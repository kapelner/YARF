// How long an update of a forest takes, against building it: see README.md. From the root of the repository:
//   eigen="$(Rscript -e 'cat(system.file("include", package = "RcppEigen"))')"
//   gcc -std=c11 -O1 -D_GNU_SOURCE -w -c bindings/engine/src/yarf_quickjs.c -o "$TMPDIR/quickjs.o"
//   g++ -std=c++17 -O2 -Ibindings/engine/src -Ibindings/engine/include -isystem "$eigen" benchmarking/updates/compare.cpp bindings/engine/src/yarf_*.cpp "$TMPDIR/quickjs.o" -o "$TMPDIR/compare" -pthread -ldl
//   "$TMPDIR/compare" <smooth|jump|noise> <n> <new rows> <rows of an update before, or 0> <trees> <repetitions>
// It prints the medians over the repetitions, for the time of the processor and, on Linux if the kernel allows it, for the number of instructions, which does not depend on what else the computer does.
#include "yarf_forest.h"
#include "yarf_options.h"

#include <algorithm>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <ctime>
#include <string>
#if defined(__linux__)
#include <linux/perf_event.h>
#include <sys/syscall.h>
#include <unistd.h>
#endif

using namespace yarf;

namespace {

double processor_time() {
  timespec now;
  clock_gettime(CLOCK_PROCESS_CPUTIME_ID, &now);
  return static_cast<double>(now.tv_sec) + 1e-9 * static_cast<double>(now.tv_nsec);
}

// of this thread and those that it starts from now on; NaN if they cannot be counted
class Instructions {
 public:
  Instructions() {
#if defined(__linux__)
    perf_event_attr what;
    std::memset(&what, 0, sizeof(what));
    what.type = PERF_TYPE_HARDWARE;
    what.size = sizeof(what);
    what.config = PERF_COUNT_HW_INSTRUCTIONS;
    what.exclude_kernel = what.exclude_hv = what.inherit = 1;
    file_ = static_cast<int>(syscall(SYS_perf_event_open, &what, 0, -1, -1, 0));
#endif
  }
  ~Instructions() {
#if defined(__linux__)
    if (file_ >= 0) {
      close(file_);
    }
#endif
  }
  double count() const {
#if defined(__linux__)
    long long number = 0;
    if (file_ >= 0 && read(file_, &number, sizeof(number)) == sizeof(number)) {
      return static_cast<double>(number);
    }
#endif
    return MISSING;
  }

 private:
  int file_ = -1;
};

struct Cost {
  double seconds, instructions;
};
Cost cost_of_building(ForestModel& model) {
  const Instructions instructions;
  const double begin = processor_time();
  model.build(1);
  model.wait([] {});
  return {processor_time() - begin, instructions.count()};
}

double median(std::vector<double> values) {
  std::sort(values.begin(), values.end());
  return values[values.size() / 2];
}

}  // namespace

int main(int argc, char** argv) {
  if (argc != 7) {
    std::puts("compare <smooth|jump|noise> <n> <new rows> <rows of an update before, or 0> <trees> <repetitions>");
    return 1;
  }
  const std::string kind = argv[1];
  const int n = std::atoi(argv[2]), num_new = std::atoi(argv[3]), before = std::atoi(argv[4]), num_trees = std::atoi(argv[5]), repetitions = std::atoi(argv[6]), p = 10, all = n + before + num_new;
  std::vector<double> build_seconds, update_seconds, ratios, instruction_ratios;
  for (int r = 0; r < repetitions; r++) {
    Random rng(100 + r);
    TrainingData data;
    data.n = all;
    data.p = p;
    data.X.resize(all, p);
    data.y.resize(all);
    data.Xother.resize(all, 0);
    for (int j = 0; j < p; j++) {
      data.feature_names.push_back("x" + std::to_string(j));
      for (int i = 0; i < all; i++) {
        data.X(i, j) = rng.rand();
      }
    }
    for (int i = 0; i < all; i++) {
      double noise = -6;
      for (int k = 0; k < 12; k++) {
        noise += rng.rand();  // nearly normal, with the variance 1
      }
      const double a = data.X(i, 0), b = data.X(i, 1), c = data.X(i, 2);
      data.y[i] = kind == "smooth" ? std::sin(6 * a) + 2 * b * c + 0.5 * noise : kind == "jump" ? (a > 0.5 ? 2 : 0) + (b > 0.3 ? 1 : 0) + noise : noise;
    }
    const auto next_rows = [&](int have, int more) {
      std::shared_ptr<OtherRows> rows(new OtherRows());
      for (int i = 0; i < have; i++) {
        rows->kept.push_back(i);
      }
      rows->num_new = more;
      for (int j = 0; j < p; j++) {
        rows->X.insert(rows->X.end(), data.X.col(j).data() + have, data.X.col(j).data() + have + more);
      }
      rows->y.assign(data.y.data() + have, data.y.data() + have + more);
      Refit change;
      change.rows = rows;
      return change;
    };
    TrainingData first = data;
    first.n = n;
    first.X = data.X.topRows(n);
    first.y = data.y.head(n);
    first.Xother.resize(n, 0);
    Settings settings;
    settings.sample_size = n;
    settings.mtry = 3;
    settings.nodesize = 5;
    settings.poisson_bootstrap = settings.draws_by_node = true;
    std::unique_ptr<ForestModel> model(new ForestModel(first, settings, {}, {}, tree_seeds(r, num_trees), r));
    cost_of_building(*model);
    if (before > 0) {
      const Refit change = next_rows(n, before);
      std::unique_ptr<ForestModel> updated = model->prepare_refit(change);
      updated->update_from(*model, change.rows->kept);
      cost_of_building(*updated);
      model = std::move(updated);
    }
    const Refit change = next_rows(n + before, num_new);
    const std::unique_ptr<ForestModel> updated = model->prepare_refit(change), built = model->prepare_refit(change);
    if (!updated->update_from(*model, change.rows->kept)) {
      std::puts("this forest cannot be updated");
      return 1;
    }
    Cost update, build;
    if (r % 2 == 0) {
      update = cost_of_building(*updated);
      build = cost_of_building(*built);
    } else {
      build = cost_of_building(*built);
      update = cost_of_building(*updated);
    }
    build_seconds.push_back(build.seconds);
    update_seconds.push_back(update.seconds);
    ratios.push_back(update.seconds / build.seconds);
    instruction_ratios.push_back(update.instructions / build.instructions);
  }
  std::printf("%-6s n %6d  new %6d  before %5d  trees %3d | ms per tree: build %8.3f update %8.3f | update / build: time %.3f instructions %.3f\n", kind.c_str(), n, num_new, before, num_trees,
              1000 * median(build_seconds) / num_trees, 1000 * median(update_seconds) / num_trees, median(ratios), median(instruction_ratios));
}
