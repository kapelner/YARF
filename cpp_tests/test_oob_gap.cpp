// The gap around what a tree has seen, for observations in the order of time, and what must not divide them
#include "yarf_model_file.h"
#include "yarf_oob.h"
#include "yarf_oob_gap.h"
#include "yarf_options.h"
#include "yarf_rules.h"
#include "yarf_standard_errors.h"
#include "yarf_studies.h"

#include "example.h"

#include "catch_amalgamated.hpp"

using namespace yarf;
using Catch::Matchers::ContainsSubstring;

namespace {

// samples of whole blocks of `length` rows that follow each other
Settings with_gap(int n, int gap, int length) {
  Settings settings;
  settings.sample_size = n;
  settings.oob_gap = gap;
  for (int i = 0; i < n; i++) {
    settings.clusters.push_back(i / length);
  }
  return settings;
}

std::unique_ptr<ForestModel> forest(const TrainingData& data, const Settings& settings, int num_threads = 1, int num_trees = 25, const std::vector<std::vector<int>>& samples = {},
                                    const std::function<void(Hooks&)>& hooks = [](Hooks&) {}, const std::vector<std::vector<int>>& others = {}) {
  std::unique_ptr<ForestModel> model(new ForestModel(data, settings, samples, others, tree_seeds(3, num_trees), 3));
  model->set_hooks(hooks);
  model->build(num_threads);
  model->wait(no_poll);
  return model;
}

std::vector<double> predictions(ForestModel& model) {
  std::vector<double> values = model.predict(model.data().X.data(), model.n(), 2, no_poll);
  int num_outputs = 0;
  for (double value : model.predict_out_of_bag(2, no_poll, &num_outputs)) {
    values.push_back(is_missing(value) ? -999 : value);
  }
  return values;
}

void first_ten(Tree& tree, Forest&, std::string&) { tree.bootstrap_indices.resize(10); }

// by definition: rows farther than `gap` from all that are used, and with clusters, only those of which this holds for the whole cluster
std::vector<char> far_from(const std::vector<int>& used, int n, int gap, const std::vector<int>& clusters = {}) {
  std::vector<char> far(n, 1);
  for (int i = 0; i < n; i++) {
    for (int row : used) {
      far[i] = std::abs(row - i) <= gap ? 0 : far[i];
    }
  }
  std::vector<char> result = far;
  for (int i = 0; i < n && !clusters.empty(); i++) {
    for (int k = 0; k < n; k++) {
      result[i] = clusters[k] == clusters[i] && far[k] == 0 ? 0 : result[i];
    }
  }
  return result;
}

void check_out_of_bag(const ForestModel& model) {
  for (int t = 0; t < model.num_trees(); t++) {
    std::vector<int> used = model.sample_of(t);
    used.insert(used.end(), model.other_indices_of(t).begin(), model.other_indices_of(t).end());
    CHECK(model.out_of_bag(t) == far_from(used, model.n(), model.settings().oob_gap, model.settings().clusters));
  }
}

}  // namespace

TEST_CASE("the gap is that of a direct calculation") {
  Random rng(4);
  for (int repetition = 0; repetition < 300; repetition++) {
    const int n = 1 + rng.rand_int(30), gap = rng.rand_int(8);
    std::vector<int> used;
    for (int k = rng.rand_int(4); k > 0; k--) {
      used.push_back(rng.rand_int(n));
    }
    std::vector<char> is_oob = far_from(used, n, 0);
    leave_gap(is_oob, gap);
    CHECK(is_oob == far_from(used, n, gap));
  }
  std::vector<char> all(5, 1);
  leave_gap(all, std::numeric_limits<int>::max());
  CHECK(all == std::vector<char>(5, 1));
}

TEST_CASE("what is out of bag has no neighbor in the sample, however it is drawn, and no tree changes") {
  const int n = 80;
  for (int num_classes : {0, 3}) {
    const TrainingData data = example_data(n, 2, num_classes);
    const auto check = [&](Settings settings, const std::vector<std::vector<int>>& samples = {}, const std::vector<std::vector<int>>& others = {}) {
      const auto model = forest(data, settings, 1, 25, samples, [](Hooks&) {}, others);
      check_out_of_bag(*model);
      settings.oob_gap = 0;
      const auto without = forest(data, settings, 1, 25, samples, [](Hooks&) {}, others);
      check_out_of_bag(*without);
      CHECK(model->predict(data.X.data(), n, 1, no_poll) == without->predict(data.X.data(), n, 1, no_poll));
    };
    for (int gap : {1, 3, 7}) {
      Settings settings;
      settings.oob_gap = gap;
      check(settings, std::vector<std::vector<int>>(25, {40, 41, 60}), std::vector<std::vector<int>>(25, {5}));
      settings.sample_size = 12;
      check(settings);
      settings.poisson_bootstrap = true;
      check(settings);
      settings.poisson_bootstrap = false;
      settings.strata.assign(n / 2, 0);
      settings.strata.insert(settings.strata.end(), n / 2, 1);
      check(settings);
      settings.strata.clear();
      settings.replace = false;
      check(settings);
      settings.honest = true;
      check(settings);
      check(with_gap(n, gap, 8));
      settings = with_gap(n, gap, 8);
      settings.replace = false;
      settings.honest = true;
      settings.sample_size = n / 2;
      check(settings);
    }
  }
}

TEST_CASE("forests with a gap: threads, refits, custom functions and trees as bytes") {
  for (int num_classes : {0, 3}) {
    const TrainingData data = example_data(120, 3, num_classes);
    const Settings settings = with_gap(120, 9, 10);
    const auto model = forest(data, settings);
    const std::vector<double> expected = predictions(*model);
    CHECK(predictions(*forest(data, settings, 4)) == expected);
    CHECK(predictions(*model->refit(Refit(), 2, no_poll)) == expected);
    Refit others;
    others.tree_seeds = tree_seeds(99, 25);
    const auto again = model->refit(others, 2, no_poll);
    for (int t = 0; t < 25; t++) {  // the same samples, and so the same gap
      CHECK(again->sample_of(t) == model->sample_of(t));
      CHECK(again->out_of_bag(t) == model->out_of_bag(t));
    }
    const std::vector<unsigned char> bytes = model->serialize();
    ForestModel read(data, settings, {}, {}, tree_seeds(3, 25), 3);
    read.deserialize(bytes.data(), bytes.size());
    CHECK(predictions(read) == expected);
    // a function that changes the sample: the gap is around what it leaves
    const auto changed = forest(data, settings, 2, 25, {}, [](Hooks& h) { h.prepare_tree = &first_ten; });
    CHECK(changed->sample_of(3).size() == 10);
    check_out_of_bag(*changed);
  }
}

TEST_CASE("standard errors do not depend on the gap") {
  const TrainingData data = example_data(80, 2);
  const auto errors = [&](int gap) {
    return standard_errors(*forest(data, with_gap(80, gap, 4), 2, 300), data.X.data(), 10, 0, StandardErrorOptions(), 2, no_poll).values;
  };
  const std::vector<double> with = errors(3), without = errors(0);
  for (std::size_t i = 0; i < with.size(); i++) {
    CHECK((with[i] == without[i] || (is_missing(with[i]) && is_missing(without[i]))));
  }
}

TEST_CASE("the rows that must stay together") {
  Settings settings;
  CHECK(dependent_groups(settings, 5).empty());
  settings.oob_gap = 1;
  CHECK(dependent_groups(settings, 5) == std::vector<int>{0, 0, 1, 1, 2});
  settings.oob_gap = 2;
  CHECK(dependent_groups(settings, 5) == std::vector<int>{0, 0, 0, 1, 1});
  settings.clusters = {1, 0, 1, 0, 1};
  CHECK(dependent_groups(settings, 5) == settings.clusters);
  // tuning gives the same for all numbers of threads
  Settings small;
  small.sample_size = 10;
  small.oob_gap = 4;
  const auto model = forest(example_data(100, 3), small, 1, 40);
  TuneOptions options;
  for (int mtry : {1, 2, 3}) {
    TuneSettings one;
    one.mtry = mtry;
    one.nodesize = 5;
    options.grid.push_back(one);
  }
  options.seed = 1;
  const auto errors = [&](int num_threads) {
    std::vector<double> result;
    for (const TuneCandidate& candidate : tune(*model, options, num_threads, [](int, int) {}, no_poll).candidates) {
      result.push_back(candidate.error);
    }
    return result;
  };
  CHECK(errors(1) == errors(3));
  options.grid[1].sample_size = 50;
  CHECK_THROWS_WITH(errors(1), ContainsSubstring("samples of single rows"));
}

TEST_CASE("a file has the gap only if there is one") {
  const TrainingData data = example_data(30, 1);
  ModelFile file;
  DataColumn column;
  column.name = "x0";
  column.values.assign(data.X.data(), data.X.data() + 30);
  file.X = {column};
  file.y.assign(data.y.data(), data.y.data() + 30);
  file.tree_seeds = {1};
  file.bootstrap_indices = {{0, 1}};
  const std::vector<unsigned char> plain = write_model(file);
  file.settings.oob_gap = 6;
  const auto with_checksum = [](std::vector<unsigned char> bytes) {
    bytes.resize(bytes.size() - 8);
    const std::uint64_t sum = fnv1a(bytes.data(), bytes.size());
    for (int i = 0; i < 8; i++) {
      bytes.push_back(static_cast<unsigned char>(sum >> (8 * i)));
    }
    return bytes;
  };
  for (bool honest : {false, true}) {
    file.settings.honest = honest;
    std::vector<unsigned char> bytes = write_model(file);
    CHECK(bytes.size() == plain.size() + 5 + (honest ? 1 : 0));
    const Settings back = read_model(bytes.data(), bytes.size()).settings;
    CHECK((back.oob_gap == 6 && back.honest == honest));
    bytes[bytes.size() - 8 - 5] = 3;  // no such part
    const std::vector<unsigned char> unknown = with_checksum(bytes);
    CHECK_THROWS_WITH(read_model(unknown.data(), unknown.size()), ContainsSubstring("not known"));
    bytes[bytes.size() - 8 - 5] = 2;
    bytes[bytes.size() - 8 - 4] = 30;  // as long as the data
    const std::vector<unsigned char> too_long = with_checksum(bytes);
    CHECK_THROWS_WITH(read_model(too_long.data(), too_long.size()), ContainsSubstring("does not fit"));
  }
  const Settings none = read_model(plain.data(), plain.size()).settings;
  CHECK((none.oob_gap == 0 && !none.honest));
}

TEST_CASE("what is not possible with a gap is an error") {
  const TrainingData data = example_data(40, 2);
  const auto make = [&](int gap) {
    Settings settings;
    settings.sample_size = 5;
    settings.oob_gap = gap;
    ForestModel(data, settings, {}, {}, {1}, 1);
  };
  CHECK_THROWS_WITH(make(-1), ContainsSubstring("negative"));
  CHECK_THROWS_WITH(make(39), ContainsSubstring("so long"));
  CHECK_NOTHROW(make(38));
  const auto model = forest(data, with_gap(40, 4, 5));
  CHECK_THROWS_WITH(model->prepare_on_rows({1, 2, 3, 9, 10}, {}, 5, 1), ContainsSubstring("follow each other"));
  CHECK_THROWS_WITH(model->prepare_with_part({1, 2, 3, 9, 10}, 5, 1), ContainsSubstring("follow each other"));
  CHECK_THROWS_WITH(extract_rules(*model, RuleOptions(), 1, no_poll), ContainsSubstring("'oob_gap'"));
}
