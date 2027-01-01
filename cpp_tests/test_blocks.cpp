// Samples of blocks of consecutive rows, the gap around what is used, and what must not divide them
#include "yarf_blocks.h"
#include "yarf_model_file.h"
#include "yarf_oob.h"
#include "yarf_options.h"
#include "yarf_rules.h"
#include "yarf_standard_errors.h"
#include "yarf_studies.h"

#include "example.h"

#include "catch_amalgamated.hpp"

using namespace yarf;
using Catch::Matchers::ContainsSubstring;

namespace {

Settings blocks(int size, int length, bool circular = false, int gap = 0) {
  Settings settings;
  settings.sample_size = size;
  settings.block_length = length;
  settings.circular_blocks = circular;
  settings.oob_gap = gap;
  return settings;
}

std::unique_ptr<ForestModel> forest(const TrainingData& data, const Settings& settings, int num_threads = 1, int num_trees = 25, const std::vector<std::vector<int>>& samples = {},
                                    const std::function<void(Hooks&)>& hooks = [](Hooks&) {}) {
  std::unique_ptr<ForestModel> model(new ForestModel(data, settings, samples, {}, tree_seeds(3, num_trees), 3));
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

// by definition: rows farther than `gap` from all that are used
std::vector<char> far_from(const std::vector<int>& used, int n, int gap) {
  std::vector<char> result(n, 1);
  for (int i = 0; i < n; i++) {
    for (int row : used) {
      result[i] = std::abs(row - i) <= gap ? 0 : result[i];
    }
  }
  return result;
}

}  // namespace

TEST_CASE("blocks of one row are the usual bootstrap") {
  const TrainingData data = example_data(60, 3);
  CHECK(block_sample(60, 45, 1, false, 7) == bootstrap_sample(60, 45, 7));
  CHECK(block_sample(60, 45, 1, true, 7) == bootstrap_sample(60, 45, 7));
  Settings usual;
  usual.sample_size = 60;
  CHECK(predictions(*forest(data, blocks(60, 1))) == predictions(*forest(data, usual)));
}

TEST_CASE("the blocks begin where the random numbers of the tree say, and all beginnings are equally likely") {
  const int n = 23, length = 5;
  for (bool circular : {false, true}) {
    const int num_starts = circular ? n : n - length + 1;
    std::vector<int> counts(num_starts, 0);
    for (std::int64_t seed : tree_seeds(1, 4000)) {
      const std::vector<int> sample = block_sample(n, 23, length, circular, seed);
      REQUIRE(sample.size() == 25);  // 4.6 blocks are rounded to 5
      Random rng = sampling_rng(seed);
      for (std::size_t b = 0; b < 5; b++) {
        const int start = rng.rand_int(num_starts);
        counts[start]++;
        for (int k = 0; k < length; k++) {
          REQUIRE(sample[b * length + k] == (start + k) % n);
        }
      }
    }
    const double expected = 20000.0 / num_starts;
    double chi_squared = 0;
    for (int count : counts) {
      chi_squared += (count - expected) * (count - expected) / expected;
    }
    CHECK(chi_squared < 54);  // about the 0.9999 quantile with 22 degrees of freedom
  }
  CHECK(block_sample(23, 7, 5, false, 1).size() == 5);
  CHECK(block_sample(23, 8, 5, false, 1).size() == 10);
  CHECK(block_sample(23, 1, 5, false, 1).size() == 5);  // at least one block
  CHECK_THROWS_AS(block_sample(23, 23, 24, false, 1), std::invalid_argument);
  CHECK(Sampler(example_data(23, 1), blocks(23, 5, true)).draw(9) == block_sample(23, 23, 5, true, 9));
}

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

TEST_CASE("what is out of bag has no neighbor in the sample, whoever draws it") {
  const TrainingData data = example_data(80, 2);
  const auto check = [&](const ForestModel& model, int gap) {
    for (int t = 0; t < model.num_trees(); t++) {
      std::vector<int> used = model.sample_of(t);
      used.insert(used.end(), model.other_indices_of(t).begin(), model.other_indices_of(t).end());
      CHECK(model.out_of_bag(t) == far_from(used, 80, gap));
    }
  };
  const auto model = forest(data, blocks(80, 8, false, 7));
  check(*model, 7);
  // the gap changes no tree
  const auto without = forest(data, blocks(80, 8));
  check(*without, 0);
  CHECK(model->predict(data.X.data(), 80, 1, no_poll) == without->predict(data.X.data(), 80, 1, no_poll));
  // given samples
  std::vector<std::vector<int>> samples;
  for (int t = 0; t < 25; t++) {
    samples.push_back(model->sample_of(t));
  }
  Settings given;
  given.oob_gap = 7;
  CHECK(predictions(*forest(data, given, 2, 25, samples)) == predictions(*model));
  // honest trees: both halves
  Settings honest;
  honest.sample_size = 20;
  honest.replace = false;
  honest.honest = true;
  honest.oob_gap = 2;
  check(*forest(data, honest), 2);
  // clusters stay together: one of which a row is near is not out of bag
  Settings clusters;
  clusters.sample_size = 40;
  clusters.oob_gap = 3;
  for (int i = 0; i < 80; i++) {
    clusters.clusters.push_back(i / 8);
  }
  const auto of_clusters = forest(data, clusters);
  for (int t = 0; t < 25; t++) {
    const std::vector<char> far = far_from(of_clusters->sample_of(t), 80, 3);
    for (int i = 0; i < 80; i++) {
      const int first = i / 8 * 8;
      CHECK((of_clusters->out_of_bag(t)[i] != 0) == std::all_of(far.begin() + first, far.begin() + first + 8, [](char is_far) { return is_far != 0; }));
    }
  }
}

TEST_CASE("forests of blocks: threads, refits, custom functions and files") {
  for (int num_classes : {0, 3}) {
    const TrainingData data = example_data(120, 3, num_classes);
    const Settings settings = blocks(90, 10, num_classes == 0, 9);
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
    for (int t = 0; t < 25; t++) {
      CHECK(changed->sample_of(t).size() == 10);
      CHECK(changed->out_of_bag(t) == far_from(changed->sample_of(t), 120, 9));
    }
  }
}

TEST_CASE("the rows that must stay together") {
  CHECK(dependent_groups(Settings(), 5).empty());
  CHECK(dependent_groups(blocks(5, 1), 5).empty());
  CHECK(dependent_groups(blocks(5, 2), 5) == std::vector<int>{0, 0, 1, 1, 2});
  CHECK(dependent_groups(blocks(5, 2, false, 3), 5) == std::vector<int>{0, 0, 0, 1, 1});
  Settings clusters = blocks(5, 0, false, 3);
  clusters.clusters = {1, 0, 1, 0, 1};
  CHECK(dependent_groups(clusters, 5) == clusters.clusters);
  // tuning gives the same for all numbers of threads
  const auto model = forest(example_data(100, 3), blocks(100, 10, false, 9), 1, 40);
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

TEST_CASE("a file has the blocks and the gap only if they are used") {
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
  file.settings.block_length = 4;
  file.settings.circular_blocks = true;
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
    CHECK(bytes.size() == plain.size() + 10 + (honest ? 1 : 0));
    const Settings back = read_model(bytes.data(), bytes.size()).settings;
    CHECK((back.block_length == 4 && back.circular_blocks && back.oob_gap == 6 && back.honest == honest));
    bytes[bytes.size() - 8 - 10] = 3;  // no such part
    const std::vector<unsigned char> unknown = with_checksum(bytes);
    CHECK_THROWS_WITH(read_model(unknown.data(), unknown.size()), ContainsSubstring("not known"));
    bytes[bytes.size() - 8 - 10] = 2;
    bytes[bytes.size() - 8 - 9] = 31;  // longer than the data
    const std::vector<unsigned char> too_long = with_checksum(bytes);
    CHECK_THROWS_WITH(read_model(too_long.data(), too_long.size()), ContainsSubstring("do not fit"));
  }
  const Settings none = read_model(plain.data(), plain.size()).settings;
  CHECK((none.block_length == 0 && !none.circular_blocks && none.oob_gap == 0 && !none.honest));
}

TEST_CASE("what does not fit together is an error") {
  const TrainingData data = example_data(40, 2);
  const auto make = [&](const std::function<void(Settings&)>& change) {
    Settings settings = blocks(40, 5);
    change(settings);
    ForestModel(data, settings, {}, {}, {1}, 1);
  };
  CHECK_NOTHROW(make([](Settings&) {}));
  CHECK_THROWS_AS(make([](Settings& s) { s.block_length = -1; }), std::invalid_argument);
  CHECK_THROWS_AS(make([](Settings& s) { s.oob_gap = -1; }), std::invalid_argument);
  CHECK_THROWS_WITH(make([](Settings& s) { s.block_length = 40; }), ContainsSubstring("so long"));
  CHECK_THROWS_WITH(make([](Settings& s) { s.oob_gap = 35; }), ContainsSubstring("so long"));
  CHECK_NOTHROW(make([](Settings& s) { s.oob_gap = 34; }));
  CHECK_THROWS_AS(make([](Settings& s) { s.block_length = 0; s.circular_blocks = true; }), std::invalid_argument);
  CHECK_THROWS_WITH(make([](Settings& s) { s.replace = false; }), ContainsSubstring("with replacement"));
  CHECK_THROWS_AS(make([](Settings& s) { s.poisson_bootstrap = true; }), std::invalid_argument);
  CHECK_THROWS_AS(make([](Settings& s) { s.strata.assign(40, 0); }), std::invalid_argument);
  CHECK_THROWS_AS(make([](Settings& s) { s.clusters.assign(40, 0); }), std::invalid_argument);
  const auto model = forest(data, blocks(40, 5, false, 4), 1, 200);
  CHECK_THROWS_WITH(model->prepare_on_rows({1, 2, 3, 9, 10}, {}, 5, 1), ContainsSubstring("follow each other"));
  CHECK_THROWS_WITH(model->prepare_with_part({1, 2, 3, 9, 10}, 5, 1), ContainsSubstring("follow each other"));
  CHECK_THROWS_WITH(standard_errors(*model, data.X.data(), 3, 0, StandardErrorOptions(), 1, no_poll), ContainsSubstring("'blocks'"));
  CHECK_THROWS_WITH(extract_rules(*model, RuleOptions(), 1, no_poll), ContainsSubstring("'blocks'"));
}
