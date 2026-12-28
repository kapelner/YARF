// The samples that the engine draws for the trees: without replacement, of other sizes, by stratum and by cluster
#include "yarf_oob.h"
#include "yarf_options.h"

#include "example.h"

#include "catch_amalgamated.hpp"

#include <map>
#include <set>

using namespace yarf;

namespace {

Settings sampling(int size, bool replace = true) {
  Settings settings;
  settings.sample_size = size;
  settings.replace = replace;
  return settings;
}

std::vector<int> draw(const TrainingData& data, const Settings& settings, std::int64_t seed) { return Sampler(data, settings).draw(seed); }

std::vector<int> counts_of(const std::vector<int>& sample, const std::vector<int>& group, int num_groups) {
  std::vector<int> counts(num_groups, 0);
  for (int row : sample) {
    counts[group[row]]++;
  }
  return counts;
}

bool all_differ(const std::vector<int>& sample) { return std::set<int>(sample.begin(), sample.end()).size() == sample.size(); }

std::vector<int> repeated(const std::vector<int>& sizes) {
  std::vector<int> groups;
  for (std::size_t g = 0; g < sizes.size(); g++) {
    groups.insert(groups.end(), sizes[g], static_cast<int>(g));
  }
  return groups;
}

std::unique_ptr<ForestModel> forest(const TrainingData& data, const Settings& settings, int num_trees, int num_threads = 1) {
  std::unique_ptr<ForestModel> model(new ForestModel(data, settings, {}, {}, tree_seeds(3, num_trees), 3));
  model->build(num_threads);
  model->wait(no_poll);
  return model;
}

}  // namespace

TEST_CASE("the usual sample is the one from before there were others") {
  const TrainingData data = example_data(50, 1);
  for (int size : {1, 30, 50, 120}) {
    CHECK(draw(data, sampling(size), 7) == bootstrap_sample(50, size, 7));
  }
}

TEST_CASE("without replacement no row comes twice, and all sets of rows are equally likely") {
  const TrainingData data = example_data(5, 1);
  std::map<std::set<int>, int> counts;
  for (std::int64_t seed : tree_seeds(1, 20000)) {
    const std::vector<int> sample = draw(data, sampling(2, false), seed);
    REQUIRE(sample.size() == 2);
    REQUIRE(all_differ(sample));
    counts[std::set<int>(sample.begin(), sample.end())]++;
  }
  REQUIRE(counts.size() == 10);
  double chi_squared = 0;
  for (const auto& entry : counts) {
    chi_squared += (entry.second - 2000.0) * (entry.second - 2000.0) / 2000;
  }
  CHECK(chi_squared < 33.7);  // the 0.9999 quantile with 9 degrees of freedom
  CHECK(all_differ(draw(data, sampling(5, false), 1)));
  CHECK_THROWS_AS(Sampler(data, sampling(6, false)), std::invalid_argument);
}

TEST_CASE("strata get the numbers asked for, or their share") {
  const TrainingData data = example_data(60, 1);
  Settings settings = sampling(60);
  settings.strata = repeated({40, 15, 5});
  CHECK(counts_of(draw(data, settings, 1), settings.strata, 3) == std::vector<int>{40, 15, 5});
  settings.sample_size = 30;
  CHECK(counts_of(draw(data, settings, 1), settings.strata, 3) == std::vector<int>{20, 8, 3});  // 7.5 and 2.5 are rounded up
  settings.sample_size = 1;
  CHECK(counts_of(draw(data, settings, 1), settings.strata, 3) == std::vector<int>{1, 1, 1});
  settings.stratum_sizes = {5, 5, 50};
  settings.sample_size = 60;
  CHECK(counts_of(draw(data, settings, 1), settings.strata, 3) == std::vector<int>{5, 5, 50});
  settings.replace = false;
  CHECK_THROWS_AS(Sampler(data, settings), std::invalid_argument);
  settings.stratum_sizes = {5, 0, 5};
  const std::vector<int> sample = draw(data, settings, 1);
  CHECK(all_differ(sample));
  CHECK(counts_of(sample, settings.strata, 3) == std::vector<int>{5, 0, 5});
  settings.stratum_sizes = {5, 5};
  CHECK_THROWS_AS(Sampler(data, settings), std::invalid_argument);
  settings.stratum_sizes = {0, 0, 0};
  CHECK_THROWS_AS(Sampler(data, settings), std::invalid_argument);
  settings.stratum_sizes = {};
  settings.strata.pop_back();
  CHECK_THROWS_AS(Sampler(data, settings), std::invalid_argument);
}

TEST_CASE("a cluster is drawn with all of its rows") {
  const TrainingData data = example_data(60, 1);
  Settings settings = sampling(30);
  settings.clusters = repeated({1, 2, 3, 4, 10, 20, 5, 5, 5, 5});
  std::vector<int> times_drawn(10, 0);
  for (std::int64_t seed : tree_seeds(1, 2000)) {
    std::vector<int> times(60, 0);
    for (int row : draw(data, settings, seed)) {
      times[row]++;
    }
    int num_clusters = 0, row = 0;
    for (int size : {1, 2, 3, 4, 10, 20, 5, 5, 5, 5}) {
      CHECK(std::all_of(times.begin() + row, times.begin() + row + size, [&](int k) { return k == times[row]; }));
      times_drawn[settings.clusters[row]] += times[row];
      num_clusters += times[row];
      row += size;
    }
    CHECK(num_clusters == 5);
  }
  double chi_squared = 0;
  for (int times : times_drawn) {
    chi_squared += (times - 1000.0) * (times - 1000.0) / 1000;
  }
  CHECK(chi_squared < 33.7);  // large clusters are not drawn more often
  settings.replace = false;
  CHECK(all_differ(draw(data, settings, 1)));
  settings.strata = settings.clusters;
  CHECK_THROWS_AS(Sampler(data, settings), std::invalid_argument);
}

TEST_CASE("a cluster is out of bag with all of its rows, also if other indices or given samples use a part of it") {
  const TrainingData data = example_data(60, 2);
  Settings settings;
  settings.clusters = repeated({20, 20, 20});
  ForestModel model(data, settings, {{0, 1, 2}, {25}}, {{45}, {}}, {1, 2}, 3);
  model.build(1);
  model.wait(no_poll);
  for (int i = 0; i < 60; i++) {
    CHECK(model.tree(0).is_oob[i] == (i >= 20 && i < 40));
    CHECK(model.tree(1).is_oob[i] == (i < 20 || i >= 40));
  }
  settings.clusters.pop_back();
  CHECK_THROWS_AS(ForestModel(data, settings, {{0}}, {}, {1}, 3), std::invalid_argument);
}

TEST_CASE("strata that are the classes follow the responses in a refit, others stay") {
  const TrainingData data = example_data(90, 2, 3);
  Settings settings = sampling(30);
  settings.stratify_by_class = true;
  settings.stratum_sizes = {5, 10, 15};
  const auto classes_in = [](ForestModel& model, int t) {
    std::vector<int> counts(3, 0);
    for (int row : model.tree(t).bootstrap_indices) {
      counts[static_cast<int>(model.data().y[row]) - 1]++;
    }
    return counts;
  };
  const auto model = forest(data, settings, 4);
  CHECK(classes_in(*model, 3) == std::vector<int>{5, 10, 15});
  Refit change;
  change.y.assign(data.y.data(), data.y.data() + 90);
  std::reverse(change.y.begin(), change.y.end());
  const auto again = model->refit(change, 1, no_poll);
  CHECK(classes_in(*again, 3) == std::vector<int>{5, 10, 15});

  settings.stratify_by_class = false;
  settings.strata = repeated({30, 30, 30});
  const auto fixed = forest(data, settings, 4);
  CHECK(fixed->refit(change, 1, no_poll)->tree(3).bootstrap_indices == fixed->tree(3).bootstrap_indices);

  settings.strata.clear();
  settings.stratify_by_class = true;
  CHECK_THROWS_AS(Sampler(example_data(90, 2), settings), std::invalid_argument);  // a regression has no classes
}

TEST_CASE("the forest is the same on any number of threads and after it was saved, however its samples are drawn") {
  const TrainingData data = example_data(80, 3);
  std::vector<Settings> all = {sampling(50, false), sampling(160), sampling(40, false), sampling(40)};
  all[2].strata = repeated({10, 30, 40});
  all[3].clusters = repeated(std::vector<int>(16, 5));
  for (const Settings& settings : all) {
    const auto one = forest(data, settings, 20), four = forest(data, settings, 20, 4);
    const std::vector<double> y_hat = one->predict(data.X.data(), 80, 1, no_poll);
    CHECK(y_hat == four->predict(data.X.data(), 80, 1, no_poll));
    const std::vector<unsigned char> bytes = one->serialize();
    ForestModel loaded(data, settings, {}, {}, tree_seeds(3, 20), 3);
    loaded.deserialize(bytes.data(), bytes.size());
    CHECK(loaded.predict(data.X.data(), 80, 1, no_poll) == y_hat);
    CHECK(loaded.tree(5).is_oob == one->tree(5).is_oob);
    CHECK(one->refit(Refit(), 2, no_poll)->predict(data.X.data(), 80, 1, no_poll) == y_hat);
    // with other seeds the refit keeps the samples
    Refit change;
    change.tree_seeds = tree_seeds(4, 20);
    CHECK(one->refit(change, 2, no_poll)->tree(7).bootstrap_indices == one->tree(7).bootstrap_indices);
  }
}
