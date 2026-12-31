// Conformal intervals and sets of classes against a direct calculation of their definitions
#include "yarf_conformal.h"
#include "yarf_math.h"
#include "yarf_options.h"

#include "example.h"

#include "catch_amalgamated.hpp"

using namespace yarf;
using Catch::Matchers::ContainsSubstring;
using Catch::Matchers::WithinAbs;

namespace {

void leave_as_it_is(Tree&, Forest&, std::string&) {}

const double INFINITE = std::numeric_limits<double>::infinity();

std::unique_ptr<ForestModel> forest_of(const TrainingData& data, int num_trees, const std::function<void(Settings&)>& set = [](Settings&) {}, const std::vector<std::vector<int>>& samples = {},
                                       const std::function<void(Hooks&)>& hooks = [](Hooks&) {}) {
  Settings settings;
  settings.mtry = 2;
  settings.nodesize = 5;
  settings.sample_size = samples.empty() ? data.n : 0;
  set(settings);
  std::unique_ptr<ForestModel> model(new ForestModel(data, settings, samples, {}, tree_seeds(5, num_trees), 5));
  model->set_hooks(hooks);
  model->build(3);
  model->wait(no_poll);
  return model;
}

const Node& leaf_at(ForestModel& model, int t, const double* X, int num_rows, int row) {
  const Node* node = model.tree(t).root;
  while (!node->is_leaf) {
    node = goes_right(*node, X[static_cast<std::size_t>(node->split_attribute) * num_rows + row]) ? node->right : node->left;
  }
  return *node;
}

// The mean over the trees without observation i, of the prediction or of the share of class k
double without(ForestModel& model, int i, const double* X, int num_rows, int row, int k = 0) {
  double sum = 0, num = 0;
  for (int t = 0; t < model.num_trees(); t++) {
    if (model.tree(t).is_oob[i]) {
      const Node& leaf = leaf_at(model, t, X, num_rows, row);
      const VectorXd ys = leaf.node_ys();
      sum += k == 0 ? leaf.y_pred : static_cast<double>((ys.array() == k).count()) / static_cast<double>(ys.size());
      num++;
    }
  }
  return sum / num;
}

double weight_in_cluster(const ForestModel& model, int i) {
  const std::vector<int>& clusters = model.settings().clusters;
  return clusters.empty() ? 1 : 1.0 / static_cast<double>(std::count(clusters.begin(), clusters.end(), clusters[i]));
}

double direct_limit(std::vector<std::pair<double, double>> values, double needed) {
  std::sort(values.begin(), values.end());
  double sum = 0;
  for (const auto& value : values) {
    sum += value.second;
    if (sum >= needed - 1e-9) {
      return value.first;
    }
  }
  return INFINITE;
}

void check_intervals(ForestModel& model, const std::vector<double>& X, int num_rows, double level, int num_units) {
  const ConformalIntervals found = conformal_intervals(model, X.data(), num_rows, level, 3, no_poll);
  CHECK(found.num_units == num_units);
  for (int row = 0; row < num_rows; row++) {
    std::vector<std::pair<double, double>> lower, upper;
    for (int i = 0; i < model.n(); i++) {
      const double error = std::abs(model.data().y[i] - without(model, i, model.data().X.data(), model.n(), i)), mean = without(model, i, X.data(), num_rows, row);
      lower.emplace_back(std::isnan(error) ? INFINITE : error - mean, weight_in_cluster(model, i));
      upper.emplace_back(std::isnan(error) ? INFINITE : mean + error, weight_in_cluster(model, i));
    }
    const double low = -direct_limit(lower, level * (num_units + 1)), high = direct_limit(upper, level * (num_units + 1));
    if (std::isinf(high)) {
      CHECK((found.upper[row] == INFINITE && found.lower[row] == -INFINITE));
    } else {
      CHECK_THAT(found.lower[row], WithinAbs(low, 1e-9));
      CHECK_THAT(found.upper[row], WithinAbs(high, 1e-9));
    }
  }
  const ConformalIntervals one = conformal_intervals(model, X.data(), num_rows, level, 1, no_poll);
  CHECK((one.lower == found.lower && one.upper == found.upper));
}

std::vector<double> scores_of(const std::vector<double>& p) {
  std::vector<double> scores(p.size());
  more_probable(p.data(), static_cast<int>(p.size()), scores.data());
  return scores;
}

void check_sets(ForestModel& model, const std::vector<double>& X, int num_rows, int K, double level, int num_units) {
  const ConformalSets found = conformal_sets(model, X.data(), num_rows, K, level, 3, no_poll);
  for (int row = 0; row < num_rows; row++) {
    std::vector<double> against(K, 0);
    for (int i = 0; i < model.n(); i++) {
      std::vector<double> own, here;
      for (int k = 1; k <= K; k++) {
        own.push_back(without(model, i, model.data().X.data(), model.n(), i, k));
        here.push_back(without(model, i, X.data(), num_rows, row, k));
      }
      if (std::isnan(own[0])) {
        continue;
      }
      const double limit = scores_of(own)[static_cast<std::size_t>(model.data().y[i]) - 1];
      const std::vector<double> scores = scores_of(here);
      for (int k = 0; k < K; k++) {
        against[k] += scores[k] > limit + 1e-9 ? weight_in_cluster(model, i) : 0;
      }
    }
    int size = 0;
    for (int k = 0; k < K; k++) {
      const bool in = found.in_set[static_cast<std::size_t>(k) * num_rows + row] != 0;
      CHECK(in == (against[k] < level * (num_units + 1) - 1e-9));
      size += in;
    }
    CHECK(size > 0);
  }
  CHECK(conformal_sets(model, X.data(), num_rows, K, level, 1, no_poll).in_set == found.in_set);
}

std::vector<double> some_rows(int n, int p) {
  Random rng(8);
  std::vector<double> X(static_cast<std::size_t>(n) * p);
  for (double& x : X) {
    x = rng.rand();
  }
  return X;
}

std::vector<int> unequal_clusters(int n) {
  std::vector<int> clusters;
  for (int i = 0; i < n; i++) {
    clusters.push_back(i < n / 2 ? i / 2 : n / 4 + (i - n / 2) / 5);
  }
  return clusters;
}

}  // namespace

TEST_CASE("the score of a class is the probability of those that are more probable") {
  CHECK(scores_of({0.5, 0.25, 0.25}) == std::vector<double>{0, 0.5, 0.5});
  CHECK(scores_of({0.125, 0.25, 0.625}) == std::vector<double>{0.875, 0.625, 0});
  CHECK(scores_of({0.5, 0.5}) == std::vector<double>{0, 0});
  CHECK(scores_of({0, 1}) == std::vector<double>{1, 0});
  // equal but for rounding
  CHECK(scores_of({0.1 + 0.2, 0.3, 0.4}) == std::vector<double>{0.4, 0.4, 0});
}

TEST_CASE("conformal intervals are those of a direct calculation") {
  const std::vector<double> X = some_rows(70, 3);  // more than are computed together
  const TrainingData data = example_data(60, 3);
  for (double level : {0.5, 0.9, 0.97}) {
    check_intervals(*forest_of(data, 50), X, 70, level, 60);
  }
  check_intervals(*forest_of(data, 50, [](Settings& settings) { settings.replace = false; settings.sample_size = 20; }), X, 70, 0.8, 60);
  check_intervals(*forest_of(data, 5), X, 70, 0.8, 60);  // some observations are in all trees
  const std::vector<int> clusters = unequal_clusters(60);  // 15 of 2 and 6 of 5
  check_intervals(*forest_of(data, 50, [&](Settings& settings) { settings.clusters = clusters; }), X, 70, 0.8, 21);
}

TEST_CASE("conformal sets are those of a direct calculation") {
  const std::vector<double> X = some_rows(70, 3);
  for (int K : {2, 4}) {
    TrainingData data = example_data(60, 3, K);
    for (int i = 0; i < 60; i += 4) {
      data.y[i] = 1 + i % K;  // some noise
    }
    for (double level : {0.5, 0.9, 0.97}) {
      check_sets(*forest_of(data, 50), X, 70, K, level, 60);
    }
    const std::vector<int> clusters = unequal_clusters(60);
    check_sets(*forest_of(data, 50, [&](Settings& settings) { settings.clusters = clusters; }), X, 70, K, 0.8, 21);
  }
}

TEST_CASE("too few observations, or trees, for the level") {
  const std::vector<double> X = some_rows(3, 2);
  for (int n : {18, 19}) {
    const ConformalIntervals found = conformal_intervals(*forest_of(example_data(n, 2), 200), X.data(), 3, 0.95, 2, no_poll);
    CHECK(found.too_few == (n == 18));
    CHECK(found.num_never_out == 0);
    CHECK(std::isinf(found.upper[0]) == (n == 18));
    const ConformalSets sets = conformal_sets(*forest_of(example_data(n, 2, 3), 200), X.data(), 3, 3, 0.95, 2, no_poll);
    CHECK(sets.too_few == (n == 18));
    if (n == 18) {
      CHECK(std::count(sets.in_set.begin(), sets.in_set.end(), 1) == 9);
    }
  }
  // 0.9 x 10 is 9, whatever the last digit of the product
  CHECK(!conformal_intervals(*forest_of(example_data(9, 2), 200), X.data(), 3, 0.9, 2, no_poll).too_few);
  CHECK(conformal_intervals(*forest_of(example_data(8, 2), 200), X.data(), 3, 0.9, 2, no_poll).too_few);
}

TEST_CASE("forests without conformal intervals are errors") {
  const TrainingData data = example_data(40, 2), classes = example_data(40, 2, 3);
  const std::vector<double> X = some_rows(3, 2);
  const auto intervals = [&](ForestModel& model, double level = 0.9) { return conformal_intervals(model, X.data(), 3, level, 2, no_poll); };
  const auto model = forest_of(data, 30);
  for (double level : {0.0, 0.49, 1.0, MISSING}) {
    CHECK_THROWS_WITH(intervals(*model, level), ContainsSubstring("at least 0.5"));
  }
  CHECK_THROWS_WITH(conformal_sets(*model, X.data(), 3, 3, 0.9, 1, no_poll), ContainsSubstring("intervals are for regressions"));
  const auto of_classes = forest_of(classes, 30);
  CHECK_THROWS_WITH(intervals(*of_classes), ContainsSubstring("intervals are for regressions"));
  CHECK_THROWS_WITH(conformal_sets(*of_classes, X.data(), 3, 2, 0.9, 1, no_poll), ContainsSubstring("not all in the classes"));
  std::vector<int> all;
  for (int i = 0; i < 40; i++) {
    all.push_back(i);
  }
  const auto same = forest_of(data, 30, [](Settings&) {}, std::vector<std::vector<int>>(30, all));
  CHECK_THROWS_WITH(intervals(*same), ContainsSubstring("all trees have all observations"));
  const auto penalized = forest_of(data, 30, [](Settings& settings) { settings.feature_penalties = {0.5, 0}; });
  CHECK_THROWS_WITH(intervals(*penalized), ContainsSubstring("feature_penalty"));
  const auto prepared = forest_of(data, 30, [](Settings&) {}, {}, [](Hooks& hooks) { hooks.prepare_tree = leave_as_it_is; });
  CHECK_THROWS_WITH(intervals(*prepared), ContainsSubstring("prepare_tree_script"));
}
