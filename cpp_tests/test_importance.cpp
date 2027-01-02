// The importance of features
#include "example.h"

#include "yarf_importance.h"
#include "yarf_javascript.h"
#include "yarf_math.h"
#include "yarf_oob.h"
#include "yarf_options.h"

#include "catch_amalgamated.hpp"

using Catch::Approx;
using namespace yarf;

namespace {

void set_hook(ForestModel& model, const std::string& name, const std::string& code) {
  model.set_hooks([&](Hooks& hooks) { set_javascript_hook(hooks, {name, std::string(JAVASCRIPT_MARK) + "\n" + code}, ""); });
}

// a forest that draws its own samples, as needed for subsamples
std::unique_ptr<ForestModel> forest_of(const TrainingData& data, int num_trees, int num_threads, const std::vector<std::pair<std::string, std::string>>& scripts = {}) {
  Settings settings;
  settings.mtry = 2;
  settings.nodesize = default_nodesize(data.is_a_regression);
  settings.sample_size = data.n;
  std::unique_ptr<ForestModel> model(new ForestModel(data, settings, {}, {}, tree_seeds(7, num_trees), 7));
  for (const auto& script : scripts) {
    set_hook(*model, script.first, script.second);
  }
  model->build(num_threads);
  model->wait(no_poll);
  return model;
}

double value_of(const Importance& result, int number) {
  for (const Importance::Group& group : result.groups) {
    if (group.number == number) {
      return group.value;
    }
  }
  return MISSING;
}

TrainingData with_weights_and_gaps(TrainingData data, bool weighted) {
  Random rng(9);
  for (int i = 0; i < data.n; i++) {
    for (int j = 0; j < data.p; j++) {
      data.X(i, j) = rng.rand() < 0.1 ? MISSING : data.X(i, j);
    }
    if (weighted) {
      data.weights.push_back(i % 5 == 0 ? 0 : rng.rand());
    }
  }
  return data;
}

}  // namespace

TEST_CASE("the feature that matters comes first, and one that no tree uses has exactly no importance") {
  for (int num_classes : {0, 3}) {
    TrainingData data = example_data(300, 4, num_classes);
    data.X.col(2).setConstant(1);
    const auto model = forest_of(data, 60, 2);
    const Importance result = importance(*model, ImportanceOptions(), 2, no_poll);
    REQUIRE(result.groups.size() == 4);
    CHECK(result.groups[0].number == 0);
    CHECK(result.groups[0].value > 10 * std::abs(result.groups[1].value));
    CHECK(value_of(result, 2) == 0);
    CHECK(is_missing(result.groups[0].standard_error));
    for (int k = 1; k < 4; k++) {
      CHECK(result.groups[k - 1].value >= result.groups[k].value);
    }
    if (num_classes == 0) {
      const OobSummary s = oob_summary(*model, 0, nullptr, false, 1, no_poll);
      CHECK(result.loss == Approx(s.l2 / (data.n - s.num_missing)));
      CHECK(result.unit == "mean squared error");
      // y = 3 x + noise: permuting x adds about twice the variance of 3 x, less what the forest smoothes
      CHECK(result.groups[0].value == Approx(1.5).epsilon(0.15));
    } else {
      CHECK(result.unit == "misclassification rate");
    }
  }
}

// The short cut must give what predicting the permuted data does. The aggregation makes it take the long way, with the same prediction.
TEST_CASE("the short cut gives the same as predicting everything again") {
  for (bool weighted : {false, true}) {
    const TrainingData data = with_weights_and_gaps(example_data(200, 5), weighted);
    const auto model = forest_of(data, 30, 1);
    ImportanceOptions options;
    options.groups = {{0}, {1, 2}, {0, 4}, {3}, {}};
    options.num_permutations = 3;
    const Importance fast = importance(*model, options, 1, no_poll);
    set_hook(*model, "aggregation", "function aggregateYhatsIntoOneYhat(y_hats, yarf) { let s = 0; for (const v of y_hats) s += v; return s / y_hats.length; }");
    const Importance slow = importance(*model, options, 4, no_poll);
    CHECK(fast.loss == Approx(slow.loss));
    for (int g = 0; g < 5; g++) {
      CHECK(value_of(fast, g) == Approx(value_of(slow, g)).margin(1e-10));
    }
    CHECK(value_of(fast, 4) == 0);
  }
}

// Without a custom cost, the means are added up for several permutations at a time, and votes are counted only once. With one, each permutation is computed by itself. Both must be the same numbers, not
// only nearly so.
TEST_CASE("the importance is the same to the last digit as with the usual error as a custom cost") {
  for (int num_classes : {0, 2, 4}) {
    for (bool gaps : {false, true}) {
      TrainingData data = example_data(150, 5, num_classes);
      if (gaps) {
        data = with_weights_and_gaps(data, false);
      }
      ImportanceOptions options;
      options.groups = {{0}, {1, 2}, {2, 3}, {4}};
      const std::string cost = num_classes == 0 ? "(y_hat - y) * (y_hat - y)" : "y_hat == y ? 0 : 1";
      for (int num_trees : {3, 60}) {
        const auto usual = forest_of(data, num_trees, 1), custom = forest_of(data, num_trees, 1, {{"oob_cost", "function oobCost(y_hat, y) { return " + cost + "; }"}});
        for (int num_permutations : {1, 2, 5, 11}) {
          options.num_permutations = num_permutations;
          const Importance a = importance(*usual, options, 1, no_poll), b = importance(*custom, options, 1, no_poll);
          CAPTURE(num_classes, gaps, num_trees, num_permutations);
          CHECK(a.loss == b.loss);
          for (int g = 0; g < 4; g++) {
            CHECK(value_of(a, g) == value_of(b, g));
          }
        }
      }
    }
  }
}

TEST_CASE("the importance does not depend on the threads, nor on what else is asked for") {
  for (int num_classes : {0, 3}) {
    const TrainingData data = with_weights_and_gaps(example_data(150, 4, num_classes), true);
    ImportanceOptions options;
    options.num_subsamples = 5;
    options.subsample_size = 40;
    const Importance one = importance(*forest_of(data, 20, 1), options, 1, no_poll), four = importance(*forest_of(data, 20, 4), options, 4, no_poll);
    CHECK(one.loss == four.loss);
    for (int k = 0; k < 4; k++) {
      CHECK(one.groups[k].number == four.groups[k].number);
      CHECK(one.groups[k].value == four.groups[k].value);
      CHECK(one.groups[k].standard_error == four.groups[k].standard_error);
      CHECK(one.groups[k].standard_error >= 0);
    }
    options.groups = {{3}};
    const Importance alone = importance(*forest_of(data, 20, 2), options, 2, no_poll);
    CHECK(alone.groups[0].value == value_of(one, 3));
    options.seed = 5;
    CHECK(importance(*forest_of(data, 20, 2), options, 2, no_poll).groups[0].value != alone.groups[0].value);
  }
}

TEST_CASE("the other types depend neither on the threads nor on what else is asked for") {
  for (const std::string& name : importance_types()) {
    for (int num_classes : {0, 3}) {
      const TrainingData data = with_weights_and_gaps(example_data(150, 4, num_classes), true);
      ImportanceOptions options;
      options.type = importance_type_called(name);
      options.num_subsamples = 4;
      const Importance one = importance(*forest_of(data, 20, 1), options, 1, no_poll), four = importance(*forest_of(data, 20, 4), options, 4, no_poll);
      INFO(name);
      CHECK(one.loss == four.loss);
      CHECK(one.groups[0].number == 0);
      for (int k = 0; k < 4; k++) {
        CHECK(one.groups[k].number == four.groups[k].number);
        CHECK(one.groups[k].value == four.groups[k].value);
        CHECK(one.groups[k].standard_error == four.groups[k].standard_error);
        CHECK(one.groups[k].standard_error >= 0);
      }
      options.num_subsamples = 0;
      options.groups = {{3}, {}};
      const Importance alone = importance(*forest_of(data, 20, 2), options, 2, no_poll);
      CHECK(value_of(alone, 0) == value_of(one, 3));
      CHECK(value_of(alone, 1) == 0);
    }
  }
}

// A tree with one split on x_0 at 1/2. Its sample has the means 1 and 3 on the sides, of 2 and 2 observations, and out of bag there are 0, 2 and 7
TEST_CASE("the decrease in impurity of a single split, by hand") {
  TrainingData data;
  data.n = 7;
  data.p = 1;
  data.X.resize(7, 1);
  data.X.col(0) << 0, 0, 1, 1, 0, 0, 1;
  data.y.resize(7);
  data.y << 1, 1, 3, 3, 0, 2, 7;
  data.Xother.resize(7, 0);
  data.feature_names = {"x"};
  ForestModel model(data, Settings(), {{0, 1, 2, 3}}, {}, {1}, 1);
  model.build(1);
  model.wait(no_poll);
  ImportanceOptions options;
  options.type = ImportanceType::IMPURITY;
  CHECK(importance(model, options, 1, no_poll).groups[0].value == Approx(1));  // the variance of 1, 1, 3, 3
  options.type = ImportanceType::IMPURITY_OOB;
  // the mean of (d - 2) (y - 3): (-1) (-3), (-1) (-1), 1 (4)
  const Importance result = importance(model, options, 1, no_poll);
  CHECK(result.groups[0].value == Approx(8.0 / 3));
  CHECK(result.loss == Approx((1.0 + 1 + 16) / 3));
  options.num_permutations = 2;
  CHECK_THROWS_AS(importance(model, options, 1, no_poll), std::invalid_argument);
}

TEST_CASE("custom costs, predictions with several numbers and splits of another form") {
  const TrainingData data = example_data(150, 4);
  const std::pair<std::string, std::string> two = {"node_assign", "function assignYhatToNode(node) { return [node.y_mean(), 2 * node.y_mean()]; }"};
  const std::pair<std::string, std::string> cost = {"oob_cost", "function oobCost(y_hat, y) { return Math.abs((y_hat.length ? y_hat[0] : y_hat) - y); }"};
  CHECK_THROWS_AS(importance(*forest_of(data, 10, 2, {two}), ImportanceOptions(), 2, no_poll), std::invalid_argument);
  const auto one_number = forest_of(data, 10, 2, {cost}), two_numbers = forest_of(data, 10, 2, {two, cost});
  const Importance one = importance(*one_number, ImportanceOptions(), 2, no_poll), several = importance(*two_numbers, ImportanceOptions(), 2, no_poll);
  CHECK(one.unit == "average custom cost");
  CHECK(one.loss == Approx(oob_summary(*one_number, 0, nullptr, true, 1, no_poll).average_cost));
  for (int j = 0; j < 4; j++) {
    CHECK(value_of(one, j) == Approx(value_of(several, j)).margin(1e-12));
  }

  const auto shapes = forest_of(data, 20, 2, {{"split_candidates", "function trySplits(node) { return [{features: [0, 1], values: [node.rng().rand()]}]; }"},
                                              {"split_direction", "function goesRight(x, split) { return x[0] > split.values[0]; }"}});
  CHECK(importance(*shapes, ImportanceOptions(), 2, no_poll).groups[0].number == 0);

  // a prediction in the leaf that uses a feature which no split does
  const auto lines = forest_of(data, 10, 2, {{"mtry", "function tryVars(node) { return [1]; }"}, {"leaf_predict", "function predictAtLeaf(leaf, x) { return 3 * x[0]; }"}});
  CHECK(importance(*lines, ImportanceOptions(), 2, no_poll).groups[0].number == 0);
}

TEST_CASE("what has no importance is an error") {
  const TrainingData data = example_data(100, 3);
  CHECK(importance_type_called("permutation") == ImportanceType::PERMUTATION);
  CHECK_THROWS_WITH(importance_type_called("votes"), Catch::Matchers::ContainsSubstring("only \"permutation\""));
  const auto given = example_forest(data, 10, 1);
  ImportanceOptions options;
  options.groups = {{3}};
  CHECK_THROWS_AS(importance(*given, options, 1, no_poll), std::out_of_range);
  options.groups.clear();
  CHECK(importance(*given, options, 1, no_poll).groups[0].number == 0);
  options.num_subsamples = 5;
  CHECK_THROWS_AS(importance(*given, options, 1, no_poll), std::invalid_argument);  // the samples were given
  const auto drawn = forest_of(data, 10, 1);
  options.subsample_size = 100;
  CHECK_THROWS_AS(importance(*drawn, options, 1, no_poll), std::invalid_argument);
}

// The regressions themselves are checked in test-importance.R
TEST_CASE("Local MDI+ has one value for each column of the data, depends neither on the threads nor on the other rows, and is 0 on average") {
  for (int num_classes : {0, 3}) {
    TrainingData data = with_weights_and_gaps(example_data(150, 4, num_classes), false);
    data.feature_groups = {{0}, {1, 3}, {2}};
    const auto model = forest_of(data, 20, 2);
    const int n = data.n, players = 3, outputs = std::max(1, num_classes);
    const LocalImportance one = local_mdi_plus(*model, data.X.data(), n, num_classes, 1, no_poll);
    REQUIRE(one.num_players == players);
    REQUIRE(one.num_outputs == outputs);
    REQUIRE(one.values.size() == static_cast<std::size_t>(n * players * outputs));
    const LocalImportance four = local_mdi_plus(*model, data.X.data(), n, num_classes, 4, no_poll);
    CHECK(one.values == four.values);
    CHECK(one.baseline == four.baseline);
    const std::vector<double> x = {data.X(70, 0), data.X(70, 1), data.X(70, 2), data.X(70, 3)};
    const LocalImportance alone = local_mdi_plus(*model, x.data(), 1, num_classes, 1, no_poll);
    for (int k = 0; k < outputs; k++) {
      CHECK(one.baseline[k] == Approx(num_classes == 0 ? data.y.mean() : (data.y.array() == k + 1).cast<double>().mean()));
      for (int j = 0; j < players; j++) {
        const std::size_t begin = static_cast<std::size_t>((k * players + j) * n);
        CHECK(alone.values[k * players + j] == one.values[begin + 70]);
        double sum = 0;
        for (int i = 0; i < n; i++) {
          sum += one.values[begin + i];
        }
        CHECK(sum / n == Approx(0).margin(1e-10));
      }
    }
  }
}

TEST_CASE("classes without observations have no Local MDI+, and what cannot be explained is an error") {
  const TrainingData data = example_data(100, 3, 2), regression = example_data(100, 3);
  const auto model = forest_of(data, 5, 2);
  const LocalImportance two = local_mdi_plus(*model, data.X.data(), data.n, 2, 1, no_poll), three = local_mdi_plus(*model, data.X.data(), data.n, 3, 1, no_poll);
  CHECK(std::equal(two.values.begin(), two.values.end(), three.values.begin()));
  CHECK(std::all_of(three.values.begin() + static_cast<std::ptrdiff_t>(two.values.size()), three.values.end(), [](double value) { return value == 0; }));
  CHECK(three.baseline[2] == 0);
  CHECK_THROWS_AS(local_mdi_plus(*model, data.X.data(), data.n, 0, 1, no_poll), std::invalid_argument);
  CHECK_THROWS_AS(local_mdi_plus(*model, data.X.data(), data.n, 1, 1, no_poll), std::invalid_argument);
  const auto shapes = forest_of(regression, 5, 2, {{"split_candidates", "function trySplits(node) { return [{features: [0, 1], values: [node.rng().rand()]}]; }"},
                                                   {"split_direction", "function goesRight(x, split) { return x[0] > split.values[0]; }"}});
  CHECK_THROWS_WITH(local_mdi_plus(*shapes, regression.X.data(), regression.n, 0, 2, no_poll), Catch::Matchers::ContainsSubstring("several columns"));
  const std::vector<double> x = {std::numeric_limits<double>::infinity(), 0, 0};
  CHECK_THROWS_WITH(local_mdi_plus(*forest_of(regression, 5, 2), x.data(), 1, 0, 2, no_poll), Catch::Matchers::ContainsSubstring("infinite"));
}
