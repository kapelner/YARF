// Lists of rules
#include "example.h"

#include "yarf_options.h"
#include "yarf_rules.h"

#include "catch_amalgamated.hpp"

using Catch::Approx;
using namespace yarf;

TEST_CASE("weights that are not negative") {
  // without a penalty and with positive solutions, these are the least squares
  const std::vector<std::vector<double>> X = {{0, 1, 0, 1, 2}, {0, 0, 1, 1, 5}};
  const std::vector<double> w = {1, 2, 1, 1, 0.5};
  std::vector<double> y;
  for (std::size_t i = 0; i < 5; i++) {
    y.push_back(3 + 2 * X[0][i] + 0.5 * X[1][i]);
  }
  NonnegativeRidge fit = nonnegative_ridge(X, y, w, 0);
  CHECK(fit.constant == Approx(3));
  CHECK(fit.weights[0] == Approx(2));
  CHECK(fit.weights[1] == Approx(0.5));
  // one column with a penalty: covariance / (variance + penalty)
  fit = nonnegative_ridge({{0, 1}}, {1, 3}, {1, 1}, 0.25);
  CHECK(fit.weights[0] == Approx(0.5 / 0.5));
  CHECK(fit.constant == Approx(2 - 0.5));
  // a column with a negative effect gets nothing
  fit = nonnegative_ridge({{0, 1}}, {3, 1}, {1, 1}, 0);
  CHECK(fit.weights[0] == 0);
  CHECK(fit.constant == Approx(2));
}

TEST_CASE("a list of rules does not depend on the threads, and says what the data do") {
  for (int num_classes : {0, 2}) {
    TrainingData data = example_data(200, 4, num_classes);
    for (int i = 0; i < 200; i += 7) {
      data.X(i, 1) = MISSING;
    }
    Settings settings;
    settings.sample_size = 200;
    settings.mtry = 2;
    for (int i = 0; i < 200; i++) {
      settings.clusters.push_back(i / 2);
    }
    ForestModel model(data, settings, {}, {}, tree_seeds(3, 10), 3);
    model.build(2);
    model.wait(no_poll);
    RuleOptions options;
    options.num_trees = 100;
    options.num_folds = 5;
    const RuleList one = extract_rules(model, options, 1, no_poll), four = extract_rules(model, options, 4, no_poll);
    REQUIRE(!one.rules.empty());
    REQUIRE(one.rules.size() == four.rules.size());
    CHECK(one.constant == four.constant);
    CHECK(one.chosen == four.chosen);
    for (std::size_t r = 0; r < one.rules.size(); r++) {
      CHECK(one.rules[r].weight == four.rules[r].weight);
      CHECK(one.rules[r].frequency == four.rules[r].frequency);
      CHECK(one.rules[r].conditions.size() <= 2);
    }
    CHECK(one.rules[0].conditions[0].feature == 0);
    const std::vector<double> low = {0.05, 0.5, 0.5, 0.5}, high = {0.95, 0.5, 0.5, 0.5};
    CHECK(one.predict(high.data()) > one.predict(low.data()) + 0.5);
    options.min_frequency = 0.99;
    CHECK(extract_rules(model, options, 2, no_poll).rules.size() <= 1);
  }
}

TEST_CASE("what conditions say and hold for") {
  const Condition below = {0, 2.5, true, true}, above = {1, 1, false, false}, known = {2, MISSING, true, false}, missing = {2, MISSING, false, true};
  CHECK(below.holds(2));
  CHECK_FALSE(below.holds(2.5));
  CHECK(below.holds(MISSING));
  CHECK(above.holds(1));
  CHECK_FALSE(above.holds(MISSING));
  CHECK(known.holds(7));
  CHECK_FALSE(known.holds(MISSING));
  CHECK(missing.holds(MISSING));
  CHECK_FALSE(missing.holds(7));
  Rule rule;
  rule.conditions = {below, above, known};
  CHECK(text_of(rule, {"size", "center", "age"}, {0, 1, 0}) == "size < 2.5 or missing & center & age is known");
}
