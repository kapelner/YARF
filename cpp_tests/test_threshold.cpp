// Classes from probabilities and shares, against direct calculations
#include "example.h"

#include "yarf_oob.h"
#include "yarf_threshold.h"

#include "catch_amalgamated.hpp"

using Catch::Approx;
using namespace yarf;

namespace {

void first_class(const double*, int, int, const double*, int, int, const int*, const Node* const*, Forest&, std::vector<double>& y_hat, std::string&) { y_hat.assign(1, 1); }

// class 2 of 2 has the first 20 of 100 rows
TrainingData rare_data() {
  TrainingData data = example_data(100, 3, 2);
  for (int i = 0; i < 100; i++) {
    data.y[i] = i < 20 ? 2 : 1;
  }
  return data;
}

std::unique_ptr<ForestModel> forest_with(const TrainingData& data, Settings settings, std::vector<std::vector<int>> samples = {}) {
  if (samples.empty() && settings.sample_size == 0) {
    settings.sample_size = data.n;
  }
  std::unique_ptr<ForestModel> model(new ForestModel(data, settings, samples, {}, {1, 2, 3, 4, 5, 6, 7, 8, 9, 10}, 1));
  model->build(1);
  model->wait(no_poll);
  return model;
}

}  // namespace

TEST_CASE("a class is predicted if its probability is the largest compared with its share") {
  // three rows with two classes
  CHECK(classes_above_shares({0.85, 0.8, 0.75, 0.15, 0.2, 0.25}, {0.8, 0.2}) == std::vector<double>{1, 2, 2});
  // equal but for rounding: the smallest share wins
  CHECK(classes_above_shares({0.9, 0.1 - 1e-17}, {0.9, 0.1}) == std::vector<double>{2});
  CHECK(classes_above_shares({0.1, 0.9}, {0.1, 0.9}) == std::vector<double>{1});
  CHECK(classes_above_shares({0.25, 0.25, 0.5}, {0.25, 0.25, 0.5}) == std::vector<double>{1});
  CHECK(classes_above_shares({0.5, 0.5}, {1, 0}) == std::vector<double>{1});
  CHECK(is_missing(classes_above_shares({MISSING, MISSING}, {0.5, 0.5})[0]));
  CHECK_THROWS_AS(classes_above_shares({0.5, 0.5, 0.5}, {0.5, 0.5}), std::invalid_argument);
}

TEST_CASE("the shares follow the weights and the samples") {
  TrainingData data = rare_data();
  Settings settings;
  CHECK(threshold_shares(*forest_with(data, settings), 2, {}, false) == std::vector<double>{0.8, 0.2});
  settings.stratify_by_class = true;
  settings.stratum_sizes = {10, 30};
  settings.sample_size = 40;
  CHECK(threshold_shares(*forest_with(data, settings), 2, {}, false) == std::vector<double>{0.25, 0.75});
  CHECK(threshold_shares(*forest_with(data, settings), 2, {}, true) == std::vector<double>{0.8, 0.2});
  for (int i = 0; i < 100; i++) {
    data.weights.push_back(i < 20 ? 3 : 1);
  }
  CHECK(threshold_shares(*forest_with(data, settings), 2, {}, false)[1] == Approx(90.0 / 100));
  CHECK(threshold_shares(*forest_with(data, settings), 2, {}, true)[1] == Approx(60.0 / 140));
}

TEST_CASE("shares that are not known are errors, unless they are given or the probabilities were corrected") {
  const TrainingData data = rare_data();
  Settings settings;
  for (int i = 0; i < 100; i++) {
    settings.strata.push_back(i % 2);
  }
  CHECK_NOTHROW(threshold_shares(*forest_with(data, settings), 2, {}, false));
  settings.stratum_sizes = {10, 40};
  settings.sample_size = 50;
  const auto model = forest_with(data, settings);
  CHECK_THROWS_AS(threshold_shares(*model, 2, {}, false), std::invalid_argument);
  CHECK(threshold_shares(*model, 2, {}, true)[1] == Approx(0.2));
  CHECK(threshold_shares(*model, 2, {0.7, 0.3}, false) == std::vector<double>{0.7, 0.3});
  CHECK_THROWS_AS(threshold_shares(*model, 2, {0.7, 0.4}, false), std::invalid_argument);
  CHECK_THROWS_AS(threshold_shares(*model, 2, {1}, false), std::invalid_argument);
  CHECK_THROWS_AS(threshold_shares(*model, 2, {1.5, -0.5}, false), std::invalid_argument);

  const auto given = example_forest(data, 5, 1);
  CHECK_THROWS_AS(threshold_shares(*given, 2, {}, false), std::invalid_argument);
  std::vector<int> all;
  for (int i = 0; i < 100; i++) {
    all.push_back(i);
  }
  CHECK(threshold_shares(*forest_with(data, Settings(), std::vector<std::vector<int>>(10, all)), 2, {}, false)[1] == Approx(0.2));

  const auto custom = forest_with(data, Settings());
  custom->set_hooks([](Hooks& hooks) { hooks.aggregation = first_class; });
  CHECK_THROWS_AS(threshold_shares(*custom, 2, {}, false), std::invalid_argument);
  CHECK_THROWS_AS(threshold_shares(*example_forest(example_data(50, 2), 2, 1), 0, {}, false), std::invalid_argument);
}

TEST_CASE("the out-of-bag summary has the classes by the threshold") {
  const TrainingData data = example_data(200, 3, 3);
  const auto model = example_forest(data, 25, 1);
  const std::vector<double> shares = {0.6, 0.3, 0.1};
  for (CalibrationMethod method : {CalibrationMethod::NONE, CalibrationMethod::LOGISTIC}) {
    const OobSummary s = oob_summary(*model, 3, nullptr, false, 1, no_poll, ClassThreshold{shares, method});
    CHECK(s.y_hat == classes_above_shares(oob_probabilities(*model, 3, nullptr, 1, no_poll, method, model->seed()).probabilities, shares));
    CHECK(s.y_hat == oob_summary(*model, 3, nullptr, false, 3, no_poll, ClassThreshold{shares, method}).y_hat);
    int wrong = 0;
    for (int i = 0; i < 200; i++) {
      wrong += !is_missing(s.y_hat[i]) && s.y_hat[i] != data.y[i] ? 1 : 0;
    }
    CHECK(s.misclassification == Approx(wrong / (200.0 - s.num_missing)));
  }
}
