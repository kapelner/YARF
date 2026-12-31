// Prediction intervals from out-of-bag errors against a direct calculation
#include "yarf_oob_intervals.h"
#include "yarf_options.h"

#include "example.h"

#include "catch_amalgamated.hpp"

using namespace yarf;
using Catch::Matchers::ContainsSubstring;

namespace {

// The mean of the trees plus 100, or two numbers
void mean_and_100(const double* y_hats, int n, int, const double*, int, int, const int*, const Node* const*, Forest&, std::vector<double>& result, std::string&) {
  result.assign(1, 100);
  for (int i = 0; i < n; i++) {
    result[0] += y_hats[i] / n;
  }
}
void two_numbers(const double*, int, int, const double*, int, int, const int*, const Node* const*, Forest&, std::vector<double>& result, std::string&) { result = {1, 2}; }

std::unique_ptr<ForestModel> forest(const TrainingData& data, int num_trees, const Settings& settings = Settings(), const std::vector<std::vector<int>>& samples = {},
                                    const std::function<void(Hooks&)>& hooks = [](Hooks&) {}) {
  Settings s = settings;
  s.mtry = 2;
  s.nodesize = 5;
  s.sample_size = samples.empty() ? data.n : 0;  // 0: the samples are given
  std::unique_ptr<ForestModel> model(new ForestModel(data, s, samples, {}, tree_seeds(5, num_trees), 5));
  model->set_hooks(hooks);
  model->build(3);
  model->wait(no_poll);
  return model;
}

// The errors from the predictions of the single trees and their samples. Without an out-of-bag tree: left out
std::vector<double> direct_errors(ForestModel& model) {
  const int n = model.n(), B = model.num_trees();
  const std::vector<int>& clusters = model.settings().clusters;
  std::vector<double> all(static_cast<std::size_t>(n) * B), errors;
  model.predict_all_trees(model.data().X.data(), n, false, all.data(), 1, no_poll);
  for (int i = 0; i < n; i++) {
    double sum = 0, num = 0;
    for (int b = 0; b < B; b++) {
      const std::vector<int>& sample = model.sample_of(b);
      if (std::none_of(sample.begin(), sample.end(), [&](int row) { return row == i || (!clusters.empty() && clusters[row] == clusters[i]); })) {
        sum += all[static_cast<std::size_t>(b) * n + i];
        num++;
      }
    }
    if (num > 0) {
      errors.push_back(model.data().y[i] - sum / num);
    }
  }
  return errors;
}

// the smallest of the values with at least the share g at or below it, by trying all
double direct_quantile(const std::vector<double>& values, double g) {
  double best = std::numeric_limits<double>::infinity();
  for (double value : values) {
    const double share = std::count_if(values.begin(), values.end(), [&](double v) { return v <= value; }) / static_cast<double>(values.size());
    best = share >= g - 1e-9 && value < best ? value : best;
  }
  return best;
}

}  // namespace

TEST_CASE("a weighted quantile is the first value with enough weight up to it") {
  std::vector<std::pair<double, double>> values;
  for (int i = 1; i <= 40; i++) {
    values.emplace_back(i, 1);
  }
  // (1 - 0.95) / 2 * 40 is a little above 1 with doubles
  CHECK(weighted_quantile(values, (1 - 0.95) / 2) == 1);
  CHECK(weighted_quantile(values, (1 + 0.95) / 2) == 39);
  CHECK(weighted_quantile(values, 0.026) == 2);
  CHECK(weighted_quantile(values, 1) == 40);
  CHECK(weighted_quantile(values, 1e-15) == 1);
  // whole weights are copies
  const std::vector<std::pair<double, double>> weighted = {{-1, 2}, {0, 1}, {3, 4}, {7, 3}}, copies = {{-1, 1}, {-1, 1}, {0, 1}, {3, 1}, {3, 1}, {3, 1}, {3, 1}, {7, 1}, {7, 1}, {7, 1}};
  for (double g : {0.05, 0.2, 0.21, 0.3, 0.31, 0.5, 0.7, 0.71, 0.95}) {
    CHECK(weighted_quantile(weighted, g) == weighted_quantile(copies, g));
  }
  CHECK(weighted_quantile({{5, 0.1}}, 0.5) == 5);
}

TEST_CASE("intervals from out-of-bag errors are those of a direct calculation, for every number of threads") {
  const TrainingData data = example_data(97, 3), other = example_data(20, 3, 0, 4);
  for (bool with_clusters : {false, true}) {
    Settings settings;
    for (int i = 0; with_clusters && i < data.n; i++) {
      settings.clusters.push_back(i / 4);
    }
    const auto model = forest(data, 60, settings);
    const std::vector<double> errors = direct_errors(*model), fit = model->predict(other.X.data(), 20, 1, no_poll);
    for (double level : {0.5, 0.9}) {
      const OobIntervals intervals = oob_intervals(*model, other.X.data(), 20, level, 1, no_poll);
      CHECK(intervals.errors.num_errors == 97);
      CHECK(intervals.errors.num_units == (with_clusters ? 25 : 97));
      CHECK(intervals.errors.num_missing == 0);
      CHECK(intervals.errors.lower == Catch::Approx(direct_quantile(errors, (1 - level) / 2)));
      CHECK(intervals.errors.upper == Catch::Approx(direct_quantile(errors, (1 + level) / 2)));
      REQUIRE(intervals.values.size() == 60);
      for (std::size_t i = 0; i < 20; i++) {
        CHECK(intervals.values[i] == fit[i]);
        CHECK(intervals.values[20 + i] == fit[i] + intervals.errors.lower);
        CHECK(intervals.values[40 + i] == fit[i] + intervals.errors.upper);
      }
      CHECK(oob_intervals(*model, other.X.data(), 20, level, 4, no_poll).values == intervals.values);
    }
  }
}

TEST_CASE("weights, missing responses and observations that are never out of bag") {
  TrainingData data = example_data(80, 2);
  data.weights.assign(80, 1);
  for (int i = 0; i < 80; i++) {
    data.weights[i] = i % 3;  // every third counts nothing
  }
  // observation 1 is in all samples, and 3, which counts nothing, too
  std::vector<std::vector<int>> samples;
  Random rng(3);
  for (int b = 0; b < 50; b++) {
    samples.push_back({1, 3});
    for (int i = 0; i < 50; i++) {
      samples.back().push_back(rng.rand_int(80));
    }
  }
  const auto model = forest(data, 50, Settings(), samples);
  const OobErrorQuantiles found = oob_error_quantiles(*model, 0.8, 2, no_poll);
  CHECK(found.num_missing == 1);
  CHECK(found.num_errors == 52);  // 80 - 27 without weight - 1
  const std::vector<double> y_hat = model->predict_out_of_bag(1, no_poll);
  std::vector<double> copies;
  for (int i = 0; i < 80; i++) {
    for (int k = 0; k < i % 3 && !is_missing(y_hat[i]); k++) {
      copies.push_back(data.y[i] - y_hat[i]);
    }
  }
  CHECK(found.lower == direct_quantile(copies, 0.1));
  CHECK(found.upper == direct_quantile(copies, 0.9));
}

TEST_CASE("an aggregation of one number has intervals of its own errors") {
  const TrainingData data = example_data(60, 2);
  const auto shifted = [](Hooks& hooks) { hooks.aggregation = mean_and_100; };
  const OobErrorQuantiles usual = oob_error_quantiles(*forest(data, 40), 0.9, 1, no_poll), moved = oob_error_quantiles(*forest(data, 40, Settings(), {}, shifted), 0.9, 1, no_poll);
  // the signed errors take the shift out again
  CHECK(moved.lower == Catch::Approx(usual.lower - 100));
  CHECK(moved.upper == Catch::Approx(usual.upper - 100));
  const auto two = [](Hooks& hooks) { hooks.aggregation = two_numbers; };
  CHECK_THROWS_WITH(oob_error_quantiles(*forest(data, 10, Settings(), {}, two), 0.9, 1, no_poll), ContainsSubstring("2 numbers"));
}

TEST_CASE("models and levels without intervals from out-of-bag errors") {
  const TrainingData data = example_data(30, 2);
  const auto model = forest(data, 20);
  for (double level : {0.0, 1.0, -1.0, MISSING}) {
    CHECK_THROWS_WITH(oob_error_quantiles(*model, level, 1, no_poll), ContainsSubstring("level"));
  }
  CHECK_THROWS_WITH(oob_error_quantiles(*forest(example_data(30, 2, 3), 5), 0.9, 1, no_poll), ContainsSubstring("regressions only"));
  std::vector<int> all;
  for (int i = 0; i < 30; i++) {
    all.push_back(i);
  }
  CHECK_THROWS_WITH(oob_error_quantiles(*forest(data, 2, Settings(), {all, all}), 0.9, 1, no_poll), ContainsSubstring("no observation has an out-of-bag prediction"));
  const auto prepares = [](Hooks& hooks) { hooks.prepare_tree = +[](Tree&, Forest&, std::string&) {}; };
  CHECK_THROWS_WITH(oob_error_quantiles(*forest(data, 5, Settings(), {}, prepares), 0.9, 1, no_poll), ContainsSubstring("prepare_tree_script"));
}
