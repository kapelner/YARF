// Summaries of the out-of-bag predictions
#include "example.h"

#include "yarf_math.h"
#include "yarf_oob.h"

#include "catch_amalgamated.hpp"

#include <numeric>

using Catch::Approx;

namespace {
void absolute_error(const double* y_hat, int, double y, int, const yarf::TrainingData&, double& result, std::string&) { result = std::abs(y_hat[0] - y); }
}  // namespace

TEST_CASE("the summary of a regression leaves out rows that are never out of bag") {
  const yarf::TrainingData data = example_data(100, 3);
  const auto model = example_forest(data, 2, 1);  // so few trees that some rows are in both samples
  const yarf::OobSummary s = yarf::oob_summary(*model, 0, nullptr, false, 1, no_poll);
  REQUIRE(s.num_missing > 0);
  double l1 = 0, l2 = 0, total = 0, mean = 0;
  int num_missing = 0;
  for (int i = 0; i < 100; i++) {
    mean += yarf::is_missing(s.y_hat[i]) ? 0 : data.y[i] / (100 - s.num_missing);
  }
  for (int i = 0; i < 100; i++) {
    if (yarf::is_missing(s.y_hat[i])) {
      num_missing++;
      CHECK(yarf::is_missing(s.residuals[i]));
      continue;
    }
    total += (data.y[i] - mean) * (data.y[i] - mean);
    l1 += std::abs(data.y[i] - s.y_hat[i]);
    l2 += (data.y[i] - s.y_hat[i]) * (data.y[i] - s.y_hat[i]);
  }
  CHECK(s.num_missing == num_missing);
  CHECK(s.l1 == Approx(l1));
  CHECK(s.l2 == Approx(l2));
  CHECK(s.mae == Approx(l1 / (100 - num_missing)));
  CHECK(s.rmse == Approx(std::sqrt(l2 / (100 - num_missing))));
  CHECK(s.pseudo_rsq == Approx(1 - l2 / total));
  CHECK(yarf::oob_error(s) == s.pseudo_rsq);
  CHECK(yarf::larger_error_is_better(s));
}

TEST_CASE("rows without a response do not count in the errors") {
  for (int num_classes : {0, 3}) {
    for (bool weighted : {false, true}) {
      yarf::TrainingData data = example_data(60, 3, num_classes);
      double weight = 0, squares = 0, absolute = 0, wrong = 0;
      for (int i = 0; i < 60; i++) {
        const double w = weighted ? 1 + i % 3 : 1;
        if (weighted) {
          data.weights.push_back(w);
        }
        if (i % 4 == 0) {
          data.y[i] = yarf::MISSING;
          continue;
        }
        weight += w;
        squares += w * (data.y[i] - 2) * (data.y[i] - 2);
        absolute += w * std::abs(data.y[i] - 2);
        wrong += data.y[i] == 2 ? 0 : w;
      }
      // all leaves predict 2, so that rows without a response have a prediction
      const auto model = example_forest(data, 60, 1, false);
      model->set_hooks([](yarf::Hooks& h) { h.node_assign = +[](yarf::Node&, std::vector<double>& result, std::string&) { result = {2}; }; });
      model->build(1);
      model->wait(no_poll);
      const yarf::OobSummary s = yarf::oob_summary(*model, num_classes, nullptr, false, 1, no_poll);
      REQUIRE(s.num_missing == 0);
      if (num_classes == 0) {
        CHECK(s.rmse == Approx(std::sqrt(squares / weight)));
        CHECK(s.mae == Approx(absolute / weight));
      } else {
        CHECK(s.misclassification == Approx(wrong / weight));
      }
    }
  }
}

TEST_CASE("the costs by iteration are those of the rows with a prediction") {
  for (int num_classes : {0, 3}) {
    for (bool weighted : {false, true}) {
      yarf::TrainingData data = example_data(100, 3, num_classes);
      for (int i = 0; weighted && i < 100; i++) {
        data.weights.push_back(1 + i % 3);
      }
      const auto model = example_forest(data, 1, 1, false, 1e-9);  // an odd number of votes, so without ties
      model->build(1);
      model->wait(no_poll);
      const yarf::OobSummary s = yarf::oob_summary(*model, num_classes, nullptr, false, 1, no_poll);
      REQUIRE(s.num_missing > 0);
      const std::vector<double> costs = model->oob_costs_by_iteration();
      REQUIRE(costs.size() == 1);
      CHECK(costs[0] == Approx(num_classes == 0 ? 1 - s.pseudo_rsq : s.misclassification));
    }
  }
}

TEST_CASE("a class without observations gives zeros in the confusion matrix") {
  const yarf::TrainingData data = example_data(120, 3, 3);
  const auto model = example_forest(data, 20, 1);
  const yarf::OobSummary s = yarf::oob_summary(*model, 4, nullptr, false, 1, no_poll);  // there is no class 4
  REQUIRE(s.confusion.size() == 16);
  int total = 0, right = 0;
  for (int k = 0; k < 4; k++) {
    CHECK(s.confusion[3 + 4 * k] == 0);
    CHECK(s.confusion[k + 4 * 3] == 0);
    right += s.confusion[k + 4 * k];
  }
  for (int count : s.confusion) {
    total += count;
  }
  CHECK(total == 120 - s.num_missing);
  CHECK(s.misclassification == Approx(1 - static_cast<double>(right) / total));
  CHECK(yarf::is_missing(s.model_errors[3]));
  CHECK(s.model_errors[0] == Approx(1 - s.confusion[0] / static_cast<double>(s.confusion[0] + s.confusion[4] + s.confusion[8])));
  CHECK(yarf::oob_error(s) == s.misclassification);
  CHECK_FALSE(yarf::larger_error_is_better(s));
}

TEST_CASE("a summary of some rows is that of these rows") {
  const auto model = example_forest(example_data(120, 3, 3), 20, 1);
  const yarf::OobSummary all = yarf::oob_summary(*model, 3, nullptr, false, 1, no_poll);
  const std::vector<int> rows = {5, 3, 90};
  const yarf::OobSummary some = yarf::oob_summary(*model, 3, &rows, false, 1, no_poll);
  CHECK(some.y_hat == std::vector<double>{all.y_hat[5], all.y_hat[3], all.y_hat[90]});
  CHECK(std::accumulate(some.confusion.begin(), some.confusion.end(), 0) == 3 - some.num_missing);
  const std::vector<int> wrong = {120};
  CHECK_THROWS(yarf::oob_summary(*model, 3, &wrong, false, 1, no_poll));
}

TEST_CASE("the median of custom costs leaves out rows that are never out of bag") {
  const yarf::TrainingData data = example_data(100, 3);
  const auto model = example_forest(data, 2, 1);
  CHECK_THROWS(yarf::oob_summary(*model, 0, nullptr, true, 1, no_poll));  // there is no custom cost yet
  model->set_hooks([](yarf::Hooks& hooks) { hooks.oob_cost = &absolute_error; });
  const yarf::OobSummary s = yarf::oob_summary(*model, 0, nullptr, true, 1, no_poll);
  std::vector<double> costs;
  for (int i = 0; i < 100; i++) {
    if (!yarf::is_missing(s.y_hat[i])) {
      costs.push_back(std::abs(s.y_hat[i] - data.y[i]));
    }
  }
  std::sort(costs.begin(), costs.end());
  const std::size_t half = costs.size() / 2;
  CHECK(s.median_cost == Approx(costs.size() % 2 == 1 ? costs[half] : (costs[half - 1] + costs[half]) / 2));
  CHECK(s.average_cost == Approx(s.total_cost / static_cast<double>(costs.size())));
  CHECK(yarf::oob_error(s) == s.average_cost);
  CHECK_FALSE(yarf::larger_error_is_better(s));
}

TEST_CASE("node ids can be asked for the trees where a row is out of bag") {
  const yarf::TrainingData data = example_data(50, 2);
  const auto model = example_forest(data, 4, 1);
  std::vector<int> all(200), oob(200);
  model->predict_node_ids(data.X.data(), 50, false, all.data(), 1, no_poll);
  model->predict_node_ids(data.X.data(), 50, true, oob.data(), 1, no_poll);
  for (int t = 0; t < 4; t++) {
    for (int i = 0; i < 50; i++) {
      CHECK(oob[t * 50 + i] == (model->tree(t).is_oob[i] ? all[t * 50 + i] : -1));
    }
  }
}

namespace {
void no_class(const double*, int, int, const double*, int, int, const int*, const yarf::Node* const*, yarf::Forest&, std::vector<double>& result,
              std::string&) {
  result.assign(1, 1.5);
}
}  // namespace

TEST_CASE("predictions that are no class are errors, with and without weights") {
  for (bool weighted : {false, true}) {
    yarf::TrainingData data = example_data(100, 3, 3);
    if (weighted) {
      data.weights.assign(100, 1);
    }
    const auto model = example_forest(data, 20, 1);
    model->set_hooks([](yarf::Hooks& hooks) { hooks.aggregation = no_class; });
    const yarf::OobSummary s = yarf::oob_summary(*model, 3, nullptr, false, 1, no_poll);
    CHECK(s.misclassification == 1);
    CHECK(std::accumulate(s.confusion.begin(), s.confusion.end(), 0) == 0);
  }
}

TEST_CASE("a perfect forest has no costs by iteration, also if all responses are equal") {
  for (double y : {0.0, 0.1, -3e5}) {
    yarf::TrainingData data = example_data(100, 3);
    data.y.setConstant(y);
    const auto model = example_forest(data, 40, 1, true, 1e-9);
    const std::vector<double> costs = model->oob_costs_by_iteration();
    REQUIRE_FALSE(costs.empty());
    CHECK(costs == std::vector<double>(costs.size(), 0));
  }
}

TEST_CASE("sums keep what doubles lose, also when they are infinite") {
  const double INF = std::numeric_limits<double>::infinity();
  CHECK(yarf::sum_of({1e100, 1, -1e100}) == 1);
  CHECK(yarf::sum_of(std::vector<double>(10, 0.1)) == 1);
  CHECK(yarf::sum_of({}) == 0);
  CHECK(yarf::sum_of({1, yarf::MISSING, 2}) == 3);
  CHECK(yarf::sum_of({1, INF}) == INF);
  CHECK(std::isnan(yarf::sum_of({INF, -INF})));
  CHECK(yarf::mean_of({1e308, 1e308, 1e308}) == Approx(1e308));
  CHECK(yarf::mean_of({1, yarf::MISSING, 2}) == 1.5);
  CHECK(yarf::is_missing(yarf::mean_of({yarf::MISSING})));
}
