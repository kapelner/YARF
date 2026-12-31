// Ridge regressions with a forest for the residuals: against fits that leave out observations themselves
#include "yarf_offset.h"
#include "yarf_linear.h"
#include "yarf_math.h"
#include "yarf_options.h"

#include "example.h"

#include "catch_amalgamated.hpp"

#include <map>

using namespace yarf;
using Catch::Approx;
using Catch::Matchers::ContainsSubstring;

namespace {

const double INFINITE = std::numeric_limits<double>::infinity();

std::vector<DataColumn> numeric_columns(int p) {
  std::vector<DataColumn> columns(static_cast<std::size_t>(p));
  for (int j = 0; j < p; j++) {
    columns[j].name = "x" + std::to_string(j);
  }
  return columns;
}

// The predictions for all rows of the ridge regression from the normal equations, with the rows of block `without` left out (-1: none), but not of the means and variances
std::vector<double> direct(const TrainingData& data, double penalty, const std::vector<int>& clusters, int without) {
  const std::size_t n = static_cast<std::size_t>(data.n), m = static_cast<std::size_t>(data.p) + 1;
  std::vector<double> w;
  double total = 0;
  for (std::size_t i = 0; i < n; i++) {
    w.push_back(is_missing(data.y[i]) ? 0 : data.weights.empty() ? 1 : data.weights[i]);
    total += w[i];
  }
  std::vector<std::vector<double>> Z(n, std::vector<double>(m, 1));
  for (std::size_t j = 1; j < m; j++) {
    double mean = 0, variance = 0;
    for (std::size_t i = 0; i < n; i++) {
      mean += w[i] / total * data.X(i, j - 1);
    }
    for (std::size_t i = 0; i < n; i++) {
      variance += w[i] / total * (data.X(i, j - 1) - mean) * (data.X(i, j - 1) - mean);
    }
    for (std::size_t i = 0; i < n; i++) {
      Z[i][j] = (data.X(i, j - 1) - mean) / std::sqrt(variance);
    }
  }
  Square A(m);
  std::vector<double> b(m, 0);
  for (std::size_t j = 1; j < m; j++) {
    A(j, j) = penalty;
  }
  for (std::size_t i = 0; i < n; i++) {
    if (w[i] == 0 || (clusters.empty() ? static_cast<int>(i) : clusters[i]) == without) {
      continue;
    }
    for (std::size_t j = 0; j < m; j++) {
      b[j] += w[i] / total * Z[i][j] * data.y[i];
      for (std::size_t k = 0; k < m; k++) {
        A(j, k) += w[i] / total * Z[i][j] * Z[i][k];
      }
    }
  }
  REQUIRE(solve_positive_definite(A, b));
  std::vector<double> result(n, 0);
  for (std::size_t i = 0; i < n; i++) {
    for (std::size_t j = 0; j < m; j++) {
      result[i] += Z[i][j] * b[j];
    }
  }
  return result;
}

std::vector<double> ys(const TrainingData& data) { return std::vector<double>(data.y.data(), data.y.data() + data.n); }

OffsetRegression regression_of(const TrainingData& data, const std::vector<int>& clusters) {
  return OffsetRegression(data.X.data(), LinearColumns(numeric_columns(data.p), {}), ys(data), data.weights, clusters, no_poll);
}

std::unique_ptr<ForestModel> forest_for(TrainingData data, const OffsetRegression::Fit& fit, const std::vector<int>& clusters, int num_threads) {
  for (int i = 0; i < data.n; i++) {
    data.y[i] -= fit.fitted[i];
  }
  Settings settings;
  settings.mtry = 2;
  settings.nodesize = 5;
  settings.sample_size = data.n;
  settings.clusters = clusters;
  std::unique_ptr<ForestModel> model(new ForestModel(data, settings, {}, {}, tree_seeds(5, 40), 5));
  model->build(num_threads);
  model->wait(no_poll);
  return model;
}

void check_equal(const std::vector<double>& a, const std::vector<double>& b) {
  REQUIRE(a.size() == b.size());
  for (std::size_t i = 0; i < a.size(); i++) {
    CHECK(a[i] == Approx(b[i]).margin(1e-9));
  }
}

}  // namespace

TEST_CASE("the regression without an observation is that of a fit without it") {
  for (int p : {3, 50}) {  // 50: more columns than observations
    for (int kind = 0; kind < 5; kind++) {
      TrainingData data = example_data(40, p);
      std::vector<int> clusters;
      if (kind % 2 == 1 || kind == 4) {
        for (int i = 0; i < data.n; i++) {
          data.weights.push_back(i % 5 == 0 ? 0 : 1 + i % 3);
        }
      }
      if (kind == 3) {
        data.y[7] = MISSING;  // the leaves with it, and so nearly all predictions, are missing
      }
      if (kind >= 2) {
        for (int i = 0; i < data.n; i++) {
          clusters.push_back(i < 20 ? 0 : i / 3 - 5);  // one with more and some with fewer than 4 observations
        }
      }
      const OffsetRegression regression = regression_of(data, clusters);
      const std::vector<double> y = ys(data);
      for (double penalty : {0.01, 2.0, 1e9}) {
        const OffsetRegression::Fit fit = regression.fit(penalty);
        check_equal(fit.fitted, direct(data, penalty, clusters, -2));
        check_equal(linear_predictions(fit.part, LinearColumns(numeric_columns(p), {}), data.X.data(), data.n), fit.fitted);
        // and the forest: the mean over the trees of the mean of the residuals, of the regression without the observation, in its leaf
        const std::unique_ptr<ForestModel> model = forest_for(data, fit, clusters, 1);
        const std::vector<double> found = regression.out_of_bag(fit, *model, 3, no_poll);
        std::vector<int> ids(static_cast<std::size_t>(data.n) * model->num_trees());
        model->predict_node_ids(data.X.data(), data.n, false, ids.data(), 1, no_poll);
        for (int i = 0; i < data.n; i++) {
          const std::vector<double> without = direct(data, penalty, clusters, clusters.empty() ? i : clusters[i]);
          CHECK(fit.without[i] == Approx(without[i]).margin(1e-9));
          double sum = 0, num = 0;
          for (int t = 0; t < model->num_trees(); t++) {
            if (!model->out_of_bag(t)[i]) {
              continue;
            }
            const int* leaf = ids.data() + static_cast<std::size_t>(t) * data.n;
            double values = 0, weights = 0;
            for (int row : model->sample_of(t)) {
              if (leaf[row] == leaf[i] && !is_missing(y[row])) {
                const double weight = data.weights.empty() ? 1 : data.weights[row];
                values += weight * (y[row] - without[row]);
                weights += weight;
              }
            }
            sum += values / weights;
            num++;
          }
          if (num > 0 && kind != 3 && !is_missing(sum)) {
            CHECK(found[i] == Approx(without[i] + sum / num).margin(1e-9));
          }
        }
      }
    }
  }
}

TEST_CASE("an infinite penalty gives the mean") {
  const TrainingData data = example_data(30, 3);
  const OffsetRegression regression = regression_of(data, {});
  const OffsetRegression::Fit fit = regression.fit(INFINITE);
  CHECK(fit.part.coefficients == std::vector<double>(3, 0));
  CHECK(fit.fitted == std::vector<double>(30, fit.part.constant));
  CHECK(fit.part.constant == Approx(mean_of(ys(data))));
  CHECK(fit.without[4] == Approx((30 * fit.part.constant - data.y[4]) / 29));
  // a line is better, and the best of all is no worse than any
  const std::vector<double> candidates = offset_penalties(false);
  const PenaltyChoice choice = regression.best_penalty(candidates, half_of_rows(30, 1, {}));
  CHECK(candidates[choice.best] < 1);
  for (double penalty : candidates) {
    CHECK(mean_of(regression.squared_errors(regression.fit(candidates[choice.best]))) <= mean_of(regression.squared_errors(regression.fit(penalty))));
  }
}

TEST_CASE("the choice of a penalty, and how much its error is too low") {
  // four rows, the first two in the first half, and three penalties
  const std::vector<char> half = {1, 1, 0, 0};
  const std::vector<std::vector<double>> errors = {{1, 1, 5, 5}, {4, 4, 1, 1}, {2, 3, 2, 3}};
  PenaltyChoice choice = choose_penalty(errors, {}, half);
  CHECK(choice.best == 1);  // means 3, 2.5, 2.5
  // the first half chooses the first penalty, which has 5 in the second; the second half chooses the second one, which has 4 in the first
  CHECK(choice.optimism == Approx((5 + 4) / 2.0 - (4 + 1) / 2.0));
  choice = choose_penalty(errors, {1, 1, 3, 3}, half);
  CHECK(choice.best == 1);
  CHECK(choose_penalty({{1, MISSING, 5}, {0, 9, 0}}, {}, {1, 1, 0}).best == 1);         // the second row does not count
  CHECK(choose_penalty({{1, 1, 5}, {0, MISSING, 0}}, {}, {1, 1, 0}).best == 0);         // the second penalty has no error for it
  CHECK(choose_penalty({{2, 2}, {1, 1}}, {}, {1, 0}).optimism == 0);
  CHECK_THROWS_AS(choose_penalty({{1, 2}}, {}, {1}), std::invalid_argument);
  // clusters are not divided
  std::vector<int> clusters;
  for (int i = 0; i < 40; i++) {
    clusters.push_back(i / 4);
  }
  const std::vector<char> halves = half_of_rows(40, 3, clusters);
  CHECK(std::count(halves.begin(), halves.end(), 1) == 20);
  for (int i = 0; i < 40; i++) {
    CHECK(halves[i] == halves[i / 4 * 4]);
  }
}

TEST_CASE("the results do not depend on the number of threads") {
  const TrainingData data = example_data(200, 4);
  std::vector<int> clusters;
  for (int i = 0; i < data.n; i++) {
    clusters.push_back(i / 4);
  }
  const OffsetRegression regression = regression_of(data, clusters);
  const OffsetRegression::Fit fit = regression.fit(0.1);
  CHECK(regression.out_of_bag(fit, *forest_for(data, fit, clusters, 1), 1, no_poll) == regression.out_of_bag(fit, *forest_for(data, fit, clusters, 4), 5, no_poll));
}

TEST_CASE("columns of the regression from factors and missing values") {
  std::vector<DataColumn> columns(3);
  columns[0].name = "a";
  for (int j : {1, 2}) {
    columns[j].name = j == 1 ? "f" : "g";
    columns[j].is_factor = true;
    columns[j].levels = {"u", "v"};
  }
  columns[2].grouped = true;  // the features: a, g, then the dummies of f, or as model_matrix() orders them
  const std::vector<Feature> features = model_matrix(columns, 0).features;
  REQUIRE(features.size() == 4);
  // rows: all known, all missing, levels that are not known
  std::vector<double> X;
  for (const Feature& feature : features) {
    if (feature.column == 0) {
      X.insert(X.end(), {5, MISSING, 6});
    } else if (feature.level == GROUPED) {
      X.insert(X.end(), {2, MISSING, 0});
    } else {
      X.insert(X.end(), {feature.level == 1 ? 1.0 : 0.0, MISSING, 0});
    }
  }
  CHECK(columns_with_missing_values(columns, X.data(), 3) == std::vector<int>{0, 1, 2});
  CHECK(columns_with_missing_values(columns, std::vector<double>(4, 1).data(), 1).empty());
  const LinearColumns linear(columns, {1});
  std::vector<std::string> names = linear.names();
  std::map<std::string, std::vector<double>> values;
  for (int i = 0; i < 3; i++) {
    std::vector<double> row;
    linear.read(X.data(), 3, i, row);
    for (std::size_t j = 0; j < names.size(); j++) {
      values[names[j]].push_back(is_missing(row[j]) ? -1 : row[j]);
    }
  }
  CHECK(values["a"] == std::vector<double>{5, -1, 6});
  CHECK(values["f_u"] == std::vector<double>{1, -1, -1});
  CHECK(values["f_v"] == std::vector<double>{0, -1, -1});
  CHECK(values["g_u"] == std::vector<double>{0, -1, -1});
  CHECK(values["g_v"] == std::vector<double>{1, -1, -1});
  CHECK(values["f_missing"] == std::vector<double>{0, 1, 0});
  CHECK(values.size() == 6);
  CHECK_THROWS_AS(LinearColumns(columns, {3}), std::invalid_argument);
}

TEST_CASE("errors of the predictions") {
  const OffsetErrors errors = offset_errors({1, 2, 3, MISSING, 9, 5}, {1, 4, MISSING, 1, 0, 4}, {1, 1, 1, 1, 0, 2});
  CHECK(errors.num_missing == 1);
  CHECK(errors.rmse == Approx(std::sqrt((0 + 4 + 2) / 4.0)));
  CHECK(errors.mae == Approx((0 + 2 + 2) / 4.0));
  const double mean = (1 + 2 + 2 * 5) / 4.0;
  CHECK(errors.r_squared == Approx(1 - 6 / ((1 - mean) * (1 - mean) + (2 - mean) * (2 - mean) + 2 * (5 - mean) * (5 - mean))));
  CHECK(is_missing(offset_errors({1}, {MISSING}, {}).rmse));
}

TEST_CASE("what a regression cannot use is an error") {
  TrainingData data = example_data(10, 2);
  const OffsetRegression regression = regression_of(data, {});
  CHECK_THROWS_AS(regression.fit(0), std::invalid_argument);
  CHECK_THROWS_AS(regression.fit(MISSING), std::invalid_argument);
  CHECK_THROWS_WITH(regression.out_of_bag(regression.fit(1), *example_forest(example_data(11, 2), 3, 1), 1, no_poll), ContainsSubstring("these observations"));
  data.X(2, 1) = INFINITE;
  CHECK_THROWS_WITH(regression_of(data, {}), ContainsSubstring("x1 has infinite values"));
  data = example_data(10, 2);
  data.y.setConstant(MISSING);
  CHECK_THROWS_WITH(regression_of(data, {}), ContainsSubstring("no observation"));
}
