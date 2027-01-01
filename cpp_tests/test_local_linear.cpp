// Local linear forests against their definition
#include "example.h"

#include "yarf_local_linear.h"
#include "yarf_math.h"

#include "catch_amalgamated.hpp"

using namespace yarf;
using Catch::Matchers::ContainsSubstring;
using Catch::Matchers::WithinAbs;

namespace {

const double INFINITE = std::numeric_limits<double>::infinity();

// the weights of the training observations for row i of them, slowly, from the nodes themselves
std::vector<double> weights_by_hand(ForestModel& model, int i, bool only_oob) {
  const TrainingData& data = model.data();
  std::vector<double> weights(data.n, 0);
  for (int t = 0; t < model.num_trees(); t++) {
    const Node* node = model.tree(t).root;
    if (only_oob && !model.tree(t).is_oob[i]) {
      continue;
    }
    while (!node->is_leaf) {
      node = goes_right(*node, data.X(i, node->split_attribute)) ? node->right : node->left;
    }
    const VectorXd w = node->weights();
    const std::vector<int> rows = node->indices();
    double total = 0;
    for (std::size_t l = 0; l < rows.size(); l++) {
      total += w[l];
    }
    for (std::size_t l = 0; l < rows.size() && total > 0; l++) {
      weights[rows[l]] += w[l] / total;
    }
  }
  const double sum = sum_of(weights);
  for (double& weight : weights) {
    weight /= sum;
  }
  return weights;
}

double weight_of(const TrainingData& data, int i) { return data.weights.empty() ? 1 : data.weights[i]; }

double variance_of(const TrainingData& data, int j) {
  double total = 0, sum = 0, squares = 0;
  for (int i = 0; i < data.n; i++) {
    total += weight_of(data, i);
    sum += weight_of(data, i) * data.X(i, j);
  }
  for (int i = 0; i < data.n; i++) {
    squares += weight_of(data, i) * (data.X(i, j) - sum / total) * (data.X(i, j) - sum / total);
  }
  return squares / total;
}

TrainingData curved_data(int n, int p) {
  TrainingData data = example_data(n, p);
  for (int i = 0; i < n; i++) {
    data.y[i] += 4 * data.X(i, 1) * data.X(i, 1);
  }
  return data;
}

}  // namespace

TEST_CASE("the predictions and slopes have the smallest penalized error") {
  for (const bool weighted : {false, true}) {
    TrainingData data = curved_data(400, 4);
    for (int i = 0; i < data.n && weighted; i++) {
      data.weights.push_back(i % 7 == 0 ? 0 : 1 + i % 3);
    }
    const auto model = example_forest(data, 30, 2);
    const std::vector<int> features = {0, 1, 3};
    for (double penalty : {0.001, 0.3}) {
      const LocalLinearPredictions found = local_linear_predictions(*model, data.X.data(), data.n, features, penalty, 1, no_poll);
      const LocalLinearPredictions again = local_linear_predictions(*model, data.X.data(), data.n, features, penalty, 4, no_poll);
      CHECK(found.y_hat == again.y_hat);
      CHECK(found.slopes == again.slopes);
      for (int i = 0; i < data.n; i += 23) {
        const std::vector<double> alpha = weights_by_hand(*model, i, false);
        // the derivatives by the prediction and by each slope are 0
        std::vector<double> derivatives(features.size() + 1, 0);
        for (int row = 0; row < data.n; row++) {
          double error = data.y[row] - found.y_hat[i];
          for (std::size_t k = 0; k < features.size(); k++) {
            error -= (data.X(row, features[k]) - data.X(i, features[k])) * found.slopes[k * data.n + i];
          }
          derivatives[0] += alpha[row] * error;
          for (std::size_t k = 0; k < features.size(); k++) {
            derivatives[k + 1] += alpha[row] * error * (data.X(row, features[k]) - data.X(i, features[k]));
          }
        }
        for (std::size_t k = 0; k < features.size(); k++) {
          derivatives[k + 1] -= penalty * variance_of(data, features[k]) * found.slopes[k * data.n + i];
        }
        for (double derivative : derivatives) {
          CHECK_THAT(derivative, WithinAbs(0, 1e-11));
        }
      }
    }
  }
}

TEST_CASE("without slopes the predictions are those of the forest, in and out of bag") {
  const auto model = example_forest(curved_data(300, 3), 40, 2);
  const TrainingData& data = model->data();
  const std::vector<double> usual = model->predict(data.X.data(), data.n, 1, no_poll), oob = model->predict_out_of_bag(1, no_poll);
  LocalLinearOptions options;
  options.features = {0, 1, 2};
  options.penalty = 0.01;
  const LocalLinearFit fit = fit_local_linear(*model, options, false, 3, no_poll);
  const LocalLinearPredictions none = local_linear_predictions(*model, data.X.data(), data.n, {}, 0.01, 2, no_poll);
  const LocalLinearPredictions infinite = local_linear_predictions(*model, data.X.data(), data.n, {0, 1}, INFINITE, 2, no_poll);
  CHECK(none.y_hat == infinite.y_hat);
  CHECK(none.slopes.empty());
  for (int i = 0; i < data.n; i++) {
    CHECK_THAT(infinite.y_hat[i], WithinAbs(usual[i], 1e-12));
    CHECK_THAT(fit.y_hat_mean[i], WithinAbs(oob[i], 1e-12));
  }
  // out of bag: the weighted mean of what is left of the responses, from the weights by hand
  for (int i = 0; i < data.n; i += 31) {
    const std::vector<double> alpha = weights_by_hand(*model, i, true);
    CHECK(alpha[i] == 0);
    double mean = 0;
    for (int row = 0; row < data.n; row++) {
      mean += alpha[row] * data.y[row];
    }
    CHECK_THAT(fit.y_hat_mean[i], WithinAbs(mean, 1e-12));
  }
}

TEST_CASE("the choice of the penalty and of the features") {
  const auto model = example_forest(curved_data(300, 6), 40, 2);
  LocalLinearOptions options;
  options.features = {0, 1, 2, 3, 4, 5};
  const LocalLinearFit chosen = fit_local_linear(*model, options, false, 1, no_poll);
  REQUIRE(chosen.penalties == local_penalties());
  REQUIRE(chosen.errors.size() == chosen.penalties.size());
  CHECK(chosen.features == options.features);
  const std::size_t best = std::min_element(chosen.errors.begin(), chosen.errors.end()) - chosen.errors.begin();
  CHECK(chosen.penalty == chosen.penalties[best]);
  CHECK(chosen.errors[best] < 0.9 * chosen.errors[0]);  // the truth is smooth
  CHECK(chosen.optimism >= 0);
  options.penalty = chosen.penalty;
  const LocalLinearFit given = fit_local_linear(*model, options, false, 4, no_poll);
  CHECK(given.y_hat == chosen.y_hat);
  CHECK(given.errors.empty());
  options.stepwise = true;
  const LocalLinearFit stepwise = fit_local_linear(*model, options, false, 4, no_poll);
  CHECK(std::includes(stepwise.features.begin(), stepwise.features.end(), options.features.begin(), options.features.begin() + 2));
  CHECK(stepwise.features.size() < 6);
}

TEST_CASE("what a local regression cannot do") {
  const auto model = example_forest(example_data(60, 2), 3, 1);
  const double* X = model->data().X.data();
  LocalLinearOptions options;
  for (const std::vector<int>& wrong : {std::vector<int>{2}, {-1}, {1, 0}, {0, 0}}) {
    options.features = wrong;
    CHECK_THROWS_WITH(fit_local_linear(*model, options, false, 1, no_poll), ContainsSubstring("different features"));
  }
  options.features = {0};
  for (double wrong : {0.0, -1.0, 1e-9}) {
    options.penalty = wrong;
    CHECK_THROWS_WITH(fit_local_linear(*model, options, false, 1, no_poll), ContainsSubstring("at least 1e-8"));
    CHECK_THROWS_WITH(local_linear_predictions(*model, X, 60, {0}, wrong, 1, no_poll), ContainsSubstring("at least 1e-8"));
  }
  CHECK_THROWS_WITH(local_linear_predictions(*model, X, 60, {0}, MISSING, 1, no_poll), ContainsSubstring("at least 1e-8"));
  CHECK(local_linear_predictions(*model, X, 0, {0}, 1, 1, no_poll).y_hat.empty());
  options.penalty = 1;
  CHECK_THROWS_WITH(fit_local_linear(*example_forest(example_data(60, 2, 3), 3, 1), options, false, 1, no_poll), ContainsSubstring("regressions only"));
  CHECK_THROWS_WITH(fit_local_linear(*example_forest(example_data(60, 2), 3, 1, false), options, false, 1, no_poll), ContainsSubstring("no completed tree"));
  TrainingData infinite = example_data(60, 2);
  infinite.X(3, 0) = INFINITE;
  CHECK_THROWS_WITH(fit_local_linear(*example_forest(infinite, 3, 1), options, false, 1, no_poll), ContainsSubstring("infinite"));
  const std::vector<double> new_row = {-INFINITE, 0.5};
  CHECK_THROWS_WITH(local_linear_predictions(*model, new_row.data(), 1, {0}, 1, 1, no_poll), ContainsSubstring("infinite"));
}
