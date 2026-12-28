// SHAP values against their definition: sums over all sets of features
#include "yarf_options.h"
#include "yarf_shap.h"

#include "example.h"

#include "catch_amalgamated.hpp"

#include <functional>

using namespace yarf;
using Catch::Matchers::ContainsSubstring;
using Catch::Matchers::WithinAbs;

namespace {

// 5 features from 4 columns: the last two are one player, as the levels of a factor
TrainingData grouped_data(int num_classes, bool weights) {
  TrainingData data = example_data(90, 5, num_classes);
  Random rng(9);
  for (int i = 0; i < data.n; i++) {
    data.X(i, 1) = rng.rand() < 0.3 ? MISSING : data.X(i, 1);
    data.X(i, 3) = rng.rand_int(3);
    data.X(i, 4) = data.X(i, 3) == 1;
    if (num_classes == 0) {
      data.y[i] += data.X(i, 2) * data.X(i, 0) + data.X(i, 3) + (is_missing(data.X(i, 1)) ? 1 : 0);
    } else if (rng.rand() < 0.4) {
      data.y[i] = 1 + rng.rand_int(num_classes);
    }
    if (weights) {
      data.weights.push_back(i % 6 == 0 ? 0 : 1 + i % 3);
    }
  }
  data.feature_groups = {{0}, {1}, {2}, {3, 4}};
  return data;
}

std::unique_ptr<ForestModel> forest(const TrainingData& data, int num_trees, int nodesize, const std::function<void(Hooks&)>& hooks = [](Hooks&) {}) {
  Settings settings;
  settings.mtry = 3;
  settings.nodesize = nodesize;
  settings.sample_size = data.n;
  std::unique_ptr<ForestModel> model(new ForestModel(data, settings, {}, {}, tree_seeds(3, num_trees), 3));
  model->set_hooks(hooks);
  model->build(2);
  model->wait(no_poll);
  return model;
}

double weight_of(const Node& node) { return node.weights().sum(); }

double leaf_value(const Node& leaf, int output, int num_classes) {
  if (num_classes == 0) {
    return leaf.y_pred;
  }
  const VectorXd ys = leaf.node_ys(), w = leaf.weights();
  double sum = 0;
  for (int i = 0; i < ys.size(); i++) {
    sum += ys[i] == output + 1 ? w[i] : 0;
  }
  return sum / w.sum();
}

// the value of the players in the bits of `known`
double value_of(const Node& node, const double* x, int known, const std::vector<int>& player_of, int output, int num_classes) {
  if (node.is_leaf) {
    return leaf_value(node, output, num_classes);
  }
  const auto below = [&](const Node& daughter) { return value_of(daughter, x, known, player_of, output, num_classes); };
  if ((known >> player_of[node.split_attribute]) & 1) {
    return below(goes_right(node, x[node.split_attribute]) ? *node.right : *node.left);
  }
  return (weight_of(*node.left) * below(*node.left) + weight_of(*node.right) * below(*node.right)) / weight_of(node);
}

void constant_leaf(Node&, std::vector<double>& y_hat, std::string&) { y_hat = {1}; }
void two_numbers(Node&, std::vector<double>& y_hat, std::string&) { y_hat = {1, 2}; }

}  // namespace

TEST_CASE("SHAP values are the Shapley values, by brute force over all sets of features") {
  const std::vector<int> player_of = {0, 1, 2, 3, 3};
  const int players = 4;
  const double factorial[] = {1, 1, 2, 6, 24};
  for (int num_classes : {0, 3}) {
    for (bool weights : {false, true}) {
      const auto model = forest(grouped_data(num_classes, weights), 6, 2);
      const int n = 12, p = model->p(), outputs = std::max(1, num_classes);
      std::vector<double> X;
      for (int j = 0; j < p; j++) {
        for (int i = 0; i < n; i++) {
          X.push_back(model->data().X(i * 5, j));
        }
      }
      const ShapValues shap = shap_values(*model, X.data(), n, num_classes, 1, no_poll);
      REQUIRE(shap.num_players == players);
      REQUIRE(shap.num_outputs == outputs);
      CHECK(shap.values == shap_values(*model, X.data(), n, num_classes, 4, no_poll).values);
      for (int l = 0; l < outputs; l++) {
        for (int i = 0; i < n; i++) {
          double x[5];
          for (int j = 0; j < p; j++) {
            x[j] = X[j * n + i];
          }
          double values[1 << 4];
          for (int known = 0; known < 1 << players; known++) {
            values[known] = 0;
            for (int t = 0; t < model->num_trees(); t++) {
              values[known] += value_of(*model->tree(t).root, x, known, player_of, l, num_classes) / model->num_trees();
            }
          }
          double sum = shap.baseline[l];
          CHECK_THAT(shap.baseline[l], WithinAbs(values[0], 1e-12));
          for (int j = 0; j < players; j++) {
            double expected = 0;
            for (int known = 0; known < 1 << players; known++) {
              if (!((known >> j) & 1)) {
                int size = 0;
                for (int k = 0; k < players; k++) {
                  size += (known >> k) & 1;
                }
                expected += factorial[size] * factorial[players - size - 1] / factorial[players] * (values[known | (1 << j)] - values[known]);
              }
            }
            const double found = shap.values[(static_cast<std::size_t>(l) * players + j) * n + i];
            CHECK_THAT(found, WithinAbs(expected, 1e-11));
            sum += found;
          }
          CHECK_THAT(sum, WithinAbs(values[(1 << players) - 1], 1e-11));
        }
      }
    }
  }
}

TEST_CASE("the values add up to the prediction, also for deep trees and shrunk leaves") {
  TrainingData data = example_data(3000, 30);
  const auto model = forest(data, 10, 1);
  model->change_all_leaves(0, 5, 2);
  const int n = 50;
  std::vector<double> X;
  for (int j = 0; j < 30; j++) {
    X.insert(X.end(), data.X.col(j).data(), data.X.col(j).data() + n);
  }
  const ShapValues shap = shap_values(*model, X.data(), n, 0, 3, no_poll);
  const std::vector<double> y_hat = model->predict(X.data(), n, 1, no_poll);
  for (int i = 0; i < n; i++) {
    double sum = shap.baseline[0];
    for (int j = 0; j < 30; j++) {
      sum += shap.values[j * n + i];
    }
    CHECK_THAT(sum, WithinAbs(y_hat[i], 1e-12));
  }
}

TEST_CASE("forests that SHAP values cannot explain are errors") {
  const TrainingData data = grouped_data(3, false);
  const auto constant = forest(data, 2, 5, [](Hooks& h) { h.node_assign = constant_leaf; });
  CHECK_THROWS_WITH(shap_values(*constant, data.X.data(), data.n, 3, 1, no_poll), ContainsSubstring("custom function"));
  const TrainingData regression = grouped_data(0, false);
  const auto several = forest(regression, 2, 5, [](Hooks& h) { h.node_assign = two_numbers; });
  CHECK_THROWS_WITH(shap_values(*several, regression.X.data(), regression.n, 0, 1, no_poll), ContainsSubstring("several numbers"));
  // one number of your own for each leaf of a regression can be explained
  const auto one = forest(regression, 2, 5, [](Hooks& h) { h.node_assign = constant_leaf; });
  const ShapValues shap = shap_values(*one, regression.X.data(), regression.n, 0, 1, no_poll);
  CHECK_THAT(shap.baseline[0], WithinAbs(1, 1e-12));
  CHECK(std::all_of(shap.values.begin(), shap.values.end(), [](double v) { return std::abs(v) < 1e-12; }));
}
