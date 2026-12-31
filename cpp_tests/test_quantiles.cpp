// Quantile regression forests against their definition
#include "example.h"

#include "catch_amalgamated.hpp"

using namespace yarf;
using Catch::Matchers::ContainsSubstring;

namespace {

const std::vector<double> ALPHAS = {0.9, 0, 0.05, 0.5, 1.0 / 3, 1, 0.5};

// inf{y: F(y) >= alpha} for row i, slowly, from the nodes themselves
double quantile_by_hand(ForestModel& model, int i, double alpha) {
  const TrainingData& data = model.data();
  std::map<double, double> weights;
  int num = 0;
  for (int t = 0; t < model.num_trees(); t++) {
    const Node* node = model.tree(t).root;
    while (!node->is_leaf) {
      node = goes_right(*node, data.X(i, node->split_attribute)) ? node->right : node->left;
    }
    const VectorXd w = node->weights();
    const std::vector<int> rows = node->indices();
    double total = 0;
    for (std::size_t l = 0; l < rows.size(); l++) {
      total += is_missing(data.y[rows[l]]) ? 0 : w[l];
    }
    for (std::size_t l = 0; l < rows.size() && total > 0; l++) {
      if (!is_missing(data.y[rows[l]]) && w[l] > 0) {
        weights[data.y[rows[l]]] += w[l] / total;
      }
    }
    num += total > 0 ? 1 : 0;
  }
  double sum = 0;
  for (const auto& response : weights) {
    sum += response.second / num;
    if (sum >= alpha - 1e-9) {
      return response.first;
    }
  }
  return weights.empty() ? MISSING : weights.rbegin()->first;
}

void one(Node&, std::vector<double>& y_hat, std::string&) { y_hat = {1}; }
void constant_cost(Node&, double& cost, std::string&) { cost = 0; }

}  // namespace

TEST_CASE("quantiles are those of the responses with the weights of the forest") {
  for (const bool weighted : {false, true}) {
    TrainingData data = example_data(700, 4);
    for (int i = 0; i < data.n; i++) {
      data.y[i] = std::floor(20 * data.y[i]) / 20;  // so that some are equal
      if (weighted) {
        data.weights.push_back(i % 7 == 0 ? 0 : 1 + i % 3);
      }
    }
    const auto model = example_forest(data, 25, 2);
    const double* X = model->data().X.data();
    const std::vector<double> result = model->quantiles(X, data.n, ALPHAS, 1, no_poll);
    REQUIRE(result.size() == data.n * ALPHAS.size());
    CHECK(result == model->quantiles(X, data.n, ALPHAS, 4, no_poll));
    for (int i = 0; i < data.n; i += 9) {
      for (std::size_t k = 0; k < ALPHAS.size(); k++) {
        CHECK(result[k * data.n + i] == quantile_by_hand(*model, i, ALPHAS[k]));
      }
    }
    // quantile_by_hand() has made the nodes again, so now they come from there
    CHECK(result == model->quantiles(X, data.n, ALPHAS, 4, no_poll));
  }
}

TEST_CASE("few responses of many have a weight") {  // they are then sorted, not searched for
  const TrainingData data = example_data(3000, 3);
  const auto model = example_forest(data, 3, 1);
  const std::vector<double> result = model->quantiles(model->data().X.data(), data.n, ALPHAS, 3, no_poll);
  for (int i = 0; i < data.n; i += 100) {
    for (std::size_t k = 0; k < ALPHAS.size(); k++) {
      CHECK(result[k * data.n + i] == quantile_by_hand(*model, i, ALPHAS[k]));
    }
  }
}

TEST_CASE("missing responses do not count") {
  TrainingData data = example_data(200, 3);
  for (int i = 0; i < data.n; i++) {
    data.y[i] = data.X(i, 0) < 0.4 || i % 5 == 0 ? MISSING : data.y[i];
  }
  const auto model = example_forest(data, 1, 1, false);
  model->set_hooks([](Hooks& hooks) {
    hooks.node_assign = one;
    hooks.cost_single_node = constant_cost;
  });
  model->build(1);
  model->wait(no_poll);
  const std::vector<double> result = model->quantiles(model->data().X.data(), data.n, {0.5}, 2, no_poll);
  int num_missing = 0;
  for (int i = 0; i < data.n; i++) {
    const double expected = quantile_by_hand(*model, i, 0.5);
    CHECK((result[i] == expected || (is_missing(result[i]) && is_missing(expected))));
    num_missing += is_missing(result[i]) ? 1 : 0;
  }
  CAPTURE(num_missing);
  CHECK(num_missing < data.n);
}

TEST_CASE("forests without quantiles") {
  const auto model = example_forest(example_data(60, 2), 3, 1);
  const double* X = model->data().X.data();
  for (double wrong : {-0.1, 1.1, MISSING}) {
    CHECK_THROWS_WITH(model->quantiles(X, 60, {0.5, wrong}, 1, no_poll), ContainsSubstring("between 0 and 1"));
  }
  CHECK(model->quantiles(X, 60, {}, 1, no_poll).empty());
  CHECK(model->quantiles(X, 0, {0.5}, 1, no_poll).empty());
  const auto classes = example_forest(example_data(60, 2, 3), 3, 1);
  CHECK_THROWS_WITH(classes->quantiles(X, 60, {0.5}, 1, no_poll), ContainsSubstring("regression"));
  const auto not_built = example_forest(example_data(60, 2), 3, 1, false);
  CHECK_THROWS_WITH(not_built->quantiles(X, 60, {0.5}, 1, no_poll), ContainsSubstring("no completed tree"));
}
