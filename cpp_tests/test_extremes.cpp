// Extreme quantiles: the fit of the tail against its first order conditions, and the whole against a direct calculation
#include "yarf_extremes.h"
#include "yarf_options.h"
#include "yarf_math.h"

#include "example.h"

#include "catch_amalgamated.hpp"

using namespace yarf;
using Catch::Approx;
using Catch::Matchers::ContainsSubstring;

namespace {

// minus the log-likelihood with its penalty, from the density
double direct_loss(const std::vector<double>& z, const std::vector<double>& w, const ParetoTail& tail, double penalty, double center) {
  double loss = penalty * (tail.shape - center) * (tail.shape - center);
  for (std::size_t i = 0; i < z.size(); i++) {
    const double base = 1 + tail.shape * z[i] / tail.scale;
    if (base <= 0) {
      return std::numeric_limits<double>::infinity();
    }
    loss += w[i] * (std::log(tail.scale) + (std::abs(tail.shape) < 1e-9 ? z[i] / tail.scale : (1 + 1 / tail.shape) * std::log(base)));
  }
  return loss;
}

std::vector<double> pareto_sample(int n, double shape, int seed) {
  Random rng(seed);
  std::vector<double> z;
  for (int i = 0; i < n; i++) {
    z.push_back(pareto_excess({2, shape}, 1 - rng.rand()));
  }
  return z;
}

std::unique_ptr<ForestModel> forest(const TrainingData& data, int num_trees, Settings settings = Settings(), const std::vector<std::vector<int>>& samples = {}, const std::function<void(Hooks&)>& hooks = [](Hooks&) {}) {
  settings.mtry = 1;
  settings.nodesize = 20;
  settings.sample_size = !samples.empty() ? 0 : settings.honest ? data.n / 2 : data.n;
  std::unique_ptr<ForestModel> model(new ForestModel(data, settings, samples, {}, tree_seeds(5, num_trees), 5));
  model->set_hooks(hooks);
  model->build(3);
  model->wait(no_poll);
  return model;
}

// the weight of each observation for a row, straight from the leaves, with only the trees for which `out` is out of bag (-1: all)
std::vector<double> direct_weights(ForestModel& model, const std::vector<double>& row, int out, const std::vector<char>& counts) {
  std::vector<double> weights(model.n(), 0);
  int num = 0;
  for (int t = 0; t < model.num_trees(); t++) {
    if (out >= 0 && !model.out_of_bag(t)[out]) {
      continue;
    }
    const Node* node = model.tree(t).root;
    while (!node->is_leaf) {
      node = goes_right(*node, row[node->split_attribute]) ? node->right : node->left;
    }
    const std::vector<int> rows = node->indices();
    const VectorXd w = node->weights();
    double total = 0;
    for (std::size_t l = 0; l < rows.size(); l++) {
      total += counts[rows[l]] ? w[l] : 0;
    }
    if (total > 0) {
      num++;
      for (std::size_t l = 0; l < rows.size(); l++) {
        weights[rows[l]] += counts[rows[l]] ? w[l] / total : 0;
      }
    }
  }
  for (double& weight : weights) {
    weight = num == 0 ? 0 : weight / num;
  }
  return weights;
}
double direct_quantile(const ForestModel& model, const std::vector<double>& weights, double alpha) {
  std::map<double, double> of_response;
  for (int i = 0; i < model.n(); i++) {
    if (weights[i] > 0) {
      of_response[model.data().y[i]] += weights[i];
    }
  }
  double sum = 0;
  for (const auto& response : of_response) {
    sum += response.second;
    if (sum >= alpha - 1e-9) {
      return response.first;
    }
  }
  return MISSING;
}

}  // namespace

TEST_CASE("the scale and the shape of a tail have the highest likelihood") {
  for (double shape : {-0.6, -0.2, 0.0, 0.25, 1.0}) {
    for (double penalty : {0.0, 0.01, 1.0}) {
      const std::vector<double> z = pareto_sample(150, shape, 3);
      std::vector<double> w;
      for (std::size_t i = 0; i < z.size(); i++) {
        w.push_back((1 + i % 3) / 300.0);
      }
      const ParetoTail tail = fit_pareto_tail(z, w, penalty, 0.1);
      const double loss = direct_loss(z, w, tail, penalty, 0.1);
      for (double scale : {0.3, 0.8, 0.97, 0.999, 1.001, 1.03, 1.3, 3.0}) {
        for (double change : {-0.5, -0.1, -0.01, 0.0, 0.01, 0.1, 0.5}) {
          const ParetoTail other = {tail.scale * scale, tail.shape + change};
          if (other.shape >= LOWEST_SHAPE && other.shape <= HIGHEST_SHAPE) {
            CHECK(direct_loss(z, w, other, penalty, 0.1) >= loss - 1e-10);
          }
        }
      }
      // equation A.10 of the paper, without a penalty
      if (penalty == 0) {
        double logs = 0, inverses = 0, total = 0;
        for (std::size_t i = 0; i < z.size(); i++) {
          total += w[i];
          logs += w[i] * std::log(1 + tail.shape / tail.scale * z[i]);
          inverses += w[i] / (1 + tail.shape / tail.scale * z[i]);
        }
        CHECK(logs / total == Approx(tail.shape).margin(1e-4));
        CHECK(inverses / total == Approx(1 / (1 + tail.shape)).margin(1e-6));
      }
    }
  }
  // many observations come close to the truth
  const ParetoTail tail = fit_pareto_tail(pareto_sample(20000, 0.3, 1), std::vector<double>(20000, 1), 0, 0);
  CHECK(tail.shape == Approx(0.3).margin(0.03));
  CHECK(tail.scale == Approx(2).margin(0.06));
}

TEST_CASE("tails of special samples") {
  const std::vector<double> z = pareto_sample(40, 0.2, 9), ones(40, 1);
  // an infinite penalty fixes the shape. For 0 the scale is the mean
  CHECK(fit_pareto_tail(z, ones, std::numeric_limits<double>::infinity(), 0).scale == Approx(mean_of(z)).epsilon(1e-14));
  CHECK(fit_pareto_tail(z, ones, std::numeric_limits<double>::infinity(), 0.4).shape == 0.4);
  CHECK(fit_pareto_tail(z, ones, 1e9, 0.4).shape == Approx(0.4).margin(1e-5));
  CHECK(fit_pareto_tail(z, ones, 1e9, 0.4).scale == Approx(fit_pareto_tail(z, ones, std::numeric_limits<double>::infinity(), 0.4).scale).epsilon(1e-5));
  // other units
  std::vector<double> larger;
  for (double value : z) {
    larger.push_back(1e6 * value);
  }
  CHECK(fit_pareto_tail(larger, ones, 0, 0).scale == Approx(1e6 * fit_pareto_tail(z, ones, 0, 0).scale).epsilon(1e-4));
  // no value, one, and some that are equal: the likelihood then rises up to the lowest shape
  CHECK(is_missing(fit_pareto_tail({}, {}, 0, 0).scale));
  CHECK(fit_pareto_tail({5}, {1}, 0, 0).shape == LOWEST_SHAPE);
  CHECK(fit_pareto_tail({5, 5, 5}, {1, 1, 1}, 0, 0).shape == LOWEST_SHAPE);
  const ParetoTail one = fit_pareto_tail({5}, {1}, 1000, 0.2);
  CHECK(one.shape == Approx(0.2).margin(0.001));
  CHECK(one.scale == Approx(5).epsilon(0.01));
}

TEST_CASE("the quantiles of a tail") {
  CHECK(pareto_excess({2, 0.5}, 0.25) == Approx(2 / 0.5 * (std::sqrt(4) - 1)));
  CHECK(pareto_excess({2, -0.5}, 0.25) == Approx(2 / 0.5 * (1 - std::sqrt(0.25))));
  CHECK(pareto_excess({2, 0}, 0.25) == Approx(2 * std::log(4)));
  CHECK(pareto_excess({2, 0.5}, 1) == 0);
  for (double shape : {1e-15, 1e-9, 1e-5, 7.2e-5, 7.3e-5, -1e-15, -1e-5}) {  // on both sides of where the formula changes
    CHECK(pareto_excess({2, shape}, 0.25) == Approx(2 * std::expm1(shape * std::log(4)) / shape).epsilon(1e-11));
  }
}

TEST_CASE("extreme quantiles are those of a direct calculation, for every number of threads") {
  for (const std::string kind : {"plain", "weights", "clusters", "honest"}) {
    TrainingData data = example_data(400, 2);
    const TrainingData rows = example_data(12, 2, 0, 4);
    Settings settings;
    Random rng(8);
    for (int i = 0; i < data.n; i++) {
      data.y[i] += pareto_excess({1 + data.X(i, 0), 0.2}, 1 - rng.rand());
      if (kind == "weights") {
        data.weights.push_back(i % 3);
      }
      if (kind == "clusters") {
        settings.clusters.push_back(i / 4);
      }
    }
    data.y[5] = kind == "plain" ? data.y[6] : data.y[5];
    settings.honest = kind == "honest";
    settings.replace = kind != "honest";
    const auto model = forest(data, 30, settings);
    ExtremeOptions options;
    options.from = 0.7;
    options.penalty = 0.01;
    const ExtremeQuantiles found = extreme_quantiles(*model, rows.X.data(), rows.n, {0.99, 0.7, 0.999}, options, 1, no_poll);
    const ExtremeQuantiles again = extreme_quantiles(*model, rows.X.data(), rows.n, {0.99, 0.7, 0.999}, options, 4, no_poll);
    CHECK(found.values == again.values);
    CHECK(found.threshold == model->quantiles(rows.X.data(), rows.n, {0.7}, 1, no_poll));

    std::vector<char> counts(data.n, 1);
    std::vector<double> excess(data.n, 0), z, w;
    for (int i = 0; i < data.n; i++) {
      counts[i] = kind != "weights" || data.weights[i] > 0;
    }
    const std::vector<char> all = counts;
    for (int i = 0; i < data.n; i++) {
      if (!all[i]) {
        continue;
      }
      const double threshold = direct_quantile(*model, direct_weights(*model, {data.X(i, 0), data.X(i, 1)}, i, all), 0.7);
      counts[i] = !is_missing(threshold);
      excess[i] = counts[i] ? data.y[i] - threshold : 0;
      if (excess[i] > 0) {
        z.push_back(excess[i]);
        w.push_back(kind == "weights" ? data.weights[i] : 1);
      }
    }
    CHECK(found.num_excesses == static_cast<int>(z.size()));
    CHECK(found.num_missing == std::count(all.begin(), all.end(), 1) - std::count(counts.begin(), counts.end(), 1));
    const ParetoTail of_all = fit_pareto_tail(z, w, 0, 0);
    CHECK(found.of_all.shape == Approx(of_all.shape));
    for (int row = 0; row < rows.n; row++) {
      const std::vector<double> weights = direct_weights(*model, {rows.X(row, 0), rows.X(row, 1)}, -1, counts);
      std::vector<double> z_row, w_row;
      double sum = 0, squares = 0;
      for (int i = 0; i < data.n; i++) {
        if (excess[i] > 0 && weights[i] > 0) {
          z_row.push_back(excess[i]);
          w_row.push_back(weights[i] / 0.3);
          sum += weights[i];
          squares += weights[i] * weights[i];
        }
      }
      const ParetoTail tail = fit_pareto_tail(z_row, w_row, 0.01, of_all.shape);
      CHECK(found.tails[row].shape == Approx(tail.shape).margin(1e-5));
      CHECK(found.tails[row].scale == Approx(tail.scale).epsilon(1e-5));
      CHECK(found.num_effective[row] == Approx(sum * sum / squares));
      CHECK(found.values[row] == Approx(found.threshold[row] + tail.scale / tail.shape * (std::pow(0.01 / 0.3, -tail.shape) - 1)).epsilon(1e-4));
      CHECK(found.values[12 + row] == found.threshold[row]);
      CHECK(found.values[24 + row] > found.values[row]);
    }
  }
}

TEST_CASE("observations that are never out of bag, and rows without an excess") {
  TrainingData data = example_data(60, 1);
  std::vector<int> rows;
  for (int i = 0; i < 60; i++) {
    data.X(i, 0) = i;
    data.y[i] = i < 30 ? 0 : i % 7;  // the first half has no response above its quantile
    if (i % 3 != 0 || i < 5) {
      rows.push_back(i);
    }
  }
  std::vector<int> others;
  for (int i = 5; i < 60; i++) {
    if (i % 3 != 1) {
      others.push_back(i);
    }
  }
  others.insert(others.end(), {0, 1, 2, 3, 4});
  const auto model = forest(data, 2, Settings(), {rows, others});
  const std::vector<double> X = {1, 55};
  const ExtremeQuantiles found = extreme_quantiles(*model, X.data(), 2, {0.99}, ExtremeOptions(), 1, no_poll);
  CHECK(found.num_missing > 0);
  CHECK(is_missing(found.values[0]));
  CHECK(found.threshold[0] == 0);
  CHECK(found.num_effective[0] == 0);
  CHECK(found.values[1] > found.threshold[1]);
}

TEST_CASE("what has no extreme quantiles") {
  const TrainingData data = example_data(100, 2);
  const auto model = forest(data, 10);
  const double* X = data.X.data();
  const auto with = [&](const std::vector<double>& alphas, double from, double penalty) { extreme_quantiles(*model, X, 5, alphas, {from, penalty}, 1, no_poll); };
  CHECK_NOTHROW(with({0.99}, 0.8, 0));
  CHECK_THROWS_WITH(with({0.79}, 0.8, 0), ContainsSubstring("at least that where the tail begins"));
  CHECK_THROWS_WITH(with({1}, 0.8, 0), ContainsSubstring("below 1"));
  CHECK_THROWS_WITH(with({0.99}, 0, 0), ContainsSubstring("between 0 and 1"));
  CHECK_THROWS_WITH(with({0.99}, 0.8, -1), ContainsSubstring("negative"));
  CHECK_THROWS_WITH(with({0.99}, 0.8, MISSING), ContainsSubstring("negative"));
  CHECK_THROWS_WITH(extreme_quantiles(*forest(example_data(100, 2, 2), 10), X, 5, {0.99}, {}, 1, no_poll), ContainsSubstring("only a regression"));
  std::vector<int> rows(100);
  for (int i = 0; i < 100; i++) {
    rows[i] = i;
  }
  CHECK_THROWS_WITH(extreme_quantiles(*forest(data, 2, Settings(), {rows, rows}), X, 5, {0.99}, {}, 1, no_poll), ContainsSubstring("no observation is out of bag"));
  const auto prepares = [](Hooks& hooks) { hooks.prepare_tree = +[](Tree&, Forest&, std::string&) {}; };
  CHECK_THROWS_WITH(extreme_quantiles(*forest(data, 5, Settings(), {}, prepares), X, 5, {0.99}, {}, 1, no_poll), ContainsSubstring("prepare_tree_script"));
  TrainingData same = data;
  std::fill(same.y.data(), same.y.data() + 100, 3.0);
  CHECK_THROWS_WITH(extreme_quantiles(*forest(same, 10), X, 5, {0.99}, {}, 1, no_poll), ContainsSubstring("nothing is known about the tail"));
}
