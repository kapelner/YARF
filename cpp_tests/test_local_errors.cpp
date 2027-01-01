// The out-of-bag errors of similar observations against a direct calculation
#include "yarf_local_errors.h"
#include "yarf_options.h"

#include "example.h"

#include "catch_amalgamated.hpp"

using namespace yarf;
using Catch::Matchers::ContainsSubstring;

namespace {

void two_numbers(const double*, int, int, const double*, int, int, const int*, const Node* const*, Forest&, std::vector<double>& result, std::string&) { result = {1, 2}; }

std::unique_ptr<ForestModel> forest(const TrainingData& data, int num_trees, const Settings& settings = Settings(), const std::function<void(Hooks&)>& hooks = [](Hooks&) {}, const std::vector<std::vector<int>>& samples = {}) {
  Settings s = settings;
  s.mtry = 2;
  s.nodesize = 5;
  s.sample_size = samples.empty() ? data.n : 0;
  std::unique_ptr<ForestModel> model(new ForestModel(data, s, samples, {}, tree_seeds(5, num_trees), 5));
  model->set_hooks(hooks);
  model->build(3);
  model->wait(no_poll);
  return model;
}

// the smallest of the errors with at least the share g of the weights at or below it, by trying all
double direct_quantile(const std::vector<double>& errors, const std::vector<double>& weights, double g) {
  double best = std::numeric_limits<double>::infinity(), total = 0;
  for (double weight : weights) {
    total += weight;
  }
  for (std::size_t k = 0; k < errors.size(); k++) {
    double sum = 0;
    for (std::size_t i = 0; i < errors.size(); i++) {
      sum += errors[i] <= errors[k] ? weights[i] : 0;
    }
    best = weights[k] > 0 && sum / total >= g - 1e-9 && errors[k] < best ? errors[k] : best;
  }
  return best;
}

}  // namespace

TEST_CASE("local errors are those of a direct calculation, for every number of threads") {
  const int n = 97, B = 60, num_new = 20;
  TrainingData data = example_data(n, 3);
  const TrainingData other = example_data(num_new, 3, 0, 4);
  const std::vector<double> probabilities = {0.05, 0.5, 1};
  for (int kind = 0; kind < 3; kind++) {  // plain, with weights, and with clusters
    Settings settings;
    for (int i = 0; i < n && kind == 2; i++) {
      settings.clusters.push_back(i / 4);
    }
    data.weights.clear();
    for (int i = 0; i < n && kind == 1; i++) {
      data.weights.push_back(i % 4);
    }
    const auto model = forest(data, B, settings);
    const std::vector<double> y_hat = model->predict_out_of_bag(1, no_poll);
    std::vector<int> leaves(n * B), of_new(num_new * B);
    model->predict_node_ids(data.X.data(), n, false, leaves.data(), 1, no_poll);
    model->predict_node_ids(other.X.data(), num_new, false, of_new.data(), 1, no_poll);
    std::vector<double> errors;
    for (int i = 0; i < n; i++) {
      errors.push_back(data.y[i] - y_hat[i]);
    }
    const LocalErrors found = local_errors(*model, other.X.data(), num_new, probabilities, 1, no_poll);
    CHECK(found.num_errors == (kind == 1 ? 72 : n));
    CHECK(found.num_missing == 0);
    REQUIRE(found.quantiles.size() == 3 * num_new);
    for (int x = 0; x < num_new; x++) {
      std::vector<double> weights(n, 0);
      std::vector<int> units;
      double total = 0, sum = 0, squares = 0;
      for (int i = 0; i < n; i++) {
        for (int b = 0; b < B; b++) {
          const std::vector<int>& sample = model->sample_of(b);
          const bool out = std::none_of(sample.begin(), sample.end(), [&](int row) { return row == i || (kind == 2 && row / 4 == i / 4); });
          weights[i] += out && leaves[b * n + i] == of_new[b * num_new + x] ? 1 : 0;
        }
        weights[i] *= kind == 1 ? data.weights[i] : 1;
        total += weights[i];
        sum += weights[i] * errors[i];
        squares += weights[i] * errors[i] * errors[i];
        const int unit = kind == 2 ? i / 4 : i;
        if (weights[i] > 0 && std::find(units.begin(), units.end(), unit) == units.end()) {
          units.push_back(unit);
        }
      }
      CHECK(found.num_units[x] == static_cast<int>(units.size()));
      CHECK(found.bias[x] == Catch::Approx(-sum / total));
      CHECK(found.mean_square[x] == Catch::Approx(squares / total));
      for (std::size_t k = 0; k < 3; k++) {
        CHECK(found.quantiles[k * num_new + x] == direct_quantile(errors, weights, probabilities[k]));
      }
    }
    const LocalErrors threads = local_errors(*model, other.X.data(), num_new, probabilities, 4, no_poll);
    CHECK(threads.quantiles == found.quantiles);
    CHECK(threads.bias == found.bias);
    CHECK(threads.mean_square == found.mean_square);
  }
}

TEST_CASE("more rows than are predicted at a time") {
  const TrainingData data = example_data(60, 2), few = example_data(10, 2, 0, 4);
  const auto model = forest(data, 30);
  const int copies = 1000;
  std::vector<double> many;
  for (int j = 0; j < 2; j++) {
    for (int c = 0; c < copies; c++) {
      many.insert(many.end(), few.X.data() + j * 10, few.X.data() + (j + 1) * 10);
    }
  }
  const LocalErrors once = local_errors(*model, few.X.data(), 10, {0.5}, 1, no_poll), all = local_errors(*model, many.data(), 10 * copies, {0.5}, 3, no_poll);
  bool same = true;
  for (int i = 0; i < 10 * copies; i++) {
    same = same && all.quantiles[i] == once.quantiles[i % 10] && all.bias[i] == once.bias[i % 10] && all.mean_square[i] == once.mean_square[i % 10] && all.num_units[i] == once.num_units[i % 10];
  }
  CHECK(same);
  CHECK(local_errors(*model, few.X.data(), 10, {}, 1, no_poll).quantiles.empty());
}

TEST_CASE("rows without a similar observation, and observations that are never out of bag") {
  const TrainingData data = example_data(40, 2);
  // only observation 0 is ever out of bag, in the second of two trees
  std::vector<std::vector<int>> samples(2);
  for (int i = 0; i < 40; i++) {
    samples[0].push_back(i);
    samples[1].push_back(std::max(1, i));
  }
  const auto model = forest(data, 2, Settings(), [](Hooks&) {}, samples);
  const LocalErrors found = local_errors(*model, data.X.data(), 40, {0.5}, 2, no_poll);
  CHECK(found.num_errors == 1);
  CHECK(found.num_missing == 39);
  const double error = data.y[0] - model->predict_out_of_bag(1, no_poll)[0];
  int num_without = 0;
  for (int i = 0; i < 40; i++) {
    const bool without = found.num_units[i] == 0;
    num_without += without ? 1 : 0;
    CHECK(is_missing(found.bias[i]) == without);
    CHECK(is_missing(found.quantiles[i]) == without);
    CHECK((without || (found.bias[i] == -error && found.quantiles[i] == error && found.mean_square[i] == error * error)));
  }
  CHECK(num_without > 0);
  CHECK(num_without < 40);
}

TEST_CASE("models without local errors") {
  const TrainingData data = example_data(30, 2);
  const auto model = forest(data, 20);
  for (double probability : {0.0, 1.1, -1.0, MISSING}) {
    CHECK_THROWS_WITH(local_errors(*model, data.X.data(), 30, {probability}, 1, no_poll), ContainsSubstring("probabilities"));
  }
  const auto fails = [&](ForestModel& of, const std::string& message) { CHECK_THROWS_WITH(local_errors(of, data.X.data(), 30, {0.5}, 1, no_poll), ContainsSubstring(message)); };
  fails(*forest(example_data(30, 2, 3), 5), "local errors are for regressions only");
  fails(*forest(data, 5, Settings(), [](Hooks& hooks) { hooks.aggregation = two_numbers; }), "2 numbers");
  fails(*forest(data, 5, Settings(), [](Hooks& hooks) { hooks.prepare_tree = +[](Tree&, Forest&, std::string&) {}; }), "prepare_tree_script");
  std::vector<int> all;
  for (int i = 0; i < 30; i++) {
    all.push_back(i);
  }
  fails(*forest(data, 2, Settings(), [](Hooks&) {}, {all, all}), "no observation has an out-of-bag prediction");
}
