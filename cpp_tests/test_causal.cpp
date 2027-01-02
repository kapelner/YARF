// Causal forests against their definition
#include "example.h"

#include "yarf_causal.h"
#include "yarf_math.h"
#include "yarf_models.hpp"

#include "catch_amalgamated.hpp"

using namespace yarf;
using Catch::Matchers::ContainsSubstring;
using Catch::Matchers::WithinAbs;
using Catch::Matchers::WithinRel;

namespace {

struct Residuals {
  std::vector<double> y, w, weights;
};
// the effect is 1 + 2 x_0, and the response has a level that the first forests missed
Residuals residuals_for(const TrainingData& data, bool weighted) {
  Random rng(3);
  Residuals r;
  for (int i = 0; i < data.n; i++) {
    r.w.push_back((rng.rand() < 0.4 ? 1 : 0) - 0.4);
    r.y.push_back(0.3 + r.w.back() * (1 + 2 * data.X(i, 0)) + rng.rand() - 0.5);
    if (weighted) {
      r.weights.push_back(i % 9 == 0 ? 0 : 1 + i % 3);
    }
  }
  return r;
}

std::unique_ptr<ForestModel> forest_for(TrainingData data, const Residuals& r, const std::vector<int>& clusters = {}, int num_trees = 40) {
  const SlopeResponses responses = slopes_as_responses(r.y, r.w, r.weights);
  for (int i = 0; i < data.n; i++) {
    data.y[i] = responses.y[static_cast<std::size_t>(i)];
  }
  data.weights = responses.weights;
  Settings settings;
  settings.mtry = data.p;
  settings.nodesize = 20;
  settings.min_leaf_size = 5;
  settings.honest = true;
  settings.replace = false;
  settings.sample_size = data.n / 2;
  settings.clusters = clusters;
  std::vector<std::int64_t> seeds;
  for (int t = 0; t < num_trees; t++) {
    seeds.push_back(100 + t);
  }
  std::unique_ptr<ForestModel> model(new ForestModel(data, settings, {}, {}, seeds, 1));
  model->build(3);
  model->wait(no_poll);
  return model;
}

// the slope at row i of the training data, slowly, from the nodes
double effect_by_hand(ForestModel& model, const Residuals& r, int i, bool only_oob) {
  const TrainingData& data = model.data();
  std::vector<double> alpha(static_cast<std::size_t>(data.n), 0);
  double num_trees = 0;
  for (int t = 0; t < model.num_trees(); t++) {
    if (only_oob && !model.tree(t).is_oob[i]) {
      continue;
    }
    const Node* node = model.tree(t).root;
    while (!node->is_leaf) {
      node = goes_right(*node, data.X(i, node->split_attribute)) ? node->right : node->left;
    }
    const std::vector<int> rows = node->indices();
    double total = 0;
    for (int row : rows) {
      total += r.weights.empty() ? 1 : r.weights[static_cast<std::size_t>(row)];
    }
    for (int row : rows) {
      alpha[static_cast<std::size_t>(row)] += (r.weights.empty() ? 1 : r.weights[static_cast<std::size_t>(row)]) / total;
    }
    num_trees++;
  }
  double w = 0, y = 0, products = 0, squares = 0;
  for (std::size_t k = 0; k < alpha.size(); k++) {
    w += alpha[k] / num_trees * r.w[k];
    y += alpha[k] / num_trees * r.y[k];
  }
  for (std::size_t k = 0; k < alpha.size(); k++) {
    products += alpha[k] * (r.w[k] - w) * (r.y[k] - y);
    squares += alpha[k] * (r.w[k] - w) * (r.w[k] - w);
  }
  return products / squares;
}

}  // namespace

TEST_CASE("an effect is the slope with the weights of the forest") {
  const TrainingData data = example_data(300, 3);
  for (const bool weighted : {false, true}) {
    const Residuals r = residuals_for(data, weighted);
    const std::unique_ptr<ForestModel> model = forest_for(data, r);
    for (const bool only_oob : {false, true}) {
      const std::vector<double> effects = causal_effects(*model, data.X.data(), data.n, only_oob, r.y, r.w, r.weights, 1, no_poll);
      CHECK(effects == causal_effects(*model, data.X.data(), data.n, only_oob, r.y, r.w, r.weights, 4, no_poll));
      for (int i = 0; i < data.n; i += 23) {
        CHECK_THAT(effects[static_cast<std::size_t>(i)], WithinRel(effect_by_hand(*model, r, i, only_oob), 1e-9));
      }
    }
  }
}

TEST_CASE("out of bag, the observation itself does not count, nor others of its cluster") {
  const TrainingData data = example_data(200, 3);
  Residuals r = residuals_for(data, false);
  std::vector<int> clusters;
  for (int i = 0; i < data.n; i++) {
    clusters.push_back(i / 4);
  }
  const std::unique_ptr<ForestModel> model = forest_for(data, r, clusters);
  const std::vector<double> before = causal_effects(*model, data.X.data(), data.n, true, r.y, r.w, {}, 2, no_poll);
  for (int i = 40; i < 44; i++) {
    r.y[static_cast<std::size_t>(i)] = 1e6;
  }
  const std::vector<double> after = causal_effects(*model, data.X.data(), data.n, true, r.y, r.w, {}, 2, no_poll);
  for (std::size_t i = 40; i < 44; i++) {
    CHECK(before[i] == after[i]);
  }
  CHECK(before != after);
}

TEST_CASE("treatments that are nearly known do no harm") {
  const TrainingData data = example_data(200, 2);
  Residuals r = residuals_for(data, false);
  for (std::size_t i = 0; i < 20; i++) {
    r.w[i] = i < 10 ? 0 : i < 15 ? 1e-200 : -1e-9;
  }
  r.y[30] = MISSING;
  const SlopeResponses responses = slopes_as_responses(r.y, r.w, {});
  for (std::size_t i = 0; i < responses.y.size(); i++) {
    CHECK(std::isfinite(responses.y[i]));
    CHECK((responses.weights[i] == 0) == (i < 20 || i == 30));
    CHECK_THAT(responses.y[i] * responses.weights[i], WithinAbs(responses.weights[i] == 0 ? 0 : r.w[i] * r.y[i], 1e-12));
  }
  const std::unique_ptr<ForestModel> model = forest_for(data, r);
  for (double effect : causal_effects(*model, data.X.data(), data.n, false, r.y, r.w, {}, 2, no_poll)) {
    CHECK(std::isfinite(effect));
  }
  CHECK_THROWS_WITH(slopes_as_responses({1, 2}, {0, 0}, {}), ContainsSubstring("fully known"));
  CHECK_THROWS_WITH(slopes_as_responses({1, INFINITY}, {1, -1}, {}), ContainsSubstring("finite"));
}

TEST_CASE("standard errors are those of a mean over the trees with the same derivative") {
  const TrainingData data = example_data(200, 2);
  Residuals r = residuals_for(data, false);
  const std::unique_ptr<ForestModel> model = forest_for(data, r, {}, 300);
  const StandardErrors errors = causal_standard_errors(*model, data.X.data(), 30, r.y, r.w, {}, StandardErrorOptions(), 3, no_poll);
  CHECK(errors.values.size() == 30);
  const std::vector<double> one_thread = causal_standard_errors(*model, data.X.data(), 30, r.y, r.w, {}, StandardErrorOptions(), 1, no_poll).values;
  CHECK(std::equal(errors.values.begin(), errors.values.end(), one_thread.begin(), [](double a, double b) { return a == b || (is_missing(a) && is_missing(b)); }));
  // all effects the same and no errors: nothing varies
  Residuals exact = r;
  for (std::size_t i = 0; i < exact.y.size(); i++) {
    exact.y[i] = 3 * exact.w[i] + 1;
  }
  for (double error : causal_standard_errors(*model, data.X.data(), 30, exact.y, exact.w, {}, StandardErrorOptions(), 3, no_poll).values) {
    CHECK(error == 0);
  }
  // twice the response: twice the effects and errors, with the same trees
  Residuals twice = r;
  for (double& y : twice.y) {
    y = 2 * y + 5;
  }
  const StandardErrors of_twice = causal_standard_errors(*model, data.X.data(), 30, twice.y, twice.w, {}, StandardErrorOptions(), 3, no_poll);
  const std::vector<double> effects = causal_effects(*model, data.X.data(), 30, false, r.y, r.w, {}, 3, no_poll), of_2 = causal_effects(*model, data.X.data(), 30, false, twice.y, twice.w, {}, 3, no_poll);
  for (std::size_t i = 0; i < 30; i++) {
    CHECK_THAT(of_2[i], WithinRel(2 * effects[i], 1e-9));
    CHECK((is_missing(errors.values[i]) && is_missing(of_twice.values[i])) == is_missing(errors.values[i]));
    if (!is_missing(errors.values[i])) {
      CHECK_THAT(of_twice.values[i], WithinRel(2 * errors.values[i], 1e-6));
    }
  }
}

TEST_CASE("averages of the scores") {
  CausalObservations data;
  data.y = {3, 1, 4, 1, 5, 9};
  data.w = {1, 0, 1, 0, 1, 0};
  data.y_hat = {2, 2, 3, 3, 4, 4};
  data.w_hat = {0.5, 0.5, 0.4, 0.4, 0.6, 0.6};
  data.effects = {1, 1, 2, 2, 0, 0};
  const auto score = [&](std::size_t i) {
    const double w = data.w[i] - data.w_hat[i];
    return data.effects[i] + w / (data.w_hat[i] * (1 - data.w_hat[i])) * (data.y[i] - data.y_hat[i] - w * data.effects[i]);
  };
  double mean = 0, squares = 0;
  for (std::size_t i = 0; i < 6; i++) {
    mean += score(i) / 6;
  }
  for (std::size_t i = 0; i < 6; i++) {
    squares += (score(i) - mean) * (score(i) - mean);
  }
  const AverageEffect all = average_effect(data, CausalTarget::ALL);
  CHECK_THAT(all.estimate, WithinRel(mean, 1e-12));
  CHECK_THAT(all.standard_error, WithinRel(std::sqrt(squares / 5 / 6), 1e-12));
  CHECK(all.num_rows == 6);
  // if the model is right, all agree
  CausalObservations exact = data;
  for (std::size_t i = 0; i < 6; i++) {
    exact.effects[i] = 2;
    exact.y[i] = exact.y_hat[i] + (exact.w[i] - exact.w_hat[i]) * 2;
  }
  for (const CausalTarget target : {CausalTarget::ALL, CausalTarget::TREATED, CausalTarget::CONTROL, CausalTarget::OVERLAP}) {
    CHECK_THAT(average_effect(exact, target).estimate, WithinAbs(2, 1e-12));
    CHECK_THAT(average_effect(exact, target).standard_error, WithinAbs(0, 1e-12));
  }
  // an observation twice, with the two as a cluster, or once with the weight 2
  CausalObservations twice = data, heavy = data;
  for (std::vector<double>* values : {&twice.y, &twice.w, &twice.y_hat, &twice.w_hat, &twice.effects}) {
    values->push_back((*values)[2]);
  }
  twice.clusters = {0, 1, 2, 3, 4, 5, 2};
  heavy.weights = {1, 1, 2, 1, 1, 1};
  for (const CausalTarget target : {CausalTarget::ALL, CausalTarget::TREATED, CausalTarget::CONTROL}) {
    CHECK_THAT(average_effect(twice, target).estimate, WithinRel(average_effect(heavy, target).estimate, 1e-12));
    CHECK_THAT(average_effect(twice, target).standard_error, WithinRel(average_effect(heavy, target).standard_error, 1e-12));
  }
  data.w_hat[0] = 0;
  CHECK(average_effect(data, CausalTarget::ALL).num_bounded == 1);
  CHECK(std::isfinite(average_effect(data, CausalTarget::ALL).estimate));
  CHECK(average_effect(data, CausalTarget::TREATED).num_bounded == 0);
  CHECK(average_effect(data, CausalTarget::CONTROL).num_bounded == 1);
  data.variances.assign(6, 0.25);
  CHECK_THROWS_WITH(average_effect(data, CausalTarget::TREATED), ContainsSubstring("0 or 1"));
}

TEST_CASE("a regression with robust standard errors") {
  // the mean: HC3 is sum (y - mean)^2 / (1 - 1 / n)^2 / n^2
  const std::vector<double> y = {1, 4, 2, 8, 5};
  const RobustRegression mean = robust_regression({{1, 1, 1, 1, 1}}, y, {}, {});
  CHECK_THAT(mean.coefficients[0], WithinRel(4.0, 1e-12));
  CHECK_THAT(mean.standard_errors[0], WithinRel(std::sqrt(30.0 / 16), 1e-12));
  const RobustRegression line = robust_regression({{1, 1, 1, 1, 1}, {1, 2, 3, 4, 5}}, {3, 5, 7, 9, 11}, {}, {});
  CHECK_THAT(line.coefficients[0], WithinAbs(1, 1e-10));
  CHECK_THAT(line.coefficients[1], WithinAbs(2, 1e-10));
  CHECK(robust_regression({{1, 1, 1, 1, 1}}, {1, 4, 2, 8, MISSING}, {}, {}).num_rows == 4);
  CHECK_THROWS_WITH(robust_regression({{1, 1, 1, 1}, {2, 2, 2, 2}}, {1, 2, 3, 4}, {}, {}), ContainsSubstring("depend on each other"));
  CHECK_THROWS_WITH(robust_regression({{1, 1, 1, 1}}, {1, 2, 3, 4}, {}, {0, 0, 0, 0}), ContainsSubstring("too few"));
}

TEST_CASE("the normal distribution") {
  CHECK_THAT(normal_tail(0), WithinAbs(0.5, 1e-15));
  CHECK_THAT(normal_tail(1.959963984540054), WithinRel(0.025, 1e-12));
  CHECK_THAT(normal_tail(-1.959963984540054), WithinRel(0.975, 1e-12));
  CHECK_THAT(normal_tail(3.000001), WithinRel(normal_tail(2.999999), 1e-4));
  CHECK_THAT(normal_tail(6), WithinRel(9.865876450376981e-10, 1e-9));
  CHECK_THAT(normal_quantile_of(0.975), WithinRel(1.959963984540054, 1e-12));
  CHECK_THAT(normal_quantile_of(0.001), WithinRel(-3.090232306167813, 1e-10));
  CHECK_THROWS(normal_quantile_of(1));
}

TEST_CASE("the interface: a model, its averages and its test") {
  using namespace yarf::api;
  const TrainingData data = example_data(400, 2);
  Random rng(5);
  std::vector<double> y, treatment;
  for (int i = 0; i < data.n; i++) {
    treatment.push_back(rng.rand() < 0.5 ? 1 : 0);
    y.push_back(data.X(i, 1) + treatment.back() * (data.X(i, 0) > 0.5 ? 3 : 0) + rng.rand());
  }
  const double* const X = data.X.data();
  const Value table = Value::list().add("a", Value::numbers_of(std::vector<double>(X, X + data.n))).add("b", Value::numbers_of(std::vector<double>(X + data.n, X + 2 * data.n)));
  Arguments arguments;
  arguments.set("X", table).set("y", Value::numbers_of(y)).set("treatment", Value::numbers_of(treatment)).set("num_trees", 200).set("seed", 1).set("verbose", false);
  Caller caller;
  caller.num_threads = 2;
  const CausalModel model = CausalModel::fit(arguments, caller);
  CHECK(model.results() == CausalModel::fit(arguments, Caller()).results());
  const Results average = model.average_effect(Arguments(), caller);
  CHECK_THAT(average.at("estimate").as_number(), WithinAbs(1.5, 0.3));
  const Value effects = model.predict(Arguments().set("new_data", Value::list().add("a", Value::numbers_of({0.2, 0.8})).add("b", Value::numbers_of({0.5, 0.5}))), caller);
  CHECK_THAT(effects.numbers()[0], WithinAbs(0, 0.4));
  CHECK_THAT(effects.numbers()[1], WithinAbs(3, 0.4));
  const Results test = model.heterogeneity(Arguments().set("num_trees", 50), caller);
  CHECK(test.at("p_value").as_number() < 1e-6);
  CHECK(test.at("table").at("feature").texts() == std::vector<std::string>{"(average)", "a", "b"});
  const CausalModel again = CausalModel::assemble(model.forest(), model.results());
  CHECK(again.average_effect(Arguments(), caller) == average);
  CHECK(again.summary() == model.summary());
  CHECK_THAT(model.summary(), ContainsSubstring("propensities from"));
  CHECK_THROWS_WITH(CausalModel::fit(Arguments(arguments).set("aggregation_script", "x"), caller), ContainsSubstring("'aggregation_script'"));
  CHECK_THROWS_WITH(CausalModel::fit(Arguments(arguments).set("treatment", Value::numbers_of(std::vector<double>(y.size(), 1))), caller), ContainsSubstring("same 'treatment'"));
  CHECK_THROWS_WITH(CausalModel::assemble(model.forest(), Value::list()).average_effect(Arguments(), caller), ContainsSubstring("no model of YARF_causal()"));
}
