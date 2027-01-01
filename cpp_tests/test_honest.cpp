// Honest trees: the two halves of a sample, and the leaves that the second one estimates, against a direct calculation
#include "yarf_honest.h"
#include "yarf_importance.h"
#include "yarf_options.h"
#include "yarf_proximity.h"

#include "example.h"

#include "catch_amalgamated.hpp"

#include <numeric>
#include <set>

using namespace yarf;
using Catch::Matchers::ContainsSubstring;

namespace {

Settings honest_settings(const TrainingData& data) {
  Settings settings;
  settings.mtry = 2;
  settings.nodesize = data.is_a_regression ? 5 : 1;
  settings.sample_size = data.n / 2;
  settings.replace = false;
  settings.honest = true;
  return settings;
}

std::unique_ptr<ForestModel> honest_forest(const TrainingData& data, const Settings& settings, int num_trees = 25, int num_threads = 3, const std::function<void(Hooks&)>& hooks = [](Hooks&) {},
                                           const std::vector<std::vector<int>>& samples = {}, const std::vector<std::vector<int>>& others = {}) {
  std::unique_ptr<ForestModel> model(new ForestModel(data, settings, samples, others, tree_seeds(5, num_trees), 5));
  model->set_hooks(hooks);
  model->build(num_threads);
  model->wait(no_poll);
  return model;
}

std::vector<double> predictions(ForestModel& model) { return model.predict(model.data().X.data(), model.n(), 2, no_poll); }

void mean_of_node(Node& node, std::vector<double>& result, std::string&) { result.assign(1, node.y_mean()); }
void mean_of_others(Node& node, std::vector<double>& result, std::string&) {
  const VectorXd ys = node.other_ys();
  double sum = 0;
  for (int i = 0; i < ys.size(); i++) {
    sum += ys[i];
  }
  result.assign(1, sum / static_cast<double>(ys.size()));
}

bool have_common(const std::vector<int>& a, const std::vector<int>& b) {
  const std::set<int> of_a(a.begin(), a.end());
  return std::any_of(b.begin(), b.end(), [&](int row) { return of_a.count(row) > 0; });
}

}  // namespace

TEST_CASE("the halves of a sample") {
  const TrainingData data = example_data(30, 2);
  Settings settings;
  settings.honest = true;
  std::vector<int> sample = {3, 9, 27, 1, 14, 9, 22};
  const HonestHalves halves = honest_halves(sample, data, settings, 7);
  CHECK_FALSE(have_common(halves.splits, halves.estimates));
  CHECK(std::set<int>(halves.estimates.begin(), halves.estimates.end()).size() == 3);  // of 6 different ones, with both copies of 9 on one side
  CHECK(halves.splits.size() + halves.estimates.size() == 7);
  CHECK(honest_halves(sample, data, settings, 7).splits == halves.splits);
  CHECK_THROWS_WITH(honest_halves({4, 4}, data, settings, 7), ContainsSubstring("at least two different observations"));
  CHECK_THROWS_AS(honest_halves({4, 30}, data, settings, 7), std::out_of_range);
  // all pairs of 4 observations are equally likely
  std::map<std::vector<int>, int> counts;
  for (int seed = 0; seed < 6000; seed++) {
    std::vector<int> estimates = honest_halves({0, 1, 2, 3}, data, settings, seed).estimates;
    counts[estimates]++;
  }
  CHECK(counts.size() == 6);
  for (const auto& count : counts) {
    CHECK(std::abs(count.second - 1000) < 150);
  }
  // clusters stay together, and half of them estimate
  for (int i = 0; i < data.n; i++) {
    settings.clusters.push_back(i / 5);
    settings.strata.push_back(i % 3);
  }
  const HonestHalves of_clusters = honest_halves({0, 1, 2, 3, 4, 10, 11, 12, 13, 14, 25, 26, 27, 28, 29}, data, settings, 1);
  CHECK(of_clusters.estimates.size() == 5);
  CHECK(of_clusters.estimates.front() / 5 == of_clusters.estimates.back() / 5);
  CHECK_THROWS_WITH(honest_halves({0, 1}, data, settings, 1), ContainsSubstring("clusters"));
  // strata only if the sample was drawn from them
  settings.clusters.clear();
  settings.sample_size = 12;
  std::vector<int> all(12);
  std::iota(all.begin(), all.end(), 0);
  for (int seed = 0; seed < 20; seed++) {
    std::vector<int> of_strata(3, 0);
    for (int row : honest_halves(all, data, settings, seed).estimates) {
      of_strata[row % 3]++;
    }
    CHECK(of_strata == std::vector<int>{2, 2, 2});
  }
}

TEST_CASE("honest trees are ordinary ones with other observations in their leaves") {
  for (const int least : {1, 4}) {
    TrainingData data = example_data(120, 4);
    for (int i = 0; i < data.n; i += 7) {
      data.X(i, 1) = MISSING;
    }
    if (least == 4) {
      for (int i = 0; i < data.n; i++) {
        data.weights.push_back(i % 3);
      }
    }
    Settings settings = honest_settings(data);
    settings.min_leaf_size = least;
    const auto model = honest_forest(data, settings);
    std::vector<std::vector<int>> splits, estimates;
    for (int t = 0; t < model->num_trees(); t++) {
      splits.push_back(model->sample_of(t));
      estimates.push_back(model->other_indices_of(t));
      CHECK(splits[t].size() == 30);
      CHECK(estimates[t].size() == 30);
      CHECK_FALSE(have_common(splits[t], estimates[t]));
      for (int i = 0; i < data.n; i++) {
        CHECK((model->out_of_bag(t)[i] == 0) == (have_common(splits[t], {i}) || have_common(estimates[t], {i})));
      }
    }
    // the same splits, as regression leaves need no random numbers
    settings.honest = false;
    settings.sample_size = 0;
    const auto ordinary = honest_forest(data, settings, 25, 1, [](Hooks&) {}, splits, estimates);
    int num_removed = 0;
    for (int t = 0; t < model->num_trees(); t++) {
      Tree& tree = model->tree(t);
      const Tree& before = ordinary->tree(t);
      num_removed += before.num_leaves - tree.num_leaves;
      CHECK(static_cast<int>(tree.nodes.size()) == 2 * tree.num_leaves - 1);
      for (const std::unique_ptr<Node>& node : tree.nodes) {
        // the estimating observations that the rules send here
        std::vector<int> rows;
        for (int row : estimates[t]) {
          const Node* at = tree.root;
          while (at != node.get() && !at->is_leaf) {
            at = goes_right(*at, data.X(row, at->split_attribute)) ? at->right : at->left;
          }
          if (at == node.get()) {
            rows.push_back(row);
          }
        }
        std::vector<int> found = node->indices(), other = node->other_node_indices();
        std::sort(found.begin(), found.end());
        std::sort(other.begin(), other.end());
        std::sort(rows.begin(), rows.end());
        CHECK(found == rows);
        CHECK(other == rows);
        CHECK(node->nodeSize() == static_cast<int>(rows.size()));
        CHECK(static_cast<int>(rows.size()) >= least);
        std::vector<double> ys, weights;
        for (int row : node->indices()) {
          ys.push_back(data.y[row]);
          weights.push_back(data.weights.empty() ? 1 : data.weights[row]);
        }
        CHECK(node->node_cost == Catch::Approx(weighted_sum_sq_err(ys, weights)).margin(1e-12));
        if (node->is_leaf) {
          CHECK(node->y_pred == Catch::Approx(weighted_mean(ys, weights)));
        }
        // each split is one of the ordinary tree
        CHECK((node->is_leaf || std::any_of(before.nodes.begin(), before.nodes.end(), [&](const std::unique_ptr<Node>& old) {
                 return !old->is_leaf && old->split_attribute == node->split_attribute && (old->split_value == node->split_value || old->split_on_missing);
               })));
        CHECK((node->parent == nullptr ? node->id == 0 && node->depth == 1 : node->depth == node->parent->depth + 1 && node->parent->left->id + 1 == node->parent->right->id));
      }
    }
    CHECK(num_removed > 0);
  }
}

TEST_CASE("honest forests: threads, custom functions, copies and other forests like them") {
  for (const int num_classes : {0, 3}) {
    TrainingData data = example_data(90, 3, num_classes);
    const Settings settings = honest_settings(data);
    const auto model = honest_forest(data, settings, 25, 1);
    const std::vector<double> expected = predictions(*model);
    CHECK(predictions(*honest_forest(data, settings, 25, 4)) == expected);
    CHECK(predictions(*model->refit(Refit(), 2, no_poll)) == expected);
    const std::vector<unsigned char> bytes = model->serialize();
    ForestModel read(data, settings, {}, {}, tree_seeds(5, 25), 5);
    read.deserialize(bytes.data(), bytes.size());
    CHECK(predictions(read) == expected);
    CHECK(read.tree(3).root->other_node_indices() == read.tree(3).root->indices());
    // other seeds for the trees, but the same halves
    Refit change;
    change.tree_seeds = tree_seeds(77, 25);
    const auto other_seeds = model->refit(change, 2, no_poll);
    for (int t = 0; t < 25; t++) {
      CHECK(other_seeds->sample_of(t) == model->sample_of(t));
      CHECK(other_seeds->other_indices_of(t) == model->other_indices_of(t));
    }
    // other samples: divided again
    Refit samples;
    samples.bootstrap_indices = bootstrap(data.n, 40, tree_seeds(3, 25));
    const auto resampled = model->refit(samples, 2, no_poll);
    CHECK(resampled->sample_of(0).size() + resampled->other_indices_of(0).size() == 40);
    CHECK_FALSE(have_common(resampled->sample_of(0), resampled->other_indices_of(0)));
    // trees that have seen only a part of the observations: all others are out of bag, and only these
    std::vector<int> part;
    for (int i = 0; i < data.n; i += 2) {
      part.push_back(i);
    }
    const auto of_part = model->prepare_with_part(part, 5, 9);
    of_part->build(1);
    of_part->wait(no_poll);
    for (int t = 0; t < 5; t++) {
      for (int i = 0; i < data.n; i++) {
        CHECK(static_cast<int>(of_part->out_of_bag(t)[i]) == i % 2);
      }
      CHECK(of_part->sample_of(t).size() + of_part->other_indices_of(t).size() == 23);
    }
    CHECK(model->prepare_on_rows(part, {}, 5, 9)->settings().honest);
    if (num_classes == 0) {
      CHECK(predictions(*honest_forest(data, settings, 25, 2, [](Hooks& h) { h.node_assign = mean_of_node; })) == expected);
      CHECK(predictions(*honest_forest(data, settings, 25, 2, [](Hooks& h) { h.node_assign = mean_of_others; })) == expected);
    }
    // the proximities of type GAP are the weights of the out-of-bag predictions
    if (num_classes == 0) {
      std::vector<double> weights(static_cast<std::size_t>(data.n) * data.n);
      proximities(*model, Proximity::GAP, nullptr, 0, {}, nullptr, 0, weights.data(), 2, no_poll);
      const std::vector<double> oob = model->predict_out_of_bag(1, no_poll);
      for (int i = 0; i < data.n; i++) {
        double sum = 0;
        for (int j = 0; j < data.n; j++) {
          sum += weights[static_cast<std::size_t>(j) * data.n + i] * data.y[j];
        }
        CHECK((is_missing(oob[i]) || sum == Catch::Approx(oob[i])));
      }
    }
  }
}

TEST_CASE("what is not honest is an error") {
  const TrainingData data = example_data(40, 3);
  const auto make = [&](const std::function<void(Settings&)>& change, const std::vector<std::vector<int>>& samples = {}, const std::vector<std::vector<int>>& others = {}) {
    Settings settings = honest_settings(data);
    change(settings);
    honest_forest(data, settings, 2, 1, [](Hooks&) {}, samples, others);
  };
  CHECK_THROWS_WITH(make([](Settings& s) { s.replace = true; }), ContainsSubstring("without replacement"));
  CHECK_THROWS_WITH(make([](Settings& s) { s.poisson_bootstrap = true; }), ContainsSubstring("without replacement"));
  CHECK_THROWS_WITH(make([](Settings& s) { s.feature_penalties = {0.5, 0.5, 0.5}; }), ContainsSubstring("not honest"));
  CHECK_THROWS_WITH(make([](Settings& s) { s.sample_size = 0; }, {{1, 2}, {3, 4}}, {{3}, {4, 5}}), ContainsSubstring("tree 2 (bootstrap_indices)"));
  CHECK_THROWS_WITH(make([](Settings& s) { s.sample_size = 1; }), ContainsSubstring("at least two"));
  CHECK_NOTHROW(make([](Settings& s) { s.sample_size = 0; }, {{1, 2}, {3, 4}}, {{3}, {5}}));
}

namespace {

// The observations 0, ..., n - 1 choose the splits and have equal responses. n, ..., 2 n - 1 have the same features and estimate, so no leaf is empty and nothing is removed.
TrainingData twice_the_features(int n, int p, int num_classes) {
  TrainingData data = example_data(2 * n, p, num_classes);
  for (int i = 0; i < n; i++) {
    for (int j = 0; j < p; j++) {
      data.X(n + i, j) = data.X(i, j);
    }
    data.y[n + i] = data.y[i];
    data.y[i] = num_classes > 0 ? 1 : 2;
  }
  return data;
}

std::unique_ptr<ForestModel> forest_of_twice(const TrainingData& data, Settings settings, int num_trees = 5, const std::function<void(Hooks&)>& hooks = [](Hooks&) {}) {
  std::vector<int> first(data.n / 2), second(data.n / 2);
  std::iota(first.begin(), first.end(), 0);
  std::iota(second.begin(), second.end(), data.n / 2);
  settings.sample_size = 0;
  return honest_forest(data, settings, num_trees, 2, hooks, std::vector<std::vector<int>>(num_trees, first), std::vector<std::vector<int>>(num_trees, second));
}

double column_value(const TrainingData& data, const std::vector<int>& rows, int j, bool highest) {
  double value = data.X(rows[0], j);
  for (int row : rows) {
    value = highest ? std::max(value, data.X(row, j)) : std::min(value, data.X(row, j));
  }
  return value;
}

}  // namespace

TEST_CASE("honest trees go on where all responses that choose are equal") {
  const int n = 200;
  const std::vector<std::pair<SplitRule, int>> rules = {{SplitRule::USUAL, 2}, {SplitRule::USUAL, 0}, {SplitRule::ENTROPY, 3}, {SplitRule::EXTRATREES, 2}, {SplitRule::EXTRATREES, 0},
                                                        {SplitRule::RANK, 0}, {SplitRule::ABSOLUTE, 0}, {SplitRule::POISSON, 0}};
  for (const auto& rule : rules) {
    for (const bool weighted : {false, true}) {
      TrainingData data = twice_the_features(n, 3, rule.second);
      for (int i = 0; weighted && i < 2 * n; i++) {
        data.weights.push_back(1 + i % 2);
      }
      Settings settings = honest_settings(data);
      settings.split_rule = rule.first;
      settings.nodesize = 12;
      const auto model = forest_of_twice(data, settings);
      std::set<int> features;
      for (int t = 0; t < model->num_trees(); t++) {
        const Tree& tree = model->tree(t);
        CHECK(tree.num_leaves > n / 12);
        for (const std::unique_ptr<Node>& node : tree.nodes) {
          const int size = node->nodeSize();  // the same in both halves
          CHECK(node->is_leaf == (size < 12));
          if (node->is_leaf) {
            continue;
          }
          features.insert(node->split_attribute);
          // the lowest values, as few as there can be of 1 / 20
          CHECK(node->left->nodeSize() == (size + 19) / 20);
          CHECK(column_value(data, node->left->indices(), node->split_attribute, true) < column_value(data, node->right->indices(), node->split_attribute, false));
        }
      }
      CHECK(features.size() == 3);
      // an ordinary tree has nothing to gain
      settings.honest = false;
      CHECK(forest_of_twice(data, settings)->tree(0).num_leaves == 1);
    }
  }
}

TEST_CASE("honest trees without a gain: limits, missing values, factors, frequent values and equal but for rounding") {
  const int n = 200;
  const auto leaves = [](const ForestModel& model, int t = 0) { return const_cast<ForestModel&>(model).tree(t).num_leaves; };
  {
    const TrainingData data = twice_the_features(n, 3, 2);
    Settings settings = honest_settings(data);
    settings.max_leaves = 5;
    CHECK(leaves(*forest_of_twice(data, settings)) == 5);
    settings.max_leaves = 0;
    settings.max_depth = 4;
    const auto shallow = forest_of_twice(data, settings);
    for (const auto& node : shallow->tree(0).nodes) {
      CHECK(node->depth <= 4);
    }
    CHECK(leaves(*shallow) >= 7);  // one can be a single observation before
    settings.max_depth = 0;
    settings.min_leaf_size = 25;
    const auto large = forest_of_twice(data, settings);
    for (const auto& node : large->tree(0).nodes) {
      CHECK(node->nodeSize() >= 25);
      CHECK((!node->is_leaf || node->nodeSize() < 50));
    }
    // until single observations
    settings.min_leaf_size = 1;
    CHECK(leaves(*forest_of_twice(data, settings)) == n);
    // the mean of the estimating half is split into parts
    const auto model = forest_of_twice(data, settings);
    const std::vector<double> shares = model->class_shares(0, 2);
    CHECK(std::count(shares.begin(), shares.end(), 1.0) > n / 2);
  }
  {  // a missing value counts as the lowest one
    TrainingData data = twice_the_features(n, 2, 0);
    for (int i = 0; i < 30; i++) {
      data.X(i, 0) = data.X(n + i, 0) = MISSING;
    }
    for (const bool by_quantile : {false, true}) {
      Settings settings = honest_settings(data);
      settings.mtry = 1;
      settings.max_leaves = 2;
      settings.missing_by_quantile = by_quantile;
      const auto model = forest_of_twice(data, settings, 30);
      int num = 0;
      for (int t = 0; t < 30; t++) {
        const Node& root = *model->tree(t).root;
        REQUIRE_FALSE(root.is_leaf);
        CHECK(root.split_on_missing == (root.split_attribute == 0));
        num += root.split_on_missing;
        CHECK((!root.split_on_missing || root.right->nodeSize() == 30));
      }
      CHECK(num > 5);
      settings.min_leaf_size = 40;  // with the 10 lowest values
      const auto larger = forest_of_twice(data, settings, 30);
      for (int t = 0; t < 30; t++) {
        const Node& root = *larger->tree(t).root;
        CHECK_FALSE(root.split_on_missing);
        CHECK(root.left->nodeSize() == 40);
        CHECK((root.split_attribute != 0 || !root.send_missing_data_right));
      }
    }
  }
  {  // a factor whose levels are split in groups
    for (const int num_classes : {0, 3}) {
      TrainingData data = twice_the_features(n, 1, num_classes);
      for (int i = 0; i < 2 * n; i++) {
        data.X(i, 0) = 1 + i % 4;
      }
      data.levels = {{"a", "b", "c", "d"}};
      Settings settings = honest_settings(data);
      settings.mtry = 1;
      CHECK(leaves(*forest_of_twice(data, settings)) == 4);
    }
  }
  {  // nothing to split, one observation, and a value that all but 3 have
    TrainingData data = twice_the_features(n, 1, 2);
    Settings settings = honest_settings(data);
    settings.mtry = 1;
    CHECK(leaves(*honest_forest(data, [&] { Settings s = settings; s.sample_size = 0; return s; }(), 1, 1, [](Hooks&) {}, {{3}}, {{4, 5, 6}})) == 1);
    for (int i = 0; i < 2 * n; i++) {
      data.X(i, 0) = i % n < 3 ? 1 : 0;
    }
    CHECK(leaves(*forest_of_twice(data, settings)) == 2);
    data.X.setConstant(7);
    CHECK(leaves(*forest_of_twice(data, settings)) == 1);
  }
  {  // equal but for rounding
    TrainingData data = twice_the_features(n, 3, 0);
    for (int i = 0; i < n; i++) {
      data.y[i] = i % 3 == 0 ? 0.3 : 0.1 + 0.2;
    }
    for (const SplitRule rule : {SplitRule::USUAL, SplitRule::ABSOLUTE, SplitRule::POISSON, SplitRule::RANK, SplitRule::EXTRATREES}) {
      Settings settings = honest_settings(data);
      settings.split_rule = rule;
      const auto model = forest_of_twice(data, settings);
      for (const auto& node : model->tree(0).nodes) {
        CHECK((!node->is_leaf || node->nodeSize() < 5));
      }
    }
  }
  {  // responses that differ, but no split of the only feature lowers the cost
    TrainingData data = twice_the_features(n, 1, 2);
    for (int i = 0; i < n; i++) {
      data.X(i, 0) = data.X(n + i, 0) = i % 2;
      data.y[i] = 1 + i / 2 % 2;
    }
    Settings settings = honest_settings(data);
    settings.mtry = 1;
    for (const SplitRule rule : {SplitRule::USUAL, SplitRule::ENTROPY}) {
      settings.split_rule = rule;
      settings.honest = true;
      CHECK(leaves(*forest_of_twice(data, settings)) == 2);
      settings.honest = false;
      CHECK(leaves(*forest_of_twice(data, settings)) == 1);
    }
  }
}

TEST_CASE("honest trees without a gain: custom functions and monotone features") {
  const int n = 100;
  const TrainingData data = twice_the_features(n, 3, 0);
  const Settings settings = honest_settings(data);
  const auto leaves = [&](const std::function<void(Hooks&)>& hooks) { return forest_of_twice(data, settings, 1, hooks)->tree(0).num_leaves; };
  CHECK(leaves([](Hooks&) {}) > n / 5);
  // who judges or chooses splits decides whether there is one
  CHECK(leaves([](Hooks& h) { h.cost_single_node = +[](Node& node, double& cost, std::string&) { const VectorXd ys = node.node_ys(); cost = sum_sq_err(std::vector<double>(ys.data(), ys.data() + ys.size())); }; }) == 1);
  CHECK(leaves([](Hooks& h) { h.choose_split = +[](Node&, const Candidates&, int& k, std::string&) { k = -1; }; }) == 1);
  // and so does a rule that ends the tree
  CHECK(leaves([](Hooks& h) { h.make_node_to_leaf = +[](Node& node, bool& leaf, std::string&) { leaf = node.depth >= 2; }; }) == 2);
  // values of a custom function are the only ones, and it has the say about missing ones
  const auto halves = forest_of_twice(data, settings, 5, [](Hooks& h) { h.split_vals = +[](Node&, int, std::vector<double>& values, std::string&) { values = {0.7, MISSING, 0.5}; }; });
  for (const auto& node : halves->tree(0).nodes) {
    CHECK((node->is_leaf || node->split_value == 0.5 || node->split_value == 0.7));
  }
  CHECK(halves->tree(0).root->split_value == 0.5);
  for (const int num_classes : {0, 2}) {
    const TrainingData of_kind = twice_the_features(n, 3, num_classes);
    Settings monotone = honest_settings(of_kind);
    monotone.monotone = {1, -1, 0};
    const auto model = forest_of_twice(of_kind, monotone);
    CHECK(model->tree(0).num_leaves > n / 5);
    TrainingData moved = of_kind;
    for (int i = 0; i < moved.n; i++) {
      moved.X(i, 0) += 0.2;
      moved.X(i, 1) -= 0.2;
    }
    const std::vector<double> before = predictions(*model), after = model->predict(moved.X.data(), moved.n, 1, no_poll);
    for (std::size_t i = 0; num_classes == 0 && i < before.size(); i++) {
      CHECK(after[i] >= before[i] - 1e-12);
    }
  }
}

// The estimating half did not choose the splits, so its means can be in the wrong order or outside of the bounds from above. The bounds of a node must not contradict each other then.
TEST_CASE("honest trees are monotone also if the estimating half contradicts the splits") {
  TrainingData data = example_data(300, 3);
  Random rng(8);
  for (int i = 0; i < data.n; i++) {
    data.y[i] = rng.rand();  // nothing but noise
  }
  Settings settings = honest_settings(data);
  settings.monotone = {1, -1, 0};
  const auto model = honest_forest(data, settings);
  const std::vector<double> before = predictions(*model);
  for (int i = 0; i < data.n; i++) {
    data.X(i, 0) += 0.2;
    data.X(i, 1) -= 0.2;
  }
  const std::vector<double> after = model->predict(data.X.data(), data.n, 1, no_poll);
  for (std::size_t i = 0; i < before.size(); i++) {
    CHECK(after[i] >= before[i] - 1e-12);
  }
}

TEST_CASE("the impurity importance does not count splits where the responses that choose are equal") {
  // feature 0 explains all in both halves, so all other splits are such ones, and the estimating half has noise
  TrainingData data = example_data(400, 3, 2);
  Random rng(4);
  std::vector<int> first(200), second(200);
  std::iota(first.begin(), first.end(), 0);
  std::iota(second.begin(), second.end(), 200);
  for (int row : second) {
    data.y[row] = rng.rand() < 0.2 ? 3 - data.y[row] : data.y[row];
  }
  Settings settings = honest_settings(data);
  settings.sample_size = 0;
  settings.mtry = 3;
  const auto model = honest_forest(data, settings, 5, 1, [](Hooks&) {}, std::vector<std::vector<int>>(5, first), std::vector<std::vector<int>>(5, second));
  CHECK(model->tree(0).num_leaves > 50);
  ImportanceOptions options;
  options.type = ImportanceType::IMPURITY;
  options.groups = {{0}, {1}, {2}};
  for (const auto& group : importance(*model, options, 2, no_poll).groups) {
    if (group.number == 0) {
      CHECK(group.value > 0.1);
    } else {
      CHECK(group.value == 0);
    }
  }
}

TEST_CASE("honest trees without a gain stay shallow") {
  const int n = 20000;
  const TrainingData data = twice_the_features(n, 2, 2);
  const auto model = forest_of_twice(data, honest_settings(data), 1);
  int deepest = 0;
  for (const auto& node : model->tree(0).nodes) {
    deepest = std::max(deepest, node->depth);
  }
  CHECK(model->tree(0).num_leaves == n);
  CHECK(deepest < 200);
}
