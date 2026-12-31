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
