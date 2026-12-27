// Limits of depth and leaf size, and weights of classes and features
#include "example.h"

#include "yarf_javascript.h"
#include "yarf_oob.h"
#include "yarf_options.h"

#include "catch_amalgamated.hpp"

#include <map>

using Catch::Approx;
using namespace yarf;

namespace {

typedef std::vector<std::pair<std::string, std::string>> Scripts;

std::unique_ptr<ForestModel> forest_of(const TrainingData& data, const std::function<void(Settings&)>& set, const Scripts& scripts = {}, int num_threads = 2,
                                       int num_trees = 20) {
  Settings settings;
  settings.mtry = 2;
  settings.sample_size = data.n;
  set(settings);
  std::unique_ptr<ForestModel> model(new ForestModel(data, settings, {}, {}, tree_seeds(3, num_trees), 3));
  for (const auto& script : scripts) {
    model->set_hooks([&](Hooks& hooks) { set_javascript_hook(hooks, {script.first, std::string(JAVASCRIPT_MARK) + "\n" + script.second}, ""); });
  }
  model->build(num_threads);
  model->wait(no_poll);
  return model;
}

void for_nodes(ForestModel& model, const std::function<void(const Node&)>& f) {
  for (int t = 0; t < model.num_trees(); t++) {
    std::vector<const Node*> todo(1, model.tree(t).root);
    while (!todo.empty()) {
      const Node* node = todo.back();
      todo.pop_back();
      f(*node);
      if (!node->is_leaf) {
        todo.push_back(node->left);
        todo.push_back(node->right);
      }
    }
  }
}

// ties, missing values and, if weighted, observations with weight 0
TrainingData mixed_data(int num_classes, bool weighted) {
  TrainingData data = example_data(200, 4, num_classes);
  Random rng(5);
  for (int i = 0; i < data.n; i++) {
    data.X(i, 1) = rng.rand_int(5);
    data.X(i, 2) = rng.rand() < 0.3 ? MISSING : data.X(i, 2);
    data.y[i] = num_classes == 0 ? data.y[i] + data.X(i, 1) : rng.rand() < 0.3 ? 1 + rng.rand_int(num_classes) : data.y[i];
    if (weighted) {
      data.weights.push_back(rng.rand() < 0.3 ? 0 : rng.rand());
    }
  }
  return data;
}

// a custom function that changes nothing but takes the way where all splits are listed, or that with nodes
const Scripts LISTED = {{"choose_split",
                         "function chooseSplit(node, c) { let best = -1, cost = node.cost(); for (let k = 0; k < c.size(); k++) if (c.get(k).cost < cost - 1e-9) { best = k; cost = "
                         "c.get(k).cost; } return best; }"}};
const Scripts WITH_NODES = {{"cost_single_node", "function nodeCost(node) { const y = node.node_ys(), w = node.weights(); let s = 0, n = 0; for (let i = 0; i < y.length; i++) { s += w[i] * "
                                                 "y[i]; n += w[i]; } let e = 0; for (let i = 0; i < y.length; i++) e += w[i] * (y[i] - s / n) ** 2; return e; }"}};

std::map<int, double> share_of_first_splits(ForestModel& model) {
  std::map<int, double> shares;
  for (int t = 0; t < model.num_trees(); t++) {
    shares[model.tree(t).root->split_attribute] += 1.0 / model.num_trees();
  }
  return shares;
}

}  // namespace

TEST_CASE("no split leaves too few observations, however splits are searched") {
  for (int num_classes : {0, 3}) {
    for (bool weighted : {false, true}) {
      const TrainingData data = mixed_data(num_classes, weighted);
      const auto set = [](Settings& s) { s.min_leaf_size = 7; };
      std::vector<Scripts> ways = {{}, LISTED};
      if (num_classes == 0) {
        ways.push_back(WITH_NODES);
      }
      std::vector<int> num_leaves;
      for (const Scripts& way : ways) {
        const auto model = forest_of(data, set, way);
        int smallest = data.n;
        num_leaves.push_back(0);
        for_nodes(*model, [&](const Node& node) {
          smallest = std::min(smallest, node.nodeSize());
          num_leaves.back() += node.is_leaf;
        });
        CHECK(smallest == 7);  // not more, or good splits would be left out
        CHECK(num_leaves.back() > 20 * 8);
      }
      // the same splits are found, up to random ties
      for (int num : num_leaves) {
        CHECK(num == Approx(num_leaves[0]).epsilon(0.05));
      }
    }
  }
}

TEST_CASE("the best of the splits that are large enough is made") {
  for (int num_classes : {0, 3}) {
    for (bool weighted : {false, true}) {
      const TrainingData data = mixed_data(num_classes, weighted);
      const auto model = forest_of(data, [](Settings& s) { s.min_leaf_size = 5; s.mtry = 4; }, {}, 2, 5);
      int num_checked = 0;
      for_nodes(*model, [&](const Node& node) {
        if (node.is_leaf) {
          return;
        }
        // all splits, slowly
        const std::vector<int> rows = node.indices();
        const std::vector<double>* weights = node.tree->row_weights();
        const auto cost = [&](const std::vector<int>& side, double& size) {
          std::vector<double> y, w;
          for (int row : side) {
            y.push_back(data.y[row]);
            w.push_back(weights == nullptr ? 1 : (*weights)[row]);
          }
          size = 0;
          for (double weight : w) {
            size += weight;
          }
          return num_classes == 0 ? weighted_sum_sq_err(y, w) : size * weighted_gini(y, w);
        };
        const auto cost_of = [&](const std::vector<int>& left, const std::vector<int>& right) {
          double left_size, right_size;
          const double sum = cost(left, left_size) + cost(right, right_size);
          return left_size > 0 && right_size > 0 ? sum : std::numeric_limits<double>::infinity();
        };
        double lowest = std::numeric_limits<double>::infinity();
        for (int j = 0; j < 4; j++) {
          std::vector<double> values;
          for (int row : rows) {
            if (!is_missing(data.X(row, j)) && (weights == nullptr || (*weights)[row] > 0)) {
              values.push_back(data.X(row, j));
            }
          }
          std::sort(values.begin(), values.end());
          values.erase(std::unique(values.begin(), values.end()), values.end());
          for (std::size_t k = 0; k + 1 < values.size(); k++) {  // the splits are between values with a weight, though all observations count for the size
            values[k] = (values[k] + values[k + 1]) / 2;
          }
          if (!values.empty()) {
            values.pop_back();
          }
          values.push_back(MISSING);
          for (double value : values) {
            for (bool missing_right : {false, true}) {
              std::vector<int> left, right;
              for (int row : rows) {
                const double x = data.X(row, j);
                (is_missing(value) ? is_missing(x) : is_missing(x) ? missing_right : x > value) ? right.push_back(row) : left.push_back(row);
              }
              if (left.size() >= 5 && right.size() >= 5) {
                lowest = std::min(lowest, cost_of(left, right));
              }
            }
          }
        }
        CHECK(cost_of(node.left->indices(), node.right->indices()) == Approx(lowest).margin(1e-9));
        num_checked++;
      });
      CHECK(num_checked > 30);
    }
  }
}

TEST_CASE("the depth is limited, and the root has depth 1") {
  const TrainingData data = mixed_data(0, false);
  for (const Scripts& way : {Scripts(), LISTED}) {
    for (int max_leaves : {0, 5}) {
      const auto model = forest_of(data, [&](Settings& s) { s.max_depth = 4; s.max_leaves = max_leaves; }, way);
      int deepest = 0;
      for (int t = 0; t < 20; t++) {
        deepest = std::max(deepest, model->shape_of(t).max_depth);
      }
      CHECK(deepest == 4);
    }
  }
  const auto stumps = forest_of(data, [](Settings& s) { s.max_depth = 2; });
  CHECK(stumps->shape_of(0).num_leaves == 2);
  CHECK(forest_of(data, [](Settings& s) { s.max_depth = 1; })->shape_of(0).num_nodes == 1);
}

TEST_CASE("limits that never bind change nothing") {
  for (int num_classes : {0, 3}) {
    const TrainingData data = mixed_data(num_classes, false);
    const auto usual = forest_of(data, [](Settings&) {}), limited = forest_of(data, [](Settings& s) { s.max_depth = 1000; });
    CHECK(usual->predict_out_of_bag(1, no_poll) == limited->predict_out_of_bag(1, no_poll));
  }
}

TEST_CASE("custom splits respect the leaf size too") {
  const Scripts custom = {{"split_candidates", "function trySplits(node) { const x = node.uniqueXvals(0); return x.length < 2 ? [] : [{features: [0], values: [x[0]]}, {features: [0], values: [x[Math.floor(x.length / 2)]]}]; }"},
                          {"split_direction", "function goesRight(x, split) { return x[0] > split.values[0]; }"}};
  const auto model = forest_of(mixed_data(0, false), [](Settings& s) { s.min_leaf_size = 6; s.mtry = 0; }, custom);
  int num_leaves = 0;
  for_nodes(*model, [&](const Node& node) {
    CHECK(node.nodeSize() >= 6);
    num_leaves += node.is_leaf;
  });
  CHECK(num_leaves > 100);
}

TEST_CASE("class weights are weights of the observations, but not in the errors and probabilities") {
  TrainingData data = mixed_data(3, true);
  data.class_weights = {1, 4, 0.5};
  const auto weighted = forest_of(data, [](Settings&) {});
  TrainingData by_hand = mixed_data(3, true);
  for (int i = 0; i < data.n; i++) {
    by_hand.weights[i] *= data.class_weights[static_cast<int>(data.y[i]) - 1];
  }
  const auto same = forest_of(by_hand, [](Settings&) {});
  CHECK(weighted->predict_out_of_bag(1, no_poll) == same->predict_out_of_bag(1, no_poll));
  CHECK(weighted->tree(0).root->weights()[0] == same->tree(0).root->weights()[0]);
  CHECK(weighted->tree(0).root->parentCost() == same->tree(0).root->parentCost());
  const OobSummary s = oob_summary(*weighted, 3, nullptr, false, 1, no_poll);
  double wrong = 0, total = 0;
  for (int i = 0; i < data.n; i++) {
    if (!is_missing(s.y_hat[i])) {
      wrong += s.y_hat[i] == data.y[i] ? 0 : data.weights[i];
      total += data.weights[i];
    }
  }
  CHECK(s.misclassification == Approx(wrong / total));

  // the shares in the leaves have only the weights of the observations, also if a hook sets those of the trees
  const auto rounds = forest_of(data, [](Settings&) {}, {{"prepare_tree", "function prepareTree(tree, yarf) { tree.weights = yarf.data.weights; }"}});
  CHECK(rounds->predict_out_of_bag(1, no_poll) == weighted->predict_out_of_bag(1, no_poll));
  const std::vector<double> p = weighted->class_probabilities(data.X.data(), data.n, 3, 1, no_poll), of_rounds = rounds->class_probabilities(data.X.data(), data.n, 3, 1, no_poll);
  for (std::size_t k = 0; k < p.size(); k++) {
    CHECK(p[k] == Approx(of_rounds[k]).margin(1e-12));
  }

  // refits have them for their own responses
  Refit change;
  change.y.assign(data.y.data(), data.y.data() + data.n);
  std::reverse(change.y.begin(), change.y.end());
  const auto refit = weighted->refit(change, 1, no_poll);
  CHECK(refit->data().growing_weights[0] == data.weights[0] * data.class_weights[static_cast<int>(data.y[data.n - 1]) - 1]);

  const std::vector<double> balanced = balanced_class_weights({1, 1, 1, 2, MISSING}, 3, {});
  CHECK(balanced == std::vector<double>{4 / (2 * 3.0), 4 / (2 * 1.0), 1});
  CHECK(balanced_class_weights({1, 2}, 2, {3, 1}) == std::vector<double>{4 / 6.0, 4 / 2.0});
}

TEST_CASE("features are drawn with their weights, and some always") {
  // no feature matters, so the first split is on any that is tried
  TrainingData data = example_data(100, 5);
  Random rng(4);
  for (int i = 0; i < data.n; i++) {
    data.y[i] = rng.rand();
  }
  const auto first = [&](const std::function<void(Settings&)>& set, int num_threads = 4) {
    const auto model = forest_of(data, [&](Settings& s) { s.mtry = 1; s.max_depth = 2; set(s); }, {}, num_threads, 4000);
    return share_of_first_splits(*model);
  };
  std::map<int, double> shares = first([](Settings& s) { s.feature_weights = {1, 2, 0, 3, 4}; });
  CHECK(shares[0] == Approx(0.1).margin(0.02));
  CHECK(shares[1] == Approx(0.2).margin(0.025));
  CHECK(shares.count(2) == 0);
  CHECK(shares[4] == Approx(0.4).margin(0.03));
  CHECK(shares == first([](Settings& s) { s.feature_weights = {1, 2, 0, 3, 4}; }, 1));
  CHECK(first([](Settings& s) { s.always_try = {3}; s.mtry = 0; })[3] == Approx(1));
  shares = first([](Settings& s) { s.always_try = {0, 1}; s.feature_weights = {1, 1, 1, 0, 0}; });
  CHECK(shares[0] + shares[1] + shares[2] == Approx(1));
  CHECK(shares[0] > 0.2);
  CHECK(shares[2] > 0.2);

  // two of three drawn one after the other: P(first) = 0.8 + 0.1 * 0.8 / 0.9 * 2. Which features were tried is seen with a hook.
  const auto model = forest_of(data, [](Settings& s) { s.mtry = 2; s.max_depth = 2; s.feature_weights = {8, 1, 1, 0, 0}; },
                               {{"choose_split", "function chooseSplit(node, c) { for (let k = 0; k < c.size(); k++) if (c.get(k).feature == 0) return k; return 0; }"}}, 4, 4000);
  CHECK(share_of_first_splits(*model)[0] == Approx(0.8 + 0.2 * 0.8 / 0.9).margin(0.015));
  // more than there are with a weight, and one with nearly all of it
  const auto all = forest_of(data, [](Settings& s) { s.mtry = 5; s.feature_weights = {1e12, 1, 1, 0, 1}; });
  CHECK(all->attribute_counts(false)[3] == 0);
  CHECK(all->attribute_counts(false)[4] > 0);
}

TEST_CASE("settings that cannot be are errors") {
  const TrainingData data = example_data(50, 3), classes = example_data(50, 3, 2);
  for (const std::function<void(Settings&)>& wrong : std::vector<std::function<void(Settings&)>>{
           [](Settings& s) { s.max_depth = -1; }, [](Settings& s) { s.min_leaf_size = 0; }, [](Settings& s) { s.feature_weights = {1, 2}; },
           [](Settings& s) { s.feature_weights = {1, 2, -1}; }, [](Settings& s) { s.feature_weights = {0, 0, 0}; }, [](Settings& s) { s.always_try = {3}; },
           [](Settings& s) { s.always_try = {1, 1}; }}) {
    CHECK_THROWS_AS(forest_of(data, wrong), std::invalid_argument);
  }
  TrainingData weighted = data;
  weighted.class_weights = {1, 1};
  CHECK_THROWS_AS(forest_of(weighted, [](Settings&) {}), std::invalid_argument);
  weighted = classes;
  weighted.class_weights = {1};
  CHECK_THROWS_AS(forest_of(weighted, [](Settings&) {}), std::invalid_argument);
  weighted.class_weights = {1, 0};
  CHECK_THROWS_AS(forest_of(weighted, [](Settings&) {}), std::invalid_argument);
  CHECK_THROWS_AS(forest_of(data, [](Settings& s) { s.always_try = {1}; }, {{"mtry", "function tryVars(node) { return [0]; }"}}), std::invalid_argument);
}

TEST_CASE("saved trees and all threads give the same with the new settings") {
  TrainingData data = mixed_data(3, true);
  data.class_weights = {1, 4, 0.5};
  const auto set = [](Settings& s) { s.min_leaf_size = 3; s.max_depth = 6; s.feature_weights = {1, 5, 1, 1}; s.always_try = {2}; s.mtry = 1; };
  const auto one = forest_of(data, set, {}, 1), four = forest_of(data, set, {}, 4);
  CHECK(one->predict_out_of_bag(1, no_poll) == four->predict_out_of_bag(4, no_poll));
  Settings settings;
  settings.sample_size = data.n;
  ForestModel empty(data, settings, {}, {}, tree_seeds(3, 20), 3);
  const std::vector<unsigned char> bytes = one->serialize();
  empty.deserialize(bytes.data(), bytes.size());
  CHECK(empty.predict_out_of_bag(1, no_poll) == one->predict_out_of_bag(1, no_poll));
}
