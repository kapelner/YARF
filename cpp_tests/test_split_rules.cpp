// The split rules besides the usual one, against their definitions
#include "yarf_javascript.h"
#include "yarf_math.h"
#include "yarf_options.h"

#include "example.h"

#include "catch_amalgamated.hpp"

#include <functional>
#include <map>

using Catch::Approx;
using Catch::Matchers::ContainsSubstring;
using namespace yarf;

namespace {

typedef std::vector<std::pair<std::string, std::string>> Scripts;

std::unique_ptr<ForestModel> forest_of(const TrainingData& data, const std::function<void(Settings&)>& set, const Scripts& scripts = {}, int num_threads = 2,
                                       int num_trees = 20) {
  Settings settings;
  settings.mtry = 2;
  settings.nodesize = 5;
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

// ties, missing values and, if weighted, observations with weight 0. The responses of a regression are counts.
TrainingData mixed_data(int num_classes, bool weighted, int n = 200) {
  TrainingData data = example_data(n, 4, num_classes);
  Random rng(5);
  for (int i = 0; i < data.n; i++) {
    data.X(i, 1) = rng.rand_int(5);
    data.X(i, 2) = rng.rand() < 0.3 ? MISSING : data.X(i, 2);
    data.y[i] = num_classes == 0 ? std::floor(2 * data.y[i] + data.X(i, 1) + 3 * rng.rand()) : rng.rand() < 0.3 ? 1 + rng.rand_int(num_classes) : data.y[i];
    if (weighted) {
      data.weights.push_back(rng.rand() < 0.3 ? 0 : rng.rand());
    }
  }
  return data;
}

// custom functions that change nothing but take the way where all splits are listed, or that with nodes
const Scripts LISTED = {{"choose_split",
                         "function chooseSplit(node, c) { let best = -1, cost = node.cost(); for (let k = 0; k < c.size(); k++) if (c.get(k).cost < cost - 1e-9) { best = k; cost = "
                         "c.get(k).cost; } return best; }"}};
const Scripts WITH_NODES = {{"cost_single_node", "function nodeCost(node) { const y = node.node_ys(), w = node.weights(); let s = 0, n = 0; for (let i = 0; i < y.length; i++) { s += w[i] * "
                                                 "y[i]; n += w[i]; } let e = 0; for (let i = 0; i < y.length; i++) e += w[i] * (y[i] - s / n) ** 2; return e; }"}};

std::vector<double> predictions(ForestModel& model) { return model.predict(model.data().X.data(), model.n(), 1, no_poll); }

void check_close(const std::vector<double>& a, const std::vector<double>& b) {
  REQUIRE(a.size() == b.size());
  for (std::size_t i = 0; i < a.size(); i++) {
    CHECK(a[i] == Approx(b[i]).margin(1e-10));
  }
}

}  // namespace

// --- Extremely randomized trees ---

TEST_CASE("a random split value is uniform between the smallest and the largest value of the node") {
  TrainingData data = example_data(100, 1);
  const auto set = [](Settings& s) {
    s.split_rule = SplitRule::EXTRATREES;
    s.mtry = 1;
    s.max_depth = 2;
  };
  const auto model = forest_of(data, set, {}, 2, 5000);
  std::vector<int> counts(10, 0);
  int num = 0;
  for (int t = 0; t < model->num_trees(); t++) {
    const Node& root = *model->tree(t).root;
    if (root.is_leaf) {
      continue;
    }
    double low = 2, high = -1;
    for (int row : root.indices()) {
      low = std::min(low, data.X(row, 0));
      high = std::max(high, data.X(row, 0));
    }
    const double share = (root.split_value - low) / (high - low);
    REQUIRE((share >= 0 && share < 1));
    counts[static_cast<int>(share * 10)]++;
    num++;
  }
  CHECK(num > 4900);
  double chi_squared = 0;
  for (int count : counts) {
    chi_squared += (count - num / 10.0) * (count - num / 10.0) / (num / 10.0);
  }
  CHECK(chi_squared < 33.7);  // the 0.9999 quantile with 9 degrees of freedom
}

TEST_CASE("the same random splits are found however splits are searched") {
  // large nodes and responses that are no whole numbers: two splits are never equally good. Otherwise the choice between them, and with it all later random numbers, could differ.
  // (Not for classes: with a chooseSplit(), pure nodes draw random numbers too.)
  for (bool weighted : {false, true}) {
    for (int num_random_splits : {1, 4}) {
      TrainingData data = mixed_data(0, weighted, 600);
      Random rng(6);
      for (double& y : data.y) {
        y += rng.rand();
      }
      const auto set = [&](Settings& s) {
        s.split_rule = SplitRule::EXTRATREES;
        s.num_random_splits = num_random_splits;
        s.nodesize = 50;
        s.min_leaf_size = 10;
      };
      const auto model = forest_of(data, set);
      check_close(predictions(*model), predictions(*forest_of(data, set, LISTED)));
      check_close(predictions(*model), predictions(*forest_of(data, set, WITH_NODES)));
    }
  }
}

TEST_CASE("random splits lower the cost and leave enough observations on both sides") {
  for (int num_classes : {0, 3}) {
    for (bool weighted : {false, true}) {
      for (int num_random_splits : {1, 4}) {
        for (int min_leaf_size : {1, 6}) {
          const TrainingData data = mixed_data(num_classes, weighted);
          const auto set = [&](Settings& s) {
            s.split_rule = SplitRule::EXTRATREES;
            s.num_random_splits = num_random_splits;
            s.min_leaf_size = min_leaf_size;
          };
          const auto model = forest_of(data, set);
          CHECK(predictions(*model) == predictions(*forest_of(data, set, {}, 4)));
          int num_nodes = 0, num_missing = 0;
          for_nodes(*model, [&](const Node& node) {
            if (node.is_leaf) {
              CHECK(node.nodeSize() >= min_leaf_size);
              return;
            }
            num_nodes++;
            num_missing += node.split_on_missing;
            for (int row : node.left->indices()) {
              CHECK_FALSE(goes_right(node, data.X(row, node.split_attribute)));
            }
            for (int row : node.right->indices()) {
              CHECK(goes_right(node, data.X(row, node.split_attribute)));
            }
            const double left = node.left->weights().sum(), right = node.right->weights().sum();
            CHECK((left > 0 && right > 0));
            const double cost = num_classes == 0 ? node.left->cost() + node.right->cost() : (left * node.left->cost() + right * node.right->cost()) / (left + right);
            CHECK(cost < node.cost());
          });
          CHECK(num_nodes > 200);
          CHECK(num_missing > 0);
        }
      }
    }
  }
}

TEST_CASE("the best of the random splits is made, so with very many of them it is nearly the best split") {
  for (int num_classes : {0, 3}) {
  for (bool weighted : {false, true}) {
  const TrainingData data = mixed_data(num_classes, weighted);
  const auto cost_of_roots = [&](const std::function<void(Settings&)>& set) {
    const auto model = forest_of(data, [&](Settings& s) { s.mtry = 4; s.max_depth = 2; set(s); });
    double sum = 0;
    for (int t = 0; t < model->num_trees(); t++) {
      const Node& root = *model->tree(t).root;
      const double left = root.is_leaf ? 0 : root.left->weights().sum(), right = root.is_leaf ? 0 : root.right->weights().sum();
      sum += root.is_leaf ? root.cost() : num_classes == 0 ? root.left->cost() + root.right->cost() : (left * root.left->cost() + right * root.right->cost()) / (left + right);
    }
    return sum;
  };
  const auto random = [&](int num) { return cost_of_roots([num](Settings& s) { s.split_rule = SplitRule::EXTRATREES; s.num_random_splits = num; }); };
  const double best = cost_of_roots([](Settings&) {}), one = random(1), many = random(3000);
  CHECK(many >= best * (1 - 1e-9));
  CHECK(many < 1.002 * best);
  CHECK(one > 1.02 * best);
  }
  }
}

TEST_CASE("random splits of huge, infinite and touching values leave observations on both sides") {
  const double INF = std::numeric_limits<double>::infinity();
  for (const std::pair<double, double>& values : {std::make_pair(-INF, INF), std::make_pair(-1.7e308, 1.7e308), std::make_pair(1.0, std::nextafter(1.0, 2.0)), std::make_pair(0.0, INF)}) {
    TrainingData data = example_data(40, 1);
    for (int i = 0; i < data.n; i++) {
      data.X(i, 0) = i % 2 == 0 ? values.first : values.second;
      data.y[i] = i % 2;
    }
    const auto model = forest_of(data, [](Settings& s) { s.split_rule = SplitRule::EXTRATREES; s.mtry = 1; });
    for (int t = 0; t < model->num_trees(); t++) {
      const Node& root = *model->tree(t).root;
      REQUIRE_FALSE(root.is_leaf);
      CHECK(root.left->is_leaf);
      CHECK(root.left->cost() == 0);
      CHECK(root.right->cost() == 0);
    }
  }
}

TEST_CASE("split rules that do not fit the data or the custom functions are errors") {
  const TrainingData data = mixed_data(0, false);
  const auto build = [&](const std::function<void(Settings&)>& set, const Scripts& scripts) { forest_of(data, set, scripts); };
  CHECK_THROWS_WITH(build([](Settings& s) { s.split_rule = SplitRule::EXTRATREES; }, {{"split_vals", "function tryVals(node, j) { return [0.5]; }"}}), ContainsSubstring("split_vals_script"));
  CHECK_THROWS_AS(build([](Settings& s) { s.split_rule = SplitRule::EXTRATREES; s.num_random_splits = 0; }, {}), std::invalid_argument);
}
