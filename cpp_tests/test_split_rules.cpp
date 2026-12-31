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

// --- Factors whose levels are split in groups ---

namespace {

// feature 1 is a factor with 7 levels, feature 2 one with 70, of which most nodes have only some
TrainingData grouped_data(int num_classes, bool weighted, int n = 300) {
  TrainingData data = mixed_data(num_classes, weighted, n);
  Random rng(12);
  data.levels.resize(4);
  for (int j : {1, 2}) {
    const int num = j == 1 ? 7 : 70;
    std::vector<double> effects;
    for (int l = 0; l < num; l++) {
      data.levels[j].push_back("level" + std::to_string(l + 1));
      effects.push_back(rng.rand());
    }
    for (int i = 0; i < n; i++) {
      const int level = rng.rand_int(num);
      data.X(i, j) = rng.rand() < 0.1 ? MISSING : level + 1;
      if (num_classes == 0) {
        data.y[i] += 3 * effects[level] + rng.rand();
      } else if (rng.rand() < 0.5) {
        data.y[i] = 1 + std::min(num_classes - 1, static_cast<int>(effects[level] * num_classes));
      }
    }
  }
  return data;
}

double cost_of_rows(const TrainingData& data, const std::vector<int>& rows, double* weight) {
  std::vector<double> ys, ws;
  *weight = 0;
  for (int row : rows) {
    ys.push_back(data.y[row]);
    ws.push_back(data.weights.empty() ? 1 : data.weights[row]);
    *weight += ws.back();
  }
  return !(*weight > 0) ? 0 : data.is_a_regression ? weighted_sum_sq_err(ys, ws) : weighted_gini(ys, ws);
}

double combined(const TrainingData& data, const std::vector<int>& left, const std::vector<int>& right) {
  double l, r;
  const double left_cost = cost_of_rows(data, left, &l), right_cost = cost_of_rows(data, right, &r);
  if (!(l > 0 && r > 0)) {
    return std::numeric_limits<double>::infinity();
  }
  return data.is_a_regression ? left_cost + right_cost : (l * left_cost + r * right_cost) / (l + r);
}

}  // namespace

TEST_CASE("the best of all groups of levels is found at the root for a regression and two classes, and nearly always for more") {
  for (int num_classes : {0, 2, 4}) {
    for (bool weighted : {false, true}) {
      const TrainingData data = grouped_data(num_classes, weighted);
      for (const Scripts& way : num_classes == 0 ? std::vector<Scripts>{{}, LISTED, WITH_NODES} : std::vector<Scripts>{{}, LISTED}) {
        const auto model = forest_of(data, [](Settings& s) { s.mtry = 1; s.always_try = {1}; s.feature_weights = {0, 1, 0, 0}; s.max_depth = 2; }, way, 2, 25);
        int num_splits = 0, num_best = 0;
        for (int t = 0; t < model->num_trees(); t++) {
          const Node& node = *model->tree(t).root;
          if (node.is_leaf || node.split_on_missing) {
            continue;
          }
          REQUIRE_FALSE(node.left_levels.empty());
          CHECK(is_missing(node.split_value));
          const std::vector<int> rows = node.indices();
          double best = std::numeric_limits<double>::infinity();
          for (int group = 0; group < 1 << 7; group++) {
            for (bool missing_left : {false, true}) {
              std::vector<int> left, right;
              for (int row : rows) {
                const double x = data.X(row, 1);
                ((is_missing(x) ? missing_left : ((group >> (static_cast<int>(x) - 1)) & 1) != 0) ? left : right).push_back(row);
              }
              best = std::min(best, combined(data, left, right));
            }
          }
          const double found = combined(data, node.left->indices(), node.right->indices());
          num_splits++;
          num_best += found <= best * (1 + 1e-9);
          CHECK(found <= best * 1.05);
        }
        CHECK(num_splits > 10);
        CHECK(num_best >= (num_classes <= 2 ? 1.0 : 0.8) * num_splits);
      }
    }
  }
}

TEST_CASE("in every node the levels are split in the order of the tree, at the best place, and all levels follow the rule") {
  for (int num_classes : {0, 2, 3}) {
    for (SplitRule rule : {SplitRule::USUAL, SplitRule::EXTRATREES}) {
      const TrainingData data = grouped_data(num_classes, false);
      const auto model = forest_of(data, [&](Settings& s) { s.split_rule = rule; });
      int num_absent = 0, num_splits = 0;
      for (int t = 0; t < model->num_trees(); t++) {
        // for each grouped feature the orders of the levels in the sample: by the mean response, or by the share of each class
        const std::vector<int>& sample = model->tree(t).bootstrap_indices;
        std::map<int, std::vector<std::vector<int>>> orders;
        std::map<int, std::vector<char>> in_sample;
        for (int j : {1, 2}) {
          const std::size_t num_levels = data.levels[j].size();
          for (int k = num_classes == 0 ? 0 : num_classes == 2 ? 2 : 1; k <= num_classes; k++) {  // of two classes, the last one
            std::vector<double> sums(num_levels + 1, 0), sizes(num_levels + 1, 0);
            for (int row : sample) {
              if (!is_missing(data.X(row, j))) {
                const std::size_t l = static_cast<std::size_t>(data.X(row, j));
                sizes[l]++;
                sums[l] += num_classes == 0 ? data.y[row] : data.y[row] == k;
              }
            }
            std::vector<int> order;
            in_sample[j].assign(num_levels + 1, 0);
            for (std::size_t l = 1; l <= num_levels; l++) {
              if (sizes[l] > 0) {
                order.push_back(static_cast<int>(l));
                in_sample[j][l] = 1;
              }
            }
            std::sort(order.begin(), order.end(), [&](int a, int b) { return std::make_pair(sums[a] / sizes[a], a) < std::make_pair(sums[b] / sizes[b], b); });
            orders[j].push_back(order);
          }
        }
        std::vector<const Node*> todo(1, model->tree(t).root);
        while (!todo.empty()) {
          const Node& node = *todo.back();
          todo.pop_back();
          if (node.is_leaf) {
            continue;
          }
          todo.push_back(node.left);
          todo.push_back(node.right);
          const int j = node.split_attribute;
          CHECK(node.left_levels.empty() == (!data.is_grouped(j) || node.split_on_missing));
          for (const Node* daughter : {node.left, node.right}) {
            for (int row : daughter->indices()) {
              CHECK(goes_right(node, data.X(row, j)) == (daughter == node.right));
            }
          }
          if (node.left_levels.empty()) {
            continue;
          }
          num_splits++;
          // some order has all of the left levels first
          CHECK(std::any_of(orders[j].begin(), orders[j].end(), [&](const std::vector<int>& order) {
            return std::is_partitioned(order.begin(), order.end(), [&](int l) { return node.left_levels.has(l); });
          }));
          for (std::size_t l = 0; l <= data.levels[j].size(); l++) {
            if (!in_sample[j][l]) {
              num_absent++;
              CHECK(node.left_levels.has(static_cast<double>(l)) == (node.left->nodeSize() >= node.right->nodeSize()));
            }
          }
          CHECK(node.left_levels.has(1000) == node.left_levels.has(0));
          if (rule == SplitRule::USUAL) {
            const std::vector<int> rows = node.indices();
            double best = std::numeric_limits<double>::infinity();
            for (std::size_t k = 0; k < orders[j].size(); k++) {
              const std::vector<int>& order = orders[j][k];
              if (num_classes > 2 && std::none_of(rows.begin(), rows.end(), [&](int row) { return data.y[row] == static_cast<double>(k + 1); })) {
                continue;  // only the classes of the node have orders
              }
              for (std::size_t num = 1; num < order.size(); num++) {
                for (bool missing_left : {false, true}) {
                  std::vector<int> left, right;
                  for (int row : rows) {
                    const double x = data.X(row, j);
                    ((is_missing(x) ? missing_left : std::find(order.begin(), order.begin() + num, static_cast<int>(x)) != order.begin() + num) ? left : right).push_back(row);
                  }
                  best = std::min(best, combined(data, left, right));
                }
              }
            }
            CHECK(combined(data, node.left->indices(), node.right->indices()) <= best * (1 + 1e-9) + 1e-12);
          }
        }
      }
      CHECK(num_splits > 50);
      CHECK(num_absent > 500);
      // all ways to a leaf, and a saved forest
      const std::vector<double> y_hat = predictions(*model);
      CHECK(y_hat == predictions(*forest_of(data, [&](Settings& s) { s.split_rule = rule; }, {}, 4)));
      std::vector<int> ids(static_cast<std::size_t>(data.n) * 20);
      model->predict_node_ids(data.X.data(), data.n, false, ids.data(), 1, no_poll);
      for (int t = 0; t < 20; t++) {
        for (int i = 0; i < data.n; i++) {
          const Node* node = model->tree(t).root;
          while (!node->is_leaf) {
            node = next_node(*node, data.X.row(i).eval().data(), data.p, Hooks());
          }
          CHECK(node->id == ids[static_cast<std::size_t>(t) * data.n + i]);
        }
      }
      for (bool with_nodes : {true, false}) {  // tree() above has made the Node objects again
        const auto other = forest_of(data, [&](Settings& s) { s.split_rule = rule; });
        const std::vector<unsigned char> bytes = (with_nodes ? model : other)->serialize();
        ForestModel loaded(data, model->settings(), {}, {}, tree_seeds(3, 20), 3);
        loaded.deserialize(bytes.data(), bytes.size());
        CHECK(predictions(loaded) == y_hat);
        CHECK(loaded.tree(3).nodes.size() == model->tree(3).nodes.size());
        TrainingData plain = data;
        plain.levels.clear();
        ForestModel other_data(plain, model->settings(), {}, {}, tree_seeds(3, 20), 3);
        CHECK_THROWS_WITH(other_data.deserialize(bytes.data(), bytes.size()), ContainsSubstring("levels"));
      }
    }
  }
}

TEST_CASE("groups of levels need levels, and no split values of one's own") {
  TrainingData data = grouped_data(0, false);
  CHECK_THROWS_WITH(forest_of(data, [](Settings&) {}, {{"split_vals", "function tryVals(node, j) { return [0.5]; }"}}), ContainsSubstring("split in groups"));
  data.X(3, 1) = 8;
  CHECK_THROWS_WITH(forest_of(data, [](Settings&) {}), ContainsSubstring("none of its levels"));
}

// --- Other costs of a regression ---

namespace {

// The cost of a group of rows by its definition. With ranks, those among `node`.
double cost_by_definition(const TrainingData& data, SplitRule rule, const std::vector<int>& rows, const std::vector<int>& node) {
  const auto weight = [&](int row) { return data.weights.empty() ? 1.0 : data.weights[row]; };
  double total = 0, sum = 0;
  for (int row : rows) {
    total += weight(row);
    sum += weight(row) * data.y[row];
  }
  if (!(total > 0)) {
    return 0;
  }
  double cost = 0;
  if (rule == SplitRule::POISSON) {
    const double mean = sum / total;
    for (int row : rows) {
      const double y = data.y[row];
      cost += weight(row) * 2 * ((y > 0 ? y * std::log(y / mean) : 0) - (y - mean));
    }
  } else if (rule == SplitRule::ABSOLUTE) {
    cost = std::numeric_limits<double>::infinity();
    for (int center : rows) {  // some response is a median
      double with_this = 0;
      for (int row : rows) {
        with_this += weight(row) * std::abs(data.y[row] - data.y[center]);
      }
      cost = std::min(cost, with_this);
    }
  } else {
    double all = 0;
    for (int row : node) {
      all += weight(row);
    }
    const auto rank = [&](int row) {
      double below = 0;
      for (int other : node) {
        below += weight(other) * (data.y[other] < data.y[row] ? 1 : data.y[other] == data.y[row] ? 0.5 : 0);
      }
      return below / all;
    };
    double mean = 0;
    std::vector<double> ranks;
    for (int row : rows) {
      ranks.push_back(rank(row));
      mean += weight(row) * ranks.back() / total;
    }
    for (std::size_t i = 0; i < rows.size(); i++) {
      cost += weight(rows[i]) * (ranks[i] - mean) * (ranks[i] - mean);
    }
  }
  return cost;
}

const Scripts EVERY_SPLIT = {{"split_vals", "function tryVals(node, j) { const v = new Set(); for (const i of node.indices()) v.add(node.data().X[i][j]); return Array.from(v).filter(x => !isNaN(x)); }"}};

}  // namespace

TEST_CASE("deviances, absolute errors and ranks: the best of all splits is made, and leaves predict means or medians") {
  for (SplitRule rule : {SplitRule::POISSON, SplitRule::ABSOLUTE, SplitRule::RANK}) {
    for (bool weighted : {false, true}) {
      for (bool grouped : {false, true}) {
        TrainingData data = mixed_data(0, weighted, 120);
        if (grouped) {
          data.levels = {{}, {"a", "b", "c", "d", "e"}, {}, {}};
          for (int i = 0; i < data.n; i++) {
            data.X(i, 1) = data.X(i, 1) + 1;
          }
        }
        const auto set = [&](Settings& s) {
          s.split_rule = rule;
          s.mtry = 4;
          s.nodesize = 10;
        };
        const auto model = forest_of(data, set, {}, 2, 6);
        CHECK(predictions(*model) == predictions(*forest_of(data, set, {}, 1, 6)));
        int num_splits = 0;
        for_nodes(*model, [&](const Node& node) {
          const std::vector<int> rows = node.indices();
          CHECK(node.cost() == Approx(cost_by_definition(data, rule, rows, rows)).margin(1e-9));
          if (node.is_leaf) {
            const VectorXd ys = node.node_ys(), w = node.weights();
            const std::vector<double> y(ys.data(), ys.data() + ys.size()), weights(w.data(), w.data() + w.size());
            CHECK(node.y_pred == Approx(rule == SplitRule::ABSOLUTE ? weighted_median(y, weights) : weighted_mean(y, weights)));
            return;
          }
          num_splits++;
          const auto cost_of = [&](const std::vector<int>& left, const std::vector<int>& right) {
            double l = 0, r = 0;
            for (int row : left) {
              l += weighted ? data.weights[row] : 1;
            }
            for (int row : right) {
              r += weighted ? data.weights[row] : 1;
            }
            return l > 0 && r > 0 ? cost_by_definition(data, rule, left, rows) + cost_by_definition(data, rule, right, rows) : std::numeric_limits<double>::infinity();
          };
          const double found = cost_of(node.left->indices(), node.right->indices());
          CHECK(found < node.cost());
          for (int j = 0; j < 4; j++) {
            if (data.is_grouped(j)) {
              continue;
            }
            for (int at : rows) {
              for (bool missing_left : {false, true}) {
                std::vector<int> left, right;
                for (int row : rows) {
                  const double x = data.X(row, j), cut = data.X(at, j);
                  ((is_missing(cut) ? !is_missing(x) : is_missing(x) ? missing_left : x <= cut) ? left : right).push_back(row);
                }
                CHECK(cost_of(left, right) >= found - 1e-9);
              }
            }
          }
        });
        CHECK(num_splits > 15);
        // with split values of one's own that include all: the same costs
        if (!grouped && !weighted) {
          const auto listed = forest_of(data, [&](Settings& s) { set(s); s.max_depth = 2; }, EVERY_SPLIT, 2, 6), usual = forest_of(data, [&](Settings& s) { set(s); s.max_depth = 2; }, {}, 2, 6);
          for (int t = 0; t < 6; t++) {
            const auto cost = [&](ForestModel& m) {
              const Node& root = *m.tree(t).root;
              return cost_by_definition(data, rule, root.left->indices(), root.indices()) + cost_by_definition(data, rule, root.right->indices(), root.indices());
            };
            CHECK(cost(*listed) == Approx(cost(*usual)));
          }
        }
        // saved forests, best-first growth, custom choices
        const auto small = forest_of(data, [&](Settings& s) { set(s); s.max_leaves = 5; });
        for (int t = 0; t < 20; t++) {
          CHECK(small->shape_of(t).num_leaves <= 5);
        }
        CHECK(small->progress() == 20);
        CHECK(forest_of(data, set, LISTED)->progress() == 20);
      }
    }
  }
}

// --- Entropy ---

namespace {

// the mean over the rows of -log(share of its class)
double entropy_by_definition(const TrainingData& data, const std::vector<int>& rows, double& total) {
  std::map<double, double> of_class;
  total = 0;
  for (int row : rows) {
    const double weight = data.weights.empty() ? 1 : data.weights[row];
    of_class[data.y[row]] += weight;
    total += weight;
  }
  double sum = 0;
  for (const auto& entry : of_class) {
    sum -= entry.second > 0 ? entry.second / total * std::log(entry.second / total) : 0;
  }
  return sum;
}

}  // namespace

TEST_CASE("entropy: the split with the largest information gain is made") {
  for (int num_classes : {2, 4}) {
    for (bool weighted : {false, true}) {
      const TrainingData data = mixed_data(num_classes, weighted, 150);
      const auto set = [&](Settings& s) {
        s.split_rule = SplitRule::ENTROPY;
        s.mtry = 4;
        s.nodesize = 8;
      };
      const auto model = forest_of(data, set, {}, 2, 6);
      CHECK(predictions(*model) == predictions(*forest_of(data, set, {}, 1, 6)));
      int num_splits = 0, num_as_gini = 0;
      for_nodes(*model, [&](const Node& node) {
        const std::vector<int> rows = node.indices();
        double total;
        CHECK(node.cost() == Approx(entropy_by_definition(data, rows, total)).margin(1e-12));
        if (node.is_leaf) {
          return;
        }
        num_splits++;
        const auto cost_of = [&](const std::vector<int>& left, const std::vector<int>& right) {
          double l, r;
          const double left_cost = entropy_by_definition(data, left, l), right_cost = entropy_by_definition(data, right, r);
          return l > 0 && r > 0 ? (l * left_cost + r * right_cost) / (l + r) : std::numeric_limits<double>::infinity();
        };
        const double found = cost_of(node.left->indices(), node.right->indices());
        CHECK(found < node.cost());
        for (int j = 0; j < 4; j++) {
          for (int at : rows) {
            for (bool missing_left : {false, true}) {
              std::vector<int> left, right;
              for (int row : rows) {
                const double x = data.X(row, j), cut = data.X(at, j);
                ((is_missing(cut) ? !is_missing(x) : is_missing(x) ? missing_left : x <= cut) ? left : right).push_back(row);
              }
              CHECK(cost_of(left, right) >= found - 1e-12);
            }
          }
        }
      });
      CHECK(num_splits > 15);
      const auto gini = forest_of(data, [&](Settings& s) { set(s); s.split_rule = SplitRule::USUAL; }, {}, 2, 6);
      for (int t = 0; t < 6; t++) {
        num_as_gini += gini->tree(t).nodes.size() == model->tree(t).nodes.size();
      }
      CHECK(num_as_gini < 6);  // it is another rule
      CHECK(forest_of(data, set, LISTED)->progress() == 20);
    }
  }
}

TEST_CASE("a pure node has the entropy 0, and entropy is for classifications without costs of one's own") {
  TrainingData data = mixed_data(3, true);
  const auto set = [](Settings& s) { s.split_rule = SplitRule::ENTROPY; };
  data.class_weights = {1, 5, 0.3};
  const auto model = forest_of(data, [&](Settings& s) { set(s); s.nodesize = 1; });
  int num_pure = 0;
  for_nodes(*model, [&](const Node& node) { num_pure += node.is_leaf && node.cost() == 0; });
  CHECK(num_pure > 100);
  CHECK_THROWS_WITH(forest_of(mixed_data(0, false), set), ContainsSubstring("classification"));
  CHECK_THROWS_WITH(forest_of(mixed_data(3, false), set, WITH_NODES), ContainsSubstring("custom function"));
  TrainingData unknown = mixed_data(3, false);
  std::fill(unknown.y.begin(), unknown.y.begin() + unknown.n / 2, yarf::MISSING);
  CHECK_THROWS_WITH(forest_of(unknown, set), ContainsSubstring("needs all responses"));
}

TEST_CASE("splits by ranks are the same for any increasing function of the responses") {
  TrainingData data = mixed_data(0, true), other = data;
  for (double& y : other.y) {
    y = y * y * y / 7 - 3;
  }
  const auto set = [](Settings& s) { s.split_rule = SplitRule::RANK; };
  const auto a = forest_of(data, set), b = forest_of(other, set);
  std::vector<int> ids(static_cast<std::size_t>(data.n) * 20), other_ids(ids.size());
  a->predict_node_ids(data.X.data(), data.n, false, ids.data(), 1, no_poll);
  b->predict_node_ids(data.X.data(), data.n, false, other_ids.data(), 1, no_poll);
  CHECK(ids == other_ids);
}

TEST_CASE("medians with weights") {
  CHECK(weighted_median({3, 1, 2}, {}) == 2);
  CHECK(weighted_median({4, 1, 2, 3}, {}) == 2.5);
  CHECK(weighted_median({4, 1, 2, 3}, {1, 1, 1, 1}) == 2.5);
  CHECK(weighted_median({4, 1, 2, 3}, {0, 1, 1, 1}) == 2);
  CHECK(weighted_median({1, 2, 3}, {5, 1, 1}) == 1);
  CHECK(weighted_median({1, 2}, {0, 3}) == 2);
  CHECK(is_missing(weighted_median({}, {})));
}

TEST_CASE("costs of a regression do not fit classes, negative counts and custom costs, and leaves that predict medians cannot be shrunk") {
  const TrainingData data = mixed_data(0, false);
  for (SplitRule rule : {SplitRule::POISSON, SplitRule::ABSOLUTE, SplitRule::RANK}) {
    const auto set = [rule](Settings& s) { s.split_rule = rule; };
    CHECK_THROWS_WITH(forest_of(mixed_data(3, false), set), ContainsSubstring("regression"));
    CHECK_THROWS_WITH(forest_of(data, set, WITH_NODES), ContainsSubstring("custom function"));
    const auto model = forest_of(data, set);
    if (rule == SplitRule::ABSOLUTE) {
      CHECK_THROWS_WITH(model->change_all_leaves(0, 5, 1), ContainsSubstring("medians"));
    } else {
      model->change_all_leaves(0, 5, 1);
      model->change_all_leaves(0, 0, 1);
    }
    CHECK_THROWS_AS(model->change_all_leaves(1, 0, 1), std::invalid_argument);
  }
  TrainingData negative = data;
  negative.y[7] = -1;
  CHECK_THROWS_WITH(forest_of(negative, [](Settings& s) { s.split_rule = SplitRule::POISSON; }), ContainsSubstring("negative"));
  TrainingData unknown = data;
  std::fill(unknown.y.begin(), unknown.y.begin() + unknown.n / 2, yarf::MISSING);
  for (SplitRule rule : {SplitRule::POISSON, SplitRule::ABSOLUTE, SplitRule::RANK}) {
    CHECK_THROWS_WITH(forest_of(unknown, [rule](Settings& s) { s.split_rule = rule; }), ContainsSubstring("needs all responses"));
  }
  const Scripts residuals = {{"prepare_tree", "function prepareTree(tree, yarf) { tree.y = Array.from(yarf.data.y, y => y - 3); }"}};
  CHECK_THROWS_WITH(forest_of(data, [](Settings& s) { s.split_rule = SplitRule::POISSON; }, residuals), ContainsSubstring("negative"));
}

TEST_CASE("split rules that do not fit the data or the custom functions are errors") {
  const TrainingData data = mixed_data(0, false);
  const auto build = [&](const std::function<void(Settings&)>& set, const Scripts& scripts) { forest_of(data, set, scripts); };
  CHECK_THROWS_WITH(build([](Settings& s) { s.split_rule = SplitRule::EXTRATREES; }, {{"split_vals", "function tryVals(node, j) { return [0.5]; }"}}), ContainsSubstring("split_vals_script"));
  CHECK_THROWS_AS(build([](Settings& s) { s.split_rule = SplitRule::EXTRATREES; s.num_random_splits = 0; }, {}), std::invalid_argument);
}

TEST_CASE("extremely randomized trees have all they need if weights, other indices and the quantile rule for missing values come together") {
  TrainingData data = example_data(100, 5);
  for (int i = 0; i < 100; i++) {
    data.weights.push_back(1 + i % 3);
  }
  for (int i = 0; i < 20; i++) {
    data.X(i, 0) = MISSING;
  }
  Settings settings;
  settings.split_rule = SplitRule::EXTRATREES;
  settings.nodesize = 5;
  settings.sample_size = 80;
  settings.missing_by_quantile = true;
  const std::vector<std::vector<int>> others(10, std::vector<int>{1, 2, 3, 30, 31});
  std::vector<std::vector<double>> found;
  for (int threads : {1, 3}) {
    ForestModel model(data, settings, {}, others, tree_seeds(3, 10), 3);
    model.build(threads);
    model.wait(no_poll);
    CHECK(model.progress() == 10);
    found.push_back(model.predict(model.data().X.data(), 100, 1, no_poll));
  }
  CHECK(found[0] == found[1]);
}
