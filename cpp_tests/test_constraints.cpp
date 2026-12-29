// Constraints on the trees: monotone features, groups of features and penalties for new ones, against their definitions
#include "yarf_javascript.h"
#include "yarf_options.h"

#include "example.h"

#include "catch_amalgamated.hpp"

#include <functional>
#include <map>
#include <set>

using Catch::Approx;
using Catch::Matchers::ContainsSubstring;
using namespace yarf;

namespace {

typedef std::vector<std::pair<std::string, std::string>> Scripts;
typedef std::function<void(Settings&)> Change;

std::unique_ptr<ForestModel> forest_of(const TrainingData& data, const Change& set, const Scripts& scripts = {}, int num_threads = 2, int num_trees = 20) {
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
        todo.push_back(node->right);
        todo.push_back(node->left);
      }
    }
  }
}

// 4 features, on which the responses depend in waves, so that no forest is monotone by itself. Feature 1 has few values, and feature 2 has missing ones. offset: added to the responses
TrainingData wavy_data(int num_classes, bool weighted, int n = 300, double offset = 0) {
  Random rng(8);
  TrainingData data = example_data(n, 4, num_classes, 23);
  for (int i = 0; i < n; i++) {
    data.X(i, 1) = rng.rand_int(6);
    const double wave = std::sin(9 * data.X(i, 0)) + (rng.rand_int(3) == 0 ? 1 : 0) * std::cos(data.X(i, 1)) + 2 * data.X(i, 3) * std::sin(12 * data.X(i, 2)) + 0.5 * rng.rand();
    data.y[i] = num_classes == 0 ? wave + offset : 1 + (wave > 0.3 ? 1 : 0);
    if (rng.rand() < 0.2) {
      data.X(i, 2) = MISSING;
    }
    if (weighted) {
      data.weights.push_back(rng.rand() < 0.2 ? 0 : rng.rand());
    }
  }
  return data;
}

// By how much the predictions fall, at most, where they should rise in feature j (sign 1) or fall (-1), over values beyond and between those of the training data with all else equal
double worst_step(const TrainingData& data, const std::vector<int>& monotone, const std::function<std::vector<double>(const double*, int)>& predict) {
  const int num_values = 40, num_rows = 60;
  Random rng(77);
  double worst = 0;
  for (int j = 0; j < data.p; j++) {
    if (monotone[static_cast<std::size_t>(j)] == 0) {
      continue;
    }
    std::vector<double> X(static_cast<std::size_t>(num_values * num_rows * data.p));
    for (int r = 0; r < num_rows; r++) {
      const int row = rng.rand_int(data.n);
      for (int v = 0; v < num_values; v++) {
        for (int k = 0; k < data.p; k++) {
          const double low = k == 1 ? -1 : -0.1, high = k == 1 ? 7 : 1.1;
          X[static_cast<std::size_t>(k) * num_values * num_rows + r * num_values + v] = k == j ? low + (high - low) * v / (num_values - 1) : data.X(row, k);
        }
      }
    }
    const std::vector<double> y_hat = predict(X.data(), num_values * num_rows);
    for (std::size_t column = 0; column * num_values * num_rows < y_hat.size(); column++) {
      for (int r = 0; r < num_rows; r++) {
        for (int v = 1; v < num_values; v++) {
          const std::size_t at = column * num_values * num_rows + static_cast<std::size_t>(r * num_values + v);
          worst = std::max(worst, -monotone[static_cast<std::size_t>(j)] * (y_hat[at] - y_hat[at - 1]));
        }
      }
    }
  }
  return worst;
}

double worst_step(ForestModel& model, const std::vector<int>& monotone, bool of_trees = false) {
  return worst_step(model.data(), monotone, [&](const double* X, int n) {
    if (!of_trees) {
      return model.predict(X, n, 1, no_poll);
    }
    std::vector<double> all(static_cast<std::size_t>(n) * static_cast<std::size_t>(model.num_trees()));
    model.predict_all_trees(X, n, false, all.data(), 1, no_poll);
    return all;
  });
}

// of the probability of class 2
double worst_probability_step(ForestModel& model, const std::vector<int>& monotone) {
  return worst_step(model.data(), monotone, [&](const double* X, int n) {
    const std::vector<double> all = model.class_probabilities(X, n, 2, 1, no_poll);
    return std::vector<double>(all.begin() + n, all.end());
  });
}

const std::vector<int> SIGNS = {1, -1, 1, 0};
const Scripts LISTED = {{"choose_split",
                         "function chooseSplit(node, c) { let best = -1, cost = node.cost(); for (let k = 0; k < c.size(); k++) if (c.get(k).cost < cost - 1e-9) { best = k; cost = "
                         "c.get(k).cost; } return best; }"}};
const Scripts WITH_NODES = {{"cost_single_node", "function nodeCost(node) { const y = node.node_ys(), w = node.weights(); let s = 0, n = 0; for (let i = 0; i < y.length; i++) { s += w[i] * "
                                                 "y[i]; n += w[i]; } let e = 0; for (let i = 0; i < y.length; i++) e += w[i] * (y[i] - s / n) ** 2; return e; }"}};
const Scripts EVERY_VALUE = {{"split_vals", "function tryVals(node, j) { const v = new Set([-5]); for (const i of node.indices()) v.add(node.data().X[i][j]); return Array.from(v).filter(x => !isNaN(x)); }"}};

// what a node would predict: the mean of the responses, their median, or the share of class 2
double value_of(const TrainingData& data, SplitRule rule, const std::vector<int>& rows) {
  std::vector<double> ys, weights;
  double sum = 0, total = 0;
  for (int row : rows) {
    ys.push_back(data.is_a_regression ? data.y[row] : data.y[row] == 2 ? 1 : 0);
    weights.push_back(data.weights.empty() ? 1 : data.weights[row]);
    sum += weights.back() * ys.back();
    total += weights.back();
  }
  return rule == SplitRule::ABSOLUTE ? weighted_median(ys, weights) : sum / total;
}

double default_cost(const TrainingData& data, const std::vector<int>& rows, double& total) {
  std::vector<double> ys, weights;
  total = 0;
  for (int row : rows) {
    ys.push_back(data.y[row]);
    weights.push_back(data.weights.empty() ? 1 : data.weights[row]);
    total += weights.back();
  }
  return !(total > 0) ? 0 : data.is_a_regression ? weighted_sum_sq_err(ys, weights) : weighted_gini(ys, weights);
}

}  // namespace

// --- Monotone features ---

TEST_CASE("predictions are monotone in every way to search splits") {
  struct Way {
    std::string name;
    Change set;
    Scripts scripts;
    bool regression, classification;
  };
  const auto rule = [](SplitRule r) { return [r](Settings& s) { s.split_rule = r; }; };
  const std::vector<Way> ways = {
      {"usual", [](Settings&) {}, {}, true, true},
      {"extratrees", [](Settings& s) { s.split_rule = SplitRule::EXTRATREES; s.num_random_splits = 2; }, {}, true, true},
      {"poisson", rule(SplitRule::POISSON), {}, true, false},
      {"absolute", rule(SplitRule::ABSOLUTE), {}, true, false},
      {"rank", rule(SplitRule::RANK), {}, true, false},
      {"entropy", rule(SplitRule::ENTROPY), {}, false, true},
      {"leaf size", [](Settings& s) { s.min_leaf_size = 7; }, {}, true, true},
      {"best first", [](Settings& s) { s.max_leaves = 12; }, {}, true, true},
      {"depth", [](Settings& s) { s.max_depth = 4; }, {}, true, true},
      {"listed", [](Settings&) {}, LISTED, true, true},
      {"nodes", [](Settings&) {}, WITH_NODES, true, true},
      {"values", [](Settings&) {}, EVERY_VALUE, true, true},
      {"sides", [](Settings& s) { s.missing_by_quantile = true; }, {}, true, true},
  };
  for (const Way& way : ways) {
    for (int num_classes : {0, 2}) {
      for (bool weighted : {false, true}) {
        if (num_classes == 0 ? !way.regression : !way.classification) {
          continue;
        }
        INFO(way.name << ", classes: " << num_classes << ", weighted: " << weighted);
        // custom functions in JavaScript that do the work of every split take long
        const int num_trees = way.scripts.empty() ? 20 : 5;
        TrainingData data = wavy_data(num_classes, weighted, way.scripts.empty() ? 300 : 100, 5);
        if (num_classes > 0 && weighted) {
          data.class_weights = {1, 2.5};
        }
        const auto free = forest_of(data, way.set, way.scripts, 2, num_trees);
        CHECK(worst_step(*free, SIGNS) > 0.2);
        const Change set = [&](Settings& s) {
          way.set(s);
          s.monotone = SIGNS;
        };
        const auto model = forest_of(data, set, way.scripts, 2, num_trees);
        CHECK(worst_step(*model, SIGNS) <= 1e-12);
        CHECK(worst_step(*model, SIGNS, true) <= 1e-12);  // so is every tree
        if (num_classes > 0) {
          CHECK(worst_probability_step(*free, SIGNS) > 0.05);
          CHECK(worst_probability_step(*model, SIGNS) <= 1e-12);
        }
        int num_nodes = 0;
        for_nodes(*model, [&](const Node&) { num_nodes++; });
        CHECK(num_nodes > num_trees * 5);
        const auto other = forest_of(data, set, way.scripts, 1, num_trees);
        CHECK(model->predict(data.X.data(), data.n, 1, no_poll) == other->predict(data.X.data(), data.n, 1, no_poll));
      }
    }
  }
}

TEST_CASE("the best of the splits that keep a tree monotone is made") {
  for (SplitRule rule : {SplitRule::USUAL, SplitRule::ABSOLUTE}) {
    for (int num_classes : {0, 2}) {
      for (bool weighted : {false, true}) {
        for (int min_leaf_size : {1, 4}) {
          if (rule == SplitRule::ABSOLUTE && num_classes > 0) {
            continue;
          }
          INFO("absolute: " << (rule == SplitRule::ABSOLUTE) << ", classes: " << num_classes << ", weighted: " << weighted << ", leaf size: " << min_leaf_size);
          const TrainingData data = wavy_data(num_classes, weighted, 120);
          const auto model = forest_of(data, [&](Settings& s) {
            s.mtry = 4;
            s.nodesize = 10;
            s.monotone = SIGNS;
            s.split_rule = rule;
            s.min_leaf_size = min_leaf_size;
          }, {}, 2, 8);
          std::map<const Node*, std::pair<double, double>> bounds;  // what the predictions below a node may be
          const double INF = std::numeric_limits<double>::infinity();
          const auto cost = [&](const std::vector<int>& left, const std::vector<int>& right) {
            if (rule == SplitRule::ABSOLUTE) {
              double sum = 0;
              for (const std::vector<int>* rows : {&left, &right}) {
                const double median = value_of(data, rule, *rows);
                for (int row : *rows) {
                  sum += (weighted ? data.weights[row] : 1) * std::abs(data.y[row] - median);
                }
              }
              return sum;
            }
            double l, r;
            const double left_cost = default_cost(data, left, l), right_cost = default_cost(data, right, r);
            return num_classes == 0 ? left_cost + right_cost : (l * left_cost + r * right_cost) / (l + r);
          };
          int num_splits = 0, num_better = 0, num_moved = 0;
          for_nodes(*model, [&](const Node& node) {
            const std::vector<int> rows = node.indices();
            const std::pair<double, double> allowed = node.parent == nullptr ? std::make_pair(-INF, INF) : bounds.at(&node);
            const double value = value_of(data, rule, rows);
            CHECK(allowed.first <= allowed.second);
            if (node.is_leaf && num_classes == 0) {
              CHECK(node.y_pred == Approx(std::min(std::max(value, allowed.first), allowed.second)).margin(1e-12));
              num_moved += std::abs(node.y_pred - value) > 1e-9;
            } else if (node.is_leaf && std::abs(value - 0.5) > 1e-9) {
              const double within = std::min(std::max(value, allowed.first), allowed.second);
              CHECK((std::abs(within - 0.5) < 1e-9 || node.y_pred == (within > 0.5 ? 2 : 1)));
            }
            const auto is_allowed = [&](int j, bool on_missing, const std::vector<int>& left, const std::vector<int>& right) {
              const double l = value_of(data, rule, left), r = value_of(data, rule, right);
              const int sign = on_missing ? 0 : SIGNS[static_cast<std::size_t>(j)];
              return sign == 0 || (std::min(l, r) >= allowed.first && std::max(l, r) <= allowed.second && sign * (r - l) >= 0);
            };
            double found = node.cost();
            if (!node.is_leaf) {
              num_splits++;
              const std::vector<int> left = node.left->indices(), right = node.right->indices();
              found = cost(left, right);
              const double middle = (value_of(data, rule, left) + value_of(data, rule, right)) / 2;
              const int sign = node.split_on_missing ? 0 : SIGNS[static_cast<std::size_t>(node.split_attribute)];
              CHECK(sign * (value_of(data, rule, right) - value_of(data, rule, left)) >= -1e-12);
              bounds[node.left] = std::make_pair(sign < 0 ? middle : allowed.first, sign > 0 ? middle : allowed.second);
              bounds[node.right] = std::make_pair(sign > 0 ? middle : allowed.first, sign < 0 ? middle : allowed.second);
            } else if (static_cast<int>(rows.size()) < 10) {
              return;
            }
            for (int j = 0; j < 4; j++) {
              for (int at : rows) {
                for (bool missing_left : {false, true}) {
                  std::vector<int> left, right;
                  // in the middle between two neighbors with a positive weight
                  double cut = data.X(at, j), next = INF;
                  for (int row : rows) {
                    next = data.X(row, j) > cut && (!weighted || data.weights[row] > 0) ? std::min(next, data.X(row, j)) : next;
                  }
                  cut = std::isfinite(next) ? (cut + next) / 2 : cut;
                  if (weighted && !(data.weights[at] > 0)) {
                    continue;
                  }
                  // if no missing one has a weight, only the side that was drawn is tried, although the sizes of the leaves depend on it
                  if (weighted && min_leaf_size > 1 && !is_missing(cut) && std::any_of(rows.begin(), rows.end(), [&](int row) { return is_missing(data.X(row, j)); }) &&
                      std::none_of(rows.begin(), rows.end(), [&](int row) { return is_missing(data.X(row, j)) && data.weights[row] > 0; })) {
                    continue;
                  }
                  const auto weight = [&](const std::vector<int>& side) {
                    double sum = 0;
                    for (int row : side) {
                      sum += weighted ? data.weights[row] : 1;
                    }
                    return sum;
                  };
                  for (int row : rows) {
                    const double x = data.X(row, j);
                    ((is_missing(cut) ? !is_missing(x) : is_missing(x) ? missing_left : x <= cut) ? left : right).push_back(row);
                  }
                  if (static_cast<int>(std::min(left.size(), right.size())) < min_leaf_size || !(weight(left) > 0 && weight(right) > 0)) {
                    continue;
                  }
                  const double other = cost(left, right);
                  num_better += other < found - 1e-9;
                  // a cut at the largest value with the missing ones on the right is the split on whether the value is missing
                  const bool on_missing = is_missing(cut) || (!missing_left && std::none_of(right.begin(), right.end(), [&](int row) { return !is_missing(data.X(row, j)); }));
                  INFO("feature " << j << " at " << cut << ", " << other << " < " << found << ", missing on the left: " << missing_left << ", node " << node.id << ", split on " << node.split_attribute);
                  CHECK((other >= found - 1e-9 || !is_allowed(j, on_missing, left, right)));
                }
              }
            }
          });
          CHECK(num_splits > 30);
          CHECK(num_better > 100);  // the constraint costs something here
          CHECK((num_moved > 0 || num_classes > 0));
        }
      }
    }
  }
}

TEST_CASE("the same monotone trees are found however splits are searched") {
  for (bool weighted : {false, true}) {
    const TrainingData data = wavy_data(0, weighted, 600);
    const auto set = [](Settings& s) {
      s.monotone = SIGNS;
      s.nodesize = 40;
      s.min_leaf_size = 8;
    };
    const auto predictions = [&](const Scripts& scripts) { return forest_of(data, set, scripts)->predict(data.X.data(), data.n, 1, no_poll); };
    const std::vector<double> usual = predictions({}), listed = predictions(LISTED), nodes = predictions(WITH_NODES);
    for (std::size_t i = 0; i < usual.size(); i++) {
      CHECK(usual[i] == Approx(listed[i]).margin(1e-10));
      CHECK(usual[i] == Approx(nodes[i]).margin(1e-10));
    }
  }
}

TEST_CASE("trimming, shrinking and pruning by hand keep predictions monotone") {
  for (bool weighted : {false, true}) {
    const TrainingData data = wavy_data(0, weighted);
    const Change set = [](Settings& s) {
      s.monotone = SIGNS;
      s.nodesize = 1;
    };
    for (double lambda : {0.5, 5.0, 50.0, 500.0}) {
      const auto model = forest_of(data, set);
      const std::vector<double> before = model->predict(data.X.data(), data.n, 1, no_poll);
      model->change_all_leaves(0, lambda, 2);
      CHECK(before != model->predict(data.X.data(), data.n, 1, no_poll));
      CHECK(worst_step(*model, SIGNS, true) <= 1e-12);
    }
    const auto model = forest_of(data, set);
    model->change_all_leaves(0.5, 0, 2);
    CHECK(worst_step(*model, SIGNS, true) <= 1e-12);
    model->change_all_leaves(0, 10, 2);
    CHECK(worst_step(*model, SIGNS, true) <= 1e-12);
  }
  const Scripts prune = {{"prune_if", "function pruneIf(node) { return node.depth >= 3 && node.indices().length % 3 == 0; }"}};
  for (int num_classes : {0, 2}) {
    const auto model = forest_of(wavy_data(num_classes, false), [](Settings& s) { s.monotone = SIGNS; }, prune);
    const auto nodes = [&] {
      int num = 0;
      for_nodes(*model, [&](const Node&) { num++; });
      return num;
    };
    const int before = nodes();
    for (int t = 0; t < 20; t++) {
      model->prune(t);
    }
    CHECK(nodes() < before - 20);
    CHECK(worst_step(*model, SIGNS, true) <= 1e-12);
    CHECK(worst_step(*model, SIGNS) <= 1e-12);
  }
}

TEST_CASE("ties between two classes do not break the order of the votes") {
  // Large leaves whose classes are often equally many, and an even number of trees
  TrainingData data = example_data(200, 2, 2);
  Random rng(4);
  for (int i = 0; i < data.n; i++) {
    data.X(i, 0) = i % 20;
    data.X(i, 1) = rng.rand_int(3);
    data.y[i] = 1 + (rng.rand() < (i % 20 < 5 ? 0 : i % 20 < 15 ? 0.5 : 1) ? 1 : 0);
  }
  int num_ties = 0;
  for (int seed = 0; seed < 30; seed++) {
    Settings settings;
    settings.mtry = 1;
    settings.max_depth = 4;
    settings.sample_size = 40;
    settings.monotone = {1, 0};
    ForestModel model(data, settings, {}, {}, tree_seeds(seed, 6), seed);
    model.build(2);
    model.wait(no_poll);
    for_nodes(model, [&](const Node& node) {
      if (node.is_leaf) {
        const VectorXd ys = node.node_ys();
        num_ties += 2 * (ys.array() == 2).count() == ys.size();
      }
    });
    for (int x1 = 0; x1 < 3; x1++) {
      std::vector<double> X, all(20 * 6);
      for (int v = 0; v < 20; v++) {
        X.push_back(v);
      }
      X.resize(40, x1);
      const std::vector<double> y_hat = model.predict(X.data(), 20, 1, no_poll);
      model.predict_all_trees(X.data(), 20, false, all.data(), 1, no_poll);
      for (int v = 1; v < 20; v++) {
        CHECK(y_hat[static_cast<std::size_t>(v)] >= y_hat[static_cast<std::size_t>(v) - 1]);
        for (std::size_t t = 0; t < 6; t++) {
          CHECK(all[t * 20 + static_cast<std::size_t>(v)] >= all[t * 20 + static_cast<std::size_t>(v) - 1]);
        }
      }
    }
  }
  CHECK(num_ties > 20);
}

TEST_CASE("what cannot be monotone is an error") {
  const auto with = [](std::vector<int> monotone, const Change& more = [](Settings&) {}) {
    return [monotone, more](Settings& s) {
      s.monotone = monotone;
      more(s);
    };
  };
  const TrainingData data = wavy_data(0, false);
  CHECK_THROWS_AS(forest_of(data, with({1, 0})), std::invalid_argument);
  CHECK_THROWS_AS(forest_of(data, with({2, 0, 0, 0})), std::invalid_argument);
  TrainingData three = wavy_data(2, false);
  three.y[0] = 3;
  CHECK_THROWS_WITH(forest_of(three, with(SIGNS)), ContainsSubstring("two classes"));
  TrainingData grouped = data;
  grouped.levels = {{}, {"a", "b", "c", "d", "e"}, {}, {}};
  CHECK_THROWS_WITH(forest_of(grouped, with(SIGNS)), ContainsSubstring("no order"));
  CHECK(forest_of(grouped, with({1, 0, 0, 0}))->progress() == 20);
  CHECK(worst_step(*forest_of(grouped, with({1, 0, 0, 0})), {1, 0, 0, 0}) <= 1e-12);
  TrainingData unknown = data;
  unknown.y[3] = yarf::MISSING;
  CHECK_THROWS_WITH(forest_of(unknown, with(SIGNS)), ContainsSubstring("missing"));
  const Scripts leaf = {{"node_assign", "function assignYhatToNode(node) { return 1; }"}}, aggregation = {{"aggregation", "function aggregateYhatsIntoOneYhat(y) { return y[0]; }"}},
                candidates = {{"split_candidates", "function trySplits(node) { return []; }"}, {"split_direction", "function goesRight(x, split) { return true; }"}};
  for (const Scripts& scripts : {leaf, aggregation, candidates}) {
    CHECK_THROWS_WITH(forest_of(data, with(SIGNS), scripts), ContainsSubstring("monotone"));
  }
  // also later
  const auto model = forest_of(data, with(SIGNS));
  CHECK_THROWS_WITH(model->set_hooks([&](Hooks& hooks) { set_javascript_hook(hooks, {"aggregation", std::string(JAVASCRIPT_MARK) + "\n" + aggregation[0].second}, ""); }), ContainsSubstring("monotone"));
  CHECK(worst_step(*model, SIGNS) <= 1e-12);
  // boosting: trees for residuals are monotone, and so is their sum
  const Scripts residuals = {{"prepare_tree", "function prepareTree(tree, yarf) { if (tree.tree_num > 0) tree.y = Array.from(yarf.data.y, (y, i) => y - yarf.fitted(tree.tree_num - 1)[i]); }"}};
  CHECK(worst_step(*forest_of(data, with(SIGNS), residuals), SIGNS) <= 1e-12);
}

// --- Which features may be split below one another ---

namespace {

// the features that are split on the way to each node that is split, with its own
void check_paths(ForestModel& model, const std::vector<std::set<int>>& groups, int& num_with_two) {
  const auto is_below = [](const Node* node, std::set<int>& features) {
    for (; node != nullptr; node = node->parent) {
      const std::vector<int> of_node = features_of(*node);
      features.insert(of_node.begin(), of_node.end());
    }
  };
  for_nodes(model, [&](const Node& node) {
    if (node.is_leaf) {
      return;
    }
    std::set<int> features;
    is_below(&node, features);
    num_with_two += features.size() > 1;
    const bool alone = features.size() == 1;
    CHECK((alone || std::any_of(groups.begin(), groups.end(), [&](const std::set<int>& group) { return std::includes(group.begin(), group.end(), features.begin(), features.end()); })));
  });
}

}  // namespace

TEST_CASE("only features of a common group are split below one another, however splits are searched") {
  const std::vector<std::vector<int>> groups = {{0, 1}, {1, 2}};  // 1 is in two, 3 in none
  const std::vector<std::set<int>> sets = {{0, 1}, {1, 2}};
  struct Way {
    std::string name;
    Change set;
    Scripts scripts;
  };
  const Scripts oblique = {{"split_candidates", "function trySplits(node) { const s = []; for (const f of [[0, 1], [0, 2], [1, 3], [3]]) for (const v of [0.3, 0.8, 2]) s.push({features: f, values: [v]}); return s; }"},
                           {"split_direction", "function goesRight(x, split) { let s = 0; for (const j of split.features) s += isNaN(x[j]) ? 0 : x[j]; return s > split.values[0]; }"}};
  const std::vector<Way> ways = {
      {"usual", [](Settings&) {}, {}},
      {"extratrees", [](Settings& s) { s.split_rule = SplitRule::EXTRATREES; }, {}},
      {"best first", [](Settings& s) { s.max_leaves = 12; }, {}},
      {"weights of features", [](Settings& s) { s.feature_weights = {1, 5, 0, 1}; s.always_try = {2}; s.mtry = 1; }, {}},
      {"listed", [](Settings&) {}, LISTED},
      {"nodes", [](Settings&) {}, WITH_NODES},
      {"chosen features", [](Settings&) {}, {{"mtry", "function tryVars(node) { return [3, 0, 1, 2]; }"}}},
      {"custom splits", [](Settings& s) { s.mtry = 1; }, oblique},
      {"monotone", [](Settings& s) { s.monotone = {1, 0, -1, 0}; }, {}},
  };
  for (const Way& way : ways) {
    for (int num_classes : {0, 2}) {
      INFO(way.name << ", classes: " << num_classes);
      const TrainingData data = wavy_data(num_classes, num_classes > 0, way.name == "nodes" || way.name == "listed" ? 150 : 300);
      const Change set = [&](Settings& s) {
        way.set(s);
        s.interaction_groups = groups;
      };
      const auto model = forest_of(data, set, way.scripts);
      int num_with_two = 0;
      check_paths(*model, sets, num_with_two);
      CHECK(num_with_two > 50);
      std::map<int, int> at_root;
      for (int t = 0; t < 20; t++) {
        for (int j : features_of(*model->tree(t).root)) {
          at_root[j]++;
        }
      }
      CHECK((at_root.size() > 1 || way.name != "usual"));
      CHECK(model->predict(data.X.data(), data.n, 1, no_poll) == forest_of(data, set, way.scripts, 1)->predict(data.X.data(), data.n, 1, no_poll));
    }
  }
}

TEST_CASE("among the features that are allowed, all are tried, or drawn with the same or their own chances") {
  TrainingData data = example_data(400, 4, 0, 5);
  // all are in a group: the same forest as without
  // (In large nodes, where two features do not make the same split. Which one it is would be drawn.)
  const auto all = [](Settings& s) {
    s.mtry = 4;
    s.nodesize = 60;
  };
  const auto grouped = [&](std::vector<std::vector<int>> groups) {
    return [=](Settings& s) {
      s.mtry = 4;
      s.nodesize = 60;
      s.interaction_groups = groups;
    };
  };
  const auto predictions = [&](const Change& set) { return forest_of(data, set)->predict(data.X.data(), data.n, 1, no_poll); };
  CHECK(predictions(all) == predictions(grouped({{0, 1, 2, 3}})));
  CHECK(predictions(all) == predictions(grouped({{0, 1, 2, 3}, {1, 2}})));
  const TrainingData wavy = wavy_data(0, false);
  CHECK(forest_of(wavy, all)->predict(wavy.X.data(), wavy.n, 1, no_poll) != forest_of(wavy, grouped({{0, 1, 2}}))->predict(wavy.X.data(), wavy.n, 1, no_poll));
  // nobody may meet another: each tree has one feature
  const auto alone = forest_of(wavy_data(0, false), grouped({{0}}));
  for (int t = 0; t < 20; t++) {
    std::set<int> features;
    for (const std::unique_ptr<Node>& node : alone->tree(t).nodes) {
      if (!node->is_leaf) {
        features.insert(node->split_attribute);
      }
    }
    CHECK(features.size() == 1);
  }
  // Responses that have nothing to do with the features, and one that is drawn. Below a split on feature 0, one of 0, 1 and 2 is, and never 3
  Random rng(9);
  for (double& y : data.y) {
    y = rng.rand();
  }
  const auto counts_below = [&](const std::vector<double>& weights) {
    const auto model = forest_of(data, [&](Settings& s) {
      s.mtry = 1;
      s.max_depth = 3;
      s.feature_weights = weights;
      s.interaction_groups = {{0, 1, 2}};
    }, {}, 2, 6000);
    std::vector<double> counts(4, 0);
    double total = 0;
    for_nodes(*model, [&](const Node& node) {
      if (!node.is_leaf && node.parent != nullptr && node.parent->split_attribute == 0) {
        counts[static_cast<std::size_t>(node.split_attribute)]++;
        total++;
      }
    });
    REQUIRE(total > 1000);
    for (double& count : counts) {
      count /= total;
    }
    return counts;
  };
  const std::vector<double> even = counts_below({}), uneven = counts_below({1, 1, 2, 1});
  for (std::size_t j = 0; j < 3; j++) {
    CHECK(even[j] == Approx(1 / 3.0).margin(0.03));
    CHECK(uneven[j] == Approx(j == 2 ? 0.5 : 0.25).margin(0.04));
  }
  CHECK(even[3] == 0);
}

TEST_CASE("groups of features that make no sense are errors") {
  const TrainingData data = wavy_data(0, false);
  for (const std::vector<std::vector<int>>& groups : std::vector<std::vector<std::vector<int>>>{{{0, 4}}, {{-1}}, {{}}, {{1, 1}}}) {
    CHECK_THROWS_WITH(forest_of(data, [&](Settings& s) { s.interaction_groups = groups; }), ContainsSubstring("groups of features"));
  }
}

// --- Penalties for features that are not used yet ---

namespace {

// how many trees a tree knows: all before the last power of 2 up to its number (from 0)
int num_known(int t) {
  int first = t > 0 ? 1 : 0;
  while (2 * first <= t && first > 0) {
    first *= 2;
  }
  return first;
}

int num_used(ForestModel& model) {
  const std::vector<int> counts = model.attribute_counts(false);
  return static_cast<int>(std::count_if(counts.begin(), counts.end(), [](int count) { return count > 0; }));
}

// one useful feature and copies of it with noise, and features that say nothing
TrainingData redundant_data(int num_classes = 0) {
  Random rng(12);
  TrainingData data = example_data(200, 40, num_classes, 31);
  for (int i = 0; i < data.n; i++) {
    for (int j = 1; j < 20; j++) {
      data.X(i, j) = data.X(i, 0) + 0.3 * rng.rand();
    }
  }
  return data;
}

}  // namespace

TEST_CASE("the split with the largest gain is made, where those of features that are not used yet count less") {
  const std::vector<double> penalties = {0.6, 0.6, 0.3, 0.6, 0.6};
  for (int num_classes : {0, 2}) {
    for (bool weighted : {false, true}) {
      TrainingData data = wavy_data(num_classes, weighted, 120);
      data.p = 5;  // the last one is another column of the same factor as feature 1
      data.X.conservativeResize(data.n, 5);
      Random rng(3);
      for (int i = 0; i < data.n; i++) {
        data.X(i, 4) = rng.rand();
      }
      data.feature_groups = {{0}, {1, 4}, {2}, {3}};
      const std::vector<std::size_t> column = {0, 1, 2, 3, 1};
      const auto model = forest_of(data, [&](Settings& s) {
        s.mtry = 5;
        s.nodesize = 12;
        s.max_depth = 4;
        s.feature_penalties = penalties;
      }, {}, 3, 12);
      std::vector<std::vector<char>> used_in(12, std::vector<char>(4, 0));
      int num_splits = 0, num_better = 0;
      for (int t = 0; t < 12; t++) {
        std::vector<char> used(4, 0);
        for (int s = 0; s < num_known(t); s++) {
          for (std::size_t g = 0; g < 4; g++) {
            used[g] = used[g] || used_in[static_cast<std::size_t>(s)][g];
          }
        }
        std::vector<const Node*> todo(1, model->tree(t).root);
        while (!todo.empty()) {  // in the order in which the tree has grown
          const Node& node = *todo.back();
          todo.pop_back();
          const std::vector<int> rows = node.indices();
          double total;
          const double before = default_cost(data, rows, total);
          const auto gain = [&](int j, const std::vector<int>& left, const std::vector<int>& right) {
            double l, r;
            const double left_cost = default_cost(data, left, l), right_cost = default_cost(data, right, r);
            const double share = used[column[static_cast<std::size_t>(j)]] ? 1 : 1 - penalties[static_cast<std::size_t>(j)];
            return !(l > 0 && r > 0) ? 0 : share * (before - (num_classes == 0 ? left_cost + right_cost : (l * left_cost + r * right_cost) / (l + r)));
          };
          if (node.is_leaf) {
            continue;
          }
          num_splits++;
          const double found = gain(node.split_attribute, node.left->indices(), node.right->indices());
          CHECK(found > 0);
          for (int j = 0; j < 5; j++) {
            for (int at : rows) {
              for (bool missing_left : {false, true}) {
                std::vector<int> left, right;
                for (int row : rows) {
                  const double x = data.X(row, j), cut = data.X(at, j);
                  ((is_missing(cut) ? !is_missing(x) : is_missing(x) ? missing_left : x <= cut) ? left : right).push_back(row);
                }
                const double other = gain(j, left, right);
                CHECK(other <= found + 1e-9);
                num_better += !used[column[static_cast<std::size_t>(j)]] && other / (1 - penalties[static_cast<std::size_t>(j)]) > found + 1e-9;
              }
            }
          }
          used[column[static_cast<std::size_t>(node.split_attribute)]] = 1;
          used_in[static_cast<std::size_t>(t)][column[static_cast<std::size_t>(node.split_attribute)]] = 1;
          todo.push_back(node.right);
          todo.push_back(node.left);
        }
      }
      CHECK(num_splits > 40);
      CHECK(num_better > 0);  // the penalty has mattered
    }
  }
}

TEST_CASE("forests with a penalty use fewer features, and are the same on any number of threads and in any way to search splits") {
  struct Way {
    std::string name;
    Change set;
    Scripts scripts;
    bool regression, classification;
  };
  const std::vector<Way> ways = {
      {"usual", [](Settings&) {}, {}, true, true},
      {"extratrees", [](Settings& s) { s.split_rule = SplitRule::EXTRATREES; s.num_random_splits = 3; }, {}, true, true},
      {"absolute", [](Settings& s) { s.split_rule = SplitRule::ABSOLUTE; }, {}, true, false},
      {"rank", [](Settings& s) { s.split_rule = SplitRule::RANK; }, {}, true, false},
      {"entropy", [](Settings& s) { s.split_rule = SplitRule::ENTROPY; }, {}, false, true},
      {"best first", [](Settings& s) { s.max_leaves = 15; }, {}, true, true},
      {"leaf size", [](Settings& s) { s.min_leaf_size = 6; }, {}, true, true},
      {"nodes", [](Settings&) {}, WITH_NODES, true, true},
      {"monotone", [](Settings& s) { s.monotone.assign(40, 0); s.monotone[0] = s.monotone[1] = 1; }, {}, true, true},
      {"groups", [](Settings& s) { s.interaction_groups = {{0, 1, 2, 3, 4, 5}, {5, 6, 7}}; }, {}, true, true},
      {"trimmed", [](Settings& s) { s.trim_alpha = 0.5; }, {}, true, false},
  };
  for (const Way& way : ways) {
    for (int num_classes : {0, 2}) {
      for (bool weighted : {false, true}) {
        if (num_classes == 0 ? !way.regression : !way.classification) {
          continue;
        }
        INFO(way.name << ", classes: " << num_classes << ", weighted: " << weighted);
        const int num_trees = way.scripts.empty() ? 40 : 8;  // JavaScript takes long
        TrainingData data = redundant_data(num_classes);
        if (weighted) {
          Random rng(2);
          for (int i = 0; i < data.n; i++) {
            data.weights.push_back(rng.rand_int(4));
          }
        }
        const auto with = [&](double penalty) {
          return [&, penalty](Settings& s) {
            way.set(s);
            s.mtry = 13;
            s.nodesize = way.scripts.empty() ? 20 : 60;
            s.feature_penalties.assign(40, penalty);
          };
        };
        const auto usual = forest_of(data, with(0), way.scripts, 2, num_trees), some = forest_of(data, with(0.5), way.scripts, 1, num_trees), strong = forest_of(data, with(0.99), way.scripts, 1, num_trees);
        CHECK(num_used(*some) <= num_used(*usual));
        CHECK(num_used(*strong) < 0.7 * num_used(*usual));
        for (int num_threads : {2, 5}) {
          CHECK(some->predict(data.X.data(), data.n, 1, no_poll) == forest_of(data, with(0.5), way.scripts, num_threads, num_trees)->predict(data.X.data(), data.n, 1, no_poll));
        }
      }
    }
  }
  // none at all is no penalty
  const TrainingData data = redundant_data();
  CHECK(forest_of(data, [](Settings&) {})->predict(data.X.data(), data.n, 1, no_poll) ==
        forest_of(data, [](Settings& s) { s.feature_penalties.assign(40, 0); })->predict(data.X.data(), data.n, 1, no_poll));
}

TEST_CASE("the same forest with penalties, whether it is built at once, in steps, until it converges or from copied trees") {
  const TrainingData data = redundant_data();
  Settings settings;
  settings.mtry = 13;
  settings.nodesize = 20;
  settings.sample_size = data.n;
  settings.feature_penalties.assign(40, 0.5);
  const auto model_of = [&](const Settings& s, int num_trees) { return std::unique_ptr<ForestModel>(new ForestModel(data, s, {}, {}, tree_seeds(3, num_trees), 3)); };
  const auto predictions = [&](ForestModel& model) { return model.predict(data.X.data(), data.n, 1, no_poll); };
  const auto once = model_of(settings, 50), steps = model_of(settings, 50), copied = model_of(settings, 50), few = model_of(settings, 21);
  once->build(3);
  once->wait(no_poll);
  for (int num : {5, 21, 50}) {
    steps->build(3, num);
    steps->wait(no_poll);
  }
  CHECK(predictions(*steps) == predictions(*once));
  few->build(2);
  few->wait(no_poll);
  for (int t = 0; t < 21; t++) {
    copied->copy_tree(*few, t, t);
  }
  copied->build(3);
  copied->wait(no_poll);
  CHECK(predictions(*copied) == predictions(*once));
  settings.stop_at_convergence = true;
  settings.tolerance = 0.01;
  const auto a = model_of(settings, 2000), b = model_of(settings, 2000);
  a->build(1);
  a->wait(no_poll);
  b->build(5);
  b->wait(no_poll);
  CHECK(a->converged());
  CHECK(a->progress() == b->progress());
  CHECK(predictions(*a) == predictions(*b));
  // stopped while threads wait for others
  const auto stopped = model_of(settings, 2000);
  stopped->build(5);
  stopped->stop_building();
}

TEST_CASE("penalties that make no sense are errors") {
  const TrainingData data = wavy_data(0, false);
  for (const std::vector<double>& penalties : std::vector<std::vector<double>>{{0.5}, {0.5, 0.5, 0.5, 1}, {-0.1, 0, 0, 0}, {yarf::MISSING, 0, 0, 0}}) {
    CHECK_THROWS_WITH(forest_of(data, [&](Settings& s) { s.feature_penalties = penalties; }), ContainsSubstring("penalty"));
  }
  CHECK_THROWS_WITH(forest_of(data, [](Settings& s) { s.feature_penalties.assign(4, 0.5); }, LISTED), ContainsSubstring("choose_split_script"));
}
