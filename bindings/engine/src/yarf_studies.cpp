// Permutation tests, ROC curves and interactions: see yarf_studies.h
#include "yarf_forest.h"

#include "yarf_importance.h"
#include "yarf_math.h"
#include "yarf_oob.h"
#include "yarf_options.h"
#include "yarf_studies.h"

#include <cstdint>
#include <limits>
#include <map>
#include <numeric>
#include <set>

namespace yarf {

PermutationTest permutation_test(ForestModel& model, int num_classes, bool custom_cost, const std::vector<int>& features,
                                 int num_permutations, std::int64_t seed, int num_threads,
                                 const std::function<void(int)>& on_step, const Poll& poll) {
  const TrainingData& data = model.data();
  for (int j : features) {
    if (j < 0 || j >= data.p) {
      throw std::out_of_range("permutation_test: there is no feature " + std::to_string(j + 1));
    }
  }
  const OobSummary summary = oob_summary(model, num_classes, nullptr, custom_cost, num_threads, poll);
  const bool larger_is_better = larger_error_is_better(summary);
  PermutationTest result;
  result.observed = oob_error(summary);
  int num_as_good = 0;
  bool any_missing = is_missing(result.observed);
  // The refits have the samples and the seeds of the model, so that the error is the same function of the data in all of them. Only
  // then is the test exact: with other seeds, a model with lucky ones would look better than the permuted fits.
  const std::vector<std::int64_t> seeds = tree_seeds(seed ^ 0x5045524D55544553LL, num_permutations);  // "PERMUTES": not those of the trees
  for (int b = 0; b < num_permutations; b++) {
    std::vector<int> permutation(data.n);
    std::iota(permutation.begin(), permutation.end(), 0);
    sampling_rng(seeds[b]).shuffle(permutation);
    Refit change;
    if (features.empty()) {
      for (int row : permutation) {
        change.y.push_back(data.y[row]);
      }
    } else {
      change.X.assign(data.X.data(), data.X.data() + data.X.size());
      for (int j : features) {
        for (int i = 0; i < data.n; i++) {
          change.X[static_cast<std::size_t>(j) * data.n + i] = data.X(permutation[i], j);
        }
      }
    }
    const std::unique_ptr<ForestModel> refit = model.refit(change, num_threads, poll);
    const double error = oob_error(oob_summary(*refit, num_classes, nullptr, custom_cost, num_threads, poll));
    result.permuted.push_back(error);
    // Equal errors count: permuting what does not matter gives the same forest, which is no evidence for the model
    num_as_good += (larger_is_better ? error >= result.observed : error <= result.observed) ? 1 : 0;
    any_missing = any_missing || is_missing(error);
    on_step(b);
  }
  if (!any_missing) {
    result.p_value = (1.0 + num_as_good) / (1.0 + num_permutations);
  }
  return result;
}

namespace {

// the squared errors out of bag of forests that are put together from trees
class OobOfTrees {
 public:
  explicit OobOfTrees(const TrainingData& data) : data_(data), K_(1) {
    for (int i = 0; !data.is_a_regression && i < data.n; i++) {
      K_ = is_missing(data.y[i]) ? K_ : std::max(K_, static_cast<int>(data.y[i]));
    }
  }
  // The responses are those of this forest
  void add(ForestModel& model, int num_threads, const Poll& poll) {
    const std::size_t n = static_cast<std::size_t>(data_.n), first = trees_.size();
    const int num_trees = model.num_trees();
    std::vector<int> leaves(data_.is_a_regression ? 0 : n * num_trees);
    std::vector<double> numbers(data_.is_a_regression ? n * num_trees : 0);
    if (data_.is_a_regression) {
      model.predict_all_trees(model.data().X.data(), data_.n, true, numbers.data(), num_threads, poll);
    } else {
      model.predict_node_ids(model.data().X.data(), data_.n, true, leaves.data(), num_threads, poll);
    }
    trees_.resize(first + num_trees);
    ForestModel::parallel_for(num_trees, num_threads, poll, [&](int t) {
      Predictions& tree = trees_[first + t];
      const std::vector<double> shares = data_.is_a_regression ? std::vector<double>() : model.class_shares(t, K_);
      for (int i = 0; i < data_.n; i++) {
        const std::size_t at = n * t + i;
        if (is_missing(model.data().y[i]) || (data_.is_a_regression ? is_missing(numbers[at]) : leaves[at] < 0)) {
          continue;
        }
        tree.rows.push_back(i);
        for (int k = 0; k < K_; k++) {  // errors, as y can be another one in the other forest
          tree.errors.push_back(data_.is_a_regression ? numbers[at] - model.data().y[i] : shares[static_cast<std::size_t>(leaves[at]) * K_ + k] - (model.data().y[i] == k + 1 ? 1 : 0));
        }
      }
    });
  }
  double error(const std::vector<int>& trees) const {
    std::vector<double> sums(static_cast<std::size_t>(data_.n) * K_);
    std::vector<int> counts(data_.n);
    for (int t : trees) {
      const Predictions& tree = trees_[t];
      for (std::size_t i = 0; i < tree.rows.size(); i++) {
        counts[tree.rows[i]]++;
        for (int k = 0; k < K_; k++) {
          sums[static_cast<std::size_t>(tree.rows[i]) * K_ + k] += tree.errors[i * K_ + k];
        }
      }
    }
    Sum result, weights;
    for (int i = 0; i < data_.n; i++) {
      const double weight = data_.weights.empty() ? 1 : data_.weights[i];
      if (counts[i] > 0) {
        weights.add(weight);
        for (int k = 0; k < K_; k++) {
          const double mean = sums[static_cast<std::size_t>(i) * K_ + k] / counts[i];
          result.add(weight * mean * mean);
        }
      }
    }
    return weights.value() > 0 ? result.value() / weights.value() : MISSING;
  }

 private:
  struct Predictions {
    std::vector<int> rows;
    std::vector<double> errors;  // K for each
  };
  const TrainingData& data_;
  int K_;
  std::vector<Predictions> trees_;
};

}  // namespace

PermutationTest tree_exchange_test(ForestModel& model, const std::vector<int>& features, const ExchangeOptions& options, int num_threads, const Poll& poll) {
  const TrainingData& data = model.data();
  for (int j : features) {
    if (j < 0 || j >= data.p) {
      throw std::out_of_range("tree_exchange_test: there is no feature " + std::to_string(j + 1));
    }
  }
  const Hooks hooks = model.current_hooks();
  if (hooks.aggregation != nullptr || hooks.leaf_predict != nullptr || hooks.node_assign != nullptr) {
    throw std::invalid_argument("exchanging trees is for forests that predict the mean of their trees, and trees the mean of a leaf. So it does not work with an aggregation_script, a leaf_predict_script or a node_assign_script.");
  }
  const int B = options.num_trees;
  if (options.num_exchanges < 1 || B < 2) {
    throw std::invalid_argument("tree_exchange_test: there must be an exchange, and at least two trees");
  }
  const int size = options.sample_size > 0 ? options.sample_size : std::max(1, static_cast<int>(exp_of(0.6 * log_of(static_cast<double>(data.n)))));
  const std::vector<std::int64_t> seeds = tree_seeds(options.seed ^ 0x45584348414E4745LL, 4);  // "EXCHANGE"
  std::vector<int> permutation(data.n);
  std::iota(permutation.begin(), permutation.end(), 0);
  sampling_rng(seeds[0]).shuffle(permutation);
  std::vector<double> X, y;
  if (features.empty()) {
    for (int row : permutation) {
      y.push_back(data.y[row]);
    }
  } else {
    X.assign(data.X.data(), data.X.data() + data.X.size());
    for (int j : features) {
      for (int i = 0; i < data.n; i++) {
        X[static_cast<std::size_t>(j) * data.n + i] = data.X(permutation[i], j);
      }
    }
  }
  OobOfTrees trees(data);
  for (const bool permuted : {false, true}) {
    const std::unique_ptr<ForestModel> forest =
        model.prepare_with_small_samples(permuted ? X : std::vector<double>(), permuted ? y : std::vector<double>(), size, B, seeds[permuted ? 2 : 1]);
    forest->build(num_threads);
    forest->wait(poll);
    trees.add(*forest, num_threads, poll);
  }
  const auto difference = [&](const std::vector<int>& order) {  // the first half is one forest
    return trees.error(std::vector<int>(order.begin() + B, order.end())) - trees.error(std::vector<int>(order.begin(), order.begin() + B));
  };
  std::vector<int> as_built(2 * static_cast<std::size_t>(B));
  std::iota(as_built.begin(), as_built.end(), 0);
  PermutationTest result;
  result.observed = difference(as_built);
  result.permuted.resize(options.num_exchanges);
  const std::vector<std::int64_t> of_exchanges = tree_seeds(seeds[3], options.num_exchanges);
  ForestModel::parallel_for(options.num_exchanges, num_threads, poll, [&](int b) {
    std::vector<int> order = as_built;
    sampling_rng(of_exchanges[b]).shuffle(order);
    std::sort(order.begin(), order.begin() + B);  // the same trees give the same sums
    std::sort(order.begin() + B, order.end());
    result.permuted[b] = difference(order);
  });
  int num_as_large = 0;
  bool any_missing = is_missing(result.observed);
  for (double other : result.permuted) {
    num_as_large += other >= result.observed ? 1 : 0;
    any_missing = any_missing || is_missing(other);
  }
  if (!any_missing) {
    result.p_value = (1.0 + num_as_large) / (1.0 + options.num_exchanges);
  }
  return result;
}

NegativeImportances negative_importances_test(ForestModel& model, const std::vector<std::vector<int>>& groups, std::int64_t seed, int num_threads, const Poll& poll) {
  const std::vector<int>& clusters = model.settings().clusters;
  const std::vector<std::int64_t> seeds = tree_seeds(seed ^ 0x4E45474154495645LL, 3);  // "NEGATIVE"
  const std::vector<int> order = validation_order(model.n(), seeds[0], clusters);
  const int first = validation_size(order, clusters, model.n() / 2);
  if (first < 2 || model.n() - first < 2) {
    throw std::invalid_argument("negative_importances_test: there are too few observations, or clusters, for two halves");
  }
  std::vector<std::vector<int>> halves = {std::vector<int>(order.begin(), order.begin() + first), std::vector<int>(order.begin() + first, order.end())};
  ImportanceOptions options;
  options.type = ImportanceType::IMPURITY_OOB;
  options.groups = groups;
  NegativeImportances result;
  for (std::size_t half = 0; half < 2; half++) {
    std::sort(halves[half].begin(), halves[half].end());
    const std::unique_ptr<ForestModel> forest = model.prepare_with_part(halves[half], model.progress(), seeds[1 + half]);
    forest->build(num_threads);
    forest->wait(poll);
    const Importance of_half = importance(*forest, options, num_threads, poll);
    result.importance.resize(of_half.groups.size(), 0);
    for (const Importance::Group& group : of_half.groups) {
      result.importance[group.number] += group.value / 2;
    }
  }
  std::vector<double> chance;
  for (double value : result.importance) {
    if (value <= 0) {
      chance.push_back(value);
    }
    if (value < 0) {
      chance.push_back(-value);
      result.num_negative++;
    }
  }
  if (result.num_negative == 0) {
    throw std::invalid_argument("no importance is negative, so nothing shows how the importance of a feature that tells nothing is distributed");
  }
  std::sort(chance.begin(), chance.end());
  for (double value : result.importance) {
    const auto as_large = chance.end() - std::lower_bound(chance.begin(), chance.end(), value);
    result.p_values.push_back((1 + static_cast<double>(as_large)) / (1 + static_cast<double>(chance.size())));
  }
  return result;
}

double fair_trials_at_least(int k, int n) {
  if (k <= 0) {
    return 1;
  }
  // from all successes on: 1, n, n (n - 1) / 2, ... times 2^-n, in steps, as 2^-n can be too small for a double
  Sum sum;
  double ways = 1;
  int halvings = n;
  for (int successes = n; successes >= k; successes--) {
    while (ways > 1 && halvings > 0) {
      ways /= 2;
      halvings--;
    }
    sum.add(std::ldexp(ways, -halvings));
    ways = ways * successes / (n - successes + 1);
  }
  return std::min(1.0, sum.value());
}

Selection select_features(ForestModel& model, const SelectOptions& options, int num_threads, const std::function<void(int, int, int, int)>& on_round, const Poll& poll) {
  const TrainingData& data = model.data();
  std::vector<std::vector<int>> groups = options.groups.empty() ? data.feature_groups : options.groups;
  for (int j = 0; groups.empty() && j < data.p; j++) {
    groups.push_back({j});
  }
  std::vector<char> in_group(data.p, 0);
  for (const std::vector<int>& group : groups) {
    for (int j : group) {
      if (j < 0 || j >= data.p) {
        throw std::out_of_range("select_features: there is no feature " + std::to_string(j + 1));
      }
      if (in_group[j]++ != 0) {
        throw std::invalid_argument("select_features: a feature can be in one group only");
      }
    }
    if (group.empty()) {
      throw std::invalid_argument("select_features: a group is empty");
    }
  }
  if (options.max_rounds < 1 || !(options.alpha > 0 && options.alpha < 1)) {
    throw std::invalid_argument("select_features: there must be a round, and the level must be between 0 and 1");
  }
  std::vector<int> others;  // features in no group
  for (int j = 0; j < data.p; j++) {
    if (in_group[j] == 0) {
      others.push_back(j);
    }
  }
  const std::size_t G = groups.size(), n = static_cast<std::size_t>(data.n);
  const int num_trees = options.num_trees > 0 ? options.num_trees : model.progress();
  Selection result;
  result.decisions.assign(G, Selection::TENTATIVE);
  result.hits.assign(G, 0);
  result.rounds.assign(G, 0);
  std::vector<std::vector<double>> values(G);
  const std::vector<std::int64_t> seeds = tree_seeds(options.seed ^ 0x53484144574F5753LL, 2 * options.max_rounds);  // a constant of its own
  int num_tentative = static_cast<int>(G);
  for (int round = 0; round < options.max_rounds && num_tentative > 0; round++) {
    std::vector<int> taking_part;
    for (std::size_t g = 0; g < G; g++) {
      if (result.decisions[g] != Selection::REJECTED) {
        taking_part.push_back(static_cast<int>(g));
      }
    }
    std::vector<int> originals = taking_part;  // of the shadows
    while (originals.size() < 5) {
      originals.insert(originals.end(), taking_part.begin(), taking_part.end());
    }
    std::vector<double> X;
    std::vector<int> from;
    std::vector<std::vector<int>> columns;
    const auto add = [&](const std::vector<int>& group, const std::vector<int>* permutation) {
      columns.emplace_back();
      for (int j : group) {
        columns.back().push_back(static_cast<int>(from.size()));
        from.push_back(j);
        for (std::size_t i = 0; i < n; i++) {
          X.push_back(data.X(permutation == nullptr ? static_cast<int>(i) : (*permutation)[i], j));
        }
      }
    };
    for (int g : taking_part) {
      add(groups[g], nullptr);
    }
    Random rng = sampling_rng(seeds[2 * static_cast<std::size_t>(round)]);
    std::vector<int> permutation(n);
    for (int g : originals) {
      std::iota(permutation.begin(), permutation.end(), 0);
      rng.shuffle(permutation);
      add(groups[g], &permutation);
    }
    ImportanceOptions of_importance;
    of_importance.type = options.type;
    of_importance.groups = columns;
    of_importance.seed = seeds[2 * static_cast<std::size_t>(round) + 1];
    for (int j : others) {
      add({j}, nullptr);
    }
    const std::unique_ptr<ForestModel> forest = model.prepare_with_features(X, from, columns, num_trees, of_importance.seed);
    forest->build(num_threads);
    forest->wait(poll);
    std::vector<double> of_round(of_importance.groups.size());
    for (const Importance::Group& group : importance(*forest, of_importance, num_threads, poll).groups) {
      of_round[group.number] = group.value;
    }
    const double highest = *std::max_element(of_round.begin() + static_cast<std::ptrdiff_t>(taking_part.size()), of_round.end());
    result.highest_shadow.push_back(highest);
    for (std::size_t k = 0; k < taking_part.size(); k++) {
      const int g = taking_part[k];
      values[g].push_back(of_round[k]);
      result.rounds[g]++;
      result.hits[g] += of_round[k] > highest ? 1 : 0;
      if (result.decisions[g] == Selection::TENTATIVE) {
        const double tests = static_cast<double>(G);
        if (tests * fair_trials_at_least(result.hits[g], round + 1) < options.alpha) {
          result.decisions[g] = Selection::CONFIRMED;
        } else if (tests * fair_trials_at_most(result.hits[g], round + 1) < options.alpha) {
          result.decisions[g] = Selection::REJECTED;
        }
      }
    }
    const auto count = [&](Selection::Decision decision) { return static_cast<int>(std::count(result.decisions.begin(), result.decisions.end(), decision)); };
    num_tentative = count(Selection::TENTATIVE);
    on_round(round + 1, count(Selection::CONFIRMED), count(Selection::REJECTED), num_tentative);
  }
  for (const std::vector<double>& of_group : values) {
    result.importance.push_back(median_of(of_group));
  }
  return result;
}

namespace {

// the features of each column of the original data
std::vector<std::vector<int>> original_columns(const TrainingData& data) {
  std::vector<std::vector<int>> result = data.feature_groups;
  for (int j = 0; data.feature_groups.empty() && j < data.p; j++) {
    result.push_back({j});
  }
  return result;
}

// the original column of each feature
std::vector<int> columns_of_features(const TrainingData& data) {
  const std::vector<std::vector<int>> columns = original_columns(data);
  std::vector<int> result(data.p, 0);
  for (std::size_t g = 0; g < columns.size(); g++) {
    for (int j : columns[g]) {
      result[j] = static_cast<int>(g);
    }
  }
  return result;
}

// the original columns on the way to each leaf of a tree
class Paths {
 public:
  // group_of: of each feature
  Paths(const ForestModel& model, const Hooks& hooks, const std::vector<int>& group_of) : data_(model.data()), hooks_(hooks), group_of_(group_of), x_(static_cast<std::size_t>(data_.p)) {}

  // of row i in the tree with this root
  std::vector<int> of(const Node& root, int row) {
    std::vector<int> result;
    const Node* node = &root;
    while (!node->is_leaf) {
      for (int j : features_of(*node)) {
        result.push_back(group_of_[j]);
      }
      if (node->custom_split) {
        for (int j = 0; j < data_.p; j++) {
          x_[static_cast<std::size_t>(j)] = data_.X(row, j);
        }
        node = next_node(*node, x_.data(), data_.p, hooks_);
      } else {
        node = goes_right(*node, data_.X(row, node->split_attribute)) ? node->right : node->left;
      }
    }
    std::sort(result.begin(), result.end());
    result.erase(std::unique(result.begin(), result.end()), result.end());
    return result;
  }

 private:
  const TrainingData& data_;
  const Hooks& hooks_;
  const std::vector<int>& group_of_;
  std::vector<double> x_;
};

// Rows and how often each is drawn
struct WeightedRows {
  std::vector<int> rows;
  std::vector<double> up_to;  // the running sum of their weights
  WeightedRows(const TrainingData& data, int of_class) {
    double sum = 0;
    for (int i = 0; i < data.n; i++) {
      const double weight = data.weights.empty() ? 1 : data.weights[i];
      if (weight > 0 && (of_class == 0 || data.y[i] == of_class)) {
        rows.push_back(i);
        up_to.push_back(sum += weight);
      }
    }
  }
  double weight(std::size_t k) const { return up_to[k] - (k == 0 ? 0 : up_to[k - 1]); }
  int draw(Random& rng) const {
    const std::size_t k = static_cast<std::size_t>(std::upper_bound(up_to.begin(), up_to.end(), rng.rand() * up_to.back()) - up_to.begin());
    return rows[std::min(k, rows.size() - 1)];
  }
};

// The sets that are left at the ends of random intersection trees. One thread
std::set<std::vector<int>> intersections(ForestModel& model, const std::vector<int>& group_of, const InteractionOptions& options, std::int64_t seed) {
  const WeightedRows rows(model.data(), options.of_class);
  std::set<std::vector<int>> result;
  if (rows.rows.empty()) {
    return result;  // no observation of the class is in this bootstrap sample
  }
  Random rng = sampling_rng(seed);
  std::size_t nodes_of_tree = 0, on_level = 1;
  for (int level = 0; level <= options.depth; level++) {
    nodes_of_tree += on_level;
    on_level *= static_cast<std::size_t>(options.num_children);
  }
  // first all that is drawn, so that each tree of the forest is looked at once
  struct Draw {
    int tree, row;
  };
  std::vector<Draw> draws(nodes_of_tree * static_cast<std::size_t>(options.num_intersections));
  std::vector<std::vector<std::size_t>> of_trees(model.num_trees());
  for (std::size_t k = 0; k < draws.size(); k++) {
    draws[k].tree = rng.rand_int(model.num_trees());
    draws[k].row = rows.draw(rng);
    of_trees[draws[k].tree].push_back(k);
  }
  const Hooks hooks = model.current_hooks();
  Paths paths(model, hooks, group_of);
  std::vector<std::vector<int>> found(draws.size());
  for (int t = 0; t < model.num_trees(); t++) {
    if (!of_trees[t].empty()) {
      model.with_nodes(t, [&](Node& root) {
        for (std::size_t k : of_trees[t]) {
          found[k] = paths.of(root, draws[k].row);
        }
      });
    }
  }
  // The nodes of an intersection tree are in the order of their levels: the parent of node k > 0 is (k - 1) / num_children
  const std::size_t first_leaf = nodes_of_tree - on_level / static_cast<std::size_t>(options.num_children);
  for (std::size_t begin = 0; begin < draws.size(); begin += nodes_of_tree) {
    for (std::size_t k = 1; k < nodes_of_tree; k++) {
      const std::vector<int>& parent = found[begin + (k - 1) / static_cast<std::size_t>(options.num_children)];
      std::vector<int> both;
      std::set_intersection(found[begin + k].begin(), found[begin + k].end(), parent.begin(), parent.end(), std::back_inserter(both));
      found[begin + k].swap(both);
      if (k >= first_leaf && found[begin + k].size() >= 2) {
        result.insert(found[begin + k]);
      }
    }
  }
  return result;
}

}  // namespace

std::vector<double> prevalence_on_paths(ForestModel& model, const std::vector<std::vector<int>>& sets, int of_class, int num_threads, const Poll& poll) {
  const std::vector<int> group_of = columns_of_features(model.data());
  const std::size_t S = sets.size(), G = original_columns(model.data()).size();
  const WeightedRows rows(model.data(), of_class);
  const Hooks hooks = model.current_hooks();
  std::vector<std::vector<double>> of_trees(model.num_trees());  // empty: not completed
  ForestModel::parallel_for(model.num_trees(), num_threads, poll, [&](int t) {
    if (!model.completed(t) || rows.rows.empty()) {
      return;
    }
    std::map<std::vector<int>, double> paths;  // and the weight of the observations on each
    Paths ways(model, hooks, group_of);
    model.with_nodes(t, [&](Node& root) {
      for (std::size_t k = 0; k < rows.rows.size(); k++) {
        paths[ways.of(root, rows.rows[k])] += rows.weight(k);
      }
    });
    of_trees[t].assign(S, 0);
    std::vector<char> on_path(G);
    for (const auto& path : paths) {
      on_path.assign(G, 0);
      for (int g : path.first) {
        on_path[g] = 1;
      }
      for (std::size_t s = 0; s < S; s++) {
        of_trees[t][s] += std::all_of(sets[s].begin(), sets[s].end(), [&](int g) { return on_path[g] != 0; }) ? path.second / rows.up_to.back() : 0;
      }
    }
  });
  std::vector<double> result;
  for (std::size_t s = 0; s < S; s++) {
    std::vector<double> shares;
    for (const std::vector<double>& of_tree : of_trees) {
      if (!of_tree.empty()) {
        shares.push_back(of_tree[s]);
      }
    }
    result.push_back(mean_of(shares));
  }
  return result;
}

StableInteractions stable_interactions(ForestModel& model, const InteractionOptions& options, int num_threads, const Poll& poll) {
  const TrainingData& data = model.data();
  if (options.num_iterations < 1 || options.num_bootstraps < 1 || options.num_intersections < 1 || options.depth < 1 || options.depth > 20 || options.num_children < 1 || options.num_children > 10) {
    throw std::invalid_argument("stable_interactions: there must be at least one iteration, bootstrap sample and intersection tree, whose depth is from 1 to 20 and whose nodes have from 1 to 10 children");
  }
  if (options.of_class != 0 && (data.is_a_regression || std::count(data.y.data(), data.y.data() + data.n, static_cast<double>(options.of_class)) == 0)) {
    throw std::invalid_argument("stable_interactions: no observation has this class");
  }
  const int num_trees = options.num_trees > 0 ? options.num_trees : model.progress();
  const std::vector<std::vector<int>> groups = original_columns(data);
  const std::vector<int> group_of = columns_of_features(data);
  StableInteractions result;
  const std::vector<std::int64_t> seeds = tree_seeds(options.seed ^ 0x494E544552414354LL, options.num_iterations + 2 * options.num_bootstraps);  // "INTERACT"
  std::vector<int> every(data.n);
  std::iota(every.begin(), every.end(), 0);
  const std::vector<double> of_model = model.settings().feature_weights;
  std::vector<double> weights = of_model;
  std::unique_ptr<ForestModel> last;
  ImportanceOptions impurity;
  impurity.type = ImportanceType::IMPURITY;
  for (int j = 0; j < data.p; j++) {
    impurity.groups.push_back({j});
  }
  for (int k = 0; k < options.num_iterations; k++) {
    if (k > 0) {
      const Importance decreases = importance(*last, impurity, num_threads, poll);
      std::vector<double> next(data.p, 0);
      for (const Importance::Group& group : decreases.groups) {
        next[group.number] = std::max(0.0, group.value) * (of_model.empty() ? 1 : of_model[group.number]);
      }
      const double total = sum_of(next);
      if (!(total > 0)) {
        break;  // no tree has a split
      }
      for (double& weight : next) {
        weight /= total;
      }
      weights = next;
    }
    last = model.prepare_on_rows(every, weights, num_trees, seeds[k]);
    last->build(num_threads);
    last->wait(poll);
    result.losses.push_back(importance(*last, impurity, num_threads, poll).loss);
  }
  result.weights.assign(groups.size(), 0);
  for (int j = 0; j < data.p; j++) {
    result.weights[group_of[j]] += weights.empty() ? 1.0 / data.p : weights[j];
  }
  const double sum_of_weights = sum_of(result.weights);
  for (double& weight : result.weights) {
    weight /= sum_of_weights;
  }

  // the bootstrap samples, of clusters if there are any
  std::vector<std::vector<int>> units;
  if (model.settings().clusters.empty()) {
    for (int i = 0; i < data.n; i++) {
      units.push_back({i});
    }
  } else {
    units.resize(num_groups(model.settings().clusters));
    for (int i = 0; i < data.n; i++) {
      units[model.settings().clusters[i]].push_back(i);
    }
  }
  std::vector<std::set<std::vector<int>>> found(options.num_bootstraps);
  ForestModel::parallel_for(options.num_bootstraps, num_threads, poll, [&](int b) {
    Random rng = sampling_rng(seeds[options.num_iterations + 2 * b]);
    std::vector<int> rows;
    for (std::size_t k = 0; k < units.size(); k++) {
      const std::vector<int>& unit = units[rng.rand_int(static_cast<int>(units.size()))];
      rows.insert(rows.end(), unit.begin(), unit.end());
    }
    std::sort(rows.begin(), rows.end());
    const Poll nothing = [] {};
    const std::unique_ptr<ForestModel> forest = model.prepare_on_rows(rows, weights, num_trees, seeds[options.num_iterations + 2 * b]);
    forest->build(1);
    forest->wait(nothing);
    found[b] = intersections(*forest, group_of, options, seeds[options.num_iterations + 2 * b + 1]);
  });
  std::map<std::vector<int>, int> counts;
  for (const std::set<std::vector<int>>& of_sample : found) {
    for (const std::vector<int>& set : of_sample) {
      counts[set]++;
    }
  }
  for (const auto& count : counts) {
    StableInteractions::Set set;
    set.features = count.first;
    set.stability = static_cast<double>(count.second) / options.num_bootstraps;
    result.sets.push_back(set);
  }

  // the prevalence in the last forest: of the sets and of each single feature
  const std::size_t S = result.sets.size();
  std::vector<std::vector<int>> sets;
  for (const StableInteractions::Set& set : result.sets) {
    sets.push_back(set.features);
  }
  for (std::size_t g = 0; g < groups.size(); g++) {
    sets.push_back({static_cast<int>(g)});
  }
  const std::vector<double> shares = prevalence_on_paths(*last, sets, options.of_class, num_threads, poll);
  for (std::size_t s = 0; s < S; s++) {
    StableInteractions::Set& set = result.sets[s];
    set.prevalence = shares[s];
    set.by_chance = 1;
    for (int g : set.features) {
      set.by_chance *= shares[S + g];
    }
  }
  std::stable_sort(result.sets.begin(), result.sets.end(), [](const StableInteractions::Set& a, const StableInteractions::Set& b) {
    return a.stability > b.stability || (a.stability == b.stability && a.prevalence > b.prevalence);
  });
  return result;
}

std::size_t max_tuning_memory = std::size_t(1) << 30;

namespace {

// Errors of the rows of a model, from its out-of-bag predictions
struct RowErrors {
  std::vector<double> errors, weights;  // for each row; the weight is 0 without a prediction

  RowErrors(ForestModel& model, int num_threads, const Poll& poll) : weights(model.n(), 0) {
    const TrainingData& data = model.data();
    int num_outputs = 1;
    const std::vector<double> y_hat = model.predict_out_of_bag(num_threads, poll, &num_outputs);
    const std::size_t n = weights.size();
    if (model.has_oob_cost()) {
      errors = model.oob_costs(y_hat, num_outputs, nullptr);
    } else if (num_outputs > 1) {
      throw std::invalid_argument("the error of predictions with several numbers is unknown. An oob_cost_calculation_script can define it.");
    } else {
      errors.assign(n, 0);
      for (std::size_t i = 0; i < n; i++) {
        const double r = y_hat[i] - data.y[i];
        errors[i] = data.is_a_regression ? r * r : (r == 0 ? 0 : 1);
      }
    }
    for (std::size_t i = 0; i < n; i++) {
      bool known = false;
      for (int l = 0; l < num_outputs; l++) {
        known = known || !is_missing(y_hat[l * n + i]);
      }
      if (known && !is_missing(errors[i])) {
        weights[i] = model.has_oob_cost() || data.weights.empty() ? 1 : data.weights[i];
      }
    }
  }

  // MISSING if none of the rows has a prediction. A rate is exact, so that ties are ties.
  double mean(const std::vector<int>& rows) const {
    Sum sum, sum_weights;
    for (int i : rows) {
      if (weights[i] > 0) {
        sum.add(weights[i] * errors[i]);
        sum_weights.add(weights[i]);
      }
    }
    return sum_weights.value() > 0 ? sum.value() / sum_weights.value() : MISSING;
  }
};

}  // namespace

std::vector<TuneSettings> combinations_to_try(const TuneValues& values, int max_num, std::int64_t seed) {
  const std::vector<int>* const of_setting[] = {&values.mtrys, &values.nodesizes, &values.sample_sizes, &values.max_leaves, &values.redraw_constant, &values.max_depths, &values.min_leaf_sizes};
  constexpr int NUM_SETTINGS = 7, FIRST_SETTINGS = 4;
  const int usual[] = {values.usual.mtry, values.usual.nodesize, values.usual.sample_size, values.usual.max_leaves, values.usual.redraw_constant, values.usual.max_depth, values.usual.min_leaf_size};
  std::int64_t num = 1;       // of all combinations; that with number k has the value k % length of mtry, and so on
  std::int64_t is_usual = 0;  // the number of the default; -1: it is not among them
  for (int s = 0; s < NUM_SETTINGS; s++) {
    const std::vector<int>& those = *of_setting[s];
    if (those.empty()) {
      throw std::invalid_argument("combinations_to_try: there must be a value for each setting");
    }
    const auto at = std::find(those.begin(), those.end(), usual[s]);
    is_usual = is_usual < 0 || at == those.end() ? -1 : is_usual + num * (at - those.begin());
    if (num > std::numeric_limits<std::int64_t>::max() / static_cast<std::int64_t>(those.size())) {
      throw std::invalid_argument("combinations_to_try: there are too many values");
    }
    num *= static_cast<std::int64_t>(those.size());
  }
  std::vector<std::int64_t> chosen;
  if (num <= max_num) {
    chosen.resize(static_cast<std::size_t>(num));
    std::iota(chosen.begin(), chosen.end(), std::int64_t(0));
  } else {
    std::set<std::int64_t> some;
    if (is_usual >= 0) {
      some.insert(is_usual);
    }
    Random rng = sampling_rng(seed ^ 0x434F4D42494E4553LL);  // "COMBINES": not the numbers of the trees
    while (static_cast<int>(some.size()) < std::max(1, max_num)) {
      std::int64_t k = 0, step = 1;
      for (int s = 0; s < NUM_SETTINGS; s++) {
        const std::int64_t size = static_cast<std::int64_t>(of_setting[s]->size());
        if (s < FIRST_SETTINGS || size > 1) {  // settings that came later take no random number unless they are tuned, so that the combinations of the others stay the same
          k += step * rng.rand_int(static_cast<int>(size));
        }
        step *= size;
      }
      some.insert(k);
    }
    chosen.assign(some.begin(), some.end());
  }
  const auto at = std::find(chosen.begin(), chosen.end(), is_usual);
  if (at != chosen.end()) {
    std::rotate(chosen.begin(), at, at + 1);
  }
  std::vector<TuneSettings> result;
  for (std::int64_t k : chosen) {
    int value[NUM_SETTINGS];
    for (int s = 0; s < NUM_SETTINGS; s++) {
      const std::int64_t size = static_cast<std::int64_t>(of_setting[s]->size());
      value[s] = (*of_setting[s])[static_cast<std::size_t>(k % size)];
      k /= size;
    }
    result.push_back({value[0], value[1], value[2], value[3], value[4], value[5], value[6]});
  }
  return result;
}

double oob_share(int n, int size) { return power_of(1 - 1.0 / n, size); }

namespace {

// How many trees each forest of a race gets, so that all out-of-bag forests are equally large: see tune()
class FairTrees {
 public:
  FairTrees(const ForestModel& model, const std::vector<TuneSettings>& grid) : num_trees_(model.num_trees()), factors_(grid.size(), 1) {
    const auto size_of = [&](const TuneSettings& settings) { return settings.sample_size > 0 ? settings.sample_size : model.sample_size(); };
    for (const TuneSettings& settings : grid) {
      sizes_differ_ = sizes_differ_ || (model.n() > 1 && size_of(settings) != size_of(grid[0]));
    }
    for (std::size_t c = 0; sizes_differ_ && c < grid.size(); c++) {
      const int size = size_of(grid[c]);
      const Settings& how = model.settings();
      if (!how.replace || !how.clusters.empty() || !how.strata.empty() || how.stratify_by_class) {
        throw std::invalid_argument("tune: only the size of bootstrap samples of single rows can be compared with others");
      }
      if (size <= 0) {
        throw std::invalid_argument("tune: the samples of the trees are given, so their size cannot be compared with others");
      }
      const double share = oob_share(model.n(), size);
      factors_[c] = oob_share(model.n(), model.n()) / share;
      if (size > model.n() && share * num_trees_ < MIN_OOB_TREES) {
        throw std::invalid_argument("with " + std::to_string(num_trees_) + " trees whose samples have " + std::to_string(size) + " of " + std::to_string(model.n()) +
                                    " observations, each observation is out of bag for only " + std::to_string(share * num_trees_).substr(0, 4) +
                                    " trees. This is too few to judge the forest: have smaller samples or more trees.");
      }
    }
  }

  bool sizes_differ() const { return sizes_differ_; }
  // of forest c, when one with samples of n rows has `trees`
  int of(int c, int trees) const {
    return sizes_differ_ ? std::max(1, static_cast<int>(std::min<double>(num_trees_, std::nearbyint(trees * factors_[c])))) : trees;
  }
  // The most trees with samples of n rows for which all of these forests can get theirs. All forests without differences
  int most(const std::vector<int>& among) const {
    if (!sizes_differ_) {
      return num_trees_;
    }
    double factor = 0;
    for (int c : among) {
      factor = std::max(factor, factors_[c]);
    }
    return std::max(1, static_cast<int>(std::min(num_trees_ / factor, 2e9)));
  }

 private:
  static constexpr double MIN_OOB_TREES = 3;
  int num_trees_;
  bool sizes_differ_ = false;
  std::vector<double> factors_;
};

}  // namespace

Tuning tune(const ForestModel& model, const TuneOptions& options, int num_threads, const std::function<void(int, int)>& on_step, const Poll& poll) {
  if (options.grid.empty()) {
    throw std::invalid_argument("tune: there is nothing to compare");
  }
  const int n = model.n();
  Tuning result;
  for (const TuneSettings& settings : options.grid) {
    if (settings.mtry < 0 || settings.mtry > model.p() || settings.nodesize < 1) {
      throw std::invalid_argument("tune: mtry must be in 0, ..., p and nodesize at least 1");
    }
    TuneCandidate candidate;
    candidate.settings = settings;
    result.candidates.push_back(candidate);
  }
  const FairTrees fair_trees(model, options.grid);
  // all rows, and two random halves, which divide no cluster: otherwise rows like those that chose would judge
  std::vector<std::vector<int>> parts(3);
  const std::vector<int> order = validation_order(n, options.seed, model.settings().clusters);
  const int half = validation_size(order, model.settings().clusters, n / 2);
  parts[0] = order;
  parts[1].assign(order.begin(), order.begin() + half);
  parts[2].assign(order.begin() + half, order.end());

  std::vector<std::unique_ptr<ForestModel>> forests(options.grid.size());
  // Every tree takes some memory even before it is built. If the best forest may get far more trees than the race has, the race has forests of its own, and
  // the best one is built again. Not with custom functions, which may ask how many trees there will be.
  const bool race_apart = model.num_trees() / 4 > options.last_trees && !model.has_custom_functions();
  bool racing = true;
  const auto prepare = [&](int c) {
    if (forests[c] == nullptr) {
      Refit change;
      change.num_trees = race_apart && racing ? fair_trees.of(c, options.last_trees) : 0;
      change.mtry = options.grid[c].mtry;
      change.nodesize = options.grid[c].nodesize;
      change.sample_size = options.grid[c].sample_size;
      change.max_leaves = options.grid[c].max_leaves;
      change.redraw_constant = options.grid[c].redraw_constant;
      change.max_depth = options.grid[c].max_depth;
      change.min_leaf_size = options.grid[c].min_leaf_size;
      forests[c] = model.prepare_refit(change);
      forests[c]->stop_at_convergence(false, options.tolerance);
    }
  };
  const auto grow = [&](int c, int num_trees) {
    prepare(c);
    if (forests[c]->progress() >= num_trees) {
      return;
    }
    forests[c]->build(num_threads, num_trees);
    forests[c]->wait(poll);
    if (fair_trees.sizes_differ() && forests[c]->samples_were_changed()) {
      throw std::invalid_argument("the custom function of prepare_tree_script changes the samples of the trees, so their size cannot be tuned");
    }
  };
  // the candidates from the lowest to the highest error; of equal ones, the first in the grid. Those without an error are last.
  std::vector<std::vector<double>> errors(3, std::vector<double>(options.grid.size(), MISSING));
  const auto ranked = [&](const std::vector<int>& among, int part) {
    std::vector<int> best_first = among;
    std::stable_sort(best_first.begin(), best_first.end(), [&](int a, int b) {
      const double x = errors[part][a], y = errors[part][b];
      return x < y || (!is_missing(x) && is_missing(y));
    });
    return best_first;
  };

  // the errors of the rows in this round
  std::vector<std::unique_ptr<RowErrors>> rows_of(options.grid.size());
  // The candidate that this part of the rows chooses
  const auto choice = [&](const std::vector<int>& among, int part) {
    const int best = ranked(among, part)[0];
    if (!options.first_is_default || best == 0 || among[0] != 0) {
      return best;
    }
    const RowErrors &usual = *rows_of[0], &other = *rows_of[best];  // only rows with a prediction from both count
    double sum_weights = 0, mean = 0, around_mean = 0;
    int num = 0;
    for (int i : parts[part]) {
      const double weight = std::min(usual.weights[i], other.weights[i]);
      if (weight > 0) {
        const double difference = usual.errors[i] - other.errors[i], distance = difference - mean;
        sum_weights += weight;
        mean += distance * weight / sum_weights;
        around_mean += weight * distance * (difference - mean);
        num++;
      }
    }
    double standard_error = num > 1 ? std::sqrt(around_mean / sum_weights / (num - 1)) : 0;
    const std::vector<int>& clusters = model.settings().clusters;
    if (!clusters.empty()) {  // rows of a cluster are not independent, but their sums are
      std::vector<double> of_cluster(num_groups(clusters), 0);
      std::vector<char> counts(of_cluster.size(), 0);
      for (int i : parts[part]) {
        const double weight = std::min(usual.weights[i], other.weights[i]);
        if (weight > 0) {
          of_cluster[clusters[i]] += weight * (usual.errors[i] - other.errors[i] - mean);
          counts[clusters[i]] = 1;
        }
      }
      const double num_clusters = static_cast<double>(std::count(counts.begin(), counts.end(), 1));
      if (num_clusters < 2) {
        return 0;  // one cluster cannot tell how much others would differ
      }
      standard_error = std::sqrt(sum_of(of_cluster, [](double sum) { return sum * sum; }) * num_clusters / (num_clusters - 1)) / sum_weights;
    }
    return mean > standard_error ? best : 0;
  };

  std::vector<int> left(options.grid.size());
  std::iota(left.begin(), left.end(), 0);
  // with only one there is nothing to compare
  // `trees`: with samples of n rows
  for (int trees = std::min(std::max(1, options.first_trees), fair_trees.most(left)), round = 1; left.size() > 1; round++) {
    on_step(trees, static_cast<int>(left.size()));
    // the data, their ranks and the samples of the trees
    std::size_t memory = 0;
    for (int c : left) {
      memory += static_cast<std::size_t>(n) * 12 * static_cast<std::size_t>(model.p()) +
                static_cast<std::size_t>(std::max(n, options.grid[c].sample_size)) * 12 * static_cast<std::size_t>(fair_trees.of(c, trees));
    }
    const bool keep = memory <= max_tuning_memory;
    for (int c : left) {
      grow(c, fair_trees.of(c, trees));
      rows_of[c].reset(new RowErrors(*forests[c], num_threads, poll));
      for (int part = 0; part < 3; part++) {
        errors[part][c] = rows_of[c]->mean(parts[part]);
      }
      if (round == 1) {
        result.candidates[c].first_error = errors[0][c];
      }
      result.candidates[c].round = round;
      result.candidates[c].num_trees = fair_trees.of(c, trees);
      result.candidates[c].error = errors[0][c];
      if (!keep) {
        forests[c].reset();
      }
    }
    if (is_missing(errors[0][ranked(left, 0)[0]])) {
      throw std::invalid_argument("tune: no observation is out of bag, so there is no error to compare");
    }
    // Who is in the better half of all rows stays, and so does who is in that of one half of the rows: each half needs its own best for the optimism
    std::vector<char> stays(options.grid.size(), 0);
    stays[0] = options.first_is_default ? 1 : 0;
    for (int part = 0; part < 3; part++) {
      const std::vector<int> best_first = ranked(left, part);
      for (std::size_t k = 0; k < (left.size() + 1) / 2; k++) {
        stays[best_first[k]] = 1;
      }
    }
    std::vector<int> stay;
    for (int c : left) {
      if (stays[c]) {
        stay.push_back(c);
      }
    }
    const int most = std::min(options.last_trees, fair_trees.most(stay));
    // Large samples may need more trees than there are for a full step. Then the last step is as long as it can be.
    const int next = fair_trees.sizes_differ() ? std::min(2 * trees, most) : 2 * trees;
    if (next > most || next <= trees) {
      break;
    }
    for (int c : left) {
      if (!stays[c]) {
        forests[c].reset();
        rows_of[c].reset();
      }
    }
    left = stay;
    trees = next;
  }
  result.best = left.size() > 1 ? choice(left, 0) : left[0];
  if (left.size() > 1) {
    const double judged_by_2 = errors[2][choice(left, 1)], judged_by_1 = errors[1][choice(left, 2)];
    // the halves may have other weights, or one row more
    const double at_best_1 = errors[1][result.best], at_best_2 = errors[2][result.best];
    result.optimism = std::max(0.0, (judged_by_1 - at_best_1 + judged_by_2 - at_best_2) / 2);
  } else {
    result.optimism = 0;
  }
  for (std::size_t c = 0; c < forests.size(); c++) {
    if (static_cast<int>(c) != result.best) {
      forests[c].reset();
    }
  }
  on_step(model.num_trees(), 1);
  racing = false;
  if (race_apart) {
    forests[result.best].reset();
  }
  prepare(result.best);
  if (options.tolerance > 0) {
    grow(result.best, result.candidates[result.best].num_trees);  // if it was thrown away: all in the race, so that this does not change where it stops
    forests[result.best]->stop_at_convergence(true, options.tolerance);
  }
  grow(result.best, model.num_trees());
  result.model = std::move(forests[result.best]);
  result.error = RowErrors(*result.model, num_threads, poll).mean(parts[0]);
  return result;
}

std::vector<MedianAt> medians_by_value(const std::vector<double>& values, const std::vector<double>& errors) {
  if (values.size() != errors.size()) {
    throw std::invalid_argument("medians_by_value: there must be an error for each value");
  }
  std::map<double, std::vector<double>> errors_at;
  for (std::size_t c = 0; c < values.size(); c++) {
    if (!is_missing(values[c]) && !is_missing(errors[c])) {
      errors_at[values[c]].push_back(errors[c]);
    }
  }
  std::vector<MedianAt> result;
  for (const auto& at : errors_at) {
    result.push_back({at.first, median_of(at.second)});
  }
  return result;
}

double metric(const std::vector<int>& confusion, Metric m) {
  if (confusion.size() != 4) {
    throw std::invalid_argument("metric: the confusion matrix must be 2 x 2");
  }
  const double tp = confusion[0], fp = confusion[1], fn = confusion[2], tn = confusion[3];
  switch (m) {
    case Metric::TPR: return tp / (tp + fn);
    case Metric::FNR: return fn / (tp + fn);
    case Metric::FPR: return fp / (fp + tn);
    case Metric::TNR: return tn / (fp + tn);
    case Metric::PPV: return tp / (tp + fp);
    case Metric::FDR: return fp / (tp + fp);
    case Metric::FOMR: return fn / (fn + tn);
    case Metric::NPV: return tn / (fn + tn);
  }
  throw std::invalid_argument("metric: there is no such metric");
}

namespace {

// The search of roc_search(). It keeps every fit under its proportion, so none is done twice.
class RocSearch {
 public:
  RocSearch(const ForestModel& model, const RocOptions& options, int num_threads,
            const std::function<void(const std::vector<RocPoint>&)>& on_step, const Poll& poll)
      : model_(model), options_(options), num_threads_(num_threads), on_step_(on_step), poll_(poll) {
    if (!(options.use_proportion > 0 && options.use_proportion <= 1)) {
      throw std::invalid_argument("roc_search: the proportion of the data to use must be in (0, 1]");
    }
    const TrainingData& data = model.data();
    for (int i = 0; i < data.n; i++) {
      if (is_missing(data.y[i])) {
        continue;  // in no sample
      }
      if (data.y[i] != 1 && data.y[i] != 2) {
        throw std::invalid_argument("roc_search: the response must have the classes 1 and 2");
      }
      (data.y[i] == 1 ? positives_ : negatives_).push_back(i);
    }
    if (data.is_a_regression || positives_.empty() || negatives_.empty()) {
      throw std::invalid_argument("roc_search: the response must have two classes with observations");
    }
  }

  // Halves the distance between the proportions a and b as long as this metric of their fits differs too much
  void refine(double a, double b, double RocPoint::*metric) {
    if (std::abs(a - b) < options_.tolerance) {
      return;
    }
    const double middle = (a + b) / 2;
    // With a tolerance below the usual one: samples with equally many positives differ only by chance, and between neighboring numbers is nothing
    if ((std::abs(a - b) < RocOptions().tolerance && num_positive(a) == num_positive(b)) || middle == a || middle == b) {
      return;
    }
    const double at_a = fit(a).*metric, at_b = fit(b).*metric;
    on_step_(points());
    if (std::abs(at_a - at_b) > options_.desired_interval) {  // false if one is NaN
      refine(a, middle, metric);
      refine(middle, b, metric);
    }
  }

  std::vector<RocPoint> points() const {
    std::vector<RocPoint> result;
    for (const auto& point : by_proportion_) {
      result.push_back(point.second);
    }
    std::stable_sort(result.begin(), result.end(), [](const RocPoint& a, const RocPoint& b) {
      return a.x < b.x || (is_missing(b.x) && !is_missing(a.x));
    });
    return result;
  }

 private:
  const ForestModel& model_;
  const RocOptions& options_;
  const int num_threads_;
  const std::function<void(const std::vector<RocPoint>&)>& on_step_;
  const Poll& poll_;
  std::vector<int> positives_, negatives_;
  std::map<double, RocPoint> by_proportion_;

  int sample_size() const { return std::max(1, static_cast<int>(std::nearbyint(options_.use_proportion * model_.n()))); }
  // in the sample of a tree
  int num_positive(double p_pos) const { return static_cast<int>(std::nearbyint(p_pos * sample_size())); }

  // the forest for this proportion of the positive class; fitted if it is not known yet
  const RocPoint& fit(double p_pos) {
    const auto known = by_proportion_.find(p_pos);
    if (known != by_proportion_.end()) {
      return known->second;
    }
    Refit change;
    // other seeds for each fit
    const std::int64_t seed = tree_seeds(options_.seed, static_cast<int>(by_proportion_.size()) + 1).back();
    change.tree_seeds = tree_seeds(seed, model_.num_trees());
    change.bootstrap_indices =
        stratified_bootstrap(positives_, negatives_, num_positive(p_pos), sample_size() - num_positive(p_pos), change.tree_seeds);
    const std::unique_ptr<ForestModel> refit = model_.refit(change, num_threads_, poll_);
    const OobSummary summary = oob_summary(*refit, 2, nullptr, false, num_threads_, poll_);
    oob_error(summary);  // throws if there is not one prediction for each observation
    const std::vector<int>& confusion = summary.confusion;
    RocPoint point;
    point.x = metric(confusion, options_.x);
    point.y = metric(confusion, options_.y);
    point.p_pos = p_pos;
    return by_proportion_.emplace(p_pos, point).first->second;
  }
};

}  // namespace

std::vector<RocPoint> roc_search(const ForestModel& model, const RocOptions& options, int num_threads,
                                 const std::function<void(const std::vector<RocPoint>&)>& on_step, const Poll& poll) {
  RocSearch search(model, options, num_threads, on_step, poll);
  const double lowest = options.min_proportion, highest = 1 - options.min_proportion;
  search.refine(lowest, 0.5, &RocPoint::x);
  search.refine(0.5, highest, &RocPoint::x);
  if (options.fine_y) {
    // begin somewhat beside 0.5, so that the proportions are not those of the first pass
    const double start = 0.45 + 0.1 * sampling_rng(options.seed).rand();
    search.refine(lowest, start, &RocPoint::y);
    search.refine(start, highest, &RocPoint::y);
  }
  return search.points();
}

double simpson_auc(const std::vector<double>& x, const std::vector<double>& y) {
  if (x.size() != y.size()) {
    throw std::invalid_argument("the area under a curve needs as many values of y as of x");
  }
  std::map<double, std::vector<double>> y_at;
  for (std::size_t i = 0; i < x.size(); i++) {
    if (!is_missing(x[i]) && !is_missing(y[i])) {
      y_at[x[i]].push_back(y[i]);
    }
  }
  if (y_at.size() < 2) {
    throw std::invalid_argument("the area under a curve needs at least two different values of x");
  }
  std::vector<double> xs, ys;
  for (const auto& point : y_at) {
    xs.push_back(point.first);
    ys.push_back(mean_of(point.second));
  }
  const std::size_t num_intervals = 2 * std::max<std::size_t>(256, x.size());
  const double width = (xs.back() - xs.front()) / static_cast<double>(num_intervals);
  double sum = 0;
  std::size_t k = 0;
  for (std::size_t i = 0; i <= num_intervals; i++) {
    const double at = i == num_intervals ? xs.back() : xs.front() + static_cast<double>(i) * width;
    while (k + 2 < xs.size() && at > xs[k + 1]) {
      k++;
    }
    const double value = ys[k] + (ys[k + 1] - ys[k]) * ((at - xs[k]) / (xs[k + 1] - xs[k]));
    sum += (i == 0 || i == num_intervals ? 1 : (i % 2 == 1 ? 4 : 2)) * value;
  }
  return sum * width / 3;
}

std::vector<Interaction> rank_interactions(const std::vector<int>& counts, int p, bool without_self) {
  if (counts.size() != static_cast<std::size_t>(p) * p) {
    throw std::invalid_argument("rank_interactions: the counts must be a p x p matrix");
  }
  std::vector<Interaction> result;
  for (int i = 0; i < p; i++) {
    for (int j = without_self ? i + 1 : i; j < p; j++) {
      result.push_back(Interaction{i, j, counts[static_cast<std::size_t>(j) * p + i]});
    }
  }
  std::stable_sort(result.begin(), result.end(), [](const Interaction& a, const Interaction& b) { return a.count > b.count; });
  return result;
}

}  // namespace yarf
