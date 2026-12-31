// Honest trees: see yarf_honest.h
#include "yarf_forest.h"

#include "yarf_honest.h"
#include "yarf_options.h"

namespace yarf {

namespace {

// the observation, or its cluster
std::size_t honest_unit(const Settings& settings, int row) { return static_cast<std::size_t>(settings.clusters.empty() ? row : settings.clusters[static_cast<std::size_t>(row)]); }
std::size_t num_honest_units(const Settings& settings, int n) { return static_cast<std::size_t>(settings.clusters.empty() ? n : num_groups(settings.clusters)); }

}  // namespace

HonestHalves honest_halves(const std::vector<int>& sample, const TrainingData& data, const Settings& settings, std::int64_t tree_seed) {
  std::uint64_t state = static_cast<std::uint64_t>(tree_seed) ^ 0x484F4E455354ULL;  // "HONEST": not the numbers that draw the sample or grow the tree
  Random rng(static_cast<std::int64_t>(split_mix(state)));
  const bool drawn = settings.sample_size > 0, by_class = drawn && settings.stratify_by_class, by_stratum = drawn && !by_class && !settings.strata.empty();
  std::vector<std::vector<int>> strata(1);  // the units of the sample, each once, in the order in which they come
  std::vector<char> estimates(num_honest_units(settings, data.n), 0), there = estimates;
  int num = 0;
  for (int row : sample) {
    if (row < 0 || row >= data.n) {
      throw std::out_of_range("the indices of a tree are not all in 1, ..., n");
    }
    const std::size_t unit = honest_unit(settings, row);
    if (there[unit] != 0) {
      continue;
    }
    there[unit] = 1;
    num++;
    const std::size_t stratum = by_class ? static_cast<std::size_t>(data.y[row]) - 1 : by_stratum ? static_cast<std::size_t>(settings.strata[static_cast<std::size_t>(row)]) : 0;
    if (stratum >= strata.size()) {
      strata.resize(stratum + 1);
    }
    strata[stratum].push_back(static_cast<int>(unit));
  }
  if (num < 2) {
    throw std::invalid_argument(std::string("an honest tree needs at least two ") + (settings.clusters.empty() ? "different observations" : "clusters") + " in its sample, for its two halves");
  }
  int num_estimating = 0;
  for (std::vector<int>& units : strata) {
    const int size = static_cast<int>(units.size()), wanted = size / 2 + ((by_class || by_stratum) && size % 2 == 1 ? rng.rand_int(2) : 0);
    for (int k = 0; k < wanted; k++) {  // the first steps of a shuffle
      std::swap(units[k], units[k + rng.rand_int(size - k)]);
      estimates[units[k]] = 1;
    }
    num_estimating += wanted;
  }
  if (num_estimating == 0 || num_estimating == num) {  // by the coins for strata with one observation each
    estimates[honest_unit(settings, sample[0])] = num_estimating == 0 ? 1 : 0;
  }
  HonestHalves halves;
  for (int row : sample) {
    (estimates[honest_unit(settings, row)] != 0 ? halves.estimates : halves.splits).push_back(row);
  }
  return halves;
}

void check_honest_halves(const Tree& tree, const Settings& settings) {
  const std::string name = "tree " + std::to_string(tree.tree_num + 1);
  if (tree.other_indices.empty()) {
    throw std::invalid_argument(name + " has no observations (other_indices) that estimate its leaves, so it cannot be honest");
  }
  std::vector<char> splits(num_honest_units(settings, tree.data->n), 0);
  for (int row : tree.bootstrap_indices) {
    splits[honest_unit(settings, row)] = 1;
  }
  if (std::any_of(tree.other_indices.begin(), tree.other_indices.end(), [&](int row) { return splits[honest_unit(settings, row)] != 0; })) {
    throw std::invalid_argument("the observations that choose the splits of " + name + " (bootstrap_indices) and those that estimate its leaves (other_indices) have " +
                                (settings.clusters.empty() ? "some" : "a cluster") + " in common, so it is not honest");
  }
}

void check_honest_settings(const Settings& settings) {
  if (settings.sample_size > 0 && (settings.replace || settings.poisson_bootstrap)) {
    throw std::invalid_argument("the samples of honest trees are drawn without replacement");
  }
}

namespace {

class HonestPruner {
 public:
  HonestPruner(Tree& tree, const Settings& settings, const Hooks& hooks)
      : tree_(tree), data_(*tree.data), hooks_(hooks), weights_(tree.row_weights()), least_(static_cast<std::size_t>(settings.min_leaf_size)) {}

  // Every leaf has enough observations then, or is the root. What is below a node is done before the node.
  void prune() {
    std::vector<Node*> order(1, tree_.root);
    for (std::size_t i = 0; i < order.size(); i++) {
      if (!order[i]->is_leaf) {
        order.push_back(order[i]->left);
        order.push_back(order[i]->right);
      }
    }
    for (std::size_t i = order.size(); i-- > 0;) {
      Node& node = *order[i];
      if (node.is_leaf) {
        continue;
      }
      Node* const removed = !enough(*node.left) ? node.left : !enough(*node.right) ? node.right : nullptr;
      if (removed != nullptr) {
        Node* const stays = removed == node.left ? node.right : node.left;
        send_down(removed->own_other_indices, *stays);
        replace(node, *stays);
      }
    }
  }

  // Tree::nodes without those that are not in the tree any more, with the daughters of a node next to each other
  void renumber() {
    std::vector<Node*> order(1, tree_.root);
    tree_.root->depth = 1;
    for (std::size_t i = 0; i < order.size(); i++) {
      const Node& node = *order[i];
      if (!node.is_leaf) {
        node.left->depth = node.right->depth = node.depth + 1;
        order.push_back(node.left);
        order.push_back(node.right);
      }
    }
    std::vector<std::unique_ptr<Node>> nodes;
    nodes.reserve(order.size());
    for (const Node* node : order) {
      nodes.push_back(std::move(tree_.nodes[static_cast<std::size_t>(node->id)]));
    }
    for (std::size_t i = 0; i < nodes.size(); i++) {
      nodes[i]->id = static_cast<int>(i);
    }
    tree_.nodes = std::move(nodes);
    tree_.num_leaves = static_cast<int>(tree_.nodes.size() + 1) / 2;
  }

 private:
  Tree& tree_;
  const TrainingData& data_;
  const Hooks& hooks_;
  const std::vector<double>* const weights_;
  const std::size_t least_;

  // all leaves below a node that is split have enough
  bool enough(const Node& node) const {
    const std::vector<int>& rows = node.own_other_indices;
    return !node.is_leaf || (rows.size() >= least_ && (weights_ == nullptr || std::any_of(rows.begin(), rows.end(), [&](int row) { return (*weights_)[static_cast<std::size_t>(row)] > 0; })));
  }

  void send_down(const std::vector<int>& rows, Node& from) const {
    std::vector<double> x(static_cast<std::size_t>(data_.p));
    for (int row : rows) {
      for (int j = 0; j < data_.p && !from.is_leaf; j++) {
        x[static_cast<std::size_t>(j)] = data_.X(row, j);
      }
      Node* node = &from;
      while (!node->is_leaf) {
        node = next_node(*node, x.data(), data_.p, hooks_);
      }
      node->own_other_indices.push_back(row);
    }
  }

  void replace(const Node& node, Node& by) {
    by.parent = node.parent;
    if (node.parent == nullptr) {
      tree_.root = &by;
    } else {
      (node.parent->left == &node ? node.parent->left : node.parent->right) = &by;
    }
  }
};

}  // namespace

void show_estimates_twice(const std::vector<std::unique_ptr<Node>>& nodes) {
  for (const std::unique_ptr<Node>& node : nodes) {
    node->own_other_indices = node->own_indices;  // none, unless it is a leaf
  }
}

void estimate_leaves(Tree& tree, const Settings& settings, const Hooks& hooks) {
  if (tree.row_weights() != nullptr && std::none_of(tree.other_indices.begin(), tree.other_indices.end(), [&](int row) { return (*tree.row_weights())[static_cast<std::size_t>(row)] > 0; })) {
    throw std::runtime_error("the half of the sample of tree " + std::to_string(tree.tree_num + 1) + " that estimates its leaves has no observation with a positive weight. Larger samples are needed.");
  }
  HonestPruner pruner(tree, settings, hooks);
  pruner.prune();
  pruner.renumber();
  for (std::size_t i = tree.nodes.size(); i-- > 0;) {  // daughters before their parents
    Node& node = *tree.nodes[i];
    node.y_pred = MISSING;  // a custom cost can have set it, from the observations that choose the splits
    node.y_preds.clear();
    if (node.is_leaf) {
      node.own_indices = node.own_other_indices;
      node.size = -1;
    } else {
      node.size = node.left->nodeSize() + node.right->nodeSize();
    }
  }
  estimate_nodes(tree, settings, hooks);
}

}  // namespace yarf
