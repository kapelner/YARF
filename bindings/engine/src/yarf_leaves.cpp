// Trimming and shrinking: see yarf_leaves.h
#include "yarf_forest.h"

#include "yarf_leaves.h"
#include "yarf_math.h"
#include "yarf_oob.h"

namespace yarf {

GrownTree::GrownTree(const Node& root, std::size_t num_ids, const std::vector<int>& monotone) : num_ids_(num_ids) {
  const std::vector<double> bounded = monotone.empty() ? std::vector<double>() : bounded_values(root, num_ids, monotone, SplitRule::USUAL);  // no medians: see check_leaves_can_change()
  const Tree& tree = *root.tree;
  const std::vector<double>* weights = tree.row_weights();
  const double* y = tree.responses();
  std::vector<std::pair<const Node*, int>> todo(1, std::make_pair(&root, -1));
  while (!todo.empty()) {
    const Node& node = *todo.back().first;
    const int parent = todo.back().second, place = static_cast<int>(nodes_.size());
    todo.pop_back();
    Known known;
    known.id = node.id;
    known.parent = parent;
    if (parent >= 0) {
      (nodes_[parent].left < 0 ? nodes_[parent].left : nodes_[parent].right) = place;
    }
    std::vector<double> ys, ws;
    for (int row : node.indices()) {
      ys.push_back(y[row]);
      ws.push_back(weights == nullptr ? 1 : (*weights)[row]);
    }
    known.size = static_cast<int>(ys.size());
    // as the builder computes the prediction of a leaf, so that nothing changes without shrinking
    double sum = 0;
    for (double value : ys) {
      sum += value;
    }
    known.mean = weights == nullptr ? sum / static_cast<double>(ys.size()) : weighted_mean(ys, ws);
    known.weight = sum_of(ws);
    known.squares = weights == nullptr ? sum_sq_err(ys) : weighted_sum_sq_err(ys, ws);
    if (!bounded.empty()) {
      const double mean = bounded[static_cast<std::size_t>(node.id)];
      known.squares += known.weight * ((known.mean - mean) * (known.mean - mean));
      known.mean = mean;
    }
    nodes_.push_back(known);
    if (!node.is_leaf) {
      todo.push_back(std::make_pair(node.right, place));
      todo.push_back(std::make_pair(node.left, place));
    }
  }
  const double mean_weight = nodes_[0].weight / nodes_[0].size;
  for (Known& known : nodes_) {
    known.weight /= mean_weight;
    known.squares /= mean_weight;
  }
}

namespace {

// -2 times the logarithm of the likelihood of the residuals of a node, without the constant that is the same for all models
double information(double weight, double squares, double variance) {
  return weight * log_of(variance) + (squares == 0 ? 0 : squares / variance);
}

}  // namespace

// for each place in nodes_: is it a leaf now?
std::vector<char> GrownTree::trimmed(double alpha) const {
  std::vector<char> is_leaf(nodes_.size());
  std::vector<double> in_leaves(nodes_.size()), known(nodes_.size(), 0);  // the squares in all leaves below, and what the node passes on
  double least = 0;
  for (std::size_t k = 0; k < nodes_.size(); k++) {
    is_leaf[k] = nodes_[k].left < 0;
    in_leaves[k] = nodes_[k].squares;
    least += is_leaf[k] ? nodes_[k].squares : 0;
  }
  if (!(alpha > 0)) {
    return is_leaf;
  }
  least /= nodes_[0].weight;
  for (std::size_t k = nodes_.size(); k-- > 0;) {
    const Known& node = nodes_[k];
    if (node.left < 0) {
      continue;
    }
    const double weight = node.weight, unexplained = in_leaves[node.left] + in_leaves[node.right];
    if (!(weight > 0)) {
      is_leaf[k] = 1;
      continue;
    }
    const double variance = std::max(least, unexplained / weight);
    double split = 0;
    for (int daughter : {node.left, node.right}) {
      split += is_leaf[daughter] ? information(nodes_[daughter].weight, nodes_[daughter].squares, variance) : known[daughter];
    }
    const double alone = information(weight, node.squares, std::max(least, node.squares / weight));
    const double penalty = alpha * log_of(std::max(1.0, weight));
    if (alone + 2 * penalty <= split + 5 * penalty) {
      is_leaf[k] = 1;
    } else {
      known[k] = split + 3 * penalty;
      in_leaves[k] = unexplained;
    }
  }
  return is_leaf;
}

GrownTree::Leaves GrownTree::leaves(const LeafSettings& settings) const {
  const std::vector<char> is_leaf = trimmed(settings.alpha);
  Leaves result{std::vector<char>(num_ids_, 0), std::vector<double>(num_ids_, MISSING)};
  std::vector<double> y_pred(nodes_.size());
  std::vector<char> below_a_leaf(nodes_.size(), 0);
  for (std::size_t k = 0; k < nodes_.size(); k++) {
    const Known& node = nodes_[k];
    const bool below = node.parent >= 0 && (below_a_leaf[node.parent] || is_leaf[node.parent]);
    below_a_leaf[k] = below;
    if (below) {
      y_pred[k] = y_pred[node.parent];
    } else if (node.parent < 0 || !(settings.lambda > 0)) {
      y_pred[k] = node.mean;
    } else {
      const Known& parent = nodes_[node.parent];
      y_pred[k] = y_pred[node.parent] + (node.mean - parent.mean) / (1 + settings.lambda / parent.size);
    }
    result.is_leaf[node.id] = !below && is_leaf[k];
    result.y_pred[node.id] = is_leaf[k] || node.left < 0 ? y_pred[k] : MISSING;
  }
  return result;
}

void change_leaves(Tree& tree, const LeafSettings& settings, const std::vector<int>& monotone) {
  if (!(settings.alpha > 0) && !(settings.lambda > 0)) {
    return;
  }
  const GrownTree::Leaves leaves = GrownTree(*tree.root, tree.nodes.size(), monotone).leaves(settings);
  std::vector<Node*> todo(1, tree.root);
  std::vector<char> stays(tree.nodes.size(), 0);
  while (!todo.empty()) {
    Node& node = *todo.back();
    todo.pop_back();
    stays[node.id] = 1;
    if (!leaves.is_leaf[node.id]) {
      todo.push_back(node.right);
      todo.push_back(node.left);
      continue;
    }
    if (!node.is_leaf) {
      node.make_leaf();
    }
    node.y_pred = leaves.y_pred[node.id];
  }
  // Without the nodes that are cut off. Daughters stay next to each other, as both go or neither.
  std::vector<std::unique_ptr<Node>> nodes;
  for (std::unique_ptr<Node>& node : tree.nodes) {
    if (stays[node->id]) {
      node->id = static_cast<int>(nodes.size());
      nodes.push_back(std::move(node));
    }
  }
  tree.nodes = std::move(nodes);
}

void check_leaves_can_change(const TrainingData& data, const Hooks& hooks, SplitRule rule, bool trims) {
  if (!data.is_a_regression) {
    throw std::invalid_argument("only the trees of a regression can be trimmed or shrunk: those of a classification predict classes, not numbers");
  }
  if (rule == SplitRule::ABSOLUTE) {
    throw std::invalid_argument("with the split rule of absolute errors, leaves predict medians, which cannot be trimmed or shrunk");
  }
  if (trims && (rule == SplitRule::POISSON || rule == SplitRule::RANK)) {
    throw std::invalid_argument("trimming judges splits by squared errors, which is not how this split rule chose them");
  }
  if (hooks.node_assign != nullptr || hooks.leaf_predict != nullptr) {
    throw std::invalid_argument("trees with a custom function for the predictions cannot be trimmed or shrunk, which is for leaves that predict an average");
  }
  if (hooks.prepare_tree != nullptr) {
    throw std::invalid_argument("trees with a prepare_tree_script cannot be trimmed or shrunk, as later trees may depend on the predictions of earlier ones");
  }
}

std::vector<double> errors_of_leaves(ForestModel& model, const std::vector<LeafSettings>& settings, int num_threads, const Poll& poll) {
  std::vector<std::unique_ptr<GrownTree>> trees(model.num_trees());
  std::vector<std::vector<double>> before(model.num_trees());
  ForestModel::parallel_for(model.num_trees(), num_threads, poll, [&](int t) {
    if (model.completed(t)) {
      before[t] = model.leaf_predictions(t);
      model.with_nodes(t, [&](Node& root) { trees[t].reset(new GrownTree(root, before[t].size(), model.settings().monotone)); });
    }
  });
  const auto set = [&](const LeafSettings* wanted) {
    ForestModel::parallel_for(model.num_trees(), num_threads, wanted == nullptr ? Poll([] {}) : poll, [&](int t) {
      if (trees[t] != nullptr) {
        model.set_leaf_predictions(t, wanted == nullptr ? before[t] : trees[t]->leaves(*wanted).y_pred);
      }
    });
  };
  std::vector<double> errors;
  try {
    for (const LeafSettings& wanted : settings) {
      set(&wanted);
      const OobSummary summary = oob_summary(model, 0, nullptr, model.has_oob_cost(), num_threads, poll);
      errors.push_back(model.has_oob_cost() ? summary.average_cost : summary.rmse);
    }
  } catch (...) {
    set(nullptr);
    throw;
  }
  set(nullptr);
  return errors;
}

}  // namespace yarf
