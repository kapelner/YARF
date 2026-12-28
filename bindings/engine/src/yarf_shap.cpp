// SHAP values: see yarf_shap.h
#include "yarf_forest.h"

#include "yarf_math.h"
#include "yarf_shap.h"

namespace yarf {

namespace {

// The points and weights of Gauss and Legendre for integrals over [0, 1], exact for polynomials of degree 2 num - 1. Without cosines, whose last digit depends on the system: the roots of a Legendre polynomial lie
// between those of the one before.
struct GaussLegendre {
  std::vector<double> t, weights;

  explicit GaussLegendre(int num) {
    // the polynomial of this degree and its derivative at x by their recurrence
    const auto legendre = [](int degree, double x, double* derivative) {
      double before = 1, now = x;
      for (int k = 2; k <= degree; k++) {
        const double next = ((2 * k - 1) * x * now - (k - 1) * before) / k;
        before = now;
        now = next;
      }
      if (derivative != nullptr) {
        *derivative = degree * (x * now - before) / (x * x - 1);
      }
      return now;
    };
    std::vector<double> roots = {0};
    for (int degree = 2; degree <= num; degree++) {
      std::vector<double> next, ends = roots;
      ends.insert(ends.begin(), -1);
      ends.push_back(1);
      for (std::size_t i = 0; i + 1 < ends.size(); i++) {
        double low = ends[i], high = ends[i + 1];
        const bool rises = legendre(degree, high, nullptr) > 0;
        for (int step = 0; step < 100; step++) {
          const double middle = (low + high) / 2;
          (((legendre(degree, middle, nullptr) > 0) == rises) ? high : low) = middle;
        }
        next.push_back((low + high) / 2);
      }
      roots = next;
    }
    for (double x : roots) {
      double derivative = 1;
      legendre(num, x, num == 1 ? nullptr : &derivative);
      t.push_back((1 + x) / 2);
      weights.push_back(1 / ((1 - x * x) * derivative * derivative));
    }
  }
};

// a tree with what the algorithm needs, nodes with parents first
struct ShapTree {
  struct Split {
    int left = -1, right = -1;  // -1: a leaf
    int player = -1;
    double left_share = 0, right_share = 0;  // of the observations of the node
    int leaf = -1;                           // its number, for the values
    // the rule, as in Node
    int attribute = -1;
    bool on_missing = false, missing_right = false;
    double split_value = 0;
    const Node* custom = nullptr;  // for custom splits, and those of the levels of a factor in groups
  };
  std::vector<Split> nodes;
  std::vector<double> values;    // of the leaves, num_outputs for each
  std::vector<double> shares;    // of the classes, for each node: see ForestModel::class_shares(). Only while the tree is prepared
  std::vector<double> baseline;  // the mean over the sample
  int depth = 0;
  const GaussLegendre* points = nullptr;  // enough for the longest path
};

class Shap {
 public:
  Shap(const ForestModel& model, const Hooks& hooks, const std::vector<int>& player_of, int num_players, int num_outputs, int num_classes)
      : model_(model), hooks_(hooks), player_of_(player_of), num_players_(num_players), num_outputs_(num_outputs), num_classes_(num_classes) {}

  // how many points a tree of this depth needs: half of the players on its longest path
  int num_points(int depth) const { return std::max(1, (std::min(depth - 1, num_players_) + 1) / 2); }

  ShapTree prepare(const Node& root) const {
    ShapTree tree;
    if (num_classes_ > 0) {
      tree.shares = model_.class_shares(root.tree->tree_num, num_classes_);
    }
    add(tree, root, 1);
    tree.shares = std::vector<double>();
    tree.baseline.assign(num_outputs_, 0);
    std::vector<double> shares(tree.nodes.size(), 1);
    for (std::size_t k = 0; k < tree.nodes.size(); k++) {
      const ShapTree::Split& s = tree.nodes[k];
      if (s.left < 0) {
        for (int l = 0; l < num_outputs_; l++) {
          tree.baseline[l] += shares[k] * tree.values[static_cast<std::size_t>(s.leaf) * num_outputs_ + l];
        }
      } else {
        shares[s.left] = shares[k] * s.left_share;
        shares[s.right] = shares[k] * s.right_share;
      }
    }
    return tree;
  }

  // Adds the values of one tree for the row x to `result`, players x outputs. `memory`: used again
  //
  // If a leaf with the value v is reached by a path with the players i, whose splits x follows (o_i = 1) or not (0), and whose daughters have the share z_i of the observations of their nodes, then
  // what a set S of players predicts by this leaf is v times the product of o_i for i in S and of z_i for the others. With m players on the path, the weight s! (m - s - 1)! / m! of a set of size s is
  // the integral of t^s (1 - t)^(m - s - 1) over [0, 1]. So the value of player j is the integral of
  //   v (o_j - z_j) times the product over i != j of f_i(t), with f_i(t) = o_i t + z_i (1 - t).
  // This is a polynomial of degree m - 1, for which the quadrature of Gauss and Legendre with m / 2 points is exact. At each point, the sum over the leaves below a split is taken once for all of
  // them (the idea of Yu, Xu, Bifet and Read 2022, Linear TreeShap, https://arxiv.org/abs/2209.08192). f is never 0, and nothing is subtracted that could cancel, so deep trees lose no digits.
  struct Memory {
    std::vector<double> followed, share;  // o and z of each player on the path; 1 and 1 (f = 1) if it is not there
    std::vector<double> inverses;         // for each depth: 1 / f of the player of its split, before the split
    std::vector<double> products, sums;   // for each depth: the product of all f at each point, and its sums with the values of the leaves below, for each output
  };
  void explain(const ShapTree& tree, const double* x, Memory& memory, double* result) const {
    const std::size_t num_points = tree.points->t.size();
    memory.followed.assign(num_players_, 1);
    memory.share.assign(num_players_, 1);
    memory.products.assign((static_cast<std::size_t>(tree.depth) + 1) * num_points, 1);
    memory.inverses.resize((static_cast<std::size_t>(tree.depth) + 1) * num_points);
    memory.sums.resize((static_cast<std::size_t>(tree.depth) + 1) * num_points * num_outputs_);
    descend(tree, 0, 0, x, memory, result);
  }

 private:
  const ForestModel& model_;
  const Hooks& hooks_;
  const std::vector<int>& player_of_;  // of each feature
  const int num_players_, num_outputs_, num_classes_;

  // Class weights do not count, as in the probabilities that are explained
  double weight_of(const Node& node) const {
    if (node.tree->row_weights() == nullptr) {
      return node.nodeSize();
    }
    Sum sum;
    for (int row : node.indices()) {
      sum.add(model_.observation_weight(*node.tree, row));
    }
    return sum.value();
  }

  int add(ShapTree& tree, const Node& node, int depth) const {
    const int k = static_cast<int>(tree.nodes.size());
    tree.nodes.push_back(ShapTree::Split());
    tree.depth = std::max(tree.depth, depth);
    if (node.is_leaf) {
      tree.nodes[k].leaf = static_cast<int>(tree.values.size()) / num_outputs_;
      if (num_classes_ == 0) {
        tree.values.push_back(node.y_pred);
        return k;
      }
      const std::size_t at = static_cast<std::size_t>(node.id) * num_classes_;
      tree.values.insert(tree.values.end(), tree.shares.begin() + at, tree.shares.begin() + at + num_classes_);
      return k;
    }
    for (int j : features_of(node)) {
      if (tree.nodes[k].player >= 0 && tree.nodes[k].player != player_of_[j]) {
        throw std::invalid_argument("a split on several columns of the data belongs to none of them, so there are no SHAP values for forests with such custom splits");
      }
      tree.nodes[k].player = player_of_[j];
    }
    if (tree.nodes[k].player < 0) {
      throw std::invalid_argument("a custom split does not say which features it uses, which SHAP values need");
    }
    ShapTree::Split& split = tree.nodes[k];
    split.attribute = node.split_attribute;
    split.on_missing = node.split_on_missing;
    split.missing_right = node.send_missing_data_right;
    split.split_value = node.split_value;
    split.custom = node.custom_split || !node.left_levels.empty() ? &node : nullptr;
    const double left = weight_of(*node.left), right = weight_of(*node.right), both = left + right;
    // if nothing in the node has a weight, no observation can tell the shares
    tree.nodes[k].left_share = both > 0 ? left / both : 0.5;
    tree.nodes[k].right_share = both > 0 ? right / both : 0.5;
    const int l = add(tree, *node.left, depth + 1), r = add(tree, *node.right, depth + 1);
    tree.nodes[k].left = l;
    tree.nodes[k].right = r;
    return k;
  }

  // as goes_right() for a Node
  bool to_the_right(const ShapTree::Split& s, const double* x) const {
    if (s.custom != nullptr) {
      return next_node(*s.custom, x, model_.p(), hooks_) == s.custom->right;
    }
    const double value = x[s.attribute];
    return is_missing(value) ? s.missing_right : s.on_missing ? !s.missing_right : !(value <= s.split_value);
  }

  // Leaves the sums of node k at `depth` in the memory
  void descend(const ShapTree& tree, int k, std::size_t depth, const double* x, Memory& memory, double* result) const {
    const std::vector<double>&t = tree.points->t, &weights = tree.points->weights;
    const std::size_t num_points = t.size(), size = num_points * num_outputs_;
    const double* product = memory.products.data() + depth * num_points;
    double* sums = memory.sums.data() + depth * size;
    const ShapTree::Split& s = tree.nodes[k];
    if (s.left < 0) {
      for (int l = 0; l < num_outputs_; l++) {
        const double value = tree.values[static_cast<std::size_t>(s.leaf) * num_outputs_ + l];
        for (std::size_t q = 0; q < num_points; q++) {
          sums[l * num_points + q] = value * product[q];
        }
      }
      return;
    }
    std::fill(sums, sums + size, 0);
    const bool goes_right = to_the_right(s, x);
    double* product_below = memory.products.data() + (depth + 1) * num_points;
    const double* sums_below = memory.sums.data() + (depth + 1) * size;
    double* inverse = memory.inverses.data() + depth * num_points;
    const double followed = memory.followed[s.player], share = memory.share[s.player];
    for (std::size_t q = 0; q < num_points; q++) {
      inverse[q] = 1 / (followed * t[q] + share * (1 - t[q]));
    }
    for (bool right : {false, true}) {
      // splits on a player that is on the path already make one step with those before
      const double o = right == goes_right ? followed : 0, z = share * (right ? s.right_share : s.left_share);
      if (o == 0 && z == 0) {
        continue;  // nobody gets here, whatever is known
      }
      for (std::size_t q = 0; q < num_points; q++) {
        product_below[q] = product[q] * (o * t[q] + z * (1 - t[q])) * inverse[q];
      }
      memory.followed[s.player] = o;
      memory.share[s.player] = z;
      descend(tree, right ? s.right : s.left, depth + 1, x, memory, result);
      memory.followed[s.player] = followed;
      memory.share[s.player] = share;
      for (std::size_t q = 0; q < num_points; q++) {
        // The leaves below count with this step, and not any more with that of the split above on the same player
        const double factor = weights[q] * ((o - z) / (o * t[q] + z * (1 - t[q])) - (followed - share) * inverse[q]);
        for (int l = 0; l < num_outputs_; l++) {
          const double sum = sums_below[l * num_points + q];
          result[static_cast<std::size_t>(l) * num_players_ + s.player] += factor * sum;
          sums[l * num_points + q] += sum;
        }
      }
    }
  }
};

}  // namespace

ShapValues shap_values(ForestModel& model, const double* X, int n_star, int num_classes, int num_threads, const Poll& poll) {
  const TrainingData& data = model.data();
  const Hooks hooks = model.current_hooks();
  if (hooks.aggregation != nullptr || hooks.leaf_predict != nullptr || (hooks.node_assign != nullptr && num_classes > 0) || model.num_outputs() > 1) {
    throw std::invalid_argument("SHAP values explain an average of the leaves, so not forests with a custom function for the aggregation, for predictions in a leaf, for the leaves of a classification or for "
                                "several numbers");
  }
  if ((num_classes == 0) != data.is_a_regression) {
    throw std::invalid_argument("SHAP values: the number of classes must be 0 for a regression, and only then");
  }
  std::vector<int> player_of(data.p);
  int num_players = 0;
  if (data.feature_groups.empty()) {
    num_players = data.p;
    for (int j = 0; j < data.p; j++) {
      player_of[j] = j;
    }
  } else {
    for (const std::vector<int>& group : data.feature_groups) {
      for (int j : group) {
        player_of[j] = num_players;
      }
      num_players++;
    }
  }
  ShapValues result;
  result.num_players = num_players;
  result.num_outputs = std::max(1, num_classes);
  const std::size_t width = static_cast<std::size_t>(num_players) * result.num_outputs;
  std::vector<int> trees;
  for (int t = 0; t < model.num_trees(); t++) {
    if (model.completed(t)) {
      if (data.is_a_regression != model.tree(t).is_a_regression) {
        throw std::invalid_argument("SHAP values: a prepare_tree_script has made regression trees for a classification, or the other way round");
      }
      trees.push_back(t);
    }
  }
  if (trees.empty()) {
    throw std::invalid_argument("there is no completed tree yet");
  }
  const Shap shap(model, hooks, player_of, num_players, result.num_outputs, num_classes);
  std::vector<double> sums(width * n_star, 0);  // row by row
  std::vector<Sum> baseline(result.num_outputs);
  std::vector<std::unique_ptr<const GaussLegendre>> points;  // with 1, 2, ... points
  // Some trees at a time, always added in the same order. A tree is prepared by one thread and used for blocks of rows by all.
  const std::size_t TOGETHER = 16;
  const int BLOCK_SIZE = 64;
  for (std::size_t first = 0; first < trees.size(); first += TOGETHER) {
    const std::size_t num = std::min(TOGETHER, trees.size() - first);
    std::vector<ShapTree> prepared(num);
    ForestModel::parallel_for(static_cast<int>(num), num_threads, poll, [&](int k) { prepared[k] = shap.prepare(*model.tree(trees[first + k]).root); });
    for (ShapTree& tree : prepared) {
      const std::size_t num_points = static_cast<std::size_t>(shap.num_points(tree.depth));
      while (points.size() < num_points) {
        points.emplace_back(new GaussLegendre(static_cast<int>(points.size()) + 1));
      }
      tree.points = points[num_points - 1].get();
      for (int l = 0; l < result.num_outputs; l++) {
        baseline[l].add(tree.baseline[l]);
      }
    }
    ForestModel::parallel_for((n_star + BLOCK_SIZE - 1) / BLOCK_SIZE, num_threads, poll, [&](int b) {
      Shap::Memory memory;
      std::vector<double> rows, of_tree(width);
      const int begin = b * BLOCK_SIZE, end = std::min(n_star, begin + BLOCK_SIZE);
      for (int i = begin; i < end; i++) {
        for (int j = 0; j < data.p; j++) {
          rows.push_back(X[static_cast<std::size_t>(j) * n_star + i]);
        }
      }
      for (const ShapTree& tree : prepared) {
        for (int i = begin; i < end; i++) {
          std::fill(of_tree.begin(), of_tree.end(), 0);
          shap.explain(tree, rows.data() + static_cast<std::size_t>(i - begin) * data.p, memory, of_tree.data());
          for (std::size_t w = 0; w < width; w++) {
            sums[static_cast<std::size_t>(i) * width + w] += of_tree[w];
          }
        }
      }
    });
  }
  const double num_trees = static_cast<double>(trees.size());
  for (const Sum& sum : baseline) {
    result.baseline.push_back(sum.value() / num_trees);
  }
  result.values.resize(sums.size());
  for (int i = 0; i < n_star; i++) {
    for (std::size_t w = 0; w < width; w++) {
      result.values[w * n_star + i] = sums[static_cast<std::size_t>(i) * width + w] / num_trees;
    }
  }
  return result;
}

}  // namespace yarf
