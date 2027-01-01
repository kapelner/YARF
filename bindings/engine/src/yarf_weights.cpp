// The leaves of rows in all trees: ForestModel::visit_leaves(), see yarf_forest.h
#include "yarf_forest.h"

namespace yarf {

namespace {

const int ROWS_OF_LEAVES = 256;  // at a time

// The observations in the leaves of a tree, where they are: with 50000 observations and 500 trees, a copy would take 100 MB
struct LeavesOfTree {
  const Tree* tree = nullptr;        // with nodes
  const int* rows = nullptr;         // without: the observations of all leaves, one leaf after the other,
  std::vector<std::uint32_t> first;  // and for each node, by position, where those of the leaf begin
  std::vector<std::uint32_t> size;
  const std::vector<double>* weights = nullptr;
};

}  // namespace

void ForestModel::visit_leaves(const double* X, int n_star, bool only_oob, int num_threads, const Poll& poll, const std::function<LeavesVisitor()>& new_visitor) {
  std::vector<int> trees;  // fixed now: an asynchronous build may go on
  for (int t = 0; t < forest_.num_trees; t++) {
    if (completed(t)) {
      trees.push_back(t);
    }
  }
  if (trees.empty()) {
    throw std::invalid_argument("there is no completed tree yet");
  }
  if (only_oob && n_star != n()) {
    throw std::logic_error("only the training data can be out of bag");
  }
  const Hooks hooks = this->hooks();
  std::vector<LeavesOfTree> leaves_of_trees(trees.size());
  parallel_for(static_cast<int>(trees.size()), num_threads, poll, [&](int k) {
    const int t = trees[k];
    LeavesOfTree& leaves = leaves_of_trees[k];
    leaves.weights = forest_.trees[t]->row_weights();
    const FlatTree& flat = flat_[t];
    std::lock_guard<std::mutex> lock(node_mutexes_[t]);
    if (!dropped_[t]) {
      leaves.tree = forest_.trees[t].get();
      return;
    }
    leaves.rows = flat.rows.data();
    leaves.first.resize(flat.nodes.size());
    leaves.size.resize(flat.nodes.size());
    std::uint32_t next = 0;
    std::vector<std::uint32_t> todo(1, 0);
    while (!todo.empty()) {  // from left to right, as in FlatTree::rows
      const std::uint32_t i = todo.back();
      todo.pop_back();
      if (flat.nodes[i].left != i) {
        todo.push_back(flat.nodes[i].left + 1);
        todo.push_back(flat.nodes[i].left);
        continue;
      }
      leaves.first[i] = next;
      leaves.size[i] = flat.sizes[i] & 0x7FFFFFFFu;  // the highest bit is not a part of the size
      next += leaves.size[i];
    }
  });

  parallel_for((n_star + ROWS_OF_LEAVES - 1) / ROWS_OF_LEAVES, num_threads, poll, [&](int b) {
    const int begin = b * ROWS_OF_LEAVES, size = std::min(n_star, begin + ROWS_OF_LEAVES) - begin;
    std::vector<double> rows(static_cast<std::size_t>(size) * p());
    for (int j = 0; j < p(); j++) {
      for (int i = 0; i < size; i++) {
        rows[static_cast<std::size_t>(i) * p() + j] = X[static_cast<std::size_t>(j) * n_star + begin + i];
      }
    }
    // the leaves of all rows of the block in all trees, tree by tree
    std::vector<std::uint32_t> positions(trees.size() * size);
    std::vector<const Node*> nodes;
    for (std::size_t k = 0; k < trees.size(); k++) {
      if (!flat_[trees[k]].nodes.empty()) {
        locate(trees[k], rows.data(), size, positions.data() + k * size);
      } else {
        leaves_of(trees[k], rows.data(), size, hooks, nodes);
        std::transform(nodes.begin(), nodes.end(), positions.begin() + k * size, [](const Node* leaf) { return static_cast<std::uint32_t>(leaf->id); });
      }
    }
    const LeavesVisitor visit = new_visitor();
    std::vector<LeafOfRow> of_row;
    for (int i = 0; i < size; i++) {
      of_row.clear();
      for (std::size_t k = 0; k < trees.size(); k++) {
        if (only_oob && !out_of_bag(trees[k])[begin + i]) {
          continue;
        }
        const LeavesOfTree& leaves = leaves_of_trees[k];
        const std::uint32_t position = positions[k * size + i];
        LeafOfRow leaf;
        leaf.weights = leaves.weights;
        if (leaves.tree == nullptr) {
          leaf.rows = leaves.rows + leaves.first[position];
          leaf.num = leaves.size[position];
        } else {
          const std::vector<int>& of_leaf = leaves.tree->nodes[position]->own_indices;
          leaf.rows = of_leaf.data();
          leaf.num = of_leaf.size();
        }
        of_row.push_back(leaf);
      }
      visit(begin + i, of_row);
    }
  });
}

}  // namespace yarf
