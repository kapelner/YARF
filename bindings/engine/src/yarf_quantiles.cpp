// Quantile regression forests: ForestModel::quantiles(), see yarf_forest.h
#include "yarf_forest.h"

#include "yarf_math.h"

namespace yarf {

namespace {

const int QUANTILE_BLOCK = 256;  // rows at a time
// Cumulated weights are sums of numbers like 1 / 3, so one that is exactly alpha could be rounded to less and give the next response. So a weight that is short of it by this share of all counts as reaching it.
const double QUANTILE_TOLERANCE = 1e-12;

// The observations in the leaves of a tree, where they are: with 50000 observations and 500 trees, a copy would take 100 MB
struct LeavesOfTree {
  const Tree* tree = nullptr;        // with nodes
  const int* rows = nullptr;         // without: the observations of all leaves, one leaf after the other,
  std::vector<std::uint32_t> first;  // and for each node, by position, where those of the leaf begin
  std::vector<std::uint32_t> size;
  const std::vector<double>* weights = nullptr;
};

// The distribution of the responses for one row: the weight of each distinct response, and which ones have any
struct WeightedResponses {
  std::vector<double> weights;
  std::vector<int> used;

  void add(int place, double weight) {
    if (weights[place] == 0) {
      used.push_back(place);
    }
    weights[place] += weight;
  }
  void clear() {
    for (int place : used) {
      weights[place] = 0;
    }
    used.clear();
  }
  // so that used is ascending
  void sort() {
    if (used.size() < weights.size() / 16) {
      std::sort(used.begin(), used.end());
      return;
    }
    used.clear();
    for (std::size_t place = 0; place < weights.size(); place++) {
      if (weights[place] != 0) {
        used.push_back(static_cast<int>(place));
      }
    }
  }
};

}  // namespace

std::vector<double> ForestModel::quantiles(const double* X, int n_star, const std::vector<double>& alphas, int num_threads, const Poll& poll) {
  const TrainingData& data = forest_.data;
  if (!data.is_a_regression) {
    throw std::invalid_argument("only a regression has quantiles");
  }
  if (std::any_of(alphas.begin(), alphas.end(), [](double alpha) { return !(alpha >= 0 && alpha <= 1); })) {
    throw std::invalid_argument("the quantiles must be between 0 and 1");
  }
  std::vector<int> trees;  // fixed now: an asynchronous build may go on
  for (int t = 0; t < forest_.num_trees; t++) {
    if (completed(t)) {
      trees.push_back(t);
    }
  }
  if (trees.empty()) {
    throw std::invalid_argument("there is no completed tree yet");
  }
  // the distinct responses, and the place of each observation among them; -1: missing
  std::vector<double> responses;
  std::copy_if(data.y.data(), data.y.data() + n(), std::back_inserter(responses), [](double y) { return !is_missing(y); });
  std::sort(responses.begin(), responses.end());
  responses.erase(std::unique(responses.begin(), responses.end()), responses.end());
  std::vector<int> places(n());
  for (int i = 0; i < n(); i++) {
    places[i] = is_missing(data.y[i]) ? -1 : static_cast<int>(std::lower_bound(responses.begin(), responses.end(), data.y[i]) - responses.begin());
  }
  std::vector<std::size_t> ascending(alphas.size());
  for (std::size_t k = 0; k < alphas.size(); k++) {
    ascending[k] = k;
  }
  std::sort(ascending.begin(), ascending.end(), [&](std::size_t a, std::size_t b) { return alphas[a] < alphas[b]; });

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

  std::vector<double> result(alphas.size() * static_cast<std::size_t>(n_star), MISSING);
  parallel_for((n_star + QUANTILE_BLOCK - 1) / QUANTILE_BLOCK, num_threads, poll, [&](int b) {
    const int begin = b * QUANTILE_BLOCK, size = std::min(n_star, begin + QUANTILE_BLOCK) - begin;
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
    WeightedResponses distribution;
    distribution.weights.assign(responses.size(), 0);
    for (int i = 0; i < size; i++) {
      int num_used = 0;  // trees that know a response in the leaf
      for (std::size_t k = 0; k < trees.size(); k++) {
        const LeavesOfTree& leaves = leaves_of_trees[k];
        const std::uint32_t position = positions[k * size + i];
        const int* first = nullptr;
        std::size_t num = 0;
        if (leaves.tree == nullptr) {
          first = leaves.rows + leaves.first[position];
          num = leaves.size[position];
        } else {
          const std::vector<int>& of_leaf = leaves.tree->nodes[position]->own_indices;
          first = of_leaf.data();
          num = of_leaf.size();
        }
        double total = 0, num_known = 0;
        for (std::size_t l = 0; l < num; l++) {
          if (places[first[l]] >= 0) {
            total += leaves.weights == nullptr ? 1 : (*leaves.weights)[first[l]];
            num_known++;
          }
        }
        if (num_known == 0) {
          continue;
        }
        num_used++;
        const bool weighted = leaves.weights != nullptr && total > 0;  // if all have weight 0, they count the same, as in class_shares()
        const double share = 1 / num_known;
        for (std::size_t l = 0; l < num; l++) {
          const int place = places[first[l]];
          const double weight = weighted ? (*leaves.weights)[first[l]] / total : share;
          if (place >= 0 && weight > 0) {
            distribution.add(place, weight);
          }
        }
      }
      if (num_used == 0) {
        continue;
      }
      // One pass through the responses for all quantiles, in ascending order, so they cannot cross
      distribution.sort();
      Sum cumulated;
      std::size_t at = 0;
      cumulated.add(distribution.weights[distribution.used[0]]);
      for (std::size_t k : ascending) {
        while (at + 1 < distribution.used.size() && cumulated.value() < (alphas[k] - QUANTILE_TOLERANCE) * num_used) {
          cumulated.add(distribution.weights[distribution.used[++at]]);
        }
        result[k * static_cast<std::size_t>(n_star) + begin + i] = responses[distribution.used[at]];
      }
      distribution.clear();
    }
  });
  return result;
}

}  // namespace yarf
