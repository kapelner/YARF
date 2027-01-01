// Isolation forests: see yarf_isolation.h, and ForestModel::path_lengths() in yarf_forest.h
#include "yarf_forest.h"

#include "yarf_isolation.h"
#include "yarf_math.h"
#include "yarf_options.h"

namespace yarf {

namespace {

const int ISOLATION_BLOCK = 256;  // rows at a time

// from the seed of the first tree, but changed, so that no tree has the same random numbers
Random isolation_rng(std::int64_t seed, int k) { return sampling_rng(tree_seeds(seed, 1)[0] ^ (std::int64_t{0x15017A7E} + k)); }

// A node of a finished tree, for rows with missing values. The daughters come after it
struct WayNode {
  int left = -1, right = -1;  // -1: a leaf
  int feature = -1;           // -1: a custom split
  double value = MISSING;
  double share_left = 0;  // of the observations of the sample in the node
  double length = 0;      // of a leaf: the path length
  bool on_missing = false, missing_right = false;
  LevelSet left_levels;
  const CustomSplit* custom = nullptr;
};

std::vector<WayNode> ways_of(const Node& root, const std::vector<double>& averages) {
  std::vector<WayNode> ways(1);
  std::vector<std::pair<const Node*, std::size_t>> todo(1, {&root, 0});
  while (!todo.empty()) {
    const Node& node = *todo.back().first;
    const std::size_t at = todo.back().second;
    todo.pop_back();
    if (node.is_leaf) {
      ways[at].length = node.depth - 1 + averages.at(static_cast<std::size_t>(node.nodeSize()));
      continue;
    }
    const std::size_t left = ways.size();
    ways.resize(left + 2);
    WayNode& way = ways[at];
    way.left = static_cast<int>(left);
    way.right = way.left + 1;
    way.share_left = static_cast<double>(node.left->nodeSize()) / node.nodeSize();
    way.feature = node.split_attribute;
    way.value = node.split_value;
    way.on_missing = node.split_on_missing;
    way.missing_right = node.send_missing_data_right;
    way.left_levels = node.left_levels;
    way.custom = node.custom_split.get();
    todo.push_back({node.right, left + 1});
    todo.push_back({node.left, left});
  }
  return ways;
}

}  // namespace

std::vector<double> isolation_responses(int n, std::int64_t seed) {
  Random rng = isolation_rng(seed, 0);
  std::vector<double> y(static_cast<std::size_t>(n));
  for (double& value : y) {
    value = rng.rand();
  }
  return y;
}

std::vector<int> isolation_donors(const std::vector<char>& is_missing, int j, std::int64_t seed) {
  std::vector<int> known, donors;
  for (std::size_t i = 0; i < is_missing.size(); i++) {
    if (is_missing[i] == 0) {
      known.push_back(static_cast<int>(i));
    }
  }
  if (known.empty()) {
    return donors;
  }
  Random rng = isolation_rng(seed, j + 1);
  for (char missing : is_missing) {
    if (missing != 0) {
      donors.push_back(known[static_cast<std::size_t>(rng.rand_int(static_cast<int>(known.size())))]);
    }
  }
  return donors;
}

std::vector<double> average_path_lengths(int max_n) {
  std::vector<double> result(static_cast<std::size_t>(std::max(max_n, 1)) + 1, 0.0);
  Sum harmonic;
  for (int n = 2; n <= max_n; n++) {
    harmonic.add(1.0 / (n - 1));
    result[static_cast<std::size_t>(n)] = 2 * harmonic.value() - 2.0 * (n - 1) / n;
  }
  return result;
}

PathLengths ForestModel::path_lengths(const double* X, int n_star, bool only_oob, int num_threads, const Poll& poll) const {
  if (only_oob && n_star != n()) {
    throw std::invalid_argument("only the training data can be out of bag");
  }
  std::vector<int> trees;  // fixed now: an asynchronous build may go on
  int largest = 1;
  for (int t = 0; t < forest_.num_trees; t++) {
    if (completed(t)) {
      trees.push_back(t);
      largest = std::max(largest, static_cast<int>(sample_of(t).size()));
    }
  }
  if (trees.empty()) {
    throw std::invalid_argument("there is no completed tree yet");
  }
  const std::vector<double> averages = average_path_lengths(largest);
  const bool any_missing = std::any_of(X, X + static_cast<std::size_t>(n_star) * static_cast<std::size_t>(p()), [](double x) { return is_missing(x); });
  // for each tree the path length of each leaf, by the number of the node, and that of a whole sample
  std::vector<std::vector<double>> of_leaves(trees.size());
  std::vector<std::vector<WayNode>> ways(any_missing ? trees.size() : 0);
  std::vector<double> of_samples(trees.size());
  parallel_for(static_cast<int>(trees.size()), num_threads, poll, [&](int k) {
    with_nodes(trees[k], [&](Node& root) {
      if (any_missing) {
        ways[k] = ways_of(root, averages);
      }
      std::vector<double>& lengths = of_leaves[k];
      of_samples[k] = averages.at(static_cast<std::size_t>(root.nodeSize()));
      std::vector<const Node*> todo(1, &root);
      while (!todo.empty()) {
        const Node& node = *todo.back();
        todo.pop_back();
        if (!node.is_leaf) {
          todo.push_back(node.left);
          todo.push_back(node.right);
          continue;
        }
        const std::size_t id = static_cast<std::size_t>(node.id);
        if (id >= lengths.size()) {
          lengths.resize(id + 1, MISSING);
        }
        lengths[id] = node.depth - 1 + averages.at(static_cast<std::size_t>(node.nodeSize()));
      }
    });
  });

  const Hooks hooks = this->hooks();
  // The length for a row with missing values. At a split of such a feature it goes on on both sides, which count by their shares of the sample, as in C4.5 (Quinlan 1993). So it is the mean over what the value could be.
  const auto length_on_both_sides = [&](const std::vector<WayNode>& of_tree, const double* x, std::vector<std::pair<int, double>>& todo) {
    Sum sum;
    todo.assign(1, {0, 1.0});
    while (!todo.empty()) {
      const WayNode& way = of_tree[static_cast<std::size_t>(todo.back().first)];
      const double share = todo.back().second;
      todo.pop_back();
      if (way.left < 0) {
        sum.add(share * way.length);
        continue;
      }
      bool right = false;
      if (way.custom != nullptr) {  // decides for itself what a missing value means
        char answer = 0;
        call_hook("split_direction_script", hooks.split_direction, x, p(), 1, *way.custom, &answer);
        right = answer != 0;
      } else {
        const double value = x[way.feature];
        if (is_missing(value) && !way.on_missing) {
          todo.push_back({way.right, share * (1 - way.share_left)});
          todo.push_back({way.left, share * way.share_left});
          continue;
        }
        right = way.on_missing ? is_missing(value) == way.missing_right : !way.left_levels.empty() ? !way.left_levels.has(value) : !(value <= way.value);
      }
      todo.push_back({right ? way.right : way.left, share});
    }
    return sum.value();
  };
  PathLengths result;
  const std::size_t num_rows = static_cast<std::size_t>(n_star);
  result.means.assign(num_rows, MISSING);
  result.scores.assign(num_rows, MISSING);
  result.num_trees.assign(num_rows, 0);
  parallel_for((n_star + ISOLATION_BLOCK - 1) / ISOLATION_BLOCK, num_threads, poll, [&](int b) {
    const int begin = b * ISOLATION_BLOCK, size = std::min(n_star, begin + ISOLATION_BLOCK) - begin;
    std::vector<double> rows(static_cast<std::size_t>(size) * static_cast<std::size_t>(p()));
    for (int j = 0; j < p(); j++) {
      for (int i = 0; i < size; i++) {
        rows[static_cast<std::size_t>(i) * p() + j] = X[static_cast<std::size_t>(j) * num_rows + begin + i];
      }
    }
    std::vector<Sum> sums(static_cast<std::size_t>(size)), sums_of_samples(static_cast<std::size_t>(size));
    std::vector<std::uint32_t> positions(static_cast<std::size_t>(size));
    std::vector<const Node*> nodes;
    std::vector<char> incomplete(static_cast<std::size_t>(size), 0);
    for (int i = 0; any_missing && i < size; i++) {
      const double* x = rows.data() + static_cast<std::size_t>(i) * static_cast<std::size_t>(p());
      incomplete[static_cast<std::size_t>(i)] = std::any_of(x, x + p(), [](double value) { return is_missing(value); });
    }
    std::vector<std::pair<int, double>> todo;
    for (std::size_t k = 0; k < trees.size(); k++) {
      const int t = trees[k];
      if (!flat_[t].nodes.empty()) {
        locate(t, rows.data(), size, positions.data());
      } else {  // custom splits
        leaves_of(t, rows.data(), size, hooks, nodes);
        std::transform(nodes.begin(), nodes.end(), positions.begin(), [](const Node* leaf) { return static_cast<std::uint32_t>(leaf->id); });
      }
      const std::vector<char>& is_oob = out_of_bag(t);
      for (int i = 0; i < size; i++) {
        if (only_oob && !is_oob[static_cast<std::size_t>(begin + i)]) {
          continue;
        }
        sums[static_cast<std::size_t>(i)].add(incomplete[static_cast<std::size_t>(i)] ? length_on_both_sides(ways[k], rows.data() + static_cast<std::size_t>(i) * static_cast<std::size_t>(p()), todo)
                                                                                      : of_leaves[k][positions[static_cast<std::size_t>(i)]]);
        sums_of_samples[static_cast<std::size_t>(i)].add(of_samples[k]);
        result.num_trees[static_cast<std::size_t>(begin + i)]++;
      }
    }
    for (int i = 0; i < size; i++) {
      const std::size_t row = static_cast<std::size_t>(begin + i);
      const double sum = sums[static_cast<std::size_t>(i)].value(), of_sample = sums_of_samples[static_cast<std::size_t>(i)].value();
      if (result.num_trees[row] > 0) {
        result.means[row] = sum / result.num_trees[row];
      }
      if (of_sample > 0) {
        result.scores[row] = exp_of(-0.69314718055994531 * (sum / of_sample));
      }
    }
  });
  return result;
}

}  // namespace yarf
