// Grows a tree: build_tree(), and the default costs and predictions.
//
// Trees are grown as in CART (Breiman, Friedman, Olshen and Stone 1984, Classification and regression trees, https://doi.org/10.1201/9781315139470), with
// random features tried in each node (Breiman 2001, Random forests, https://doi.org/10.1023/A:1010933404324). Missing values are "incorporated in
// attributes" (MIA: Twala, Jones and Hand 2008, Good methods for coping with missing data in decision trees,
// https://doi.org/10.1016/j.patrec.2008.01.010): each split is tried with them on the left and on the right, and so is the split on whether the value is missing.
//
// There are four ways to find the split of a node, all with the same result where they overlap:
// - by scores, if costs, split values and the choice are the default: score() for each feature, then choose()
// - with nodes, for custom costs or split values: try_with_nodes() makes both daughters for every split
// - by scores of a few random splits, for extremely randomized trees with default costs: find_random_split()
// - with candidates, if a custom function must see all splits, or with weights: find_candidate()
#include "yarf_forest.h"
#include "yarf_custom_functions.h"
#include "yarf_honest.h"
#include "yarf_math.h"

#include <deque>
#include <iterator>
#include <numeric>

// YARF_COLD: for what only some forests need, kept out of the functions that all of them spend their time in. YARF_INLINE: for what is called so often in several places that a call would cost too much
#if defined(__GNUC__)
#define YARF_COLD __attribute__((noinline))
#define YARF_INLINE inline __attribute__((always_inline))
#else
#define YARF_COLD
#define YARF_INLINE inline
#endif

namespace yarf {

double sum_sq_err(const std::vector<double>& ys) {
  double sum = 0;
  for (double y : ys) {
    sum += y;
  }
  const double mean = sum / static_cast<double>(ys.size());
  double sse = 0;
  for (double y : ys) {
    sse += (y - mean) * (y - mean);
  }
  return sse;
}

double gini(const std::vector<double>& ys) {
  std::vector<double> sorted(ys);
  std::sort(sorted.begin(), sorted.end());
  const double n = static_cast<double>(ys.size());
  double sum = 0;
  for (std::size_t i = 0; i < sorted.size();) {
    std::size_t end = i + 1;
    while (end < sorted.size() && sorted[end] == sorted[i]) {
      end++;
    }
    const double count = static_cast<double>(end - i);
    sum += count * (n - count);
    i = end;
  }
  return sum / (n * n);
}

// none if there are no values
std::vector<double> modes_of(const std::vector<double>& values) {
  // classes are small whole numbers: count them
  const int MAX_CLASS = 255;
  int counts[MAX_CLASS + 1] = {0};
  bool countable = true;
  int last = 0;
  for (double value : values) {
    if (!(value >= 0 && value <= MAX_CLASS) || value != static_cast<int>(value)) {
      countable = false;
      break;
    }
    const int k = static_cast<int>(value);
    counts[k]++;
    last = std::max(last, k);
  }
  std::vector<double> modes;  // in ascending order
  if (countable) {
    const int largest = *std::max_element(counts, counts + last + 1);
    for (int k = 0; k <= last && largest > 0; k++) {
      if (counts[k] == largest) {
        modes.push_back(k);
      }
    }
  } else {
    std::vector<double> sorted(values);
    std::sort(sorted.begin(), sorted.end());
    std::size_t largest = 0;
    for (std::size_t i = 0; i < sorted.size();) {
      std::size_t end = i + 1;
      while (end < sorted.size() && sorted[end] == sorted[i]) {
        end++;
      }
      if (end - i > largest) {
        largest = end - i;
        modes.clear();
      }
      if (end - i == largest) {
        modes.push_back(sorted[i]);
      }
      i = end;
    }
  }
  return modes;
}

double random_mode(const std::vector<double>& values, Random& rng) {
  const std::vector<double> modes = modes_of(values);
  return modes.empty() ? MISSING : modes[rng.rand_int(static_cast<int>(modes.size()))];
}

namespace {

// the total weight of each value, in ascending order
std::map<double, double> weights_of_values(const std::vector<double>& values, const std::vector<double>& weights) {
  std::map<double, double> totals;
  for (std::size_t i = 0; i < values.size(); i++) {
    totals[is_missing(values[i]) ? 0 : values[i]] += weights[i];  // as class_of() does
  }
  return totals;
}

double total_of(const std::vector<double>& values) {
  double sum = 0;
  for (double value : values) {
    sum += value;
  }
  return sum;
}

}  // namespace

double weighted_mean(const std::vector<double>& ys, const std::vector<double>& weights) {
  double sum = 0;
  for (std::size_t i = 0; i < ys.size(); i++) {
    sum += weights[i] * ys[i];
  }
  return sum / total_of(weights);
}

double weighted_sum_sq_err(const std::vector<double>& ys, const std::vector<double>& weights) {
  const double mean = weighted_mean(ys, weights);
  double sse = 0;
  for (std::size_t i = 0; i < ys.size(); i++) {
    sse += weights[i] * ((ys[i] - mean) * (ys[i] - mean));
  }
  return sse;
}

double weighted_gini(const std::vector<double>& ys, const std::vector<double>& weights) {
  const double total = total_of(weights);
  double sum = 0;
  for (const auto& of_class : weights_of_values(ys, weights)) {
    sum += of_class.second * (total - of_class.second);
  }
  return sum / (total * total);
}

std::vector<double> weighted_modes_of(const std::vector<double>& values, const std::vector<double>& weights) {
  const std::map<double, double> totals = weights_of_values(values, weights);
  double largest = 0;
  for (const auto& of_value : totals) {
    largest = std::max(largest, of_value.second);
  }
  std::vector<double> modes;
  for (const auto& of_value : totals) {
    if (of_value.second == largest) {
      modes.push_back(of_value.first);
    }
  }
  return modes;
}

double weighted_median(const std::vector<double>& ys, const std::vector<double>& weights) {
  std::vector<std::pair<double, double>> sorted;
  for (std::size_t i = 0; i < ys.size(); i++) {
    const double weight = weights.empty() ? 1 : weights[i];
    if (weight > 0) {
      sorted.emplace_back(ys[i], weight);
    }
  }
  if (sorted.empty()) {
    return MISSING;
  }
  std::sort(sorted.begin(), sorted.end());
  double total = 0, below = 0;
  for (const auto& entry : sorted) {
    total += entry.second;
  }
  for (std::size_t k = 0; k + 1 < sorted.size(); k++) {
    below += sorted[k].second;
    if (below * 2 > total) {
      return sorted[k].first;
    }
    if (below * 2 == total) {
      return sorted[k].first / 2 + sorted[k + 1].first / 2;
    }
  }
  return sorted.back().first;
}

std::vector<double> balanced_class_weights(const std::vector<double>& y, int num_classes, const std::vector<double>& weights) {
  std::vector<double> result(num_classes, 0);
  double total = 0;
  for (std::size_t i = 0; i < y.size(); i++) {
    if (!is_missing(y[i])) {
      const double weight = weights.empty() ? 1 : weights[i];
      result.at(static_cast<std::size_t>(y[i]) - 1) += weight;
      total += weight;
    }
  }
  const double num_present = static_cast<double>(std::count_if(result.begin(), result.end(), [](double weight) { return weight > 0; }));
  for (double& weight : result) {
    weight = weight > 0 ? total / (num_present * weight) : 1;
  }
  return result;
}

double value_of_leaf(const Tree& tree, const std::vector<int>& rows, SplitRule rule) {
  const double* y = tree.responses();
  const std::vector<double>* weights = tree.row_weights();
  std::vector<double> ys, ws;
  for (int row : rows) {
    ys.push_back(tree.is_a_regression ? y[row] : y[row] == 2 ? 1 : 0);
    if (weights != nullptr) {
      ws.push_back((*weights)[static_cast<std::size_t>(row)]);
    }
  }
  if (rule == SplitRule::ABSOLUTE) {
    return weighted_median(ys, ws);
  }
  return weights != nullptr ? weighted_mean(ys, ws) : total_of(ys) / static_cast<double>(ys.size());
}

void separate_bounds(const Node& node, const std::vector<int>& monotone, double left_value, double right_value, Bounds& left, Bounds& right) {
  const int sign = node.split_on_missing || node.custom_split ? 0 : monotone[static_cast<std::size_t>(node.split_attribute)];
  if (sign != 0) {
    // Within the bounds of the node (left and right still are these), or a prediction below could not be within its own. Only the estimating half of an honest tree, which did not choose the split, can have daughters outside of them.
    const double middle = left.clip(left_value / 2 + right_value / 2);
    Bounds &lower = sign > 0 ? left : right, &upper = sign > 0 ? right : left;
    lower.high = std::min(lower.high, middle);
    upper.low = std::max(upper.low, middle);
  }
}

std::vector<double> bounded_values(const Node& root, std::size_t num_ids, const std::vector<int>& monotone, SplitRule rule) {
  std::vector<double> values(num_ids, MISSING);
  std::vector<Bounds> bounds(num_ids);
  std::vector<const Node*> todo(1, &root);
  values[static_cast<std::size_t>(root.id)] = value_of_leaf(*root.tree, root.indices(), rule);
  while (!todo.empty()) {
    const Node& node = *todo.back();
    todo.pop_back();
    const std::size_t id = static_cast<std::size_t>(node.id);
    if (!node.is_leaf) {
      const std::size_t left = static_cast<std::size_t>(node.left->id), right = static_cast<std::size_t>(node.right->id);
      values[left] = value_of_leaf(*root.tree, node.left->indices(), rule);
      values[right] = value_of_leaf(*root.tree, node.right->indices(), rule);
      bounds[left] = bounds[right] = bounds[id];
      separate_bounds(node, monotone, values[left], values[right], bounds[left], bounds[right]);
      todo.push_back(node.left);
      todo.push_back(node.right);
    }
    values[id] = bounds[id].clip(values[id]);
  }
  return values;
}

double vote_of_share(const Tree& tree, double share) {
  if (std::abs(share - 0.5) > 1e-12) {
    return share > 0.5 ? 2 : 1;
  }
  unsigned drawn = 0;
  for (int row : tree.bootstrap_indices) {
    drawn ^= static_cast<unsigned>(row);
  }
  return 1 + static_cast<double>(drawn & 1);
}

void check_weights(const std::vector<double>& weights, int n, const std::string& whose) {
  bool any = false;
  for (double weight : weights) {
    if (!std::isfinite(weight) || weight < 0) {
      throw std::invalid_argument(whose + " must be finite numbers and not negative");
    }
    any = any || weight > 0;
  }
  if (weights.size() != static_cast<std::size_t>(n) || !any) {
    throw std::invalid_argument(whose + " must be a number for each row of the training data, not all 0");
  }
}

// some features at a time, so that a thread need not be woken up for each
void FeatureRanks::for_features(const TrainingData& data, int num_threads, const std::function<void(int)>& f) {
  const int at_a_time = 16, num_parts = (data.p + at_a_time - 1) / at_a_time;
  if (static_cast<double>(data.n) * data.p < 50000) {
    num_threads = 1;  // starting threads would take longer
  }
  ForestModel::parallel_for(num_parts, num_threads, [] {}, [&](int part) {
    for (int j = part * at_a_time; j < std::min(data.p, (part + 1) * at_a_time); j++) {
      f(j);
    }
  });
}

void FeatureRanks::compute(const TrainingData& data, int num_threads) {
  features_.resize(data.p);
  // some features at a time, so that the memory to sort them is allocated once for all of these
  const int at_a_time = 16, num_parts = (data.p + at_a_time - 1) / at_a_time;
  if (static_cast<double>(data.n) * data.p < 50000) {
    num_threads = 1;  // starting threads would take longer
  }
  ForestModel::parallel_for(num_parts, num_threads, [] {}, [&](int part) {
    std::vector<std::pair<double, int>> sorted;
    std::vector<double> values;  // of the feature: sorted and distinct
    for (int j = part * at_a_time; j < std::min(data.p, (part + 1) * at_a_time); j++) {
      Feature& feature = features_[j];
      feature.ranks.assign(data.n, MISSING_RANK);
      values.clear();
      sorted.clear();
      for (int i = 0; i < data.n; i++) {
        if (!is_missing(data.X(i, j))) {
          sorted.push_back(std::make_pair(data.X(i, j), i));
        }
      }
      feature.missing = sorted.size() < static_cast<std::size_t>(data.n);
      std::sort(sorted.begin(), sorted.end());
      for (const std::pair<double, int>& entry : sorted) {
        if (values.empty() || values.back() != entry.first) {
          feature.touching = feature.touching || (!values.empty() && between(values.back(), entry.first) >= entry.first);
          values.push_back(entry.first);
        }
        feature.ranks[entry.second] = static_cast<std::uint32_t>(values.size() - 1);
      }
      feature.num_values = static_cast<int>(values.size());
    }
  });
}

void FeatureRanks::compute_from(const FeatureRanks& old, const TrainingData& old_data, const std::vector<int>& new_rows, const TrainingData& data, int num_threads) {
  features_.resize(static_cast<std::size_t>(data.p));
  const int num_kept = static_cast<int>(std::count_if(new_rows.begin(), new_rows.end(), [](int row) { return row >= 0; }));
  for_features(data, num_threads, [&](int j) {
    const Feature& before = old.features_[static_cast<std::size_t>(j)];
    Feature& feature = features_[static_cast<std::size_t>(j)];
    const double *old_column = old_data.X.data() + static_cast<std::size_t>(j) * static_cast<std::size_t>(old_data.n), *column = data.X.data() + static_cast<std::size_t>(j) * static_cast<std::size_t>(data.n);
    // the old values that are still there, by their rank
    const std::size_t num_old = static_cast<std::size_t>(before.num_values);
    std::vector<double> values(num_old);
    std::vector<char> stays(num_old, 0);
    for (std::size_t i = 0; i < new_rows.size(); i++) {
      if (new_rows[i] >= 0) {
        const std::uint32_t rank = before.ranks[i];
        values[rank] = old_column[i];
        stays[rank] = 1;
      }
    }
    std::vector<double> added(column + num_kept, column + data.n);
    std::sort(added.begin(), added.end());
    added.erase(std::unique(added.begin(), added.end()), added.end());
    // both in ascending order give the new ranks
    std::vector<std::uint32_t> new_rank(num_old, 0), rank_of_added(added.size());
    std::uint32_t num = 0;
    double last = 0;
    bool touching = false;
    const auto next = [&](double value) {
      touching = touching || (num > 0 && between(last, value) >= value);
      last = value;
      return num++;
    };
    std::size_t a = 0;
    for (std::size_t r = 0; r < num_old; r++) {
      if (!stays[r]) {
        continue;
      }
      for (; a < added.size() && added[a] < values[r]; a++) {
        rank_of_added[a] = next(added[a]);
      }
      new_rank[r] = next(values[r]);
      if (a < added.size() && added[a] == values[r]) {
        rank_of_added[a++] = new_rank[r];
      }
    }
    for (; a < added.size(); a++) {
      rank_of_added[a] = next(added[a]);
    }
    feature.ranks.resize(static_cast<std::size_t>(data.n));
    for (std::size_t i = 0; i < new_rows.size(); i++) {
      if (new_rows[i] >= 0) {
        feature.ranks[static_cast<std::size_t>(new_rows[i])] = new_rank[before.ranks[i]];
      }
    }
    for (int i = num_kept; i < data.n; i++) {
      feature.ranks[static_cast<std::size_t>(i)] = rank_of_added[static_cast<std::size_t>(std::lower_bound(added.begin(), added.end(), column[i]) - added.begin())];
    }
    feature.num_values = static_cast<int>(num);
    feature.missing = false;
    feature.touching = touching;
  });
}

std::size_t FeatureRanks::bytes() const {
  std::size_t bytes = 0;
  for (const Feature& feature : features_) {
    bytes += sizeof(Feature) + feature.ranks.capacity() * sizeof(std::uint32_t);
  }
  return bytes;
}

namespace {

// the observations of a node sorted on one feature, and those with a missing value in the order of the node
struct SortedFeature {
  // the rank of the value above the position in the node, which breaks ties as a stable sort does
  std::vector<std::uint64_t> present;
  std::vector<int> missing;  // positions in the node
  int order_class = 0;       // if it is a factor whose levels are split in groups: by the share of which class are they ordered?
  int size() const { return static_cast<int>(present.size()); }
  std::uint32_t rank(int i) const { return static_cast<std::uint32_t>(present[i] >> 32); }
  int position(int i) const { return static_cast<int>(present[i] & 0xFFFFFFFFu); }
};

// Sorts on the ranks (below num_ranks) in the upper halves of the keys, with a radix sort from the lowest byte of the ranks on. The lower halves must be
// ascending: they stay so for equal ranks. What is in `buffer` does not matter.
void sort_on_ranks(std::vector<std::uint64_t>& keys, std::vector<std::uint64_t>& buffer, int num_ranks) {
  const std::size_t RADIX_MIN = 64;  // below, comparing is faster than counting
  // features with few different values, as rounded measurements and the dummies of factors
  if (num_ranks <= FEW_RANKS && keys.size() > 4) {
    buffer.resize(keys.size());
    sort_on_few_ranks(keys.data(), buffer.data(), keys.size());
    keys.swap(buffer);
    return;
  }
  if (keys.size() < RADIX_MIN) {
    buffer.resize(keys.size());
    if (sort_few(keys.data(), buffer.data(), keys.size()) != keys.data()) {
      keys.swap(buffer);
    }
    return;
  }
  const int BITS = 8;
  const std::uint32_t MASK = (1u << BITS) - 1;
  buffer.resize(keys.size());
  for (int shift = 0; shift < 32 && ((num_ranks - 1) >> shift) > 0; shift += BITS) {
    std::uint32_t starts[(1u << BITS) + 1] = {0};
    for (std::uint64_t key : keys) {
      starts[((key >> (32 + shift)) & MASK) + 1]++;
    }
    for (std::uint32_t digit = 0; digit < MASK; digit++) {
      starts[digit + 1] += starts[digit];
    }
    for (std::uint64_t key : keys) {
      buffer[starts[(key >> (32 + shift)) & MASK]++] = key;
    }
    keys.swap(buffer);
  }
}

// Extremely randomized trees whose random splits must be listed, as some of them must not be made, or count less: find_random_split() does not know which
bool lists_random_splits(const Settings& settings) { return settings.split_rule == SplitRule::EXTRATREES && !(settings.monotone.empty() && settings.feature_penalties.empty()); }

// The best split of a node so far
struct Split {
  double cost = 0;  // to beat
  int attribute = -1;
  double value = MISSING;      // of a factor whose levels are split in groups: the last place in the order that goes left
  int order_class = 0;         // the order: see SortedFeature
  bool on_missing = false;     // is the rule whether the value is missing?
  bool missing_right = false;  // do missing values go right?
  int num_left = 0;  // how many of the sorted, present observations go left
  int num_missing = 0;
  double left_cost = 0;
  double right_cost = 0;
};

// A split that can be carried out: the rule, and the daughters with their observations
struct FoundSplit {
  Candidate rule;
  std::unique_ptr<CustomSplit> custom;  // that of the rule
  LevelSet left_levels;                 // that of the rule
  std::unique_ptr<Node> left, right;
};

// The row numbers of a node, wherever they are
class Rows {
 public:
  Rows(const std::vector<int>& rows) : data_(rows.data()), size_(rows.size()) {}
  Rows(const int* data, std::size_t size) : data_(data), size_(size) {}
  const int* data() const { return data_; }
  const int* begin() const { return data_; }
  const int* end() const { return data_ + size_; }
  std::size_t size() const { return size_; }
  int operator[](std::size_t i) const { return data_[i]; }

 private:
  const int* data_;
  std::size_t size_;
};

// Grows one tree, on one thread. Positions are places in rows_of() the node that is split, rows are those of the training data, and ranks are
// those of FeatureRanks. The memory of the members is used again for every node.
class TreeBuilder {
 public:
  TreeBuilder(Tree& tree, const FeatureRanks& ranks, const Settings& settings, const Hooks& hooks,
              const std::atomic<bool>& stop, BuildMemory& memory, const std::vector<char>& used)
      : tree_(tree), data_(*tree.data), y_(tree.responses()), weights_(tree.row_weights()),
        regression_(tree.is_a_regression), ranks_(ranks), settings_(settings), hooks_(hooks), stop_(stop), memory_(memory), spare_(memory.nodes),
        default_costs_(hooks.cost_single_node == nullptr && hooks.cost_both_children == nullptr),
        by_scores_(default_costs_ && hooks.split_vals == nullptr && !needs_candidates()),
        // what a custom cost function sees of the other observations must not change when the side of missing values is drawn
        monotone_(!settings.monotone.empty()), penalized_(!settings.feature_penalties.empty()), leaves_out_(monotone_ || penalized_ || settings.min_leaf_size > 1),
        uses_candidates_(needs_candidates() || (!by_scores_ && (weights_ != nullptr || (settings.missing_by_quantile && !tree.other_indices.empty())))),
        in_arrays_(by_scores_ && (settings.split_rule == SplitRule::USUAL || settings.split_rule == SplitRule::ENTROPY) && !monotone_ && !penalized_ && !(settings.trim_alpha > 0) &&
                   !(settings.shrink_lambda > 0) && tree.other_indices.empty() && !any_hook(hooks)) {
    if (default_costs_ && !regression_) {
      for (Eigen::Index i = 0; i < data_.n; i++) {
        num_classes_ = std::max(num_classes_, class_of(static_cast<int>(i)) + 1);
      }
      left_counts_.resize(num_classes_);
      right_counts_.resize(num_classes_);
      node_counts_.resize(num_classes_);
    }
    if (penalized_) {
      prepare_penalties(used);
    }
  }

  // false: stopped
  bool build() {
    begin_draws();
    const bool done = grow();
    end_draws();
    return done;
  }

  // The same tree from an old one: see "Updates" in yarf_forest.h
  bool update(const OldTree& old, TreeArrays& arrays, TreeBlocks& blocks, UpdateCounts& counts, TakenOver* taken_over) {
    if (!in_arrays_) {
      throw std::logic_error("only trees without anything special can be updated");
    }
    taken_over_ = taken_over;
    if (taken_over_ != nullptr) {
      taken_over_->new_ids.assign(old.nodes->size(), TakenOver::NONE);
    }
    begin_draws();
    begin();
    const bool done = grow_from(old, arrays, blocks, counts);
    end_draws();
    arrays.rows = std::move(memory_.rows);  // those of the leaves, from left to right
    memory_.rows.clear();
    tree_.root = nullptr;
    spare_.insert(spare_.end(), std::make_move_iterator(tree_.nodes.rbegin()), std::make_move_iterator(tree_.nodes.rend()));
    std::vector<std::unique_ptr<Node>>().swap(tree_.nodes);
    return done;
  }

  // For an honest tree that is grown: see estimate_nodes() in yarf_honest.h
  void estimate() {
    if (has_own_cost(settings_.split_rule)) {
      prepare_responses(tree_.other_indices);
    }
    for (const std::unique_ptr<Node>& node : tree_.nodes) {  // parents before their daughters
      if (!node->is_leaf) {
        node->own_indices = node->indices();
      }
      compute_cost(*node);
      if (!node->is_leaf) {
        std::vector<int>().swap(node->own_indices);
      }
    }
    begin_draws();
    // The bounds of monotone features are those of these observations, not of the ones that chose the splits
    const std::vector<double> bounded = monotone_ ? bounded_values(*tree_.root, tree_.nodes.size(), settings_.monotone, settings_.split_rule) : std::vector<double>();
    for (const std::unique_ptr<Node>& node : tree_.nodes) {
      if (!node->is_leaf) {
        place_daughters(*node);  // where they are now: leaves may have been removed
        continue;
      }
      draw_for(*node, Draws::LEAF);
      if (monotone_) {
        const double value = bounded[static_cast<std::size_t>(node->id)];
        node->y_pred = regression_ ? value : vote_of_share(tree_, value);
      } else {
        assign_prediction(*node);
      }
    }
    end_draws();
  }

 private:
  // --- The random numbers of a node, if they do not depend on the nodes before: see Settings::draws_by_node ---

  std::uint64_t draws_of_tree_ = 0;
  std::vector<std::uint64_t> places_of_nodes_;  // for each node of the tree, by its id: a number for where it is

  static std::uint64_t place_of_daughter(std::uint64_t place, bool right) {
    std::uint64_t state = 2 * place + (right ? 1 : 0);
    return split_mix(state);
  }

  void begin_draws() {
    if (settings_.draws_by_node) {
      draws_of_tree_ = tree_.rng.next();
      places_of_nodes_.assign(1, 1);  // the root
    }
  }

  // Whoever asks for more random numbers later gets the same ones whatever the last node was
  void end_draws() {
    if (settings_.draws_by_node) {
      tree_.rng.set_seed(static_cast<std::int64_t>(~draws_of_tree_));
    }
  }

  // for the daughters of a node, which have just been adopted
  void place_daughters(const Node& node) {
    if (settings_.draws_by_node) {
      const std::uint64_t place = places_of_nodes_[static_cast<std::size_t>(node.id)];
      places_of_nodes_.resize(static_cast<std::size_t>(node.right->id) + 1);
      places_of_nodes_[static_cast<std::size_t>(node.left->id)] = place_of_daughter(place, false);
      places_of_nodes_[static_cast<std::size_t>(node.right->id)] = place_of_daughter(place, true);
    }
  }

  // what: the numbers for looking for a split, for making a leaf and for what follows a split are different ones
  enum class Draws { SPLIT, LEAF, DAUGHTERS };
  void draw_for(const Node& node, Draws what) {
    if (settings_.draws_by_node) {
      std::uint64_t state = places_of_nodes_[static_cast<std::size_t>(node.id)] + static_cast<std::uint64_t>(what);
      tree_.rng.set_seed(static_cast<std::int64_t>(draws_of_tree_ ^ split_mix(state)));
    }
  }

  void begin() {
    tree_.root = adopt(make_node());
    tree_.root->tree = &tree_;
    memory_.rows.clear();
    if (in_arrays_) {
      memory_.rows = tree_.bootstrap_indices;
      memory_.other_rows.resize(memory_.rows.size());
      tree_.root->size = static_cast<int>(memory_.rows.size());
      first_row_.assign(1, 0);
    } else {
      tree_.root->own_indices = tree_.bootstrap_indices;
    }
    tree_.root->own_other_indices = tree_.other_indices;
    if (weights_ != nullptr && !any_weight(tree_.bootstrap_indices)) {
      throw std::runtime_error("the sample of tree " + std::to_string(tree_.tree_num + 1) +
                               " has no observation with a positive weight. Other bootstrap_indices are needed.");
    }
    if (has_own_cost(settings_.split_rule)) {
      if (is_for_regressions(settings_.split_rule) != regression_) {  // a prepare_tree_script has changed it
        throw std::runtime_error(std::string("the split rule is for a ") + (regression_ ? "classification" : "regression") + ", and tree " + std::to_string(tree_.tree_num + 1) + " is a " +
                                 (regression_ ? "regression" : "classification"));
      }
      prepare_responses(tree_.bootstrap_indices);
    }
    if (monotone_) {
      check_monotone_responses();
    }
    tree_.num_leaves = 1;  // custom functions may look at it from the cost of the root on
    compute_cost(*tree_.root);
    after_birth(*tree_.root);
  }

  bool grow() {
    begin();
    if (hooks_.split_priority != nullptr || settings_.max_leaves > 0) {
      return build_best_first();
    }
    // depth first, left before right; no recursion because trees can be as deep as there are observations
    std::vector<Node*> todo(1, tree_.root);
    while (!todo.empty()) {
      if (stop_) {
        return false;
      }
      Node* node = todo.back();
      todo.pop_back();
      if (split(*node)) {
        todo.push_back(node->right);
        todo.push_back(node->left);
      } else if (!stop_) {
        make_leaf(*node);
      }
    }
    return !stop_;
  }

  // a node whose split is known but not made
  struct OpenNode {
    double priority;
    Node* node;
    FoundSplit split;
    // for a heap with the highest priority on top, and of equal ones the oldest node
    bool operator<(const OpenNode& other) const {
      return priority < other.priority || (priority == other.priority && node->id > other.node->id);
    }
  };

  // Always carries out the open split with the highest priority, until max_leaves is reached
  bool build_best_first() {
    std::vector<OpenNode> heap;
    const auto may_grow = [this] { return settings_.max_leaves == 0 || tree_.num_leaves < settings_.max_leaves; };
    const auto open = [&](Node* node) {
      OpenNode entry;
      entry.node = node;
      if (!stop_ && may_grow() && find_split(*node, entry.split)) {
        entry.priority = priority_of(*node, entry.split.rule);
        if (entry.priority > -std::numeric_limits<double>::infinity()) {  // not if it is NaN
          heap.push_back(std::move(entry));
          std::push_heap(heap.begin(), heap.end());
          return;
        }
      }
      if (!stop_) {
        make_leaf(*node);
      }
    };
    open(tree_.root);
    while (!stop_ && !heap.empty() && may_grow()) {
      std::pop_heap(heap.begin(), heap.end());
      OpenNode next = std::move(heap.back());
      heap.pop_back();
      carry_out(*next.node, next.split);
      open(next.node->left);
      open(next.node->right);
    }
    for (OpenNode& entry : heap) {
      if (!stop_) {
        make_leaf(*entry.node);
      }
    }
    return !stop_;
  }

  // The decrease of the cost of the tree. The costs of a classification are means, so they count for each observation.
  double priority_of(Node& node, const Candidate& split) {
    if (hooks_.split_priority != nullptr) {
      double priority = MISSING;
      call_hook("split_priority_script", hooks_.split_priority, node, split, priority);
      return priority;
    }
    return (node.node_cost - split.cost) * (regression_ ? 1 : weight_of(rows_of(node)));
  }

  void make_leaf(Node& node) {
    draw_for(node, Draws::LEAF);
    node.is_leaf = true;
    if (!settings_.honest) {  // see estimate_leaves()
      assign_prediction(node);
    }
    if (in_arrays_ && node.depth % 2 == 0) {
      const Rows rows = rows_of(node);
      std::copy(rows.begin(), rows.end(), memory_.rows.begin() + first_row_[node.id]);
    }
  }

  Tree& tree_;
  const TrainingData& data_;
  const double* const y_;                   // the responses
  const std::vector<double>* const weights_;  // nullptr: none
  const bool regression_;
  const FeatureRanks& ranks_;
  const Settings& settings_;
  const Hooks& hooks_;
  const std::atomic<bool>& stop_;
  BuildMemory& memory_;
  SpareNodes& spare_;
  const bool default_costs_;
  const bool by_scores_;  // the fast way for the usual splits
  const bool splits_without_gain_ = settings_.honest && default_costs_ && hooks_.choose_split == nullptr;  // see cut_off_lowest(). Custom functions that judge or choose splits decide themselves
  const bool monotone_;    // are predictions monotone in some features?
  const bool grouped_features_ = !settings_.interaction_groups.empty();  // may only some features be split below one another?
  // is there any of the constraints: monotone features, groups of features, penalties?
  const bool constrained_ = !(settings_.monotone.empty() && settings_.interaction_groups.empty() && settings_.feature_penalties.empty());
  const bool penalized_;  // do splits of features that are not used yet count less?
  const bool leaves_out_;  // must some splits not be made, although they have observations on both sides, or do some count less?
  const bool uses_candidates_;
  // Are the row numbers of the nodes in two arrays, see rows_of(), and not in Node::own_indices? That saves allocating memory for each node. Only if nobody else looks at the nodes: no custom function,
  // and neither trimming nor shrinking. The rare ways that need the row numbers of daughters before these belong to the tree, or as vectors, have them in the nodes, too.
  const bool in_arrays_;
  std::vector<int> first_row_;  // then for each node of the tree, by its id: where its row numbers begin
  const Kernels& kernels_ = kernels();
  const bool any_grouped_ = !data_.levels.empty();  // is there a factor whose levels are split in groups?

  std::vector<int> all_features_;  // in the order that the last draw left
  std::vector<std::pair<int, int>> swaps_;  // with draws_by_node, what that draw has swapped, to take it back
  // Features of which some are drawn and others always tried: all of them, or those that are allowed in a node
  struct Choice {
    std::vector<int> features, always;
    std::vector<double> weights, weight_up_to;  // of `features`, 0 for those in `always`, and their running sums
    int num_drawable = 0;                       // how many have a weight
  };
  std::unique_ptr<Choice> choice_;  // of all
  std::vector<char> is_drawn_;      // of chosen_features()
  // of "Which features may be split below one another": the groups that have all features on the way to a node, and what may be split there
  struct Allowed {
    std::vector<int> groups;  // places in groups_
    Choice choice;
  };
  std::vector<std::vector<int>> groups_;  // those of the settings, ascending each, and one for each feature that is in none
  std::vector<std::unique_ptr<Allowed>> allowed_sets_;
  std::map<std::vector<int>, int> place_of_allowed_;  // in allowed_sets_, by the groups
  std::vector<int> allowed_of_node_;                  // for each node of the tree, by its id: a place in allowed_sets_
  SortedFeature current_;  // the feature being tried
  const int* sorted_rows_ = nullptr;  // the observations of the node that the positions in a SortedFeature refer to
  std::vector<std::uint64_t> sort_buffer_;
  // of the node being split, in its order: the responses (centered, too) or the classes and how many there are of each
  std::vector<double> node_ys_, node_centered_ys_;
  std::vector<int> node_classes_;
  std::vector<std::int64_t> node_counts_;
  std::int64_t node_counts_sq_ = 0;
  // of the sorted observations up to each one: the sum of the responses, or for each direction of the missing values the sums
  // of squared class counts on the left and right
  std::vector<double> first_sums_, left_sq_[2], right_sq_[2];
  std::vector<double> scores_[2];  // for the two directions of missing values
  std::vector<double> ys_;         // sorted, the missing ones last

  // A split whose score is within rounding of the lowest
  struct NearLowest {
    double score;
    int i;  // the split is after this observation; -1: missing or not
    int num_left;
    bool missing_right;
    double left_sq, right_sq;  // classification: the sums of squared class counts
  };
  // The same with weights
  struct NearLowestWeighted {
    double score;
    double value;  // MISSING: missing or not
    int num_left;  // of the present observations, those with weight 0 too
    bool missing_right;
  };
  // The features that have such splits
  struct Contender {
    int attribute;
    double lowest;
    SortedFeature sorted;
    std::vector<NearLowest> candidates;
    std::vector<NearLowestWeighted> weighted_candidates;
  };
  std::vector<Contender> contenders_;  // more than num_contenders_, to keep the memory
  int num_contenders_ = 0;
  double part_sums_[4];  // the sums of the four parts of the sample, see score_regression()
  double lowest_ = 0;  // score in the node
  double to_beat_ = 0;  // the score of the node itself
  double tolerance_ = 0;  // how far the scores can be off
  double node_mean_ = 0;  // regression: that of the responses in the node
  int num_classes_ = 0;  // with 0 for a missing response
  std::vector<std::int64_t> left_counts_, right_counts_;
  // for custom costs: the daughters being tried, and the best ones so far
  std::unique_ptr<Node> try_left_, try_right_, best_left_, best_right_;

  // With weights, of the sorted observations that have a positive one (there is one key more behind them): their sizes and sums, or for classes the squared
  // sums, on both sides of the split after each
  bool any_weight_0_ = false;  // in the node
  std::vector<std::uint64_t> weighted_keys_;
  std::vector<int> weighted_missing_;  // positions in the node
  std::vector<double> node_weighted_ys_;  // the weights times the centered responses
  std::vector<double> sorted_weights_, sorted_tops_;
  std::vector<double> left_tops_[2], right_tops_[2], weighted_left_sizes_[2], weighted_right_sizes_[2];

  // of score_random_splits(): the values of the feature in the node and the split values
  std::vector<double> node_xs_, random_values_;
  // the observations left of a split value, all of the node and those with a missing value: for each class its weight, or for a regression the sum of the responses (weighted and centered), and the total weight
  struct RandomSide {
    std::vector<double> tops;
    double size = 0;
    int num = 0;
  };
  RandomSide random_left_, random_all_, random_missing_;
  int num_random_missing_ = 0;

  // of "Monotone features"
  std::vector<Bounds> bounds_;       // for each node of the tree, by its id: between which numbers all predictions below it are
  Bounds bounds_here_;               // those of the node being split
  std::vector<double> node_values_;  // of its observations: the responses, or 1 for the second class and 0 for the first
  std::vector<char> allowed_[2];     // for current_, and for each number of present observations on the left: may it be split there, with the missing ones on the left [0] or right [1]?

  // of orders_of() and places_of()
  const std::vector<int> ONE_ORDER = {0};
  const Node* ordered_node_ = nullptr;  // the one that order_classes_ is for
  std::vector<int> classes_in_tree_, order_classes_, random_order_;
  std::map<std::pair<int, int>, std::vector<int>> places_;  // for a feature and a class
  std::deque<LevelSet> candidate_levels_;  // of candidates_, which point to them
  LevelSet trial_levels_;

  // of other split rules, for each row of the training data: y log(y), and the rank in the node that was looked at last
  std::vector<double> y_log_y_, ranks_in_node_;
  std::vector<double> n_log_n_;  // of whole numbers, for entropies
  std::vector<double> ranks_in_tree_;  // the rank in the sample
  std::vector<std::pair<double, double>> low_heap_, high_heap_;  // of sum_absolute()

  // If all splits of a node are listed: the splits, and where their observations are
  struct Source {
    int sorted;    // position in sorted_; for custom splits -1 - (position in custom_splits_)
    int num_left;  // how many of the sorted, present observations go left
    bool side_is_settled;  // is missing_right decided?
    double value;          // Candidate::value, or for a factor whose levels are split in groups the last place in the order that goes left
  };
  std::vector<Candidate> candidates_;
  std::vector<Source> sources_;
  std::vector<SortedFeature> sorted_;  // of the features that are tried; more than num_sorted_, to keep the memory
  int num_sorted_ = 0;
  // the default costs of the daughters if missing values go left [0] or right [1] (only [0] if there are none), for each
  // number of present observations on the left
  std::vector<double> left_costs_[2], right_costs_[2];
  std::vector<double> left_sizes_[2], right_sizes_[2];  // the total weights, or the numbers of observations
  // with weights: those of the node, in its order; how many of the present observations up to each one have a positive weight
  std::vector<double> node_weights_;
  std::vector<int> num_weighted_;
  int num_weighted_missing_ = 0;
  std::vector<double> class_weights_;  // the running sums of sum_classification()
  std::vector<double> class_terms_;    // of sum_entropy()
  // the custom splits of the node, and for each of its observations, do they go right?
  std::vector<CustomSplit> custom_splits_;
  std::vector<std::vector<char>> custom_sides_;

  int next_id_ = 0;  // the number of nodes so far. In an update, not all of them are objects

  // makes a node part of the tree, which owns it from now on
  Node* adopt(std::unique_ptr<Node> node) {
    node->id = next_id_++;
    tree_.nodes.push_back(std::move(node));
    return tree_.nodes.back().get();
  }

  // The row numbers of a node of the tree. If in_arrays_, its daughters have theirs at the same place of the other array, first the left one. So a node still has its own while its split is only
  // planned, and make_leaf() sees to it that in the end memory_.rows has those of all leaves from left to right.
  Rows rows_of(const Node& node) const {
    return in_arrays_ ? Rows((node.depth % 2 == 1 ? memory_.rows : memory_.other_rows).data() + first_row_[node.id], static_cast<std::size_t>(node.size)) : Rows(node.own_indices);
  }

  std::vector<double> ys_of(Rows rows) const {
    std::vector<double> ys(rows.size());
    for (std::size_t i = 0; i < rows.size(); i++) {
      ys[i] = y_[rows[i]];
    }
    return ys;
  }

  // sets Node::node_cost; a custom function may set more
  void compute_cost(Node& node) {
    if (hooks_.cost_single_node != nullptr) {
      call_hook("cost_single_node_calc_script", hooks_.cost_single_node, node, node.node_cost);
    } else if (settings_.split_rule == SplitRule::RANK) {
      rank_in(node.own_indices);
      node.node_cost = cost_on_trial(node.own_indices);
    } else {
      node.node_cost = default_cost(rows_of(node));
    }
  }

  // --- Other costs ---

  // for each row of the training data what the costs need
  void prepare_responses(const std::vector<int>& sample) {
    if (std::any_of(sample.begin(), sample.end(), [this](int row) { return is_missing(y_[row]); })) {
      throw std::runtime_error("this split rule needs all responses, and the sample of tree " + std::to_string(tree_.tree_num + 1) + " has a missing one");
    }
    if (settings_.split_rule == SplitRule::POISSON) {
      y_log_y_.assign(static_cast<std::size_t>(data_.n), 0);
      for (int row : sample) {
        const double y = y_[row];
        if (y < 0) {
          throw std::runtime_error("the Poisson deviance is for counts, so no response may be negative");
        }
        y_log_y_[static_cast<std::size_t>(row)] = y > 0 ? y * log_of(y) : 0;
      }
    } else if (settings_.split_rule == SplitRule::RANK) {
      ranks_in_node_.assign(static_cast<std::size_t>(data_.n), 0);
    } else if (settings_.split_rule == SplitRule::ENTROPY && weights_ == nullptr) {
      n_log_n_.assign(1, 0);
      for (std::size_t n = 1; n <= sample.size(); n++) {
        n_log_n_.push_back(static_cast<double>(n) * log_of(static_cast<double>(n)));
      }
    }
  }

  // of the responses with this total weight, sum, and sum of y log(y). The means are where the logarithms are, so the terms y - mean cancel.
  static double deviance(double weight, double sum, double sum_log) { return weight > 0 && sum > 0 ? std::max(0.0, 2 * (sum_log - sum * log_of(sum / weight))) : 0; }

  // Sets ranks_in_node_ for these rows: the share of the total weight below each response, with half of that of ties
  YARF_COLD void rank_in(const std::vector<int>& rows) {
    std::vector<int> sorted = rows;
    std::sort(sorted.begin(), sorted.end(), [this](int a, int b) { return y_[a] < y_[b]; });
    const auto weight = [this](int row) { return weights_ == nullptr ? 1.0 : (*weights_)[static_cast<std::size_t>(row)]; };
    double total = 0;
    for (int row : sorted) {
      total += weight(row);
    }
    double below = 0;
    for (std::size_t i = 0; i < sorted.size();) {
      double tied = 0;
      std::size_t end = i;
      for (; end < sorted.size() && y_[sorted[end]] == y_[sorted[i]]; end++) {
        tied += weight(sorted[end]);
      }
      for (std::size_t k = i; k < end; k++) {
        ranks_in_node_[static_cast<std::size_t>(sorted[k])] = (below + tied / 2) / total;
      }
      below += tied;
      i = end;
    }
  }

  // The cost of a daughter on trial. With ranks, these are the ones in the node that is split, whose cost they are compared with.
  double cost_on_trial(const std::vector<int>& rows) const {
    if (settings_.split_rule != SplitRule::RANK) {
      return default_cost(rows);
    }
    std::vector<double> ranks(rows.size());
    for (std::size_t i = 0; i < rows.size(); i++) {
      ranks[i] = ranks_in_node_[static_cast<std::size_t>(rows[i])];
    }
    return weights_ == nullptr ? sum_sq_err(ranks) : weighted_sum_sq_err(ranks, weights_of(rows));
  }

  double default_cost(Rows rows) const {
    const std::vector<double> ys = ys_of(rows);
    if (has_own_cost(settings_.split_rule)) {
      return other_cost(rows, ys);
    }
    if (weights_ != nullptr) {
      const std::vector<double> weights = weights_of(rows);
      return regression_ ? weighted_sum_sq_err(ys, weights) : weighted_gini(ys, weights);
    }
    return regression_ ? sum_sq_err(ys) : gini(ys);
  }

  // of classes with these weights, or numbers of observations: exactly 0 if there is only one
  static double entropy(const std::vector<double>& of_class, double total) {
    double sum = 0;
    for (double weight : of_class) {
      sum += weight > 0 && weight < total ? weight / total * log_of(total / weight) : 0;
    }
    return sum;
  }

  // The cost that a split must be below. One into daughters with the same shares of the classes does not lower the entropy, but can seem to by rounding.
  double cost_to_beat(const Node& node) const { return settings_.split_rule == SplitRule::ENTROPY ? node.node_cost - 1e-14 : node.node_cost; }

  // that of ABSOLUTE, POISSON and ENTROPY; ys: the responses. The ranks of RANK depend on the node: see cost_on_trial()
  YARF_COLD double other_cost(Rows rows, const std::vector<double>& ys) const {
    if (settings_.split_rule == SplitRule::ABSOLUTE) {
      const std::vector<double> weights = weights_ == nullptr ? std::vector<double>() : weights_of(rows);
      const double median = weighted_median(ys, weights);
      double sum = 0;
      for (std::size_t i = 0; i < ys.size(); i++) {
        sum += (weights.empty() ? 1 : weights[i]) * std::abs(ys[i] - median);
      }
      return sum;
    }
    if (settings_.split_rule == SplitRule::ENTROPY) {
      std::vector<double> of_class(static_cast<std::size_t>(num_classes_), 0);
      double total = 0;
      for (int row : rows) {
        const double weight = weights_ == nullptr ? 1 : (*weights_)[static_cast<std::size_t>(row)];
        of_class[static_cast<std::size_t>(class_of(row))] += weight;
        total += weight;
      }
      return entropy(of_class, total);
    }
    double total = 0, sum = 0, sum_log = 0;  // POISSON
    for (int row : rows) {
      const double weight = weights_ == nullptr ? 1 : (*weights_)[static_cast<std::size_t>(row)];
      total += weight;
      sum += weight * y_[row];
      sum_log += weight * y_log_y_[static_cast<std::size_t>(row)];
    }
    return deviance(total, sum, sum_log);
  }

  std::vector<double> weights_of(Rows rows) const {
    std::vector<double> weights(rows.size());
    for (std::size_t i = 0; i < rows.size(); i++) {
      weights[i] = (*weights_)[rows[i]];
    }
    return weights;
  }

  // the total weight, or the number if there are no weights
  double weight_of(Rows rows) const {
    return weights_ == nullptr ? static_cast<double>(rows.size()) : total_of(weights_of(rows));
  }

  bool any_weight(const std::vector<int>& rows) const {
    return std::any_of(rows.begin(), rows.end(), [this](int row) { return (*weights_)[row] > 0; });
  }

  // the hook for a new node of the tree, which is not called for daughters on trial
  void after_birth(Node& node) {
    if (hooks_.after_node_birth != nullptr) {
      call_hook("after_node_birth_function_script", hooks_.after_node_birth, node);
    }
  }

  // sets Node::y_pred, and Node::y_preds if there is a custom function
  void assign_prediction(Node& node) {
    if (hooks_.node_assign != nullptr) {
      assign_custom_prediction(hooks_, node);
      return;
    }
    if (monotone_) {
      assign_bounded(node);
      return;
    }
    const std::vector<double> ys = ys_of(rows_of(node));
    if (settings_.split_rule == SplitRule::ABSOLUTE) {
      node.y_pred = weighted_median(ys, weights_ == nullptr ? std::vector<double>() : weights_of(node.own_indices));
      return;
    }
    if (weights_ != nullptr) {
      const std::vector<double> weights = weights_of(rows_of(node));
      if (regression_) {
        node.y_pred = weighted_mean(ys, weights);
      } else {
        const std::vector<double> modes = weighted_modes_of(ys, weights);
        node.y_pred = modes[tree_.rng.rand_int(static_cast<int>(modes.size()))];
      }
    } else if (regression_) {
      double sum = 0;
      for (double y : ys) {
        sum += y;
      }
      node.y_pred = sum / static_cast<double>(ys.size());
    } else {
      node.y_pred = random_mode(ys, tree_.rng);
    }
  }

  bool must_be_leaf(Node& node) {
    if ((settings_.max_depth > 0 && node.depth >= settings_.max_depth) ||
        (settings_.min_leaf_size > 1 && node.nodeSize() < 2 * static_cast<std::int64_t>(settings_.min_leaf_size))) {
      return true;
    }
    if (hooks_.make_node_to_leaf != nullptr) {
      bool leaf = false;
      call_hook("make_node_to_leaf_script", hooks_.make_node_to_leaf, node, leaf);
      return leaf;
    }
    return node.nodeSize() < settings_.nodesize;
  }

  // From 0, in random order, so that ties between features are broken at random. By default mtry of them without replacement (Breiman 2001)
  YARF_INLINE std::vector<int> features_to_try(Node& node) {
    if (hooks_.mtry != nullptr) {
      std::vector<int> features;
      call_hook("mtry_script", hooks_.mtry, node, features);
      for (int j : features) {
        if (j < 0 || j >= data_.p) {
          throw std::runtime_error("the custom function of mtry_script returned feature " + std::to_string(j) +
                                   ", but features are 0, ..., " + std::to_string(data_.p - 1));
        }
      }
      if (grouped_features_) {
        const std::vector<int>& allowed = allowed_in(node).choice.features;
        features.erase(std::remove_if(features.begin(), features.end(), [&](int j) { return !std::binary_search(allowed.begin(), allowed.end(), j); }), features.end());
      }
      tree_.rng.shuffle(features);
      return features;
    }
    if (grouped_features_) {
      return chosen_features(allowed_in(node).choice);
    }
    if (!settings_.feature_weights.empty() || !settings_.always_try.empty()) {
      if (!choice_) {
        std::vector<int> all(static_cast<std::size_t>(data_.p));
        std::iota(all.begin(), all.end(), 0);
        choice_.reset(new Choice(choice_among(all)));
      }
      return chosen_features(*choice_);
    }
    // The first mtry steps of a shuffle. It can start from the order that the last node left: any order does.
    if (all_features_.empty()) {
      all_features_.resize(data_.p);
      for (int j = 0; j < data_.p; j++) {
        all_features_[j] = j;
      }
    }
    for (; !swaps_.empty(); swaps_.pop_back()) {
      std::swap(all_features_[swaps_.back().first], all_features_[swaps_.back().second]);
    }
    for (int i = 0; i < settings_.mtry; i++) {
      draw_feature(i);
    }
    return std::vector<int>(all_features_.begin(), all_features_.begin() + settings_.mtry);
  }

  // one step of the shuffle: which feature is at place i
  YARF_INLINE void draw_feature(int i) {
    const int from = i + tree_.rng.rand_int(data_.p - i);
    std::swap(all_features_[i], all_features_[from]);
    if (settings_.draws_by_node) {
      swaps_.emplace_back(i, from);
    }
  }

  // features: ascending
  Choice choice_among(const std::vector<int>& features) const {
    Choice choice;
    choice.features = features;
    double sum = 0;
    for (int j : features) {
      const bool always = std::binary_search(settings_.always_try.begin(), settings_.always_try.end(), j);
      const double weight = always ? 0 : settings_.feature_weights.empty() ? 1 : settings_.feature_weights[static_cast<std::size_t>(j)];
      if (always) {
        choice.always.push_back(j);
      }
      choice.weights.push_back(weight);
      choice.weight_up_to.push_back(sum += weight);
      choice.num_drawable += weight > 0;
    }
    return choice;
  }

  // The features that are always tried, and mtry of the others, drawn one after the other with probabilities proportional to their weights, or all that have a weight if these are fewer
  std::vector<int> chosen_features(const Choice& from) {
    const std::size_t p = from.features.size();
    is_drawn_.resize(std::max(is_drawn_.size(), p), 0);
    std::vector<int> features;  // places in from.features
    const int num = std::min(settings_.mtry, from.num_drawable);
    while (static_cast<int>(features.size()) < num) {
      // If the feature was drawn before, draw again: that is the same as drawing from the rest. After some times in vain, sum up the weights of the rest instead.
      int chosen = -1;
      for (int tries = 0; tries < 8 && chosen < 0; tries++) {
        const double at = tree_.rng.rand() * from.weight_up_to.back();
        const std::size_t j = static_cast<std::size_t>(std::upper_bound(from.weight_up_to.begin(), from.weight_up_to.end(), at) - from.weight_up_to.begin());
        chosen = j < p && from.weights[j] > 0 && !is_drawn_[j] ? static_cast<int>(j) : -1;
      }
      if (chosen < 0) {
        double left = 0;
        for (std::size_t j = 0; j < p; j++) {
          left += is_drawn_[j] ? 0 : from.weights[j];
        }
        double at = tree_.rng.rand() * left;
        for (std::size_t j = 0; j < p; j++) {
          if (is_drawn_[j] || !(from.weights[j] > 0)) {
            continue;
          }
          chosen = static_cast<int>(j);  // the last one if rounding leads past it
          at -= from.weights[j];
          if (at < 0) {
            break;
          }
        }
      }
      is_drawn_[chosen] = 1;
      features.push_back(chosen);
    }
    for (int& j : features) {
      is_drawn_[j] = 0;
      j = from.features[static_cast<std::size_t>(j)];
    }
    features.insert(features.end(), from.always.begin(), from.always.end());
    tree_.rng.shuffle(features);  // ties between features are broken by their order, not by their weights
    return features;
  }

  // Has the feature one value in the node, or only missing ones? Observations without weight do not count.
  bool is_constant(const Node& node, int j) const {
    const double* column = data_.X.data() + static_cast<std::size_t>(j) * static_cast<std::size_t>(data_.n);
    bool any = false;
    double first = 0;
    for (int row : rows_of(node)) {
      const double x = column[row];
      if (weights_ != nullptr && !((*weights_)[static_cast<std::size_t>(row)] > 0)) {
        continue;
      }
      if (any && x != first && !(is_missing(x) && is_missing(first))) {
        return false;
      }
      any = true;
      first = x;
    }
    return true;
  }

  // For Settings::redraw_constant: if no feature that was drawn varies in the node, draws more, one by one in the same random order, until one does. This uses random numbers only in
  // such nodes, so a forest without any is the same as without the setting.
  void draw_until_one_varies(const Node& node, std::vector<int>& features) {
    const auto constant = [&](int j) { return is_constant(node, j); };
    if (settings_.mtry <= 0 || !std::all_of(features.begin(), features.end(), constant) || (!splits_without_gain_ && all_equal(node))) {
      return;
    }
    if (grouped_features_ || choice_) {
      const Choice& from = grouped_features_ ? allowed_in(node).choice : *choice_;
      std::vector<double> weights = from.weights;
      for (std::size_t k = 0; k < weights.size(); k++) {
        if (std::find(features.begin(), features.end(), from.features[k]) != features.end()) {
          weights[k] = 0;
        }
      }
      while (std::any_of(weights.begin(), weights.end(), [](double weight) { return weight > 0; })) {
        double at = tree_.rng.rand() * total_of(weights);
        std::size_t chosen = 0;
        for (std::size_t k = 0; k < weights.size(); k++) {
          if (weights[k] > 0) {
            chosen = k;  // the last one if rounding leads past it
            at -= weights[k];
            if (at < 0) {
              break;
            }
          }
        }
        weights[chosen] = 0;
        if (!constant(from.features[chosen])) {
          features.push_back(from.features[chosen]);
          return;
        }
      }
      return;
    }
    for (int i = settings_.mtry; i < data_.p; i++) {
      draw_feature(i);
      if (!constant(all_features_[i])) {
        features.push_back(all_features_[i]);
        return;
      }
    }
  }

  // Do so many observations on the left leave enough on both sides?
  bool large_enough(int num_left, int num) const { return num_left >= settings_.min_leaf_size && num - num_left >= settings_.min_leaf_size; }

  // must all splits be listed, instead of only keeping the best one?
  bool uses_candidates() const { return uses_candidates_; }
  bool needs_candidates() const { return lists_random_splits(settings_) || (!settings_.feature_penalties.empty() && (!default_costs_ || hooks_.split_vals != nullptr)) || settings_.split_rule == SplitRule::POISSON || settings_.split_rule == SplitRule::ABSOLUTE || (settings_.split_rule == SplitRule::ENTROPY && (weights_ != nullptr || hooks_.split_vals != nullptr)) || (settings_.split_rule == SplitRule::RANK && hooks_.split_vals != nullptr) || hooks_.split_candidates != nullptr || hooks_.choose_split != nullptr || hooks_.missing_direction != nullptr || (weights_ != nullptr && settings_.missing_by_quantile && !tree_.other_indices.empty()); }

  // False: the node stays a leaf.
  bool split(Node& node) {
    FoundSplit found;
    if (!find_split(node, found)) {
      return false;
    }
    carry_out(node, found);
    return true;
  }

  // Looks for the best split and makes the daughters, which do not belong to the tree yet
  // for all nodes: false if it must be a leaf, no split is better, or the tree is stopped
  bool find_split(Node& node, FoundSplit& found) {
    draw_for(node, Draws::SPLIT);
    if (must_be_leaf(node)) {
      return false;
    }
    ordered_node_ = nullptr;
    std::vector<int> features = features_to_try(node);
    const bool first_direction = tree_.rng.rand() > 0.5;  // of the observations with a missing value; true: right
    const bool equal = default_costs_ && (regression_ || splits_without_gain_) && hooks_.choose_split == nullptr && all_equal(node);
    if (equal && !splits_without_gain_) {
      return false;
    }
    if (settings_.redraw_constant) {
      draw_until_one_varies(node, features);
    }
    if (constrained_) {
      prepare_constraints(node);
    }
    return (!equal && find_gain(node, features, first_direction, found)) || (splits_without_gain_ && !stop_ && !is_missing(node.node_cost) && cut_off_lowest(node, features, equal, first_direction, found));
  }

  // The split with the lowest cost, if it is lower than that of the node
  bool find_gain(Node& node, const std::vector<int>& features, bool first_direction, FoundSplit& found) {
    if (uses_candidates()) {
      return find_candidate(node, features, first_direction, found);
    }
    if (by_scores_ && settings_.split_rule == SplitRule::EXTRATREES) {
      return find_random_split(node, features, first_direction, found);
    }
    const bool weighted = by_scores_ && weights_ != nullptr;
    if (by_scores_) {
      if (weighted && !(node.node_cost > 0)) {
        return false;  // no split can be better
      }
      prepare(node);
    }
    Split best;
    best.cost = cost_to_beat(node);
    for (int j : features) {
      if (stop_) {
        return false;
      }
      if (any_grouped_ && data_.is_grouped(j)) {
        try_grouped(node, j, first_direction, best);
        continue;
      }
      sort_on(node, j);
      if (collected_) {
        collect_blocks(j);
      }
      if (weighted) {
        score_with_weights(j, first_direction);
      } else if (by_scores_) {
        score(j, first_direction);
      } else {
        try_with_nodes(node, j, first_direction, best);
      }
    }
    const Contender* winner = !by_scores_ ? nullptr : weighted ? choose_with_weights(best) : choose(node, best);
    if (best.attribute < 0) {
      return false;
    }
    if (by_scores_) {
      best.num_missing = static_cast<int>(winner->sorted.missing.size());
    }
    if (best.num_missing == 0) {
      best.missing_right = side_without_missing(best.num_left, node.nodeSize(), best.missing_right);
    }
    std::unique_ptr<Node> &left = found.left, &right = found.right;
    if (by_scores_) {
      left = make_daughter(node);
      right = make_daughter(node);
      if (in_arrays_) {
        distribute_in_arrays(node, winner->sorted, best, *left, *right);
      } else {
        const std::size_t num_missing = winner->sorted.missing.size();
        left->own_indices.reserve(best.num_left + (best.missing_right ? 0 : num_missing));
        right->own_indices.reserve(winner->sorted.present.size() - best.num_left + (best.missing_right ? num_missing : 0));
        distribute(node, winner->sorted, best, *left, *right);
      }
      left->node_cost = best.left_cost;
      right->node_cost = best.right_cost;
    } else {
      left = std::move(best_left_);
      right = std::move(best_right_);
    }
    Candidate& rule = found.rule = rule_of(best);
    if (is_grouped(rule)) {
      found.left_levels = left_levels_of(rule.feature, best.order_class, best.value, left->nodeSize() >= right->nodeSize());
      rule.value = MISSING;
      rule.left_levels = &found.left_levels;
    }
    if (by_scores_ && !in_arrays_) {
      send_others(node, rule, *left, *right);
    }
    rule.cost = !penalized_ ? best.cost : combine(left->node_cost, right->node_cost, weight_of(left->own_indices), weight_of(right->own_indices));  // not what it was judged by
    rule.left_cost = left->node_cost;
    rule.right_cost = right->node_cost;
    if (settings_.split_rule == SplitRule::RANK) {  // these are with the ranks in the node, but a daughter has ranks of its own
      compute_cost(*left);
      compute_cost(*right);
    }
    rule.num_left = left->nodeSize();
    rule.num_right = right->nodeSize();
    return true;
  }

  // --- Honest trees: splits without a gain ---
  // If the observations that choose the splits have the same response, or no split lowers their cost, those that estimate the leaf can still differ. In an ordinary tree both daughters would predict the same as
  // the node, but here a leaf that is wider than nodesize asks for has a larger bias. So the node is split all the same, as in the package grf (Athey, Tibshirani and Wager 2019), at a place that says nothing
  // about the responses: the lowest values of the first of the drawn features that varies are cut off, at least LEAST_SHARE of the observations, which is the default of alpha there. A missing value
  // counts as the lowest one. Without such a share, trees could be as deep as there are observations, and the time quadratic. If one value is so frequent that no cut leaves this share on both sides, the most even one is made.
  static constexpr int LEAST_SHARE = 20;  // 1 / 20

  // equal: do all observations have the same response? Then the predictions of the daughters are in any order.
  YARF_COLD bool cut_off_lowest(Node& node, const std::vector<int>& features, bool equal, bool first_direction, FoundSplit& found) {
    const int num = node.nodeSize(), enough = (num + LEAST_SHARE - 1) / LEAST_SHARE;
    for (int j : features) {
      if (stop_) {
        return false;
      }
      const std::vector<int>& orders = orders_of(node, j);
      if (orders.empty()) {
        continue;  // no response is known
      }
      const int order_class = orders[0];
      const bool grouped = any_grouped_ && data_.is_grouped(j);
      if (grouped) {
        sort_levels(node, j, order_class);
      } else {
        sort_on(node, j);
      }
      if (monotone_ && !equal) {
        find_allowed(j);
      }
      if (weights_ != nullptr) {
        count_weighted(node);
      }
      const int num_missing = static_cast<int>(current_.missing.size());
      Split best;
      int most_even = 0;
      // is this one large enough, so that no other is needed?
      const auto consider = [&](double value, int num_left, bool on_missing, bool missing_right) {
        const int left = num_left + (missing_right ? 0 : num_missing), smaller = std::min(left, num - left);
        if (smaller <= most_even || !(equal ? large_enough(left, num) : may_split(num_left, missing_right, on_missing))) {
          return false;
        }
        if (weights_ != nullptr) {
          const int with_weight = num_weighted_[static_cast<std::size_t>(num_left)] + (missing_right ? 0 : num_weighted_missing_);
          if (with_weight == 0 || with_weight == num_weighted_.back() + num_weighted_missing_) {
            return false;
          }
        }
        most_even = smaller;
        best.attribute = j;
        best.value = value;
        best.num_left = num_left;
        best.on_missing = on_missing;
        best.missing_right = missing_right;
        return smaller >= enough;
      };
      if (num_missing == 0 || !consider(MISSING, current_.size(), true, true)) {
        std::vector<double> values = split_values(node, j, false);
        values.erase(std::remove_if(values.begin(), values.end(), is_missing), values.end());  // of a custom function
        std::sort(values.begin(), values.end());
        for (double value : values) {
          const bool missing_right = num_missing > 0 && hooks_.missing_direction != nullptr && missing_direction(node, j, value) > 0;
          if (consider(value, num_at_or_below(j, value), false, missing_right)) {
            break;
          }
        }
      }
      if (best.attribute < 0) {
        continue;
      }
      Candidate& rule = found.rule = rule_of(best);
      rule.num_left = best.num_left + (best.missing_right ? 0 : num_missing);
      rule.num_right = num - rule.num_left;
      if (num_missing == 0) {
        rule.missing_right = first_direction;
        settle_side(node, rule);
      }
      found.left = make_daughter(node);
      found.right = make_daughter(node);
      distribute(node, current_, best, *found.left, *found.right);
      if (grouped && !best.on_missing) {
        found.left_levels = left_levels_of(j, order_class, best.value, rule.num_left >= rule.num_right);
        rule.value = MISSING;
        rule.left_levels = &found.left_levels;
      }
      send_others(node, rule, *found.left, *found.right);
      if (settings_.split_rule == SplitRule::RANK) {  // see find_split()
        rank_in(node.own_indices);
        rule.left_cost = cost_on_trial(found.left->own_indices);
        rule.right_cost = cost_on_trial(found.right->own_indices);
        rule.cost = rule.left_cost + rule.right_cost;
        compute_cost(*found.left);
        compute_cost(*found.right);
      } else {
        rule.cost = daughters_cost(*found.left, *found.right);
        rule.left_cost = found.left->node_cost;
        rule.right_cost = found.right->node_cost;
      }
      return true;
    }
    return false;
  }

  // Tries the splits of a factor whose levels are split in groups
  YARF_COLD void try_grouped(Node& node, int j, bool first_direction, Split& best) {
    for (int order_class : orders_of(node, j)) {
      if (stop_) {
        return;
      }
      sort_levels(node, j, order_class);
      if (by_scores_ && weights_ != nullptr) {
        score_with_weights(j, first_direction);
      } else if (by_scores_) {
        score(j, first_direction);
      } else {
        try_with_nodes(node, j, first_direction, best);
      }
    }
  }

  static Candidate rule_of(const Split& split) {
    Candidate rule;
    rule.feature = split.attribute;
    rule.value = split.value;
    rule.on_missing = split.on_missing;
    rule.missing_right = split.missing_right;
    return rule;
  }

  // the daughters' shares of the other observations
  void send_others(const Node& node, const Candidate& rule, Node& left, Node& right) const {
    left.own_other_indices.clear();
    right.own_other_indices.clear();
    const std::vector<char> sides = sides_of(rule, node.own_other_indices);
    for (std::size_t i = 0; i < sides.size(); i++) {
      (sides[i] != 0 ? right : left).own_other_indices.push_back(node.own_other_indices[i]);
    }
  }

  // for each of these rows of the training data, does it go right?
  std::vector<char> sides_of(const Candidate& rule, const std::vector<int>& rows) const {
    std::vector<char> sides(rows.size());
    if (rule.custom == nullptr) {
      std::transform(rows.begin(), rows.end(), sides.begin(), [&](int row) { return goes_right(rule, row) ? 1 : 0; });
    } else if (!rows.empty()) {
      const std::vector<double> xs = xs_of(rows);
      call_hook("split_direction_script", hooks_.split_direction, xs.data(), data_.p, static_cast<int>(rows.size()), *rule.custom, sides.data());
    }
    return sides;
  }

  // the features of these rows, one row after the other
  std::vector<double> xs_of(const std::vector<int>& rows) const {
    const std::size_t p = static_cast<std::size_t>(data_.p);
    std::vector<double> xs(rows.size() * p);
    for (std::size_t j = 0; j < p; j++) {
      const double* column = data_.X.data() + j * static_cast<std::size_t>(data_.n);
      for (std::size_t i = 0; i < rows.size(); i++) {
        xs[i * p + j] = column[rows[i]];
      }
    }
    return xs;
  }

  // not for custom splits
  bool goes_right(const Candidate& rule, int row) const {
    const double x = data_.X(row, rule.feature);
    return is_missing(x) ? rule.missing_right : !(rule.on_missing || (rule.left_levels != nullptr ? rule.left_levels->has(x) : x <= rule.value));
  }

  // Splits the node for good
  void carry_out(Node& node, FoundSplit& found) {
    draw_for(node, Draws::DAUGHTERS);
    node.split_attribute = found.rule.feature;
    node.custom_split = std::move(found.custom);
    node.split_value = found.rule.value;
    node.left_levels = std::move(found.left_levels);
    node.split_on_missing = found.rule.on_missing;
    node.send_missing_data_right = found.rule.missing_right;
    node.left = adopt(std::move(found.left));
    node.right = adopt(std::move(found.right));
    place_daughters(node);
    tree_.num_leaves++;
    // the daughters know the observations now
    if (in_arrays_) {
      first_row_.push_back(first_row_[node.id]);
      first_row_.push_back(first_row_[node.id] + node.left->size);
    } else {
      node.size = static_cast<int>(node.own_indices.size());
      std::vector<int>().swap(node.own_indices);
      std::vector<int>().swap(node.own_other_indices);
    }
    if (constrained_) {
      pass_constraints_down(node);
    }
    after_birth(*node.left);
    after_birth(*node.right);
  }

  // --- Updates: see yarf_forest.h ---

  // An observation that comes, goes, or is there another number of times in a node. Its place in the old data matters only if it is not in the new ones.
  struct Change {
    int row, old_row;
    int before, after;  // how often
  };

  static constexpr int SMALLEST_WITH_BLOCKS = 256;  // observations in a node: smaller ones are searched as fast without
  static constexpr int BLOCK_SIZE = 64;             // observations in a block, more or less
  // The bounds are only computed and tried in a node with at least so many observations for each one that comes or goes. Between 25 and 400 it makes hardly any difference; without a limit, updates with many new observations
  // took up to 9% longer than building
  static constexpr std::size_t FOR_EACH_CHANGE = 200;
  static bool changes_little(const Node& node, const std::vector<Change>& changes) { return changes.size() * FOR_EACH_CHANGE < static_cast<std::size_t>(node.nodeSize()); }
  std::unique_ptr<NodeBlocks> collected_;           // of the node that find_split() looks at; nullptr: not wanted

  // A node of the new tree that is still to be split
  struct Todo {
    Node* node;
    int old;                      // the node of the old tree at the same place; -1: there is none with nearly the same observations, so it is grown from scratch
    std::size_t first;            // where the observations of the old one begin in OldTree::rows
    std::vector<Change> changes;  // against the old one. None: all below is the same
  };

  double x_of(const Change& c, int j, const OldTree& old) const { return c.row >= 0 ? data_.X(c.row, j) : old.data->X(c.old_row, j); }
  double y_of(const Change& c, const OldTree& old) const { return c.row >= 0 ? y_[c.row] : old.data->y[c.old_row]; }

  // As the loop in grow(), and in the same order, so that the nodes get the same ids
  bool grow_from(const OldTree& old, TreeArrays& arrays, TreeBlocks& new_blocks, UpdateCounts& counts) {
    const std::size_t about = old.nodes->size() + old.nodes->size() / 8 + 16;
    arrays.nodes.reserve(about);
    arrays.y_preds.reserve(about);
    arrays.costs.reserve(about);
    arrays.sizes.reserve(about);
    const auto finish_leaf = [&](Node& node) {
      make_leaf(node);
      write(arrays, node);
    };
    std::vector<Todo> todo(1);
    todo[0].node = tree_.root;
    todo[0].old = 0;
    todo[0].first = 0;
    todo[0].changes = changes_of_sample(old);
    while (!todo.empty()) {
      if (stop_) {
        return false;
      }
      Todo next = std::move(todo.back());
      todo.pop_back();
      Node& node = *next.node;
      if (next.old >= 0 && next.changes.empty()) {
        copy_below(node, old, next.old, next.first, arrays, new_blocks);
        continue;
      }
      if (next.old < 0 || (*old.nodes)[static_cast<std::size_t>(next.old)].left == static_cast<std::uint32_t>(next.old)) {
        counts.searched += node.nodeSize();
        if (split(node)) {
          write(arrays, node);
          todo.push_back(Todo{node.right, -1, 0, {}});
          todo.push_back(Todo{node.left, -1, 0, {}});
        } else if (!stop_) {
          finish_leaf(node);
        }
        continue;
      }
      counts.nodes++;
      const FlatNode& was = (*old.nodes)[static_cast<std::size_t>(next.old)];
      const int was_on = static_cast<int>(was.attribute_and_missing >> 1);
      FoundSplit found;
      std::shared_ptr<const NodeBlocks> blocks;
      bool is_split = false, same_sides = false;
      const auto known = old.blocks == nullptr ? TreeBlocks::const_iterator() : old.blocks->find(next.old);
      if (old.blocks != nullptr && known != old.blocks->end() && changes_little(node, next.changes)) {
        std::unique_ptr<NodeBlocks> changed(new NodeBlocks(*known->second));
        change_blocks(node, next.changes, old, *changed);
        if (confirm(node, was_on, was.split_value, *changed, found)) {
          blocks = std::move(changed);
          is_split = same_sides = true;
          counts.confirmed++;
        } else {
          counts.in_vain += node.nodeSize();
        }
      }
      if (!is_split) {
        counts.searched += node.nodeSize();
        if (node.nodeSize() >= SMALLEST_WITH_BLOCKS && changes_little(node, next.changes)) {
          collected_.reset(new NodeBlocks());
        }
        is_split = find_split(node, found);
        blocks = std::move(collected_);
        collected_.reset();
      }
      if (stop_) {
        return false;
      }
      if (!is_split) {
        finish_leaf(node);
        continue;
      }
      Todo left{nullptr, -1, 0, {}}, right{nullptr, -1, 0, {}};
      if (found.rule.feature == was_on && pass_down(node, next, was.split_value, found.rule.value, same_sides, old, left.changes, right.changes)) {
        left.old = static_cast<int>(was.left);
        right.old = left.old + 1;
        left.first = next.first;
        right.first = next.first + static_cast<std::size_t>((*old.sizes)[static_cast<std::size_t>(left.old)]);
      }
      carry_out(node, found);
      write(arrays, node);
      if (blocks != nullptr && !blocks->of_features.empty()) {
        new_blocks[node.id] = blocks;
      }
      left.node = node.left;
      right.node = node.right;
      todo.push_back(std::move(right));
      todo.push_back(std::move(left));
    }
    return !stop_;
  }

  // Both samples are in ascending order
  std::vector<Change> changes_of_sample(const OldTree& old) const {
    std::vector<int> before(static_cast<std::size_t>(data_.n), 0), after = before;
    std::vector<Change> changes;
    for (std::size_t i = 0; i < old.sample->size();) {
      const int row = (*old.sample)[i], to = (*old.new_rows)[static_cast<std::size_t>(row)];
      int num = 0;
      for (; i < old.sample->size() && (*old.sample)[i] == row; i++) {
        num++;
      }
      if (to < 0) {
        changes.push_back(Change{-1, row, num, 0});
      } else {
        before[static_cast<std::size_t>(to)] = num;
      }
    }
    for (int row : tree_.bootstrap_indices) {
      after[static_cast<std::size_t>(row)]++;
    }
    for (int row = 0; row < data_.n; row++) {
      const std::size_t r = static_cast<std::size_t>(row);
      if (before[r] != after[r]) {
        changes.push_back(Change{row, -1, before[r], after[r]});
      }
    }
    return changes;
  }

  // the entries of a node that is a leaf, or has just been split
  static void write(TreeArrays& arrays, const Node& node) {
    const std::size_t i = static_cast<std::size_t>(node.id);
    make_room(arrays, i);
    arrays.nodes[i] = node.is_leaf ? FlatNode{std::numeric_limits<double>::infinity(), static_cast<std::uint32_t>(i), 0}
                                   : FlatNode{node.split_value, static_cast<std::uint32_t>(node.left->id), 2 * static_cast<std::uint32_t>(node.split_attribute) + (node.send_missing_data_right ? 1 : 0)};
    arrays.y_preds[i] = node.y_pred;
    arrays.costs[i] = node.node_cost;
    arrays.sizes[i] = static_cast<std::uint32_t>(node.nodeSize());
  }
  static void make_room(TreeArrays& arrays, std::size_t i) {
    if (i >= arrays.nodes.size()) {
      arrays.nodes.resize(i + 1);
      arrays.y_preds.resize(i + 1);
      arrays.costs.resize(i + 1);
      arrays.sizes.resize(i + 1);
    }
  }

  // Copies a node that has the same observations as an old one, and all below it
  void copy_below(const Node& top, const OldTree& old, int old_top, std::size_t first, TreeArrays& arrays, TreeBlocks& new_blocks) {
    copies_.assign(1, std::make_pair(static_cast<std::uint32_t>(old_top), static_cast<std::uint32_t>(top.id)));
    const std::uint32_t first_below = static_cast<std::uint32_t>(next_id_);
    std::size_t last = first;
    while (!copies_.empty()) {
      const std::size_t i = copies_.back().first, to = copies_.back().second;
      copies_.pop_back();
      if (taken_over_ != nullptr) {
        taken_over_->new_ids[i] = static_cast<std::uint32_t>(to);
      }
      make_room(arrays, to);
      FlatNode& node = arrays.nodes[to] = (*old.nodes)[i];
      arrays.y_preds[to] = (*old.y_preds)[i];
      arrays.costs[to] = (*old.costs)[i];
      const std::uint32_t size = arrays.sizes[to] = (*old.sizes)[i];
      if (node.left == i) {
        node.left = static_cast<std::uint32_t>(to);
        last += size;
        continue;
      }
      if (old.blocks != nullptr && size >= static_cast<std::uint32_t>(SMALLEST_WITH_BLOCKS)) {
        const auto known = old.blocks->find(static_cast<int>(i));
        if (known != old.blocks->end()) {
          new_blocks[static_cast<int>(to)] = known->second;
        }
      }
      const std::uint32_t was_left = node.left;
      node.left = static_cast<std::uint32_t>(next_id_);
      next_id_ += 2;
      tree_.num_leaves++;
      copies_.emplace_back(was_left + 1, node.left + 1);
      copies_.emplace_back(was_left, node.left);
    }
    if (taken_over_ != nullptr) {
      taken_over_->subtrees.push_back(TakenOver::Subtree{static_cast<std::uint32_t>(top.id), first_below, static_cast<std::uint32_t>(next_id_) - 1});
    }
    // the leaves are in the same order there, and get their row numbers where make_leaf() would put them
    std::transform(old.rows->begin() + static_cast<std::ptrdiff_t>(first), old.rows->begin() + static_cast<std::ptrdiff_t>(last), memory_.rows.begin() + first_row_[top.id],
                   [&](int row) { return (*old.new_rows)[static_cast<std::size_t>(row)]; });
    first_row_.resize(static_cast<std::size_t>(next_id_));  // those of the copied nodes are not needed, but the next ones come after them
  }
  TakenOver* taken_over_ = nullptr;
  std::vector<std::pair<std::uint32_t, std::uint32_t>> copies_;  // nodes of the old tree, and their numbers in the new one

  // Which observations come and go in the daughters, if a split at was_at moves to `at`. same_sides: is it known that no others than those that have changed are between the two? False if there are so many that both
  // daughters are better grown from scratch. (Utgoff 1994 calls it slewing to move a cut in this way.)
  bool pass_down(const Node& node, const Todo& todo, double was_at, double at, bool same_sides, const OldTree& old, std::vector<Change>& left, std::vector<Change>& right) {
    const int j = static_cast<int>((*old.nodes)[static_cast<std::size_t>(todo.old)].attribute_and_missing >> 1);
    const auto pass = [&](Change c, bool was_right, bool is_right) {
      if (was_right == is_right) {
        if (c.before != c.after) {
          (is_right ? right : left).push_back(c);
        }
        return;
      }
      if (c.before > 0) {
        (was_right ? right : left).push_back(Change{c.row, c.old_row, c.before, 0});
      }
      if (c.after > 0) {
        (is_right ? right : left).push_back(Change{c.row, c.old_row, 0, c.after});
      }
    };
    for (const Change& c : todo.changes) {
      const double x = x_of(c, j, old);
      pass(c, !(x <= was_at), !(x <= at));
    }
    if (same_sides || was_at == at) {
      return true;
    }
    has_changed_.resize(static_cast<std::size_t>(data_.n), 0);
    for (const Change& c : todo.changes) {
      if (c.row >= 0) {
        has_changed_[static_cast<std::size_t>(c.row)] = 1;
      }
    }
    const double low = std::min(was_at, at), high = std::max(was_at, at);
    const double* column = data_.X.data() + static_cast<std::size_t>(j) * static_cast<std::size_t>(data_.n);
    std::vector<Change> moved;
    std::size_t num_moved = 0;
    for (int row : rows_of(node)) {
      const double x = column[row];
      if (x > low && x <= high && !has_changed_[static_cast<std::size_t>(row)]) {
        num_moved++;
        if (!moved.empty() && moved.back().row == row) {  // the same row several times: they are neighbors
          moved.back().before++;
          moved.back().after++;
        } else {
          moved.push_back(Change{row, -1, 1, 1});
        }
      }
    }
    for (const Change& c : todo.changes) {
      if (c.row >= 0) {
        has_changed_[static_cast<std::size_t>(c.row)] = 0;
      }
    }
    if (num_moved * 8 >= static_cast<std::size_t>(node.nodeSize())) {
      left.clear();
      right.clear();
      return false;
    }
    for (const Change& c : moved) {
      const double x = column[c.row];
      pass(c, !(x <= was_at), !(x <= at));
    }
    return true;
  }
  std::vector<char> has_changed_;  // for each row; all 0 outside of pass_down()

  static std::size_t block_of(const std::vector<SplitBlock>& blocks, double x) {
    return static_cast<std::size_t>(std::lower_bound(blocks.begin(), blocks.end(), x, [](const SplitBlock& block, double value) { return block.end < value; }) - blocks.begin());
  }

  // Widens the strips for these changes. Without looking at any other observation
  void change_blocks(Node& node, const std::vector<Change>& changes, const OldTree& old, NodeBlocks& blocks) {
    // the random numbers in the order in which find_split() takes them
    draw_for(node, Draws::SPLIT);
    tried_ = features_to_try(node);
    first_direction_ = tree_.rng.rand() > 0.5;
    if (settings_.redraw_constant) {
      draw_until_one_varies(node, tried_);
    }
    if (tried_ != blocks.features) {
      blocks.of_features.clear();
      return;
    }
    for (const Change& c : changes) {
      const double num = c.after - c.before, y = y_of(c, old) - blocks.center;
      blocks.spread += std::abs(num * y);
      blocks.num_added += std::abs(num);
      for (std::size_t k = 0; k < tried_.size(); k++) {
        const double x = x_of(c, tried_[k], old);
        SplitBlock& block = blocks.of_features[k][block_of(blocks.of_features[k], x)];
        if (block.size <= 0 && num > 0) {
          block.only_value = x;
        } else if (block.only_value != x) {  // also if it is NaN
          block.only_value = MISSING;
        }
        block.size += num;
        block.sum += num * y;
        const double step = num * (y - block.slope);
        block.low = std::min(block.low, block.low + step);
        block.high = std::max(block.high, block.high + step);
      }
    }
  }
  std::vector<int> tried_;  // the features of the node
  bool first_direction_ = false;

  // the sorted observations begin, ..., end - 1 of `sorted` as a block; ys: their responses less the center, by position
  template <class Response>
  SplitBlock summary(const SortedFeature& sorted, int j, int begin, int end, double last, Response y_at) const {
    SplitBlock block;
    block.end = last;
    block.size = end - begin;
    for (int i = begin; i < end; i++) {
      block.sum += y_at(sorted.position(i));
    }
    block.slope = end > begin ? block.sum / block.size : 0;
    if (end > begin && sorted.rank(begin) == sorted.rank(end - 1)) {
      block.only_value = value_at(sorted, j, begin);
    }
    double n = 0, s = 0;
    for (int i = begin; i < end; i++) {
      n++;
      s += y_at(sorted.position(i));
      if (i + 1 == end || sorted.rank(i) != sorted.rank(i + 1)) {
        block.low = std::min(block.low, s - block.slope * n);
        block.high = std::max(block.high, s - block.slope * n);
      }
    }
    return block;
  }

  // The same divided into blocks of about BLOCK_SIZE observations. Equal values are in the same one. The last one ends at `last`
  template <class Response>
  void add_blocks(const SortedFeature& sorted, int j, int begin, int end, double last, Response y_at, std::vector<SplitBlock>& blocks) const {
    while (begin < end) {
      int next = begin + 1;
      while (next < end && (sorted.rank(next) == sorted.rank(next - 1) || (next - begin < BLOCK_SIZE && !starts_long_run(sorted, next, end)))) {
        next++;
      }
      blocks.push_back(summary(sorted, j, begin, next, next == end ? last : value_at(sorted, j, next - 1), y_at));
      begin = next;
    }
  }
  // So many equal values get a block of their own, whose bound is exact
  static bool starts_long_run(const SortedFeature& sorted, int i, int end) { return i + BLOCK_SIZE <= end && sorted.rank(i) == sorted.rank(i + BLOCK_SIZE - 1) && sorted.rank(i) != sorted.rank(i - 1); }

  // in find_split(), after prepare() and sort_on()
  void collect_blocks(int j) {
    if (collected_->of_features.empty()) {
      collected_->center = node_mean_;
      collected_->num_added = static_cast<double>(node_centered_ys_.size());
      for (double y : node_centered_ys_) {
        collected_->spread += std::abs(y);
      }
    }
    collected_->features.push_back(j);
    collected_->of_features.emplace_back();
    add_blocks(current_, j, 0, current_.size(), std::numeric_limits<double>::infinity(), [this](int position) { return node_centered_ys_[static_cast<std::size_t>(position)]; }, collected_->of_features.back());
  }

  // Of a node with N observations and the sum S: by how much a split with n on the left, whose sum is s up to `error`, lowers the squared error at most, rounding included
  struct Reductions {
    double N, S, error;
    double unsplit() const { return S * S / N; }
    double at_most(double n, double s) const {
      const double left = std::abs(s) + error, right = std::abs(S - s) + 2 * error;
      const double top = left * left / n + right * right / (N - n), base = unsplit();
      return top - base + 1e-13 * (top + base);
    }
  };

  // The most that a split of the block can lower the squared error, if n0 observations with the sum s0 are left of the block; -infinity: it has no split
  static double most_in(const SplitBlock& block, double n0, double s0, const Reductions& r) {
    const double none = -std::numeric_limits<double>::infinity();
    if (block.size <= 0) {
      return none;
    }
    const double last = std::min(n0 + block.size, r.N - 1);
    if (!is_missing(block.only_value)) {
      return n0 + block.size < r.N ? r.at_most(n0 + block.size, s0 + block.sum) : none;
    }
    const double first = n0 + 1;
    if (first > last) {
      return none;
    }
    double most = none;
    for (double n : {first, last}) {
      for (double off : {block.low, block.high}) {
        most = std::max(most, r.at_most(n, s0 + block.slope * (n - n0) + off));
      }
    }
    return most;
  }

  // Is the split of feature f at was_at still the best one, by a clear margin? If so, `found` is it, with a value in the middle between its present neighbors, as find_split() would return it. `blocks`, which have had
  // the changes, are made narrow again where the observations were looked at. If not, nothing is known, and `blocks` are of no use.
  bool confirm(Node& node, int f, double was_at, NodeBlocks& blocks, FoundSplit& found) {
    if (blocks.of_features.empty() || must_be_leaf(node)) {
      return false;
    }
    const std::vector<int>& features = blocks.features;
    if (std::find(features.begin(), features.end(), f) == features.end()) {
      return false;
    }
    prepare(node);
    sort_on(node, f);
    const int m = current_.size();
    int num_left = 0;
    for (int step = m; step > 0; step /= 2) {
      while (num_left + step <= m && value_at(current_, f, num_left + step - 1) <= was_at) {
        num_left += step;
      }
    }
    if (num_left == 0 || num_left == m) {
      return false;
    }
    // how much the present split lowers the squared error
    double left_sum = 0, right_sum = 0;
    for (int i = 0; i < m; i++) {
      (i < num_left ? left_sum : right_sum) += node_centered_ys_[static_cast<std::size_t>(current_.position(i))];
    }
    const double N = m, sum = left_sum + right_sum;
    const double reduction = left_sum * left_sum / num_left + right_sum * right_sum / (N - num_left) - sum * sum / N;
    // The scores of find_split() are within tolerance_, and it computes those within 2 tolerance_ of the lowest from scratch. So a split that is this much worse can neither win there nor tie.
    const double target = reduction - 8 * tolerance_;
    if (!(target > 0)) {
      return false;
    }
    // Everything in the blocks is relative to their center
    const double shift = node_mean_ - blocks.center;
    const auto y_at = [&](int position) { return node_ys_[static_cast<std::size_t>(position)] - blocks.center; };
    Reductions r;
    r.N = N;
    r.S = sum + N * shift;
    r.error = 1e-15 * (blocks.num_added + 16) * blocks.spread;  // more than what so many additions can be off
    // Where are the splits that come near? Each block that may have one is opened: its observations are looked at (Alsabti, Ranka and Singh 1998; Jin and Agrawal 2003).
    is_open_.resize(features.size());
    bool on_f = true;
    std::swap(sorted_on_f_, current_);
    for (std::size_t k = 0; k < features.size(); k++) {
      std::vector<SplitBlock>& of_feature = blocks.of_features[k];
      const int j = features[k];
      std::vector<char>& open = is_open_[k];
      open.assign(of_feature.size(), 0);
      bool any = false;
      double n0 = 0, s0 = 0;
      for (std::size_t b = 0; b < of_feature.size(); b++) {
        const SplitBlock& block = of_feature[b];
        if (most_in(block, n0, s0, r) >= target) {
          const bool present = j == f && !is_missing(block.only_value) && n0 + block.size == num_left;
          if (!is_missing(block.only_value) && !present) {
            return false;  // this is a split
          }
          open[b] = present ? 0 : 1;
          any = any || !present;
        }
        n0 += block.size;
        s0 += block.sum;
      }
      if (n0 != N) {
        return false;  // cannot be
      }
      if (!any) {
        continue;
      }
      on_f = j == f;
      const SortedFeature& sorted = on_f ? sorted_on_f_ : sort_in(node, j, of_feature, open);
      std::vector<SplitBlock>& tighter = tighter_;
      tighter.clear();
      n0 = s0 = 0;
      int at = 0;
      for (std::size_t b = 0; b < of_feature.size(); b++) {
        const SplitBlock& block = of_feature[b];
        if (!open[b]) {
          tighter.push_back(block);
          n0 += block.size;
          s0 += block.sum;
          at += on_f ? static_cast<int>(block.size) : 0;
          continue;
        }
        const int begin = at, end = at + static_cast<int>(block.size);
        if (end > sorted.size()) {
          return false;  // cannot be
        }
        double n = n0, s = s0;
        for (int i = begin; i < end; i++) {
          n++;
          s += y_at(sorted.position(i));
          const bool is_split = n < N && (i + 1 == end || sorted.rank(i) != sorted.rank(i + 1));
          if (is_split && !(on_f && n == num_left) && r.at_most(n, s) >= target) {
            return false;
          }
        }
        if (end - begin >= 2 * BLOCK_SIZE) {
          add_blocks(sorted, j, begin, end, block.end, y_at, tighter);
        } else {
          tighter.push_back(summary(sorted, j, begin, end, block.end, y_at));
        }
        at = end;
        n0 = n;
        s0 = s;
      }
      std::swap(of_feature, tighter);
    }
    std::swap(sorted_on_f_, current_);

    Split best;
    best.attribute = f;
    best.num_left = num_left;
    best.missing_right = first_direction_;
    ys_.clear();
    for (std::uint64_t key : current_.present) {
      ys_.push_back(node_ys_[key & 0xFFFFFFFFu]);
    }
    exact_sses(num_left, m, 0, first_direction_, best.left_cost, best.right_cost);
    best.cost = best.left_cost + best.right_cost;
    if (!(best.cost < node.node_cost)) {
      return false;
    }
    best.value = midpoint(current_, f, num_left - 1);
    make_daughters(node, current_, best, found);
    return true;
  }
  std::vector<std::vector<char>> is_open_;
  std::vector<SplitBlock> tighter_;
  SortedFeature sorted_on_f_;

  // the observations of the node that are in open blocks, sorted on feature j. The others are left out.
  const SortedFeature& sort_in(const Node& node, int j, const std::vector<SplitBlock>& blocks, const std::vector<char>& open) {
    // neighboring open blocks are one range of values (above, up to]
    ranges_.clear();
    for (std::size_t b = 0; b < blocks.size(); b++) {
      if (open[b]) {
        if (b > 0 && open[b - 1]) {
          ranges_.back().second = blocks[b].end;
        } else {
          ranges_.emplace_back(b == 0 ? -std::numeric_limits<double>::infinity() : blocks[b - 1].end, blocks[b].end);
        }
      }
    }
    const bool from_the_first = open[0] != 0;  // -infinity can be a value too
    const Rows rows = rows_of(node);
    const double* column = data_.X.data() + static_cast<std::size_t>(j) * static_cast<std::size_t>(data_.n);
    const std::uint32_t* ranks = ranks_.ranks(j);
    current_.present.clear();
    current_.missing.clear();
    sorted_rows_ = rows.data();
    for (std::size_t i = 0; i < rows.size(); i++) {
      const double x = column[rows[i]];
      bool in = from_the_first && x <= ranges_[0].second;
      for (std::size_t k = 0; !in && k < ranges_.size() && x > ranges_[k].first; k++) {
        in = x <= ranges_[k].second;
      }
      if (in) {
        current_.present.push_back((static_cast<std::uint64_t>(ranks[rows[i]]) << 32) | i);
      }
    }
    sort_on_ranks(current_.present, sort_buffer_, ranks_.num_values(j));
    return current_;
  }
  std::vector<std::pair<double, double>> ranges_;

  // the daughters of a split that is chosen by scores
  void make_daughters(Node& node, const SortedFeature& sorted, const Split& best, FoundSplit& found) {
    found.left = make_daughter(node);
    found.right = make_daughter(node);
    distribute_in_arrays(node, sorted, best, *found.left, *found.right);
    found.left->node_cost = best.left_cost;
    found.right->node_cost = best.right_cost;
    found.rule = rule_of(best);
    found.rule.cost = best.cost;
    found.rule.left_cost = best.left_cost;
    found.rule.right_cost = best.right_cost;
    found.rule.num_left = found.left->nodeSize();
    found.rule.num_right = found.right->nodeSize();
  }

  // --- Constraints ---

  // for the node that is split now
  YARF_COLD void prepare_constraints(const Node& node) {
    cost_here_ = node.node_cost;
    if (monotone_) {
      prepare_monotone(node);
    }
  }

  // from a node that was split to its daughters
  YARF_COLD void pass_constraints_down(const Node& node) {
    if (monotone_) {
      pass_bounds_down(node);
    }
    if (grouped_features_) {
      pass_groups_down(node);
    }
    if (penalized_) {
      for (int j : features_of(node)) {
        use(j);
      }
    }
  }

  // --- Which features may be split below one another: see Settings::interaction_groups ---

  // that with these groups, which are ascending and have at least one
  int place_of(const std::vector<int>& groups) {
    const auto known = place_of_allowed_.find(groups);
    if (known != place_of_allowed_.end()) {
      return known->second;
    }
    std::vector<int> features;
    for (int g : groups) {
      features.insert(features.end(), groups_[static_cast<std::size_t>(g)].begin(), groups_[static_cast<std::size_t>(g)].end());
    }
    std::sort(features.begin(), features.end());
    features.erase(std::unique(features.begin(), features.end()), features.end());
    allowed_sets_.emplace_back(new Allowed{groups, choice_among(features)});
    return place_of_allowed_[groups] = static_cast<int>(allowed_sets_.size()) - 1;
  }

  YARF_COLD const Allowed& allowed_in(const Node& node) {
    if (allowed_sets_.empty()) {  // the root
      std::vector<char> is_in_one(static_cast<std::size_t>(data_.p), 0);
      groups_ = settings_.interaction_groups;
      for (std::vector<int>& group : groups_) {
        std::sort(group.begin(), group.end());
        for (int j : group) {
          is_in_one[static_cast<std::size_t>(j)] = 1;
        }
      }
      for (int j = 0; j < data_.p; j++) {
        if (!is_in_one[static_cast<std::size_t>(j)]) {
          groups_.emplace_back(1, j);
        }
      }
      std::vector<int> all(groups_.size());
      std::iota(all.begin(), all.end(), 0);
      allowed_of_node_.assign(1, place_of(all));
    }
    return *allowed_sets_[static_cast<std::size_t>(allowed_of_node_[static_cast<std::size_t>(node.id)])];
  }

  // the groups that are allowed in this node and have all these features
  std::vector<int> groups_with(const Node& node, const std::vector<int>& features) {
    std::vector<int> groups;
    for (int g : allowed_in(node).groups) {
      const std::vector<int>& group = groups_[static_cast<std::size_t>(g)];
      if (std::all_of(features.begin(), features.end(), [&](int j) { return std::binary_search(group.begin(), group.end(), j); })) {
        groups.push_back(g);
      }
    }
    return groups;
  }

  YARF_COLD void pass_groups_down(const Node& node) {
    const int place = place_of(groups_with(node, features_of(node)));
    allowed_of_node_.resize(tree_.nodes.size());
    allowed_of_node_[static_cast<std::size_t>(node.left->id)] = allowed_of_node_[static_cast<std::size_t>(node.right->id)] = place;
  }

  // --- Penalties for features that are not used yet: see Settings::feature_penalties. Within a feature, the best split stays the best, so only features are compared in another way. ---

  std::vector<const std::vector<int>*> group_of_;  // for each feature, those that are one with it; nullptr: only itself
  std::vector<double> gain_shares_;                // for each feature, which share of the gain counts now
  double cost_here_ = 0;                           // of the node being split

  YARF_COLD void prepare_penalties(const std::vector<char>& used) {
    gain_shares_.clear();
    for (double penalty : settings_.feature_penalties) {
      gain_shares_.push_back(1 - penalty);
    }
    group_of_.assign(gain_shares_.size(), nullptr);
    for (const std::vector<int>& group : data_.feature_groups) {
      for (int j : group) {
        group_of_[static_cast<std::size_t>(j)] = &group;
      }
    }
    for (std::size_t j = 0; j < used.size(); j++) {
      if (used[j]) {
        use(static_cast<int>(j));
      }
    }
  }

  void use(int j) {
    gain_shares_[static_cast<std::size_t>(j)] = 1;
    if (group_of_[static_cast<std::size_t>(j)] != nullptr) {
      for (int other : *group_of_[static_cast<std::size_t>(j)]) {
        gain_shares_[static_cast<std::size_t>(other)] = 1;
      }
    }
  }

  // The cost by which a split of feature j is judged: that of the node less the gain that counts. The same for scores, if that of the node is given.
  double judged(double cost, int j, double of_node) const {
    const double share = gain_shares_[static_cast<std::size_t>(j)];
    return share < 1 ? of_node + share * (cost - of_node) : cost;
  }

  // A custom split counts as its feature with the largest penalty
  double judged(const Candidate& c, double cost) const {
    if (c.custom == nullptr) {
      return judged(cost, c.feature, cost_here_);
    }
    double highest = cost;
    for (int j : c.custom->features) {
      highest = std::max(highest, judged(cost, j, cost_here_));
    }
    return highest;
  }

  // --- Monotone features: see Bounds in yarf_forest.h ---

  YARF_COLD void check_monotone_responses() const {
    const std::string of_tree = " of tree " + std::to_string(tree_.tree_num + 1);
    if (regression_ != data_.is_a_regression) {
      throw std::runtime_error("monotone predictions are of the same kind in all trees, but the responses" + of_tree + " are of another");
    }
    if (std::any_of(tree_.bootstrap_indices.begin(), tree_.bootstrap_indices.end(), [this](int row) { return is_missing(y_[row]) || (!regression_ && y_[row] > 2); })) {
      throw std::runtime_error("monotone predictions need responses that are numbers or two classes, and none may be missing, unlike those" + of_tree);
    }
  }

  // for the daughters of a node
  YARF_COLD void pass_bounds_down(const Node& node) {
    bounds_.resize(tree_.nodes.size());
    const std::size_t left = static_cast<std::size_t>(node.left->id), right = static_cast<std::size_t>(node.right->id);
    bounds_[left] = bounds_[right] = bounds_[static_cast<std::size_t>(node.id)];
    separate_bounds(node, settings_.monotone, value_of_leaf(tree_, node.left->own_indices, settings_.split_rule), value_of_leaf(tree_, node.right->own_indices, settings_.split_rule), bounds_[left], bounds_[right]);
  }

  // sets Node::y_pred
  YARF_COLD void assign_bounded(Node& node) {
    bounds_.resize(tree_.nodes.size());
    const double value = bounds_[static_cast<std::size_t>(node.id)].clip(value_of_leaf(tree_, node.own_indices, settings_.split_rule));
    node.y_pred = regression_ ? value : vote_of_share(tree_, value);
  }

  YARF_COLD void prepare_monotone(const Node& node) {
    bounds_.resize(tree_.nodes.size());
    bounds_here_ = bounds_[static_cast<std::size_t>(node.id)];
    node_values_.clear();
    for (int row : node.own_indices) {
      node_values_.push_back(regression_ ? y_[row] : y_[row] == 2 ? 1 : 0);
    }
    if (weights_ != nullptr) {
      node_weights_ = weights_of(node.own_indices);
    }
  }

  // for each split of current_ into two values: are the predictions of the daughters in the right order and within the bounds of the node?
  YARF_COLD void find_allowed(int j) {
    const bool any_missing = !current_.missing.empty();
    const int m = current_.size(), sign = settings_.monotone[static_cast<std::size_t>(j)];
    if (sign == 0) {
      allowed_[0].assign(static_cast<std::size_t>(m) + 1, 1);
      allowed_[1].assign(static_cast<std::size_t>(m) + 1, 1);
      return;
    }
    const auto is_within = [this](double value) { return value >= bounds_here_.low && value <= bounds_here_.high; };
    for (int right = 0; right < 2; right++) {
      std::vector<char>& allowed = allowed_[right];
      if (right == 1 && !any_missing) {
        allowed = allowed_[0];
        break;
      }
      if (settings_.split_rule == SplitRule::ABSOLUTE) {
        sum_absolute(right == 1, true);
      } else {
        double sum = 0;
        sum_from_both_ends(right == 1, true, [&] { sum = 0; }, [&](int position, double weight) { sum += weight * node_values_[static_cast<std::size_t>(position)]; }, [&](double n) { return sum / n; });
      }
      const std::vector<double> &lefts = left_costs_[right], &rights = right_costs_[right];
      allowed.resize(static_cast<std::size_t>(m) + 1);
      for (std::size_t i = 0; i < allowed.size(); i++) {
        allowed[i] = is_within(lefts[i]) && is_within(rights[i]) && sign * (rights[i] - lefts[i]) >= 0;
      }
    }
  }

  // may current_ be split so, for all that is known besides the costs? num_left: of the present observations
  bool may_split(int num_left, bool missing_right, bool on_missing) const {
    const int num_missing = static_cast<int>(current_.missing.size()), left = num_left + (missing_right ? 0 : num_missing);
    return large_enough(left, current_.size() + num_missing) && (!monotone_ || on_missing || allowed_[missing_right][static_cast<std::size_t>(num_left)] != 0);
  }

  // --- Extremely randomized trees ---

  // Uniform between the smallest and the largest value in the node, which differ. At least one observation is on each side.
  double random_value(double low, double high) {
    double value = low + tree_.rng.rand() * (high - low);
    if (!(std::isfinite(value) && value >= low)) {  // the difference may be infinite
      value = between(low, high);
    }
    return value < high ? value : low;
  }

  // The best of the random splits of these features, found without sorting: with the splits, costs and random numbers of split_values() in the other ways
  YARF_COLD bool find_random_split(Node& node, const std::vector<int>& features, bool first_direction, FoundSplit& found) {
    if (!(node.node_cost > 0)) {
      return false;  // no split can be better
    }
    prepare(node);
    const std::vector<int>& rows = node.own_indices;
    add_up(rows.size(), [](std::size_t) { return true; }, random_all_);
    Candidate best;
    double lowest = std::numeric_limits<double>::infinity();
    bool any_missing = false;  // of the feature of the best split
    int best_class = 0;        // by which the levels of it are ordered
    for (int j : features) {
      if (stop_) {
        return false;
      }
      const int order_class = orders_of(node, j)[0];
      const double score = score_random_splits(rows, j, order_class, first_direction, lowest, best);
      if (score < lowest) {
        lowest = score;
        any_missing = num_random_missing_ > 0;
        best_class = order_class;
      }
    }
    if (best.feature < 0) {
      return false;
    }
    if (is_grouped(best)) {
      found.left_levels = left_levels_of(best.feature, best_class, best.value, true);
      best.left_levels = &found.left_levels;
      const auto num_left = std::count_if(rows.begin(), rows.end(), [&](int row) { return !goes_right(best, row); });
      found.left_levels = left_levels_of(best.feature, best_class, best.value, 2 * num_left >= static_cast<std::ptrdiff_t>(rows.size()));
      best.value = MISSING;
    }
    if (!any_missing) {
      const int num_left = static_cast<int>(std::count_if(rows.begin(), rows.end(), [&](int row) { return !goes_right(best, row); }));
      best.missing_right = side_without_missing(num_left, static_cast<int>(rows.size()), first_direction);
    }
    found.left = make_daughter(node);
    found.right = make_daughter(node);
    for (int row : rows) {
      (goes_right(best, row) ? found.right : found.left)->own_indices.push_back(row);
    }
    best.left_cost = found.left->node_cost = default_cost(found.left->own_indices);
    best.right_cost = found.right->node_cost = default_cost(found.right->own_indices);
    best.cost = combine(best.left_cost, best.right_cost, weight_of(found.left->own_indices), weight_of(found.right->own_indices));
    if (!(best.cost < node.node_cost)) {
      return false;
    }
    best.num_left = found.left->nodeSize();
    best.num_right = found.right->nodeSize();
    send_others(node, best, *found.left, *found.right);
    found.rule = best;
    return true;
  }

  // of the observations of the node, by position, for which take() is true
  template <class Take>
  void add_up(std::size_t n, Take take, RandomSide& side) const {
    int num = 0;
    double size = 0;
    if (regression_) {
      const double* ys = weights_ == nullptr ? node_centered_ys_.data() : node_weighted_ys_.data();
      double sum = 0;
      if (weights_ == nullptr) {
        for (std::size_t i = 0; i < n; i++) {
          const bool in = take(i);
          num += in;
          sum += in ? ys[i] : 0.0;
        }
        size = num;
      } else {
        for (std::size_t i = 0; i < n; i++) {
          const bool in = take(i);
          num += in;
          size += in ? node_weights_[i] : 0.0;
          sum += in ? ys[i] : 0.0;
        }
      }
      side.tops.assign(1, sum);
    } else {
      side.tops.assign(static_cast<std::size_t>(num_classes_), 0);
      for (std::size_t i = 0; i < n; i++) {
        const bool in = take(i);
        const double weight = in ? (weights_ == nullptr ? 1.0 : node_weights_[i]) : 0.0;
        num += in;
        size += weight;
        side.tops[static_cast<std::size_t>(node_classes_[i])] += weight;
      }
    }
    side.size = size;
    side.num = num;
  }

  // Scores the random splits of a feature: the sums of squared errors less that of the squared responses, or the same for classes as 0 and 1. If one is below `lowest`, it becomes `best`. Returns
  // the lowest score.
  double score_random_splits(const std::vector<int>& rows, int j, int order_class, bool first_direction, double lowest, Candidate& best) {
    const double INF = std::numeric_limits<double>::infinity();
    const std::size_t n = rows.size();
    const double* column = data_.X.data() + static_cast<std::size_t>(j) * static_cast<std::size_t>(data_.n);
    node_xs_.resize(n);
    double* xs = node_xs_.data();
    double low = INF, high = -INF;
    int num_present = 0;
    const int* places = data_.is_grouped(j) ? places_of(j, order_class).data() : nullptr;
    for (std::size_t i = 0; i < n; i++) {
      double x = column[rows[i]];
      if (places != nullptr && x == x) {
        x = places[static_cast<std::size_t>(x)];
      }
      xs[i] = x;
      num_present += x == x;
      if (weights_ == nullptr || node_weights_[i] > 0) {  // comparisons with a missing value are false
        low = x < low ? x : low;
        high = x > high ? x : high;
      }
    }
    num_random_missing_ = static_cast<int>(n) - num_present;
    if (num_random_missing_ > 0) {
      add_up(n, [xs](std::size_t i) { return xs[i] != xs[i]; }, random_missing_);
    }
    double found = INF;
    const auto try_split = [&](const RandomSide& left, bool with_missing, const Candidate& rule) {
      const double size = left.size + (with_missing ? random_missing_.size : 0), right_size = random_all_.size - size;
      const int num = left.num + (with_missing ? random_missing_.num : 0);
      if (!(size > 0 && right_size > 0) || num == 0 || num == random_all_.num || !large_enough(num, random_all_.num)) {
        return;
      }
      double left_top = 0, right_top = 0;
      for (std::size_t c = 0; c < left.tops.size(); c++) {
        const double top = left.tops[c] + (with_missing ? random_missing_.tops[c] : 0), rest = random_all_.tops[c] - top;
        left_top += top * top;
        right_top += rest * rest;
      }
      const double score = -(left_top / size + right_top / right_size);
      // of splits that differ by rounding only, such as the same one on two features, the first
      if (score < std::min(lowest, found) - 2 * tolerance_) {
        found = score;
        best = rule;
      }
    };
    Candidate rule;
    rule.feature = j;
    if (low < high) {
      random_values_.clear();
      for (int k = 0; k < settings_.num_random_splits; k++) {
        random_values_.push_back(random_value(low, high));
      }
      std::sort(random_values_.begin(), random_values_.end());
      for (const double value : random_values_) {
        add_up(n, [xs, value](std::size_t i) { return xs[i] <= value; }, random_left_);
        rule.value = value;
        for (int direction = 0; direction < (num_random_missing_ > 0 ? 2 : 1); direction++) {
          rule.missing_right = direction == 0 ? first_direction : !first_direction;
          try_split(random_left_, !rule.missing_right && num_random_missing_ > 0, rule);
        }
      }
    }
    if (num_random_missing_ > 0) {
      rule.value = MISSING;
      rule.on_missing = rule.missing_right = true;
      add_up(n, [xs](std::size_t i) { return xs[i] == xs[i]; }, random_left_);
      try_split(random_left_, false, rule);
    }
    return found;
  }

  // --- With all splits listed ---

  // Lists all splits of the node, lets one be chosen and makes its daughters
  bool find_candidate(Node& node, const std::vector<int>& features, bool first_direction, FoundSplit& found) {
    splitting_ = &node;
    candidates_.clear();
    sources_.clear();
    num_sorted_ = 0;
    if (default_costs_) {
      if (hooks_.choose_split == nullptr && !(node.node_cost > 0)) {
        return false;  // no split can be better
      }
      prepare(node);
    }
    if (sorted_.size() < features.size()) {
      sorted_.resize(features.size());
    }
    candidate_levels_.clear();
    for (int j : features) {
      const std::vector<int>& orders = orders_of(node, j);
      if (sorted_.size() < static_cast<std::size_t>(num_sorted_) + orders.size()) {
        sorted_.resize(static_cast<std::size_t>(num_sorted_) + orders.size() + features.size());
      }
      for (int order_class : orders) {
        if (stop_) {
          return false;
        }
        list_candidates(node, j, first_direction, order_class, order_class == orders[0]);
      }
    }
    if (hooks_.split_candidates != nullptr && !stop_) {
      list_custom_splits(node);
    }
    const int k = stop_ || candidates_.empty() ? -1 : choose_candidate(node);
    if (k < 0) {
      return false;
    }
    found.rule = candidates_[k];
    Candidate& rule = found.rule;
    if (!sources_[k].side_is_settled) {
      settle_side(node, rule);
      candidates_[k] = rule;
    }
    if (rule.custom != nullptr) {
      found.custom.reset(new CustomSplit(*rule.custom));
      rule.custom = found.custom.get();
    }
    // The daughters are made (again), so that their costs are exact and what a custom cost function writes to them is kept
    found.left = make_daughter(node);
    found.right = make_daughter(node);
    list_rows(k, false, found.left->own_indices);
    list_rows(k, true, found.right->own_indices);
    if (is_grouped(rule)) {
      const Source& source = sources_[static_cast<std::size_t>(k)];
      found.left_levels = left_levels_of(rule.feature, sorted_[static_cast<std::size_t>(source.sorted)].order_class, source.value, found.left->nodeSize() >= found.right->nodeSize());
      rule.value = MISSING;
      rule.left_levels = &found.left_levels;
    }
    send_others(node, rule, *found.left, *found.right);
    if (settings_.split_rule == SplitRule::RANK) {
      found.rule.left_cost = cost_on_trial(found.left->own_indices);
      found.rule.right_cost = cost_on_trial(found.right->own_indices);
      found.rule.cost = found.rule.left_cost + found.rule.right_cost;
      compute_cost(*found.left);
      compute_cost(*found.right);
      return true;
    }
    found.rule.cost = daughters_cost(*found.left, *found.right);
    found.rule.left_cost = found.left->node_cost;
    found.rule.right_cost = found.right->node_cost;
    return true;
  }

  // The splits on feature j: the values in ascending order, each with missing values in the first direction and then in the other
  // one; then the split on missingness
  // For a factor whose levels are split in groups there can be several orders of the levels; the split on missingness is listed for the first one only.
  void list_candidates(Node& node, int j, bool first_direction, int order_class, bool is_first_order) {
    if (any_grouped_ && data_.is_grouped(j)) {
      sort_levels(node, j, order_class);
    } else {
      sort_on(node, j);
    }
    const int m = current_.size();
    const int num_missing = static_cast<int>(current_.missing.size());
    const std::vector<double> values = split_values(node, j);
    if (monotone_) {
      find_allowed(j);
    }
    if (weights_ != nullptr) {
      count_weighted(node);
    }
    if (default_costs_) {
      for (int right = 0; right < 2; right++) {
        if (num_missing == 0 && right == 1) {
          continue;  // the side of missing values makes no difference
        }
        if (settings_.split_rule == SplitRule::POISSON) {
          sum_poisson(node.own_indices, right == 1);
        } else if (settings_.split_rule == SplitRule::ABSOLUTE) {
          sum_absolute(right == 1);
        } else if (settings_.split_rule == SplitRule::ENTROPY) {
          sum_entropy(right == 1);
        } else if (regression_) {
          sum_regression(right == 1);
        } else {
          sum_classification(right == 1);
        }
      }
    }
    // If only other observations have a missing value, scripts must see where they go. So the side is decided before the choice.
    const bool settle_now = num_missing == 0 && (hooks_.missing_direction != nullptr || settings_.missing_by_quantile) &&
                            std::any_of(node.own_other_indices.begin(), node.own_other_indices.end(),
                                        [&](int row) { return is_missing(data_.X(row, j)); });
    Candidate c;
    c.feature = j;
    for (double value : values) {
      if (stop_) {
        return;
      }
      c.value = value;
      const int num_left = num_at_or_below(j, value);
      const int side = num_missing > 0 && hooks_.missing_direction != nullptr ? missing_direction(node, j, value) : 0;
      for (int direction = 0; direction < (num_missing > 0 ? 2 : 1); direction++) {
        c.missing_right = direction == 0 ? first_direction : !first_direction;
        if (side != 0 && c.missing_right != (side > 0)) {
          continue;
        }
        if (settle_now) {
          c.num_left = num_left;
          settle_side(node, c);
        }
        add_candidate(node, c, num_left, num_missing > 0 || settle_now);
      }
    }
    if (num_missing > 0 && is_first_order) {
      c.value = MISSING;
      c.on_missing = c.missing_right = true;
      add_candidate(node, c, m, true);
    }
    std::swap(sorted_[num_sorted_++], current_);
  }

  // for current_: fills num_weighted_ and num_weighted_missing_
  void count_weighted(const Node& node) {
    const std::vector<int>& rows = node.own_indices;
    const auto has_weight = [&](int position) { return (*weights_)[rows[position]] > 0 ? 1 : 0; };
    num_weighted_.assign(1, 0);
    for (int i = 0; i < current_.size(); i++) {
      num_weighted_.push_back(num_weighted_.back() + has_weight(current_.position(i)));
    }
    num_weighted_missing_ = 0;
    for (int position : current_.missing) {
      num_weighted_missing_ += has_weight(position);
    }
  }

  // -1: left, 1: right, 0: undecided
  int missing_direction(Node& node, int j, double value) {
    int side = 0;
    call_hook("missing_direction_script", hooks_.missing_direction, node, j, data_.is_grouped(j) ? MISSING : value, side);
    if (side < -1 || side > 1) {
      throw std::runtime_error("the custom function of missing_direction_script returned " + std::to_string(side) +
                               ", which is none of -1 (left), 1 (right) and 0 (undecided)");
    }
    return side;
  }

  // decides where missing values go if the node has none; num_left is set
  void settle_side(Node& node, Candidate& c) {
    const int side = hooks_.missing_direction != nullptr ? missing_direction(node, c.feature, c.value) : 0;
    c.missing_right = side != 0 ? side > 0 : side_without_missing(c.num_left, node.nodeSize(), c.missing_right);
  }

  // Do missing values go right in a split of a feature that has none in the node? `drawn`: a side drawn at random before
  bool side_without_missing(int num_left, int num, bool drawn) {
    return settings_.missing_by_quantile ? tree_.rng.rand() * num >= num_left : drawn;
  }

  // adds the splits of split_candidates_script that have observations on both sides to the candidates
  void list_custom_splits(Node& node) {
    custom_splits_.clear();
    call_hook("split_candidates_script", hooks_.split_candidates, node, custom_splits_);
    if (custom_splits_.empty()) {
      return;
    }
    const std::vector<int>& rows = node.own_indices;
    const std::vector<double> xs = xs_of(rows);
    custom_sides_.resize(custom_splits_.size());
    std::vector<int> left, right;
    for (std::size_t k = 0; k < custom_splits_.size() && !stop_; k++) {
      const CustomSplit& split = custom_splits_[k];
      for (int j : split.features) {
        if (j < 0 || j >= data_.p) {
          throw std::runtime_error("the custom function of split_candidates_script returned a split on feature " + std::to_string(j) +
                                   ", but features are 0, ..., " + std::to_string(data_.p - 1));
        }
      }
      if (grouped_features_ && groups_with(node, split.features).empty()) {
        continue;
      }
      std::vector<char>& sides = custom_sides_[k];
      sides.resize(rows.size());
      call_hook("split_direction_script", hooks_.split_direction, xs.data(), data_.p, static_cast<int>(rows.size()), split, sides.data());
      left.clear();
      right.clear();
      for (std::size_t i = 0; i < rows.size(); i++) {
        (sides[i] != 0 ? right : left).push_back(rows[i]);
      }
      if (left.empty() || right.empty() || !large_enough(static_cast<int>(left.size()), static_cast<int>(rows.size())) || (weights_ != nullptr && !(any_weight(left) && any_weight(right)))) {
        continue;
      }
      Candidate c;
      c.custom = &split;
      c.num_left = static_cast<int>(left.size());
      c.num_right = static_cast<int>(right.size());
      if (default_costs_) {
        c.left_cost = cost_on_trial(left);
        c.right_cost = cost_on_trial(right);
        c.cost = combine(c.left_cost, c.right_cost, weight_of(left), weight_of(right));
      } else {
        make_trial_daughters(node);
        try_left_->own_indices = left;
        try_right_->own_indices = right;
        send_others(node, c, *try_left_, *try_right_);
        c.cost = daughters_cost(*try_left_, *try_right_);
        c.left_cost = try_left_->node_cost;
        c.right_cost = try_right_->node_cost;
      }
      candidates_.push_back(c);
      sources_.push_back(Source{-1 - static_cast<int>(k), 0, true, MISSING});
    }
  }

  // Lists a split of current_ with its costs, unless a daughter would be empty
  void add_candidate(Node& node, Candidate c, int num_left, bool side_is_settled) {
    const int num_missing = static_cast<int>(current_.missing.size());
    c.num_left = num_left + (c.missing_right ? 0 : num_missing);
    c.num_right = node.nodeSize() - c.num_left;
    if (c.num_left == 0 || c.num_right == 0 || (leaves_out_ && !may_split(num_left, c.missing_right, c.on_missing))) {
      return;
    }
    if (weights_ != nullptr) {
      const int left = num_weighted_[num_left] + (c.missing_right ? 0 : num_weighted_missing_);
      if (left == 0 || left == num_weighted_.back() + num_weighted_missing_) {
        return;  // all weights are 0 on one side
      }
    }
    const double value = c.value;
    if (is_grouped(c) && (hooks_.choose_split != nullptr || !node.own_other_indices.empty())) {  // somebody needs the rule
      candidate_levels_.push_back(left_levels_of(c.feature, current_.order_class, value, c.num_left >= c.num_right));
      c.left_levels = &candidate_levels_.back();
      c.value = MISSING;
    }
    if (default_costs_) {
      const bool right = num_missing > 0 && c.missing_right;
      c.left_cost = left_costs_[right][num_left];
      c.right_cost = right_costs_[right][num_left];
      c.cost = combine(c.left_cost, c.right_cost, left_sizes_[right][num_left], right_sizes_[right][num_left]);
    } else {
      Split split;
      split.missing_right = c.missing_right;
      split.num_left = num_left;
      make_trial_daughters(node);
      distribute(node, current_, split, *try_left_, *try_right_);
      send_others(node, c, *try_left_, *try_right_);
      c.cost = daughters_cost(*try_left_, *try_right_);
      c.left_cost = try_left_->node_cost;
      c.right_cost = try_right_->node_cost;
    }
    candidates_.push_back(c);
    sources_.push_back(Source{num_sorted_, num_left, side_is_settled, value});
  }

  // the position in candidates_, -1: none
  int choose_candidate(Node& node) {
    const int num = static_cast<int>(candidates_.size());
    if (hooks_.choose_split != nullptr) {
      int k = -1;
      call_hook("choose_split_script", hooks_.choose_split, node, Candidates(candidates_.data(), num, this, &list_rows_of), k);
      if (k < -1 || k >= num) {
        throw std::runtime_error("the custom function of choose_split_script returned " + std::to_string(k) + ", but the candidates are 0, ..., " +
                                 std::to_string(num - 1) + ", and -1 is none");
      }
      return k;
    }
    // The first one with the lowest cost. The default costs are rounded, except those of classifications without weights, so those
    // within rounding of the lowest are computed again as the costs of nodes are.
    const bool rounded = default_costs_ && (regression_ || weights_ != nullptr || settings_.split_rule == SplitRule::ENTROPY);
    double limit = std::numeric_limits<double>::infinity();
    for (const Candidate& c : candidates_) {
      limit = std::min(limit, penalized_ ? judged(c, c.cost) : c.cost);
    }
    limit += !rounded ? 0 : regression_ ? 2 * tolerance_ : 1e-12;
    int best = -1;
    double lowest = cost_to_beat(node);
    std::vector<int> left, right;
    for (int k = 0; k < num; k++) {
      double cost = candidates_[k].cost;
      if (!((penalized_ ? judged(candidates_[k], cost) : cost) <= limit)) {
        continue;
      }
      if (rounded) {
        list_rows(k, false, left);
        list_rows(k, true, right);
        cost = combine(cost_on_trial(left), cost_on_trial(right), weight_of(left), weight_of(right));
      }
      cost = penalized_ ? judged(candidates_[k], cost) : cost;
      if (cost < lowest) {
        lowest = cost;
        best = k;
      }
    }
    return best;
  }

  const Node* splitting_ = nullptr;  // whose splits are in candidates_

  // For Candidates, which are used in the library of the custom function: throws nothing. `engine` is the TreeBuilder.
  static bool list_rows_of(const void* engine, int k, bool right, bool other, std::vector<int>& rows) {
    try {
      const TreeBuilder& builder = *static_cast<const TreeBuilder*>(engine);
      if (other) {
        const std::vector<int>& others = builder.splitting_->own_other_indices;
        const std::vector<char> sides = builder.sides_of(builder.candidates_[k], others);
        for (std::size_t i = 0; i < others.size(); i++) {
          if ((sides[i] != 0) == right) {
            rows.push_back(others[i]);
          }
        }
      } else {
        builder.list_rows(k, right, rows);
      }
      return true;
    } catch (...) {
      return false;
    }
  }

  // the observations on one side of a candidate, in the order that the daughter has them in
  void list_rows(int k, bool right, std::vector<int>& rows) const {
    const std::vector<int>& in_node = splitting_->own_indices;
    const Source& source = sources_[k];
    rows.clear();
    if (source.sorted < 0) {
      const std::vector<char>& sides = custom_sides_[-1 - source.sorted];
      for (std::size_t i = 0; i < in_node.size(); i++) {
        if ((sides[i] != 0) == right) {
          rows.push_back(in_node[i]);
        }
      }
      return;
    }
    const SortedFeature& sorted = sorted_[source.sorted];
    for (int i = right ? source.num_left : 0; i < (right ? sorted.size() : source.num_left); i++) {
      rows.push_back(in_node[sorted.position(i)]);
    }
    if (candidates_[k].missing_right == right) {
      for (int position : sorted.missing) {
        rows.push_back(in_node[position]);
      }
    }
  }

  // Fills left_costs_, right_costs_ and the sizes for each number of present observations on the left, with the missing ones on one side. Both sides are added up from their ends, so that small daughters have
  // small rounding errors. add(position, weight) adds an observation to the sums of a daughter, cost(weight) is its cost, and clear() empties it. Costs between equal values are not needed, and are not
  // computed if `only_between_values`.
  template <class Clear, class Add, class Cost>
  void sum_from_both_ends(bool missing_right, bool only_between_values, Clear clear, Add add, Cost cost) {
    const int m = current_.size();
    std::vector<double> &lefts = left_costs_[missing_right], &rights = right_costs_[missing_right];
    std::vector<double> &left_sizes = left_sizes_[missing_right], &right_sizes = right_sizes_[missing_right];
    for (std::vector<double>* values : {&lefts, &rights, &left_sizes, &right_sizes}) {
      values->resize(m + 1);
    }
    for (bool left : {true, false}) {
      clear();
      double n = 0;
      const auto add_one = [&](int position) {
        const double weight = weights_ == nullptr ? 1 : node_weights_[position];
        n += weight;
        add(position, weight);
      };
      if (missing_right != left) {
        for (int position : current_.missing) {
          add_one(position);
        }
      }
      for (int i = 0; i <= m; i++) {
        const int num_left = left ? i : m - i;
        if (!only_between_values || num_left == 0 || num_left == m || current_.rank(num_left - 1) != current_.rank(num_left)) {
          (left ? lefts[i] : rights[m - i]) = n > 0 ? cost(n) : 0;
        }
        (left ? left_sizes[i] : right_sizes[m - i]) = n;
        if (i < m) {
          add_one(current_.position(left ? i : m - 1 - i));
        }
      }
    }
  }

  // the sums of squared errors, from the sums of the centered responses and their squares
  void sum_regression(bool missing_right) {
    double sum = 0, sum_sq = 0;
    sum_from_both_ends(missing_right, false, [&] { sum = sum_sq = 0; },
                       [&](int position, double weight) {
                         const double y = node_centered_ys_[position];
                         sum += weight * y;
                         sum_sq += weight * (y * y);
                       },
                       [&](double n) { return std::max(0.0, sum_sq - sum * sum / n); });
  }

  // the Poisson deviances
  void sum_poisson(const std::vector<int>& rows, bool missing_right) {
    double sum = 0, sum_log = 0;
    sum_from_both_ends(missing_right, true, [&] { sum = sum_log = 0; },
                       [&](int position, double weight) {
                         sum += weight * node_ys_[position];
                         sum_log += weight * y_log_y_[static_cast<std::size_t>(rows[position])];
                       },
                       [&](double n) { return deviance(n, sum, sum_log); });
  }

  // The sums of the absolute differences to the median. The observations below it, with at least half of the weight, and those above it are in a heap each, with the ones next to the median on top.
  // medians: the medians instead of these sums
  void sum_absolute(bool missing_right, bool medians = false) {
    typedef std::pair<double, double> Entry;  // the centered response and its weight
    const auto is_higher = [](const Entry& a, const Entry& b) { return a.first > b.first; };
    const auto is_lower = [](const Entry& a, const Entry& b) { return a.first < b.first; };
    double low_weight = 0, low_sum = 0, high_weight = 0, high_sum = 0;
    const auto push = [&](const Entry& e, bool low) {
      std::vector<Entry>& heap = low ? low_heap_ : high_heap_;
      heap.push_back(e);
      low ? std::push_heap(heap.begin(), heap.end(), is_lower) : std::push_heap(heap.begin(), heap.end(), is_higher);
      (low ? low_weight : high_weight) += e.second;
      (low ? low_sum : high_sum) += e.second * e.first;
    };
    const auto pop = [&](bool low) {
      std::vector<Entry>& heap = low ? low_heap_ : high_heap_;
      low ? std::pop_heap(heap.begin(), heap.end(), is_lower) : std::pop_heap(heap.begin(), heap.end(), is_higher);
      const Entry e = heap.back();
      heap.pop_back();
      (low ? low_weight : high_weight) -= e.second;
      (low ? low_sum : high_sum) -= e.second * e.first;
      return e;
    };
    sum_from_both_ends(missing_right, true,
                       [&] {
                         low_heap_.clear();
                         high_heap_.clear();
                         low_weight = low_sum = high_weight = high_sum = 0;
                       },
                       [&](int position, double weight) {
                         if (!(weight > 0)) {
                           return;
                         }
                         const Entry e(medians ? node_values_[position] : node_centered_ys_[position], weight);
                         push(e, low_heap_.empty() || e.first <= low_heap_.front().first);
                         while (low_weight < high_weight && !high_heap_.empty()) {  // it can be empty and have a weight, by rounding
                           push(pop(false), true);
                         }
                         while (low_heap_.size() > 1 && low_weight - low_heap_.front().second >= high_weight + low_heap_.front().second) {
                           push(pop(true), false);
                         }
                       },
                       [&](double) {
                         const double median = low_heap_.front().first;
                         if (medians) {
                           return low_weight == high_weight && !high_heap_.empty() ? median / 2 + high_heap_.front().first / 2 : median;
                         }
                         return std::max(0.0, median * low_weight - low_sum + (high_sum - median * high_weight));
                       });
  }

  // The entropies, from sums of n log(n) over the classes. An observation changes the term of its class only.
  void sum_entropy(bool missing_right) {
    sum_from_both_ends(missing_right, true,
                       [&] {
                         class_weights_.assign(static_cast<std::size_t>(num_classes_), 0);
                         class_terms_.assign(static_cast<std::size_t>(num_classes_), 0);
                       },
                       [&](int position, double weight) {
                         const std::size_t k = static_cast<std::size_t>(node_classes_[static_cast<std::size_t>(position)]);
                         const double of_class = class_weights_[k] += weight;
                         class_terms_[k] = weights_ == nullptr ? n_log_n_[static_cast<std::size_t>(of_class)] : of_class > 0 ? of_class * log_of(of_class) : 0;
                       },
                       [&](double n) {
                         double sum = 0;
                         for (double term : class_terms_) {
                           sum += term;
                         }
                         return std::max(0.0, ((weights_ == nullptr ? n_log_n_[static_cast<std::size_t>(n)] : n * log_of(n)) - sum) / n);
                       });
  }

  // the same for the Gini impurities
  void sum_classification(bool missing_right) {
    const int m = current_.size();
    std::vector<double> &lefts = left_costs_[missing_right], &rights = right_costs_[missing_right];
    std::vector<double> &left_sizes = left_sizes_[missing_right], &right_sizes = right_sizes_[missing_right];
    for (std::vector<double>* values : {&lefts, &rights, &left_sizes, &right_sizes}) {
      values->resize(m + 1);
    }
    const auto run = [&](bool left) {
      class_weights_.assign(num_classes_, 0);
      double n = 0, sum_sq = 0;  // exact without weights: they are whole numbers
      const auto add = [&](int position) {
        const double weight = weights_ == nullptr ? 1 : node_weights_[position];
        double& of_class = class_weights_[node_classes_[position]];
        sum_sq += weight * (2 * of_class + weight);
        of_class += weight;
        n += weight;
      };
      if (missing_right != left) {
        for (int position : current_.missing) {
          add(position);
        }
      }
      for (int i = 0; i <= m; i++) {
        (left ? lefts[i] : rights[m - i]) = n > 0 ? std::max(0.0, (n * n - sum_sq) / (n * n)) : 0;
        (left ? left_sizes[i] : right_sizes[m - i]) = n;
        if (i < m) {
          add(current_.position(left ? i : m - 1 - i));
        }
      }
    };
    run(true);
    run(false);
  }

  // The cost of a split: the total over the observations for regression, the mean for classification
  double combine(double left_cost, double right_cost, double n_left, double n_right) const {
    return regression_ ? left_cost + right_cost : (n_left * left_cost + n_right * right_cost) / (n_left + n_right);
  }

  // the values that are tried for the sorted feature. random: with split_rule EXTRATREES, only random ones
  std::vector<double> split_values(Node& node, int j, bool random = true) {
    std::vector<double> values;
    if (hooks_.split_vals != nullptr) {
      call_hook("split_vals_script", hooks_.split_vals, node, j, values);
      return values;
    }
    if (random && settings_.split_rule == SplitRule::EXTRATREES) {
      int first = 0, last = current_.size() - 1;
      const auto has_no_weight = [&](int i) { return weights_ != nullptr && !((*weights_)[node.own_indices[current_.position(i)]] > 0); };
      while (first <= last && has_no_weight(first)) {
        first++;
      }
      while (first <= last && has_no_weight(last)) {
        last--;
      }
      if (first <= last && current_.rank(first) != current_.rank(last)) {
        const double low = value_at(current_, j, first), high = value_at(current_, j, last);
        for (int k = 0; k < settings_.num_random_splits; k++) {
          values.push_back(random_value(low, high));
        }
        std::sort(values.begin(), values.end());
      }
      return values;
    }
    if (weights_ != nullptr) {  // observations with weight 0 must not matter, so the values are between others
      int last = -1;
      for (int i = 0; i < current_.size(); i++) {
        if ((*weights_)[node.own_indices[current_.position(i)]] > 0) {
          if (last >= 0 && current_.rank(last) != current_.rank(i)) {
            values.push_back(between(value_at(current_, j, last), value_at(current_, j, i)));
          }
          last = i;
        }
      }
      return values;
    }
    for (int i = 0; i + 1 < current_.size(); i++) {
      if (current_.rank(i) != current_.rank(i + 1)) {
        values.push_back(midpoint(current_, j, i));
      }
    }
    return values;
  }

  // how many of the sorted, present observations go left; none if the value is NaN
  int num_at_or_below(int j, double value) const {
    if (is_missing(value)) {
      return 0;
    }
    const std::vector<std::uint64_t>& present = current_.present;
    const auto above = std::upper_bound(present.begin(), present.end(), value, [&](double v, std::uint64_t key) {
      return v < value_of(key, j);
    });
    return static_cast<int>(above - present.begin());
  }

  // Makes try_left_ and try_right_ daughters of this node, or clears what a cost function has written to them. Their observations are set by the caller.
  void make_trial_daughters(Node& node) {
    if (!try_left_ || try_left_->parent != &node) {
      try_left_ = make_daughter(node);
      try_right_ = make_daughter(node);
    }
    for (Node* daughter : {try_left_.get(), try_right_.get()}) {
      daughter->y_pred = MISSING;
      daughter->other_info.clear();
    }
  }

  // computes the costs of both daughters and of the split
  double daughters_cost(Node& left, Node& right) {
    compute_cost(left);
    compute_cost(right);
    if (hooks_.cost_both_children != nullptr) {
      double cost = MISSING;
      call_hook("cost_both_children_calc_script", hooks_.cost_both_children, left, right, cost);
      return cost;
    }
    return combine(left.node_cost, right.node_cost, weight_of(left.own_indices), weight_of(right.own_indices));
  }

  // are the responses with a positive weight the same?
  bool all_equal(const Node& node) const {
    const Rows rows = rows_of(node);
    if (weights_ != nullptr) {
      const auto has_weight = [this](int row) { return (*weights_)[row] > 0; };
      const double y = y_[*std::find_if(rows.begin(), rows.end(), has_weight)];
      return std::all_of(rows.begin(), rows.end(), [&](int row) { return !has_weight(row) || y_[row] == y; });
    }
    const double first = y_[rows[0]];
    for (int row : rows) {
      if (y_[row] != first) {
        return false;
      }
    }
    return true;
  }

  // --- Factors whose levels are split in groups. The levels in the sample of the tree are put into an order, once, and in each node their places in it, 0, 1, ..., are split as numbers: k - 1 splits
  // of k levels instead of 2^(k - 1) - 1. In the order of the mean response, the best of all groups for the whole sample is among these for a regression and for two classes (Fisher 1958, On grouping for
  // maximum homogeneity, https://doi.org/10.1080/01621459.1958.10501479; Breiman, Friedman, Olshen and Stone 1984, section 4.2.2). For more classes there is no such order: that by the share of
  // each class is tried.
  // An order for each node would be better for its own observations, but factors with many levels would then fit noise. One order is as good or better in predictions (Wright and Koenig 2019, Splitting
  // on categorical predictors in random forests, https://doi.org/10.7717/peerj.6339). They order once for all trees, which puts the responses of the out-of-bag observations into the trees. ---

  bool is_grouped(const Candidate& rule) const { return any_grouped_ && rule.custom == nullptr && !rule.on_missing && rule.feature >= 0 && data_.is_grouped(rule.feature); }

  // The places of the levels of feature j in the order for a class (0 for a regression): -1 for levels that are not in the sample of the tree
  const std::vector<int>& places_of(int j, int order_class) {
    std::vector<int>& places = places_[std::make_pair(j, order_class)];
    if (!places.empty()) {
      return places;
    }
    const std::size_t num_levels = data_.levels[static_cast<std::size_t>(j)].size() + 1;
    std::vector<double> sums(num_levels, 0), sizes(num_levels, 0);
    const double* ys = y_;
    if (settings_.split_rule == SplitRule::RANK) {
      if (ranks_in_tree_.empty()) {
        const std::vector<double> in_node = ranks_in_node_;  // still needed
        rank_in(tree_.bootstrap_indices);
        ranks_in_tree_ = ranks_in_node_;
        ranks_in_node_ = in_node;
      }
      ys = ranks_in_tree_.data();
    }
    std::vector<int> levels;
    std::vector<char> known(num_levels, 0);
    for (int row : tree_.bootstrap_indices) {
      const double level = data_.X(row, j);
      if (is_missing(level)) {
        continue;
      }
      const std::size_t l = static_cast<std::size_t>(level);
      if (!known[l]) {
        known[l] = 1;
        levels.push_back(static_cast<int>(l));
      }
      if (regression_ && is_missing(y_[row])) {
        continue;  // says nothing about the order
      }
      const double weight = weights_ == nullptr ? 1 : (*weights_)[row];
      sizes[l] += weight;
      sums[l] += weight * (regression_ ? ys[row] : class_of(row) == order_class ? 1 : 0);
    }
    for (std::size_t l = 0; l < num_levels; l++) {
      sums[l] = sizes[l] > 0 ? sums[l] / sizes[l] : std::numeric_limits<double>::infinity();  // those whose observations all have the weight 0, or no response, come last
    }
    if (settings_.split_rule == SplitRule::ABSOLUTE) {  // by the median
      std::vector<std::vector<double>> ys_of_level(num_levels), weights_of_level(num_levels);
      for (int row : tree_.bootstrap_indices) {
        const double level = data_.X(row, j);
        if (!is_missing(level)) {
          ys_of_level[static_cast<std::size_t>(level)].push_back(y_[row]);
          weights_of_level[static_cast<std::size_t>(level)].push_back(weights_ == nullptr ? 1 : (*weights_)[row]);
        }
      }
      for (int l : levels) {
        sums[l] = sizes[l] > 0 ? weighted_median(ys_of_level[l], weights_of_level[l]) : sums[l];
      }
    }
    std::sort(levels.begin(), levels.end(), [&](int a, int b) { return sums[a] < sums[b] || (sums[a] == sums[b] && a < b); });
    places.assign(num_levels, -1);
    for (std::size_t place = 0; place < levels.size(); place++) {
      places[levels[place]] = static_cast<int>(place);
    }
    return places;
  }

  // The classes by whose shares the levels of feature j are ordered in this node, one after the other. {0} for a regression and for all other features
  const std::vector<int>& orders_of(const Node& node, int j) {
    if (!data_.is_grouped(j) || regression_) {
      return ONE_ORDER;
    }
    if (ordered_node_ != &node) {
      const auto classes_in = [this](Rows rows, std::vector<int>& classes) {
        std::vector<char> known(static_cast<std::size_t>(num_classes_) + 1, 0);
        classes.clear();
        for (int row : rows) {
          const std::size_t k = static_cast<std::size_t>(class_of(row));
          if (weights_ == nullptr || (*weights_)[row] > 0) {
            known.resize(std::max(known.size(), k + 1), 0);
            known[k] = 1;
          }
        }
        for (std::size_t k = 1; k < known.size(); k++) {
          if (known[k]) {
            classes.push_back(static_cast<int>(k));
          }
        }
      };
      if (classes_in_tree_.empty()) {
        classes_in(tree_.bootstrap_indices, classes_in_tree_);
      }
      if (classes_in_tree_.size() <= 2) {  // the order for one is that for the other, backwards
        order_classes_.assign(1, classes_in_tree_.empty() ? 0 : classes_in_tree_.back());
      } else {
        classes_in(rows_of(node), order_classes_);
      }
      ordered_node_ = &node;
    }
    if (settings_.split_rule == SplitRule::EXTRATREES && order_classes_.size() > 1) {  // one at random
      random_order_.assign(1, order_classes_[static_cast<std::size_t>(tree_.rng.rand_int(static_cast<int>(order_classes_.size())))]);
      return random_order_;
    }
    return order_classes_;
  }

  // The levels that go left if places in the order up to `value` do. Those that are not in the sample of the tree go to the daughter with more observations: a rule for the "absent levels" of Au (2018,
  // Random forests, decision trees, and categorical predictors: the absent levels problem, https://jmlr.org/papers/v19/16-474.html)
  YARF_COLD LevelSet left_levels_of(int j, int order_class, double value, bool left_is_larger) {
    const std::vector<int>& places = places_of(j, order_class);
    LevelSet levels;
    levels.bits.assign(LevelSet::num_words(places.size() - 1), 0);
    for (std::size_t l = 0; l < places.size(); l++) {
      levels.set(l, places[l] < 0 ? left_is_larger : places[l] <= value);
    }
    return levels;
  }

  // fills current_. Not for factors whose levels are split in groups: see sort_levels()
  void sort_on(const Node& node, int j) {
    const std::uint32_t* ranks = ranks_.ranks(j);
    const Rows rows = rows_of(node);
    sorted_rows_ = rows.data();
    current_.present.resize(rows.size());
    current_.missing.clear();
    std::size_t num_present = 0;
    if (!ranks_.has_missing(j)) {
      for (std::size_t i = 0; i < rows.size(); i++) {
        current_.present[i] = (static_cast<std::uint64_t>(ranks[rows[i]]) << 32) | i;
      }
      num_present = rows.size();
    }
    for (std::size_t i = num_present; i < rows.size(); i++) {
      const std::uint32_t rank = ranks[rows[i]];
      if (rank == FeatureRanks::MISSING_RANK) {
        current_.missing.push_back(static_cast<int>(i));
      } else {
        current_.present[num_present++] = (static_cast<std::uint64_t>(rank) << 32) | i;
      }
    }
    current_.present.resize(num_present);
    sort_on_ranks(current_.present, sort_buffer_, ranks_.num_values(j));
  }

  YARF_COLD void sort_levels(const Node& node, int j, int order_class) {
    const Rows rows = rows_of(node);
    const std::vector<int>& places = places_of(j, order_class);
    sorted_rows_ = rows.data();
    current_.order_class = order_class;
    current_.present.clear();
    current_.missing.clear();
    const double* column = data_.X.data() + static_cast<std::size_t>(j) * static_cast<std::size_t>(data_.n);
    for (std::size_t i = 0; i < rows.size(); i++) {
      const double level = column[rows[i]];
      if (is_missing(level)) {
        current_.missing.push_back(static_cast<int>(i));
      } else {
        current_.present.push_back((static_cast<std::uint64_t>(places[static_cast<std::size_t>(level)]) << 32) | i);
      }
    }
    sort_on_ranks(current_.present, sort_buffer_, static_cast<int>(places.size()));
  }

  // what all features need of a node
  void prepare(const Node& node) {
    const Rows rows = rows_of(node);
    const std::size_t n = rows.size();
    num_contenders_ = 0;
    lowest_ = std::numeric_limits<double>::infinity();
    if (weights_ != nullptr) {
      node_weights_ = weights_of(rows);
      any_weight_0_ = std::any_of(node_weights_.begin(), node_weights_.end(), [](double weight) { return !(weight > 0); });
    }
    if (!regression_) {
      node_classes_.resize(n);
      std::fill(node_counts_.begin(), node_counts_.end(), 0);
      for (std::size_t i = 0; i < n; i++) {
        node_classes_[i] = class_of(rows[i]);
        node_counts_[node_classes_[i]]++;
      }
      node_counts_sq_ = 0;
      for (std::int64_t count : node_counts_) {
        node_counts_sq_ += count * count;
      }
      // the score is n (cost - 1)
      tolerance_ = (settings_.split_rule == SplitRule::ENTROPY ? 1e-12 : 1e-13) * static_cast<double>(n);
      to_beat_ = static_cast<double>(n) * (node.node_cost - 1);
      if (weights_ != nullptr) {  // there it is (cost - 1) times the total weight
        const double total = total_of(node_weights_);
        tolerance_ = (1e-12 + 1e-15 * static_cast<double>(n)) * total;
        to_beat_ = total * (node.node_cost - 1);
      }
      return;
    }
    node_ys_.resize(n);
    node_centered_ys_.resize(n);
    const double* ys = y_;
    if (settings_.split_rule == SplitRule::RANK) {
      rank_in(node.own_indices);
      ys = ranks_in_node_.data();
    }
    double sum = 0, largest = 0;
    for (std::size_t i = 0; i < n; i++) {
      node_ys_[i] = ys[rows[i]];
      sum += weights_ == nullptr ? node_ys_[i] : node_weights_[i] * node_ys_[i];
      largest = std::max(largest, std::abs(node_ys_[i]));
    }
    const double total = weights_ == nullptr ? static_cast<double>(n) : total_of(node_weights_);
    const double mean = node_mean_ = sum / total;
    double sum_sq = 0;
    for (std::size_t i = 0; i < n; i++) {
      node_centered_ys_[i] = node_ys_[i] - mean;
      const double square = node_centered_ys_[i] * node_centered_ys_[i];
      sum_sq += weights_ == nullptr ? square : node_weights_[i] * square;
    }
    // the score is the cost less the sum of all squares
    const double size = static_cast<double>(n);
    const double mean_error = size * 4e-16 * largest;
    tolerance_ = 1e-13 * size * sum_sq + total * mean_error * mean_error;
    if (settings_.split_rule == SplitRule::ABSOLUTE || settings_.split_rule == SplitRule::POISSON) {  // sums of other terms
      double terms = 0;
      for (std::size_t i = 0; i < n; i++) {
        const double weight = weights_ == nullptr ? 1 : node_weights_[i];
        terms += weight * (settings_.split_rule == SplitRule::ABSOLUTE ? std::abs(node_centered_ys_[i]) + largest * 1e-2 : std::abs(y_log_y_[rows[i]]) + node_ys_[i] * (1 + std::abs(log_of(std::max(largest, 1e-300)))));
      }
      tolerance_ = 1e-15 * size * terms;
    }
    to_beat_ = node.node_cost - sum_sq;
    if (weights_ != nullptr) {
      node_weighted_ys_.resize(n);
      for (std::size_t i = 0; i < n; i++) {
        node_weighted_ys_[i] = node_weights_[i] * node_centered_ys_[i];
      }
    }
  }

  // a new node, or one of a finished tree that is made as good as new but keeps the memory of its row numbers. tree, id and size are set by the caller.
  std::unique_ptr<Node> make_node() {
    if (spare_.empty()) {
      return std::unique_ptr<Node>(new Node());
    }
    std::unique_ptr<Node> node = std::move(spare_.back());
    spare_.pop_back();
    if (in_arrays_) {  // Then all trees of this thread were built in this way, so all else is as in a new node. Setting all of it takes about 1% of the instructions for a tree.
      node->parent = node->left = node->right = nullptr;
      node->depth = 1;
      node->is_leaf = node->split_on_missing = node->send_missing_data_right = false;
      node->split_attribute = -1;
      node->split_value = node->y_pred = node->node_cost = MISSING;
      node->left_levels.bits.clear();
      return node;
    }
    std::vector<int> rows = std::move(node->own_indices);
    rows.clear();
    *node = Node();
    node->own_indices = std::move(rows);
    return node;
  }

  std::unique_ptr<Node> make_daughter(Node& node) {
    std::unique_ptr<Node> daughter = make_node();
    daughter->tree = &tree_;
    daughter->parent = &node;
    daughter->depth = node.depth + 1;
    return daughter;
  }

  // Gives the observations to the daughters: the present ones in the order of the feature, then the missing ones
  static void distribute(const Node& node, const SortedFeature& sorted, const Split& split, Node& left, Node& right) {
    const std::vector<int>& rows = node.own_indices;
    left.own_indices.clear();
    right.own_indices.clear();
    for (int i = 0; i < split.num_left; i++) {
      left.own_indices.push_back(rows[sorted.position(i)]);
    }
    for (int i = split.num_left; i < sorted.size(); i++) {
      right.own_indices.push_back(rows[sorted.position(i)]);
    }
    std::vector<int>& home = (split.missing_right ? right : left).own_indices;
    for (int position : sorted.missing) {
      home.push_back(rows[position]);
    }
  }

  // the same in the other array
  YARF_INLINE void distribute_in_arrays(const Node& node, const SortedFeature& sorted, const Split& split, Node& left, Node& right) {
    const int* rows = rows_of(node).data();
    int* const begin = (node.depth % 2 == 1 ? memory_.other_rows : memory_.rows).data() + first_row_[node.id];
    int* to = begin;
    const auto put_present = [&](int from, int end) {
      for (int i = from; i < end; i++) {
        *to++ = rows[sorted.position(i)];
      }
    };
    const auto put_missing = [&] {
      for (int position : sorted.missing) {
        *to++ = rows[position];
      }
    };
    put_present(0, split.num_left);
    if (!split.missing_right) {
      put_missing();
    }
    left.size = static_cast<int>(to - begin);
    put_present(split.num_left, sorted.size());
    if (split.missing_right) {
      put_missing();
    }
    right.size = node.size - left.size;
  }

  // the i-th smallest value of feature j in the node that was sorted last
  // Of a factor whose levels are split in groups, a value is the place of the level in the order
  double value_at(const SortedFeature& sorted, int j, int i) const { return value_of(sorted.present[static_cast<std::size_t>(i)], j); }
  // the value of feature j that belongs to a key of the sorted sample: a rank and a position
  double value_of(std::uint64_t key, int j) const { return any_grouped_ && data_.is_grouped(j) ? static_cast<double>(key >> 32) : data_.X(sorted_rows_[key & 0xFFFFFFFFu], j); }

  // The split value between two neighbors in the sorted sample. It can be rounded to the larger one.
  double midpoint(const SortedFeature& sorted, int j, int i) const {
    return between(value_at(sorted, j, i), value_at(sorted, j, i + 1));
  }

  // How many observations are at or below the midpoint after i: i + 1, unless it is rounded to the next value
  int num_at_or_below_midpoint(int j, int i) const {
    const double value = midpoint(current_, j, i);
    int num = i + 1;
    while (num < current_.size() && value_at(current_, j, num) <= value) {
      num++;
    }
    return num;
  }

  int class_of(int row) const {
    const double y = y_[row];
    return is_missing(y) ? 0 : static_cast<int>(y);
  }

  // Scores all splits on a feature in one pass, up to rounding. If some could be the best of the node, the feature becomes a
  // contender.
  void score(int j, bool first_direction) {
    const int m = current_.size();
    const int num_missing = static_cast<int>(current_.missing.size());
    if (m == 0) {
      return;
    }
    // The split after the last present observation is that on missingness, so it is scored too. It must not look like one
    // between equal values: the next key has another rank.
    const int count = num_missing > 0 ? m : m - 1;
    if (count == 0) {
      return;
    }
    current_.present.push_back(~std::uint64_t(0));
    double lowest = std::numeric_limits<double>::infinity();
    const int num_directions = num_missing > 0 ? 2 : 1;
    for (int direction = 0; direction < num_directions; direction++) {
      const bool missing_right = direction == 0 ? first_direction : !first_direction;
      scores_[direction].resize(m);
      double low = regression_ ? score_regression(direction, missing_right, m, num_missing, count)
                   : settings_.split_rule == SplitRule::ENTROPY ? score_entropy(direction, missing_right, m, num_missing, count)
                               : score_classification(direction, missing_right, m, num_missing, count);
      if (leaves_out_) {
        if (direction == 0 && monotone_) {
          current_.present.pop_back();
          find_allowed(j);
          current_.present.push_back(~std::uint64_t(0));
        }
        low = leave_out(j, direction, count, m, missing_right);
      }
      lowest = std::min(lowest, low);
    }
    current_.present.pop_back();
    if (!(lowest - tolerance_ < to_beat_) || lowest > lowest_ + 2 * tolerance_) {
      return;
    }
    const bool touching = ranks_.has_touching_values(j);
    if (touching) {
      lowest = correct_touching(j, first_direction, m, num_missing);
      if (!(lowest - tolerance_ < to_beat_)) {
        return;  // perhaps there is no split at all, and all scores are infinite
      }
    }

    if (lowest < lowest_ - 2 * tolerance_) {
      num_contenders_ = 0;
    }
    lowest_ = std::min(lowest_, lowest);
    if (num_contenders_ == static_cast<int>(contenders_.size())) {
      contenders_.emplace_back();
    }
    Contender& contender = contenders_[num_contenders_++];
    contender.attribute = j;
    contender.lowest = lowest;
    contender.candidates.clear();
    const double limit = lowest_ + 2 * tolerance_;
    const bool keeps_squares = !regression_ && settings_.split_rule != SplitRule::ENTROPY;
    const auto add = [&](int direction, int i, int num_left, int at) {
      const bool missing_right = i < 0 || (direction == 0 ? first_direction : !first_direction);
      NearLowest c{scores_[direction][at], i, num_left, missing_right, 0, 0};
      if (keeps_squares) {
        c.left_sq = left_sq_[direction][num_left - 1];
        c.right_sq = right_sq_[direction][num_left - 1];
      }
      contender.candidates.push_back(c);
    };
    const int right = first_direction ? 0 : 1;  // the direction with the missing values on the right
    for (int i = 0; i + 1 < m; i++) {
      for (int direction = 0; direction < num_directions; direction++) {
        if (scores_[direction][i] <= limit) {
          add(direction, i, touching ? num_at_or_below_midpoint(j, i) : i + 1, i);
        }
      }
    }
    if (num_missing > 0 && scores_[right][m - 1] <= limit) {
      add(right, -1, m, m - 1);
    }
    std::swap(contender.sorted, current_);
  }

  // Gives the splits that must not be made, as they leave too few observations on a side or are not monotone, an infinite score, and returns the lowest of the others. Penalizes these. j: the feature; m: the present observations
  double leave_out(int j, int direction, int count, int m, bool missing_right) {
    double lowest = std::numeric_limits<double>::infinity();
    std::vector<double>& scores = scores_[direction];
    // without any missing ones on the right, the last split is none, and has no score
    const int scored = missing_right ? count : std::min(count, m - 1);
    const int num = m + static_cast<int>(current_.missing.size()), more_left = num - m;
    for (int i = 0; i < scored; i++) {
      if (!large_enough(i + 1 + (missing_right ? 0 : more_left), num) || (monotone_ && i + 1 < m && allowed_[missing_right][static_cast<std::size_t>(i) + 1] == 0)) {
        scores[i] = std::numeric_limits<double>::infinity();
      } else if (penalized_) {
        scores[i] = judged(scores[i], j, to_beat_);
      }
      lowest = std::min(lowest, scores[i]);
    }
    return lowest;
  }

  // The lowest score of the first `count` splits of current_, which are written to scores_[direction]. direction 0 must come first: it also makes
  // the running sums. m: the present observations
  double score_regression(int direction, bool missing_right, int m, int num_missing, int count) {
    // Four sums at a time over four parts of the sample. Later the sums of the parts before come on top.
    const int PARTS = 4;
    const int part = m / PARTS;
    double sums[PARTS + 1] = {0};
    const std::uint64_t* keys = current_.present.data();
    const double* ys = node_centered_ys_.data();
    if (direction == 0) {
      first_sums_.resize(m);
      double* first = first_sums_.data();
      double s0 = 0, s1 = 0, s2 = 0, s3 = 0;
      for (int i = 0; i < part; i++) {
        first[i] = s0 += ys[keys[i] & 0xFFFFFFFFu];
        first[part + i] = s1 += ys[keys[part + i] & 0xFFFFFFFFu];
        first[2 * part + i] = s2 += ys[keys[2 * part + i] & 0xFFFFFFFFu];
        first[3 * part + i] = s3 += ys[keys[3 * part + i] & 0xFFFFFFFFu];
      }
      for (int i = PARTS * part; i < m; i++) {
        first[i] = s3 += ys[keys[i] & 0xFFFFFFFFu];
      }
      part_sums_[0] = s0;
      part_sums_[1] = s1;
      part_sums_[2] = s2;
      part_sums_[3] = s3;
    }
    double missing_sum = 0;
    for (int position : current_.missing) {
      missing_sum += ys[position];
    }
    for (int k = 0; k < PARTS; k++) {
      sums[k + 1] = sums[k] + part_sums_[k];
    }
    RegressionSums s;
    s.n = m + num_missing;
    s.total_sum = sums[PARTS] + missing_sum;
    double lowest = std::numeric_limits<double>::infinity();
    for (int k = part > 0 ? 0 : PARTS - 1; k < PARTS; k++) {
      const int begin = k * part, end = k == PARTS - 1 ? count : (k + 1) * part;
      s.first_n = begin + 1 + (missing_right ? 0 : num_missing);
      s.left_sum = sums[k] + (missing_right ? 0 : missing_sum);
      // without any on the right, the last split is none
      const int scored = missing_right ? end : std::min(end, m - 1);
      lowest = std::min(lowest, kernels_.score_regression(keys + begin, first_sums_.data() + begin, scored - begin, s,
                                                          scores_[direction].data() + begin));
    }
    return lowest;
  }

  // The same for classes. The squared counts are kept up to date: (c + 1)^2 = c^2 + 2 c + 1
  double score_classification(int direction, bool missing_right, int m, int num_missing, int count) {
    std::int64_t *left = left_counts_.data(), *right = right_counts_.data();
    std::fill(left_counts_.begin(), left_counts_.end(), 0);
    std::copy(node_counts_.begin(), node_counts_.end(), right);
    std::int64_t left_sq = 0, right_sq = node_counts_sq_;
    if (!missing_right) {
      for (int position : current_.missing) {
        const int k = node_classes_[position];
        left_sq += 2 * left[k]++ + 1;
        right_sq -= 2 * right[k]-- - 1;
      }
    }
    left_sq_[direction].resize(m);
    right_sq_[direction].resize(m);
    double *lefts = left_sq_[direction].data(), *rights = right_sq_[direction].data();
    const std::uint64_t* keys = current_.present.data();
    for (int i = 0; i < m; i++) {
      const int k = node_classes_[keys[i] & 0xFFFFFFFFu];
      left_sq += 2 * left[k]++ + 1;
      right_sq -= 2 * right[k]-- - 1;
      lefts[i] = static_cast<double>(left_sq);
      rights[i] = static_cast<double>(right_sq);
    }
    const int scored = missing_right ? count : m - 1;
    return kernels_.score_classification(keys, lefts, rights, scored,
                                         1 + (missing_right ? 0 : num_missing), m + num_missing, scores_[direction].data());
  }

  // The same for entropies: these, less 1, times the number of observations. The kernels of the others give equal values an infinite score, and so does this.
  YARF_COLD double score_entropy(int direction, bool missing_right, int m, int num_missing, int count) {
    std::int64_t *left = left_counts_.data(), *right = right_counts_.data();
    std::fill(left_counts_.begin(), left_counts_.end(), 0);
    std::copy(node_counts_.begin(), node_counts_.end(), right);
    if (!missing_right) {
      for (int position : current_.missing) {
        left[node_classes_[position]]++;
        right[node_classes_[position]]--;
      }
    }
    const std::size_t n = static_cast<std::size_t>(m + num_missing);
    const std::uint64_t* keys = current_.present.data();
    double lowest = std::numeric_limits<double>::infinity();
    double* scores = scores_[direction].data();
    for (int i = 0; i < m; i++) {
      const int k = node_classes_[keys[i] & 0xFFFFFFFFu];
      left[k]++;
      right[k]--;
      scores[i] = std::numeric_limits<double>::infinity();
      if (i < (missing_right ? count : m - 1) && (keys[i] >> 32) != (keys[i + 1] >> 32)) {
        const std::size_t n_left = static_cast<std::size_t>(i + 1 + (missing_right ? 0 : num_missing));
        double sum = 0;
        for (int c = 0; c < num_classes_; c++) {
          sum += n_log_n_[static_cast<std::size_t>(left[c])] + n_log_n_[static_cast<std::size_t>(right[c])];
        }
        scores[i] = n_log_n_[n_left] + n_log_n_[n - n_left] - sum - static_cast<double>(n);
        lowest = std::min(lowest, scores[i]);
      }
    }
    return lowest;
  }

  // the entropies of both daughters, as other_cost() computes them
  YARF_COLD void exact_entropies(const SortedFeature& sorted, int num_left, bool missing_right, double& left_cost, double& right_cost) const {
    std::vector<double> left(static_cast<std::size_t>(num_classes_), 0), right = left;
    for (int i = 0; i < sorted.size(); i++) {
      (i < num_left ? left : right)[static_cast<std::size_t>(node_classes_[static_cast<std::size_t>(sorted.position(i))])]++;
    }
    for (int position : sorted.missing) {
      (missing_right ? right : left)[static_cast<std::size_t>(node_classes_[static_cast<std::size_t>(position)])]++;
    }
    left_cost = entropy(left, total_of(left));
    right_cost = entropy(right, total_of(right));
  }

  // --- Scores with weights: as score() and choose(), with the splits, costs and choice of list_candidates() and choose_candidate(). Observations with
  // weight 0 must not matter, so only the others are scored, and the split values are between them. ---

  void score_with_weights(int j, bool first_direction) {
    const std::uint64_t* keys = current_.present.data();
    int m = current_.size();
    const std::vector<int>* missing = &current_.missing;
    if (any_weight_0_) {
      const auto has_weight = [this](int position) { return node_weights_[position] > 0; };
      weighted_keys_.clear();
      std::copy_if(current_.present.begin(), current_.present.end(), std::back_inserter(weighted_keys_),
                   [&](std::uint64_t key) { return has_weight(static_cast<int>(key & 0xFFFFFFFFu)); });
      weighted_missing_.clear();
      std::copy_if(current_.missing.begin(), current_.missing.end(), std::back_inserter(weighted_missing_), has_weight);
      m = static_cast<int>(weighted_keys_.size());
      weighted_keys_.push_back(~std::uint64_t(0));
      keys = weighted_keys_.data();
      missing = &weighted_missing_;
    } else {
      current_.present.push_back(~std::uint64_t(0));  // for the kernel: the next key has another rank
      keys = current_.present.data();
    }
    // If all missing ones have weight 0, their side makes no difference, and the first one is taken
    const int num_directions = missing->empty() ? 1 : 2;
    const int count = missing->empty() ? m - 1 : m;
    double lowest = std::numeric_limits<double>::infinity();
    if (count > 0) {
      sum_sorted(keys, m);
      for (int direction = 0; direction < num_directions; direction++) {
        const bool missing_right = direction == 0 ? first_direction : !first_direction;
        // the last split, that on missingness, needs missing ones on the right
        lowest = std::min(lowest, score_direction(direction, missing_right, keys, m, *missing, missing_right ? count : m - 1));
      }
    }
    if (!any_weight_0_) {
      current_.present.pop_back();
    }
    const bool limited = leaves_out_ && count > 0;
    if (!limited && (count <= 0 || !(lowest - tolerance_ < to_beat_) || lowest > lowest_ + 2 * tolerance_)) {
      return;
    }
    if (monotone_) {
      find_allowed(j);
    }
    const auto rank = [keys](int i) { return static_cast<std::uint32_t>(keys[i] >> 32); };
    const auto value_after = [&](int i) { return between(value_of(keys[i], j), value_of(keys[i + 1], j)); };
    if (ranks_.has_touching_values(j)) {
      lowest = correct_touching_with_weights(keys, j, first_direction, rank, value_after, m, num_directions);
      if (!(lowest - tolerance_ < to_beat_)) {
        return;  // perhaps there is no split at all, and all scores are infinite
      }
    }
    if (limited) {
      // Observations with weight 0 count too, so the sizes follow from the split values
      lowest = std::numeric_limits<double>::infinity();
      for (int direction = 0; direction < num_directions; direction++) {
        const bool missing_right = direction == 0 ? first_direction : !first_direction;
        for (int i = 0; i < m; i++) {
          double& score = scores_[direction][i];
          if (std::isfinite(score)) {
            const bool on_missing = i + 1 == m;
            const int num_left = on_missing ? current_.size() : num_at_or_below(j, value_after(i));
            score = !may_split(num_left, missing_right, on_missing) ? std::numeric_limits<double>::infinity() : penalized_ ? judged(score, j, to_beat_) : score;
            lowest = std::min(lowest, score);
          }
        }
      }
      if (!(lowest - tolerance_ < to_beat_) || lowest > lowest_ + 2 * tolerance_) {
        return;
      }
    }
    if (lowest < lowest_ - 2 * tolerance_) {
      num_contenders_ = 0;
    }
    lowest_ = std::min(lowest_, lowest);
    if (num_contenders_ == static_cast<int>(contenders_.size())) {
      contenders_.emplace_back();
    }
    Contender& contender = contenders_[num_contenders_++];
    contender.attribute = j;
    contender.lowest = lowest;
    contender.weighted_candidates.clear();
    const double limit = lowest_ + 2 * tolerance_;
    for (int i = 0; i + 1 < m; i++) {
      for (int direction = 0; direction < num_directions; direction++) {
        if (scores_[direction][i] <= limit) {
          const double value = value_after(i);
          contender.weighted_candidates.push_back(
              NearLowestWeighted{scores_[direction][i], value, num_at_or_below(j, value), direction == 0 ? first_direction : !first_direction});
        }
      }
    }
    const int right = first_direction ? 0 : 1;  // the direction with the missing values on the right
    if (num_directions == 2 && scores_[right][m - 1] <= limit) {
      contender.weighted_candidates.push_back(NearLowestWeighted{scores_[right][m - 1], MISSING, current_.size(), true});
    }
    std::swap(contender.sorted, current_);
  }

  // Puts the weights and the weighted responses into the order of the feature, and for regression sums them up from both ends. So small daughters have
  // small rounding errors, however different the weights are.
  void sum_sorted(const std::uint64_t* keys, int m) {
    sorted_weights_.resize(m);
    double* weights = sorted_weights_.data();
    for (int i = 0; i < m; i++) {
      weights[i] = node_weights_[keys[i] & 0xFFFFFFFFu];
    }
    std::vector<double> &left_sizes = weighted_left_sizes_[0], &right_sizes = weighted_right_sizes_[0];
    left_sizes.resize(m);
    right_sizes.resize(m);
    if (!regression_) {
      double left = 0, right = 0;
      for (int i = 0; i < m; i++) {
        left_sizes[i] = left += weights[i];
        right_sizes[m - 1 - i] = right;  // of those after it
        right += weights[m - 1 - i];
      }
      return;
    }
    sorted_tops_.resize(m);
    double* tops = sorted_tops_.data();
    for (int i = 0; i < m; i++) {
      tops[i] = node_weighted_ys_[keys[i] & 0xFFFFFFFFu];
    }
    left_tops_[0].resize(m);
    right_tops_[0].resize(m);
    double *left_tops = left_tops_[0].data(), *right_tops = right_tops_[0].data();
    double left = 0, right = 0, left_top = 0, right_top = 0;
    for (int i = 0, back = m - 1; i < m; i++, back--) {
      left_sizes[i] = left += weights[i];
      left_tops[i] = left_top += tops[i];
      right_sizes[back] = right;
      right_tops[back] = right_top;
      right += weights[back];
      right_top += tops[back];
    }
  }

  // the scores of the splits after the observations 0, ..., count - 1 with the missing values on one side
  double score_direction(int direction, bool missing_right, const std::uint64_t* keys, int m, const std::vector<int>& missing, int count) {
    scores_[direction].assign(m, std::numeric_limits<double>::infinity());
    const double *left_sizes = weighted_left_sizes_[0].data(), *right_sizes = weighted_right_sizes_[0].data();
    if (!missing.empty()) {
      double size = 0;
      for (int position : missing) {
        size += node_weights_[position];
      }
      std::vector<double>& with = missing_right ? weighted_right_sizes_[1] : weighted_left_sizes_[1];
      add_to(size, missing_right ? right_sizes : left_sizes, m, with);
      (missing_right ? right_sizes : left_sizes) = with.data();
    }
    if (!regression_) {
      sum_squared_classes(missing_right, keys, m, missing);
      return kernels_.score_weighted(keys, left_tops_[0].data(), right_tops_[0].data(), left_sizes, right_sizes, false, count, scores_[direction].data());
    }
    const double *left_tops = left_tops_[0].data(), *right_tops = right_tops_[0].data();
    if (!missing.empty()) {
      double top = 0;
      for (int position : missing) {
        top += node_weighted_ys_[position];
      }
      std::vector<double>& with = missing_right ? right_tops_[1] : left_tops_[1];
      add_to(top, missing_right ? right_tops : left_tops, m, with);
      (missing_right ? right_tops : left_tops) = with.data();
    }
    return kernels_.score_weighted(keys, left_tops, right_tops, left_sizes, right_sizes, true, count, scores_[direction].data());
  }

  static void add_to(double value, const double* from, int m, std::vector<double>& to) {
    to.resize(m);
    for (int i = 0; i < m; i++) {
      to[i] = from[i] + value;
    }
  }

  // The sums of the squared weights of the classes, from both ends for the reason above
  void sum_squared_classes(bool missing_right, const std::uint64_t* keys, int m, const std::vector<int>& missing) {
    left_tops_[0].resize(m);
    right_tops_[0].resize(m);
    double *lefts = left_tops_[0].data(), *rights = right_tops_[0].data();
    const double* weights = sorted_weights_.data();
    double sum_sq = 0;
    const auto add = [&](int k, double weight) {
      double& of_class = class_weights_[k];
      sum_sq += weight * (2 * of_class + weight);
      of_class += weight;
    };
    for (bool left : {true, false}) {
      class_weights_.assign(num_classes_, 0);
      sum_sq = 0;
      if (missing_right != left) {
        for (int position : missing) {
          add(node_classes_[position], node_weights_[position]);
        }
      }
      if (left) {
        for (int i = 0; i < m; i++) {
          add(node_classes_[keys[i] & 0xFFFFFFFFu], weights[i]);
          lefts[i] = sum_sq;
        }
      } else {
        for (int i = m - 1; i >= 0; i--) {
          rights[i] = sum_sq;
          add(node_classes_[keys[i] & 0xFFFFFFFFu], weights[i]);
        }
      }
    }
  }

  // as correct_touching()
  template <class Rank, class Value>
  double correct_touching_with_weights(const std::uint64_t* keys, int j, bool first_direction, const Rank& rank, const Value& value_after, int m, int num_directions) {
    const double INF = std::numeric_limits<double>::infinity();
    double lowest = INF;
    for (int i = 0; i + 1 < m; i++) {
      if (rank(i) == rank(i + 1)) {
        continue;
      }
      const double value = value_after(i);
      int num_left = i + 1;
      while (num_left < m && value_of(keys[num_left], j) <= value) {
        num_left++;
      }
      for (int direction = 0; direction < num_directions; direction++) {
        const bool missing_right = direction == 0 ? first_direction : !first_direction;
        double& score = scores_[direction][i];
        if (num_left == m && !(num_directions == 2 && missing_right)) {
          score = INF;  // nothing is on the right
        } else if (num_left != i + 1) {
          score = scores_[direction][num_left - 1];
        }
        lowest = std::min(lowest, score);
      }
    }
    return num_directions == 2 ? std::min(lowest, scores_[first_direction ? 0 : 1][m - 1]) : lowest;
  }

  // The costs are exactly those that default_cost() computes for the daughters: the same numbers added in the same order
  const Contender* choose_with_weights(Split& best) {
    const double limit = lowest_ + 2 * tolerance_;
    const Contender* winner = nullptr;
    for (int k = 0; k < num_contenders_; k++) {
      const Contender& contender = contenders_[k];
      if (contender.lowest > limit) {
        continue;
      }
      const SortedFeature& sorted = contender.sorted;
      for (const NearLowestWeighted& c : contender.weighted_candidates) {
        if (c.score > limit) {
          continue;
        }
        double left_size, right_size;
        const double left_cost = exact_weighted_cost(sorted, 0, c.num_left, !c.missing_right, left_size);
        const double right_cost = exact_weighted_cost(sorted, c.num_left, sorted.size(), c.missing_right, right_size);
        double cost = combine(left_cost, right_cost, left_size, right_size);
        cost = penalized_ ? judged(cost, contender.attribute, cost_here_) : cost;
        if (cost < best.cost) {
          best.cost = cost;
          best.attribute = contender.attribute;
          best.order_class = contender.sorted.order_class;
          best.on_missing = is_missing(c.value);
          best.value = c.value;
          best.missing_right = c.missing_right;
          best.num_left = c.num_left;
          best.left_cost = left_cost;
          best.right_cost = right_cost;
          winner = &contender;
        }
      }
    }
    return winner;
  }

  // of the sorted observations begin, ..., end - 1 and perhaps the missing ones after them
  double exact_weighted_cost(const SortedFeature& sorted, int begin, int end, bool with_missing, double& size) {
    const auto for_each = [&](const auto& f) {
      for (int i = begin; i < end; i++) {
        f(sorted.position(i));
      }
      if (with_missing) {
        for (int position : sorted.missing) {
          f(position);
        }
      }
    };
    double total = 0;
    if (regression_) {
      double sum = 0, sse = 0;
      for_each([&](int position) {
        sum += node_weights_[position] * node_ys_[position];
        total += node_weights_[position];
      });
      const double mean = sum / total;
      for_each([&](int position) { sse += node_weights_[position] * ((node_ys_[position] - mean) * (node_ys_[position] - mean)); });
      size = total;
      return sse;
    }
    class_weights_.assign(num_classes_, 0);
    for_each([&](int position) {
      class_weights_[node_classes_[position]] += node_weights_[position];
      total += node_weights_[position];
    });
    double sum = 0;
    for (double weight : class_weights_) {
      sum += weight * (total - weight);
    }
    size = total;
    return sum / (total * total);
  }

  // If the midpoint of two values is rounded to the larger one, the observations with that value go left too: the split is the
  // one after them. Returns the lowest score.
  double correct_touching(int j, bool first_direction, int m, int num_missing) {
    const double INF = std::numeric_limits<double>::infinity();
    double lowest = INF;
    for (int i = 0; i + 1 < m; i++) {
      if (current_.rank(i) == current_.rank(i + 1)) {
        continue;
      }
      const int num_left = num_at_or_below_midpoint(j, i);
      for (int direction = 0; direction < (num_missing > 0 ? 2 : 1); direction++) {
        double& score = scores_[direction][i];
        if (num_left == m && !(num_missing > 0 && first_direction && direction == 0)) {
          score = INF;  // nothing is on the right
        } else if (num_left != i + 1) {
          score = monotone_ && num_left == m && !allowed_[1][static_cast<std::size_t>(m)] ? INF : scores_[direction][num_left - 1];  // the last score is that of a split on missingness
        }
        lowest = std::min(lowest, score);
      }
    }
    return num_missing > 0 ? std::min(lowest, scores_[first_direction ? 0 : 1][m - 1]) : lowest;
  }

  // Computes the splits within rounding of the lowest score from scratch and takes the first with the lowest cost. So the
  // choice between (nearly) equal splits does not depend on how the scores are rounded. best.cost must be that of the node; nullptr if no split is better.
  const Contender* choose(const Node& node, Split& best) {
    const double n = static_cast<double>(node.nodeSize());
    const double limit = lowest_ + 2 * tolerance_;
    const bool regression = regression_, by_entropy = settings_.split_rule == SplitRule::ENTROPY, penalized = penalized_;  // not read again for each split
    const Contender* winner = nullptr;
    for (int k = 0; k < num_contenders_; k++) {
      const Contender& contender = contenders_[k];
      if (contender.lowest > limit) {
        continue;
      }
      const SortedFeature& sorted = contender.sorted;
      const int num_missing = static_cast<int>(sorted.missing.size());
      if (regression_) {
        ys_.clear();
        for (std::uint64_t key : sorted.present) {
          ys_.push_back(node_ys_[key & 0xFFFFFFFFu]);
        }
        for (int position : sorted.missing) {
          ys_.push_back(node_ys_[position]);
        }
      }
      for (const NearLowest& c : contender.candidates) {
        if (c.score > limit) {
          continue;
        }
        const double n_left = c.num_left + (c.missing_right ? 0 : num_missing), n_right = n - n_left;
        double left_cost, right_cost;
        if (regression) {
          exact_sses(c.num_left, sorted.size(), num_missing, c.missing_right, left_cost, right_cost);
        } else if (by_entropy) {
          exact_entropies(sorted, c.num_left, c.missing_right, left_cost, right_cost);
        } else {
          left_cost = (n_left * n_left - c.left_sq) / (n_left * n_left);
          right_cost = (n_right * n_right - c.right_sq) / (n_right * n_right);
        }
        // the total over the observations for regression, the mean for classification
        double cost = regression ? left_cost + right_cost : (n_left * left_cost + n_right * right_cost) / n;
        cost = penalized ? judged(cost, contender.attribute, cost_here_) : cost;
        if (cost < best.cost) {
          best.cost = cost;
          best.attribute = contender.attribute;
          best.order_class = contender.sorted.order_class;
          best.on_missing = c.i < 0;
          best.value = c.i < 0 ? MISSING : midpoint(sorted, contender.attribute, c.i);
          best.missing_right = c.missing_right;
          best.num_left = c.num_left;
          best.left_cost = left_cost;
          best.right_cost = right_cost;
          winner = &contender;
        }
      }
    }
    return winner;
  }

  // The sums of squared errors of both daughters. Each adds its observations in the order it will have them in, first the
  // present and then the missing ones; the two are independent, so the processor can do them at the same time.
  void exact_sses(int num_left, int m, int num_missing, bool missing_right, double& left_cost, double& right_cost) const {
    const double* ys = ys_.data();
    const int num_right = m - num_left, both = std::min(num_left, num_right);
    const auto add_up = [&](double left_mean, double right_mean, bool squares, double& left, double& right) {
      double l = 0, r = 0;
      const auto term = [squares](double y, double mean) { return squares ? (y - mean) * (y - mean) : y; };
      for (int i = 0; i < both; i++) {
        l += term(ys[i], left_mean);
        r += term(ys[num_left + i], right_mean);
      }
      for (int i = both; i < num_left; i++) {
        l += term(ys[i], left_mean);
      }
      for (int i = both; i < num_right; i++) {
        r += term(ys[num_left + i], right_mean);
      }
      double& home = missing_right ? r : l;
      for (int i = 0; i < num_missing; i++) {
        home += term(ys[m + i], missing_right ? right_mean : left_mean);
      }
      left = l;
      right = r;
    };
    double left_sum, right_sum;
    add_up(0, 0, false, left_sum, right_sum);
    add_up(left_sum / (num_left + (missing_right ? 0 : num_missing)), right_sum / (num_right + (missing_right ? num_missing : 0)),
           true, left_cost, right_cost);
  }

  // With custom costs or split values: makes both daughters for every split of current_ and keeps the best ones in best_left_ and best_right_
  void try_with_nodes(Node& node, int j, bool first_direction, Split& best) {
    const int m = current_.size();
    const int num_missing = static_cast<int>(current_.missing.size());

    if (m == 0 && hooks_.split_vals == nullptr) {
      return;
    }
    if (monotone_) {
      find_allowed(j);
    }
    for (double value : split_values(node, j)) {
      if (stop_) {
        return;
      }
      Split split;
      split.attribute = j;
      split.order_class = current_.order_class;
      split.value = value;
      split.num_missing = num_missing;
      split.num_left = num_at_or_below(j, value);
      for (int direction = 0; direction < (num_missing > 0 ? 2 : 1); direction++) {
        split.missing_right = direction == 0 ? first_direction : !first_direction;
        if (!try_nodes(node, split, best)) {
          break;
        }
      }
    }
    Split on_missing;
    on_missing.attribute = j;
    on_missing.on_missing = true;
    on_missing.missing_right = true;
    on_missing.num_left = m;
    on_missing.num_missing = num_missing;
    try_nodes(node, on_missing, best);
  }

  // false: a daughter would be empty
  bool try_nodes(Node& node, Split split, Split& best) {
    make_trial_daughters(node);
    Node &left = *try_left_, &right = *try_right_;
    distribute(node, current_, split, left, right);
    if (left.own_indices.empty() || right.own_indices.empty()) {
      return false;
    }
    if (leaves_out_ && !may_split(split.num_left, split.missing_right, split.on_missing)) {
      return true;
    }
    Candidate rule = rule_of(split);
    if (is_grouped(rule) && !node.own_other_indices.empty()) {
      trial_levels_ = left_levels_of(rule.feature, split.order_class, split.value, left.nodeSize() >= right.nodeSize());
      rule.left_levels = &trial_levels_;
    }
    send_others(node, rule, left, right);
    split.cost = daughters_cost(left, right);
    if (split.cost < best.cost) {
      best = split;
      best_left_ = std::move(try_left_);
      best_right_ = std::move(try_right_);
    }
    return true;
  }
};

}  // namespace

bool needs_ranks(const Settings& settings, const Hooks& hooks) {
  // missing_by_quantile: with weights and other indices, needs_candidates() lists all splits
  return settings.split_rule != SplitRule::EXTRATREES || any_hook(hooks) || lists_random_splits(settings) || settings.missing_by_quantile || settings.honest;  // honest: see cut_off_lowest()
}

bool build_tree(Tree& tree, const FeatureRanks& ranks, const Settings& settings, const Hooks& hooks,
                const std::atomic<bool>& stop, BuildMemory& memory, const std::vector<char>& used) {
  return TreeBuilder(tree, ranks, settings, hooks, stop, memory, used).build();
}

bool update_tree(Tree& tree, const OldTree& old, const FeatureRanks& ranks, const Settings& settings, const Hooks& hooks, const std::atomic<bool>& stop, BuildMemory& memory, TreeArrays& arrays, TreeBlocks& blocks,
                 UpdateCounts& counts, TakenOver* taken_over) {
  return TreeBuilder(tree, ranks, settings, hooks, stop, memory, {}).update(old, arrays, blocks, counts, taken_over);
}

void estimate_nodes(Tree& tree, const Settings& settings, const Hooks& hooks) {
  const FeatureRanks no_ranks;
  const std::atomic<bool> stop{false};
  BuildMemory memory;
  TreeBuilder(tree, no_ranks, settings, hooks, stop, memory, {}).estimate();
}

}  // namespace yarf
