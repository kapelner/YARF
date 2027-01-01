// The engine: ForestModel builds, keeps, changes, saves and uses a forest. Of the .cpp files, yarf_builder.cpp grows a tree and yarf_forest.cpp has the rest.
#ifndef YARF_FOREST_H
#define YARF_FOREST_H

// A seed must give the same forest whatever the compiler and its flags, so no multiply-add may be fused behind our back (GCC
// does it with -march=native). This must come before all other includes. It is not a flag in Makevars because R CMD check
// reports -ffp-contract=off as non-portable.
#if defined(__clang__)
#pragma clang fp contract(off)
#elif defined(__GNUC__)
#pragma GCC optimize("fp-contract=off")
#endif
// For the same reason, and because it breaks NaN, which stands for missing values
#ifdef __FAST_MATH__
#error "YARF cannot be compiled with -ffast-math (or -Ofast)"
#endif

#include "YARF.h"
#include "yarf_kernels.h"

#include <algorithm>
#include <chrono>
#include <condition_variable>
#include <functional>
#include <limits>
#include <map>
#include <memory>
#include <mutex>
#include <thread>

// Nothing in the files yarf_* may use R: this code runs on worker threads. Only rcpp_*.cpp of the R package do.
namespace yarf {

class Reader;   // yarf_bytes.h
class Writer;
class Sampler;  // yarf_options.h
struct Importance;  // yarf_importance.h
struct ImportanceOptions;
struct LocalImportance;

// called regularly on the thread of the caller; throws to stop the work (R: user interrupts)
typedef std::function<void()> Poll;

// Which splits are tried, and which of them is the best
enum class SplitRule {
  // the lowest sum of squared errors (regression) or Gini impurity (classification), between all neighboring values
  USUAL = 0,
  // the same costs, but only for num_random_splits values of each feature, uniform between its smallest and largest value in the node (Geurts, Ernst and Wehenkel 2006,
  // Extremely randomized trees, https://doi.org/10.1007/s10994-006-6226-1). Nothing is sorted.
  EXTRATREES = 1,
  // Regressions with other costs of a node, between all neighboring values:
  // the Poisson deviance 2 sum(y log(y / mean) - (y - mean)), for counts (McCullagh and Nelder 1989, Generalized linear models, https://doi.org/10.1201/9780203753736)
  POISSON = 2,
  // the sum of the absolute differences to the median, which is then also what the leaf predicts
  ABSOLUTE = 3,
  // The sum of squared errors of the ranks that the responses have in the node, divided by the number of observations. The best split has the largest Wilcoxon rank sum statistic (Shi, Shepherd and Li
  // 2026, Wilcoxon random forests for robust distributional prediction, https://arxiv.org/abs/2609.31931). Ties share their ranks.
  RANK = 4,
  // Classifications with the entropy -sum(share log(share)) of the classes, with natural logarithms, as the cost of a node: the split with the largest information gain, or lowest deviance (Quinlan 1986,
  // Induction of decision trees, https://doi.org/10.1007/BF00116251; Breiman, Friedman, Olshen and Stone 1984, section 4.3)
  ENTROPY = 5
};
constexpr SplitRule LAST_SPLIT_RULE = SplitRule::ENTROPY;
// the rules with a cost of their own, for one kind of response each
inline bool is_for_regressions(SplitRule rule) { return rule == SplitRule::POISSON || rule == SplitRule::ABSOLUTE || rule == SplitRule::RANK; }
inline bool has_own_cost(SplitRule rule) { return is_for_regressions(rule) || rule == SplitRule::ENTROPY; }

struct Settings {
  int mtry = 1;      // features that are tried in a node; 0: only custom splits. At most p.
  int nodesize = 1;  // a node with fewer observations (not weights) is not split
  SplitRule split_rule = SplitRule::USUAL;
  int num_random_splits = 1;  // of EXTRATREES: for each feature in each node
  bool stop_at_convergence = false;
  double tolerance = 0.001;  // converged: the gap is at most this, see Convergence
  // the side for missing values of a feature that has none in the node: left with the share of the observations that go left, not 1/2
  bool missing_by_quantile = false;
  int max_leaves = 0;  // of a tree; 0: no limit
  int max_depth = 0;   // of a tree, whose root has the depth 1; 0: no limit
  int min_leaf_size = 1;  // no split leaves fewer observations (not weights) on a side
  // For each feature, how likely it is to be drawn as one of the mtry; not negative. Empty: all are equally likely. One with weight 0 is never drawn.
  std::vector<double> feature_weights;
  std::vector<int> always_try;  // features (from 0, ascending) that are tried in every node, besides mtry others
  // A node whose drawn features are all constant in it is a leaf, as in ranger and randomForest, though others could divide it. true: features are drawn until one varies, as in scikit-learn
  bool redraw_constant = false;
  // For each feature 1 if predictions may only rise in it, -1 if they may only fall, 0 if they may do both. Empty: no such constraint. For numbers, and for the probability of the second of two
  // classes. All trees are monotone, and so the forest is: see Bounds.
  std::vector<int> monotone;
  // Groups of features, each once in a group: only features that have a group in common may be split below one another, so all splits on the way to a leaf are on features of one group. A feature can be in
  // several groups; one in none may only be split below itself. The mtry features are drawn from those that are allowed in the node. Empty: no such constraint. As in XGBoost (interaction_constraints);
  // LightGBM never uses the features in no group.
  std::vector<std::vector<int>> interaction_groups;
  // For each feature, by which share the gain of a split of it (how much the split lowers the cost) counts less as long as the feature is not used: at least 0 and below 1. Empty: not at all. Regularized
  // random forests (Deng and Runger 2012, Feature selection via regularized trees, https://doi.org/10.1109/IJCNN.2012.6252640; 2013, Gene selection with guided regularized random forest,
  // https://doi.org/10.1016/j.patcog.2013.05.018), whose lambda is 1 minus this. Used is a feature that is split in the same tree so far, or in one that the tree knows: see num_known_trees(). The features of
  // a group in TrainingData::feature_groups are one feature here.
  std::vector<double> feature_penalties;
  // > 0: no samples are given. The bootstrap sample of a tree, of this size, is drawn from its seed when the tree is built.
  int sample_size = 0;
  // How they are drawn: see Sampler. All but `clusters` and `oob_gap` have no effect on the trees if the samples are given.
  bool replace = true;
  bool poisson_bootstrap = false;  // the samples that are drawn have this size only on average, see poisson_bootstrap_sample()
  // The random numbers of a node come from the seed of the tree and from where the node is in it, not from those that the nodes before have used up. So what happens in one node does not change the others. In a
  // Poisson bootstrap, how often a row is in the sample comes from the seed of the tree and from the number of the row: see numbered_bootstrap_sample().
  bool draws_by_node = false;
  // These numbers, ascending, not negative and one for each row; empty: 0, 1, ... The rows keep them if others are taken out: see change_rows(). Without draws_by_node and poisson_bootstrap they have no effect.
  std::vector<int> row_numbers;
  // At most so many bytes are kept in a forest that can be updated, besides its trees, for the next ForestModel::update_from(). The rest is computed again when it is needed, so this changes only the time.
  double max_bytes_for_updates = 2e9;
  std::vector<int> strata;         // for each row its stratum 0, 1, ...; empty: none
  bool stratify_by_class = false;  // the strata are the classes instead. A refit for other responses then has other samples.
  std::vector<int> stratum_sizes;  // how many rows of each stratum, or class 1, 2, ...; empty: their shares of sample_size
  std::vector<int> clusters;       // for each row its cluster 0, 1, ...; empty: none. The rows of a cluster are in or out of bag together.
  // For rows in the order of time, see yarf_blocks.h. > 0: the samples are blocks of so many rows that follow each other
  int block_length = 0;
  bool circular_blocks = false;  // the first row follows the last one
  int oob_gap = 0;               // a row is out of bag only if none of so many before and after it is used. Also if the samples are given
  // > 0: no tree is begun later than so many seconds after build(), but the first one always is. Trees that have begun are completed. If they were given up, slow trees,
  // which are the large ones, would be missing more often than others. So the forest has the first trees of its seeds, as many as there was time for.
  double max_seconds = 0;
  // what is done to the leaves of each tree when it was grown: see yarf_leaves.h. 0: nothing
  double trim_alpha = 0, shrink_lambda = 0;
  int trees_per_round = 1;  // with a hook prepare_tree: the trees that are prepared together, when all before them are completed
  // One half of the sample of each tree chooses the splits, and the other one estimates the leaves: see yarf_honest.h. If samples are given without other_indices, they are divided; with other_indices, the
  // sample chooses and these estimate. nodesize counts the observations that choose, min_leaf_size those of each half.
  bool honest = false;
};

// The place of each value among the distinct values of its feature. Sorting the observations of a node is then sorting small
// integers, and equal values are equal integers.
class FeatureRanks {
 public:
  static constexpr std::uint32_t MISSING_RANK = 0xFFFFFFFFu;

  // must be done before a tree is built; then it is only read, by all threads
  void compute(const TrainingData& data, int num_threads = 1);
  // The same result from the ranks of other data, without sorting: rows that come or go only insert or take out values. new_rows: for each row of the old data its place in the new ones, -1 if it is gone; the rows
  // that stay are the first ones of the new data, in their order. Neither data may have missing values.
  void compute_from(const FeatureRanks& old, const TrainingData& old_data, const std::vector<int>& new_rows, const TrainingData& data, int num_threads = 1);
  bool operator==(const FeatureRanks& other) const { return features_ == other.features_; }
  std::size_t bytes() const;
  bool empty() const { return features_.empty(); }
  // of feature j for each row, from 0; MISSING_RANK where the value is missing
  const std::uint32_t* ranks(int j) const { return features_[j].ranks.data(); }
  int num_values(int j) const { return features_[j].num_values; }
  bool has_missing(int j) const { return features_[j].missing; }
  bool any_missing() const { return std::any_of(features_.begin(), features_.end(), [](const Feature& feature) { return feature.missing; }); }
  bool any_touching() const { return std::any_of(features_.begin(), features_.end(), [](const Feature& feature) { return feature.touching; }); }
  // are there neighbors so close that their midpoint is rounded to the larger one?
  bool has_touching_values(int j) const { return features_[j].touching; }

 private:
  struct Feature {
    std::vector<std::uint32_t> ranks;  // for each row
    int num_values = 0;                // distinct ones
    bool missing = false;
    bool touching = false;
    bool operator==(const Feature& o) const { return ranks == o.ranks && num_values == o.num_values && missing == o.missing && touching == o.touching; }
  };
  // f(j) for each feature, some at a time for each thread
  static void for_features(const TrainingData& data, int num_threads, const std::function<void(int)>& f);
  std::vector<Feature> features_;
};

// Nodes of finished trees that a thread uses again for its next tree, as allocating them takes about a tenth of the time of a tree
typedef std::vector<std::unique_ptr<Node>> SpareNodes;

// What a thread keeps from tree to tree
struct BuildMemory {
  SpareNodes nodes;
  // The row numbers in the leaves of the tree that was built last, from left to right, if they are not in Node::own_indices; empty if they are there. See TreeBuilder::rows_of()
  std::vector<int> rows;
  std::vector<int> other_rows;  // only used while a tree grows
};

// Does build_tree() look at the ranks of the values with these settings?
bool needs_ranks(const Settings& settings, const Hooks& hooks);

// With penalties for features that are not used yet, tree t (from 0) knows the features of the trees before this one: 0, 1, 2, 2, 4, 4, 4, 4, 8, ... So the trees t, ..., 2 t - 1 can grow at the same time, and
// what a tree knows depends on its number only, not on the number of threads or on when the trees after the first ones are added. Deng and Runger let each tree know all before it, which needs one thread.
int num_known_trees(int t);

// Grows one tree from its samples, seed, responses and weights. Returns false if `stop` was set before the end; the tree is then of no use. Throws
// std::runtime_error if a custom function fails or returns what makes no sense. `ranks` must have been computed from the same training data, unless they are not needed.
// used: for each feature whether a tree before uses it. Only with penalties for the others
// The row numbers of the leaves can be in memory.rows afterwards, and are for ForestModel::drop_nodes() then.
bool build_tree(Tree& tree, const FeatureRanks& ranks, const Settings& settings, const Hooks& hooks,
                const std::atomic<bool>& stop, BuildMemory& memory, const std::vector<char>& used = {});

// --- Updates: the tree for other observations from the tree that there is. The result is the same, bit for bit, as that of build_tree(), but only what has changed is grown again.
//
// The random numbers of a node must not depend on the nodes before (Settings::draws_by_node). Then a node of the new tree at the same place tries the same features, and as long as the splits above are on the same
// features, it has its observations in the same order as in the old one: sorted on the features of these splits, the last one first, and then by row. So if none of its observations has come or gone, all that
// is below stays as it is. If some have, its split is looked for again as in build_tree(). If it is on the same feature, the few observations that are on another side now come and go in the daughters, and otherwise both
// daughters are grown from scratch.
//
// Large nodes would take long to be searched each time. So they keep bounds for all splits, in blocks: see SplitBlock. If these show that no split comes near the present one, that is the best one and need not be
// compared with the others. If many of the observations of a node have changed, this is rarely so, and the bounds are not even tried. So there is nothing to choose between updating a forest and building it: where little has
// changed an update is faster, and at worst it does what build_tree() does, and a few percent more (benchmarking/updates). "Near" is several times the rounding error that build_tree() allows for itself, which computes all splits within it from scratch. If there is any doubt, the node is searched as there.
//
// What this builds on: growing again only what has changed, and bounds for a block of splits from its corners: Gehrke, Ganti, Ramakrishnan and Loh (1999), BOAT, https://doi.org/10.1145/304182.304197. Opening only the blocks that
// could have the best split: Alsabti, Ranka and Singh (1998), CLOUDS; Jin and Agrawal (2003), https://doi.org/10.1145/956750.956821. Moving a cut by moving the observations between: Utgoff (1994),
// https://doi.org/10.1016/B978-1-55860-335-6.50046-5. Random forests with exact insertion and deletion: Brophy and Lowd (2020), https://arxiv.org/abs/2009.05567v1; Wang et al. (2025), DynFrs, https://arxiv.org/abs/2410.01588. ---

// The splits of a node after the values in (end of the block before, end] of a feature. A split after some of these, with n observations and the sum s of their responses in the block, is
// in the strip low <= s - slope * n <= high. As the reduction of the squared error is convex in n and s, it is largest at a corner of a region that has all splits (as in BOAT).
// An observation that comes or goes shifts the splits after it by the same step, so it is enough to widen the strip by this step: no other observation is looked at.
struct SplitBlock {
  double end = std::numeric_limits<double>::infinity();
  double size = 0, sum = 0;  // of all observations in the block; the responses less NodeBlocks::center
  double slope = 0, low = 0, high = 0;
  double only_value = MISSING;  // if all observations in the block have this value. There is one split then, after all of them.
};
struct NodeBlocks {
  double center = 0;
  double spread = 0;    // at least the sum of |response - center| over all observations that have ever been in the sums
  double num_added = 0;  // how many these are
  std::vector<int> features;  // that are tried in the node, in this order. With redraw_constant they can change with the observations
  std::vector<std::vector<SplitBlock>> of_features;  // for each of these
};
typedef std::map<int, std::shared_ptr<const NodeBlocks>> TreeBlocks;  // by the id of the node

// The nodes of a tree without missing values and without Node objects: see ForestModel::FlatTree. A node is at the place of its id.
struct TreeArrays {
  std::vector<FlatNode> nodes;
  std::vector<double> y_preds, costs;
  std::vector<std::uint32_t> sizes;
  std::vector<int> rows;  // the observations, leaf by leaf from left to right
};
// A tree of a forest for other observations
struct OldTree {
  const std::vector<FlatNode>* nodes = nullptr;  // the arrays are those of TreeArrays
  const std::vector<double>*y_preds = nullptr, *costs = nullptr;
  const std::vector<std::uint32_t>* sizes = nullptr;
  const std::vector<int>* rows = nullptr;
  const std::vector<int>* sample = nullptr;  // in ascending order
  const TrainingData* data = nullptr;
  const std::vector<int>* new_rows = nullptr;  // for each row of `data` the one in the new data, or -1 if it is not there. Ascending
  const TreeBlocks* blocks = nullptr;
};

// Which parts of an old tree are in the new one as they were
struct TakenOver {
  static constexpr std::uint32_t NONE = 0xFFFFFFFFu;
  struct Subtree {
    std::uint32_t top, first, last;  // the ids in the new tree: of the highest node and of those below it, which follow each other; first > last: there are none
    bool has(std::uint32_t id) const { return id == top || (id >= first && id <= last); }
  };
  std::vector<Subtree> subtrees;
  std::vector<std::uint32_t> new_ids;  // for each node of the old tree; NONE: it is in none of them
};

// What was done
struct UpdateCounts {
  std::atomic<long long> nodes{0};      // that had other observations than in the old tree, without those below ones that were grown from scratch
  std::atomic<long long> confirmed{0};  // for how many of them the bounds were enough
  std::atomic<long long> searched{0};   // observations in nodes that were searched as in build_tree(), counted once for each node
  std::atomic<long long> in_vain{0};    // those of them where the bounds were tried before
  std::atomic<long long> walked{0};     // out-of-bag observations whose leaf had to be looked for from a node that was taken over on, or in what is new
};

// For a regression with the usual splits without any missing values, weights, custom functions, constraints, max_leaves or min_leaf_size, and draws_by_node. All settings must be those of the old tree, and so must the seed
// of the tree, whose sample must be in ascending order too. The new tree is written to `arrays`, and `tree` has no nodes afterwards, as creating objects for all that stays the same would take longer than the rest.
// blocks: those of the new tree. taken_over: what of the old tree it has, if that is wanted
bool update_tree(Tree& tree, const OldTree& old, const FeatureRanks& ranks, const Settings& settings, const Hooks& hooks, const std::atomic<bool>& stop, BuildMemory& memory, TreeArrays& arrays, TreeBlocks& blocks,
                 UpdateCounts& counts, TakenOver* taken_over = nullptr);

// The default costs, predictions and aggregations. No vector may be empty and no response missing.
// The sum of squared errors around the mean, the cost of a regression as in CART (Breiman, Friedman, Olshen and Stone 1984, Classification and regression
// trees, https://doi.org/10.1201/9781315139470)
double sum_sq_err(const std::vector<double>& ys);
// The Gini impurity 1 - the sum of the squared shares of the classes, the cost of a classification there
double gini(const std::vector<double>& ys);
// the same with a weight for each value
double weighted_sum_sq_err(const std::vector<double>& ys, const std::vector<double>& weights);
double weighted_gini(const std::vector<double>& ys, const std::vector<double>& weights);
double weighted_mean(const std::vector<double>& ys, const std::vector<double>& weights);
// The value with half of the weight on both sides, or the mean of two. Empty weights: all are 1
double weighted_median(const std::vector<double>& ys, const std::vector<double>& weights);
// the values with the largest total weight, ascending
std::vector<double> weighted_modes_of(const std::vector<double>& values, const std::vector<double>& weights);
// throws unless they are finite, not negative and not all 0, one for each of n rows. `whose`: for the message
void check_weights(const std::vector<double>& weights, int n, const std::string& whose);
// For each of the classes 1, ..., num_classes, W / (K times its total weight), where W is the weight of all observations and K the number of classes that have some. So each class weighs
// the same in total. 1 for classes without observations. weights: of the observations, or empty
std::vector<double> balanced_class_weights(const std::vector<double>& y, int num_classes, const std::vector<double>& weights);
double commons_mean(const double* values, int n);  // of n > 0 values
std::vector<double> modes_of(const std::vector<double>& values);  // the most frequent values, ascending
// one of them, each with the same probability; MISSING if there are no values
double random_mode(const std::vector<double>& values, Random& rng);

// --- Monotone features: predictions may only rise, or only fall, in them, as with monotonic_cst in scikit-learn. A split of such a feature is only made if the prediction of its right daughter is not on the
// wrong side of that of the left one. This is not enough: further down, a leaf on the left could predict more than one on the right. So the middle of the two predictions is a bound for all that is below, up to
// which the one side and from which on the other may go. Other splits pass the bounds on, and what a leaf predicts is moved to the next bound if it is outside of them. (Such a split may have such daughters, but one of a
// monotone feature may not, so that the middle is within the bounds.)
// So, with all else equal, two values of the feature part at one split, on whose sides the predictions are in the right order: each tree is monotone, and with it their mean, or the votes.
// Nodes that are not leaves have such a prediction too. So a tree stays monotone if they become leaves (pruning), and also if it is shrunk: with weights a = 1 / (1 + lambda / n) that do not grow
// from a node to those below it, the shrunk predictions below a daughter with prediction m, upper bound b and shrunk prediction s, of a node with weight a, are at most s + a (b - m) = s' + a (b - m'), where m'
// and s' are those of the node itself, and those below the other daughter are at least that.
// Of a classification with two classes, the share of the second one is monotone. The weights of classes count in it, but not in class probabilities: these are an increasing function of it. ---
struct Bounds {
  double low = -std::numeric_limits<double>::infinity(), high = std::numeric_limits<double>::infinity();
  double clip(double value) const { return value < low ? low : value > high ? high : value; }
};
// What a leaf with these rows predicts without bounds: a mean, a median (ABSOLUTE), or for a classification the share of class 2
double value_of_leaf(const Tree& tree, const std::vector<int>& rows, SplitRule rule);
// left and right: the bounds of the node, which become those of its daughters, whose observations have these values. monotone: as in Settings
void separate_bounds(const Node& node, const std::vector<int>& monotone, double left_value, double right_value, Bounds& left, Bounds& right);
// for each node of a tree, by its id (below num_ids), its value within its bounds
std::vector<double> bounded_values(const Node& root, std::size_t num_ids, const std::vector<int>& monotone, SplitRule rule);
// The class that a leaf with this share of class 2 votes for. If it is 1/2, or nearly so, all leaves of a tree must decide alike, or it could count as the second class here and as the first one where the share
// is as large or larger. So that is drawn once for the tree: from its sample, which it keeps in files and copies.
double vote_of_share(const Tree& tree, double share);

// calls a custom function and throws what went wrong there
template <class... Params, class... Args>
void call_hook(const char* name, const Hook<Params...>& hook, Args&&... args) {
  std::string error;
  hook(std::forward<Args>(args)..., error);
  if (!error.empty()) {
    throw std::runtime_error(std::string("error in the custom function of ") + name + ": " + error);
  }
}

// the prediction of a leaf by the custom function
inline void assign_custom_prediction(const Hooks& hooks, Node& leaf) {
  std::vector<double> y_preds;
  call_hook("node_assign_script", hooks.node_assign, leaf, y_preds);
  if (y_preds.empty()) {
    throw std::runtime_error("the custom function of node_assign_script returned no number");
  }
  leaf.y_pred = y_preds[0];
  leaf.y_preds = std::move(y_preds);
}

// does this value of the split attribute go to the right daughter? Not for custom splits
inline bool goes_right(const Node& node, double x) {
  if (is_missing(x)) {
    return node.send_missing_data_right;
  }
  if (node.split_on_missing) {
    return !node.send_missing_data_right;
  }
  if (!node.left_levels.empty()) {
    return !node.left_levels.has(x);
  }
  return !(x <= node.split_value);
}

// The daughter of a split node for an observation with the p features x. Throws if the custom function for the direction does.
inline Node* next_node(const Node& node, const double* x, int p, const Hooks& hooks) {
  if (!node.custom_split) {
    return goes_right(node, x[node.split_attribute]) ? node.right : node.left;
  }
  if (hooks.split_direction == nullptr) {
    throw std::logic_error("the custom function of split_direction_script is missing");
  }
  char right = 0;
  call_hook("split_direction_script", hooks.split_direction, x, p, 1, *node.custom_split, &right);
  return right != 0 ? node.right : node.left;
}

// the features that a split node uses, each once
inline std::vector<int> features_of(const Node& node) {
  if (!node.custom_split) {
    return std::vector<int>(1, node.split_attribute);
  }
  std::vector<int> features = node.custom_split->features;
  std::sort(features.begin(), features.end());
  features.erase(std::unique(features.begin(), features.end()), features.end());
  return features;
}

// Other observations for a model that is fitted again: some of its own, in their order, and new ones after them
struct OtherRows {
  std::vector<int> kept;              // rows of the training data, from 0, ascending
  int num_new = 0;
  std::vector<double> X, y, Xother;   // of the new rows, column-major
  std::vector<double> weights;        // of the new rows, if the model has some
  std::vector<int> strata, clusters;  // of the new rows, if the model has some. Numbers go on from those of the model; the classes as strata follow from y.
};

// What is different when a model is fitted again. What is empty stays as it is.
struct Refit {
  // nullptr: the same rows. Otherwise X, y and bootstrap_indices are for all rows and must be empty. Only if the samples are drawn; they are the same share of the rows, unless sample_size says how large they are.
  std::shared_ptr<const OtherRows> rows;
  std::vector<double> X;  // n x p, column-major
  std::vector<double> y;  // n
  std::vector<std::vector<int>> bootstrap_indices;  // for each tree
  std::vector<std::int64_t> tree_seeds;             // for each tree
  int mtry = -1, nodesize = -1, max_leaves = -1, max_depth = -1, min_leaf_size = -1;  // -1: as it is
  int redraw_constant = -1;                         // 0 or 1; -1: as it is
  int sample_size = 0;                              // > 0: samples of this size, drawn from the seeds of the trees
  int num_trees = 0;                                // only the first ones; 0: all
};

// How much memory a forest that stops at convergence may take for the resamples of its trees, unless it is a plain average or has a custom aggregation.
// Data with more rows are represented by a random sample of them.
struct ReplicateLimits {
  std::size_t max_cells = 50000000;  // numbers of 4 bytes, so 200 MB
  std::size_t min_rows = 20000;      // but never fewer rows than this, or all
};
extern ReplicateLimits replicate_limits;  // the tests change it, and only while no forest is built

// How far the error of a forest that stops at convergence is from that of infinitely many trees on the same data: for an average
// the expected error for new data, otherwise the out-of-bag error
struct Convergence {
  double gap = MISSING;      // NaN if it is not known (yet)
  int num_trees_needed = 0;  // an estimate for the tolerance; 0: not known
};

// The observations in the leaf of a row in one tree, as often as they are in the sample that the leaf is estimated from
struct LeafOfRow {
  const int* rows = nullptr;
  std::size_t num = 0;
  const std::vector<double>* weights = nullptr;  // of all rows of the training data in this tree; nullptr: all count the same
};
// row: from 0; leaves: of the trees that count for it, in their order
typedef std::function<void(int row, const std::vector<LeafOfRow>& leaves)> LeavesVisitor;

// How few random splits separate rows from the others: see ForestModel::path_lengths()
struct PathLengths {
  // For each row the mean over the trees of the number of splits on its way, plus the mean depth c(k) that the k observations in its leaf would have below it, had the tree gone on (algorithm 3 in the paper). NaN without a tree
  std::vector<double> means;
  // 2^(-mean / c(size of the samples)), equation 2 there: between 0 and 1, near 1 for outliers, and 1/2 for a row whose way is as long as the average one. If the samples differ in size, the mean of c()
  std::vector<double> scores;
  std::vector<int> num_trees;  // that count for the row
};

// A forest with its data, settings, custom functions and threads.
//
// build() returns at once and worker threads build the trees; everything else is called by one thread, that of the caller. It may predict and ask for
// results in the meantime, which use the trees completed so far, but not prune, serialize or refit. What fails on a worker is kept as text and thrown by
// wait(). The model must stay where it is (trees point to its data), so it cannot be copied; the destructor stops the threads and waits for them.
class ForestModel {
 public:
  // Rows from 0; a sample, other indices (or none for all trees: {}) and a seed for each tree, whose number is that of the samples. `seed` breaks ties
  // between classes in predictions. Throws if a row or a weight is wrong or a sample is empty.
  ForestModel(TrainingData data, const Settings& settings, std::vector<std::vector<int>> bootstrap_indices,
              std::vector<std::vector<int>> other_indices, const std::vector<std::int64_t>& tree_seeds, std::int64_t seed);
  ~ForestModel();
  ForestModel(const ForestModel&) = delete;
  ForestModel& operator=(const ForestModel&) = delete;

  // `change` gets the hooks in use. Threads and predictions that have begun go on with those from before.
  void set_hooks(const std::function<void(Hooks&)>& change);

  // A new forest with all settings and custom functions of this one, built. This one need not be built.
  std::unique_ptr<ForestModel> refit(const Refit& change, int num_threads, const Poll& poll) const;

  // The same, but without trees
  std::unique_ptr<ForestModel> prepare_refit(const Refit& change) const;

  // Forests with all other settings and custom functions of this one, for tests that need one or two more. Not built. Both throw std::invalid_argument if the samples of this one were given, or if a custom
  // function prepares its trees or has pruned them.
  // With all observations, but the trees have only seen these rows: their samples are as large a part of them as before, and all other rows are out of bag for all trees
  std::unique_ptr<ForestModel> prepare_with_part(const std::vector<int>& rows, int num_trees, std::int64_t seed) const;
  // With other features: new feature j has the values X (column-major, as many rows) and the name, levels, weight, penalty and constraints of feature from[j] of this one. groups: of the new features, as in
  // TrainingData::feature_groups, each named after that of this forest which has its first feature. An mtry that was the default is that for the new number of features, and others are the same part of it. Given samples stay as they are. max_depth: 0: that of this one.
  // Throws std::invalid_argument if there are custom functions, as these can ask for features by their numbers, except those for the out-of-bag cost and the aggregation.
  std::unique_ptr<ForestModel> prepare_with_features(const std::vector<double>& X, const std::vector<int>& from, const std::vector<std::vector<int>>& groups, int num_trees, std::int64_t seed, int max_depth = 0) const;
  // With these rows of this one, which may be there several times, and their strata and clusters. feature_weights: as in Settings; empty: those of this one. Custom functions are kept, also those that prepare trees
  std::unique_ptr<ForestModel> prepare_on_rows(const std::vector<int>& rows, const std::vector<double>& feature_weights, int num_trees, std::int64_t seed) const;
  // With samples of about this size (the strata in proportion). X (column-major) and y: empty: those of this one
  std::unique_ptr<ForestModel> prepare_with_small_samples(const std::vector<double>& X, const std::vector<double>& y, int sample_size, int num_trees, std::int64_t seed) const;

  // Copies a completed tree of another forest for the same data, with the same settings and custom functions, to the place `to`, where none is yet. Its seed there must be that
  // of the tree, and so must its sample if they are given. build() then builds only the trees that are missing, as if it had built all.
  void copy_tree(const ForestModel& from, int t, int to);

  // Before build(): the trees are updated from those of another forest where that is possible, which gives the same trees as building them. `from` must be the same forest for other rows: its rows `kept`
  // (ascending) are the first ones of this one, in their order. It must stay as it is until this one is built. Returns whether trees can be updated; if not, they are all built.
  bool update_from(const ForestModel& from, const std::vector<int>& kept);
  // Is this a forest whose trees update_tree() can make, as far as the settings say? Only such a forest keeps what the next update can use besides its trees, and never in files or copies
  bool is_plain() const;
  const UpdateCounts& update_counts() const { return update_counts_; }
  // what is kept for that, at most Settings::max_bytes_for_updates in all
  std::size_t bytes_of_blocks() const;  // the bounds
  const FeatureRanks& ranks() const { return ranks_; }
  std::size_t bytes_of_oob_leaves() const;

  // Starts the threads and returns. Only once for a model, unless num_trees > 0: then they build the trees up to this number, and after wait() the next call
  // goes on from there. The trees are the same as if all were built at once.
  void build(int num_threads, int num_trees = 0);
  // From now on the forest stops at convergence, or does not. The trees that there are count too. Only while it is not being built
  void stop_at_convergence(bool stop, double tolerance);
  void wait(const Poll& poll);            // until they are done; throws what a tree threw
  void stop_building();                   // returns at once: trees that are not completed are given up
  bool is_building() const { return num_running_ > 0; }
  std::string error() const;  // of the first tree that failed; "" if none did
  int progress() const;       // the number of completed trees
  bool stopped() const { return stop_; }
  bool converged() const { return converged_; }
  bool out_of_time() const { return out_of_time_; }  // did it end by max_seconds, with fewer trees than num_trees()? Then it is also stopped()
  Convergence convergence() const;
  // when the last thread ended, in milliseconds since 1970; 0: not yet
  double completion_time_ms() const { return completion_time_ms_; }

  // Computes the out-of-bag cost after each tree, also without stopping at convergence
  void track_oob_costs(bool on) { track_oob_costs_ = on; }
  // The cost after each tree, in units of 1 - R^2, of the misclassification rate or of the custom cost (a sum). With a custom aggregation it begins with the
  // first tree that is completed after track_oob_costs(true), unless a hook decides about convergence.
  std::vector<double> oob_costs_by_iteration() const;
  int num_trees_of_last_cost() const;  // how many trees the last of them is for

  bool has_custom_functions() const;
  // Are the samples of all trees drawn from their seeds?
  bool draws_samples() const { return settings_.sample_size > 0; }
  int sample_size() const { return settings_.sample_size; }  // of each tree; 0: they were given
  bool poisson_bootstrap() const { return settings_.poisson_bootstrap; }
  bool samples_were_changed() const;                          // by the hook prepare_tree, of any completed tree
  // of a completed tree, without making its nodes again, as tree() does
  const std::vector<int>& sample_of(int t) const { return forest_.trees[t]->bootstrap_indices; }  // of an honest tree, the observations that choose the splits; other_indices_of() estimate
  const std::vector<int>& other_indices_of(int t) const { return forest_.trees[t]->other_indices; }
  const std::vector<char>& out_of_bag(int t) const { return forest_.trees[t]->is_oob; }  // for each row
  std::int64_t seed() const { return seed_; }  // that of the model, not of a tree
  Hooks current_hooks() const { return hooks(); }  // a copy
  bool has_oob_cost() const { return hooks().oob_cost != nullptr; }  // a custom function for it
  int n() const { return forest_.data.n; }
  int p() const { return forest_.data.p; }
  int num_trees() const { return forest_.num_trees; }
  const TrainingData& data() const { return forest_.data; }
  Tree& tree(int t);  // throws unless t is a completed tree
  struct TreeShape {
    int num_nodes = 0, num_leaves = 0, max_depth = 0;
  };
  TreeShape shape_of(int t) const;  // of a completed tree
  bool has_nodes(int t) const { return !dropped_[t]; }  // or only their compact form
  // calls f(root of tree t) without keeping the nodes in memory if they are not there
  void with_nodes(int t, const std::function<void(Node&)>& f) const;
  bool completed(int t) const { return forest_.trees[t]->completed.load(std::memory_order_acquire); }

  // How many numbers a tree predicts for an observation: those of the first completed tree, 1 if there is none
  int num_outputs();

  // X: column-major, n_star x p. The result has a column for each number of a prediction (num_outputs of them, which an aggregation
  // function decides); NaN where no tree predicts the row.
  std::vector<double> predict(const double* X, int n_star, int num_threads, const Poll& poll, int* num_outputs = nullptr);
  // only with the trees where the leaf of the row passes hooks.predict_if; NaN if there are none
  std::vector<double> predict_if(const double* X, int n_star, int num_threads, const Poll& poll, int* num_outputs = nullptr);
  std::vector<double> predict_out_of_bag(int num_threads, const Poll& poll, int* num_outputs = nullptr);
  // For one new row (p numbers) of a regression, or with a custom aggregation: what predict() would say if the forest had only the trees of a part. parts: positions in `trees`, which are completed. A number for each
  // part, NaN for one without trees. Throws std::invalid_argument if the aggregation gives several numbers
  std::vector<double> predict_with_parts(const double* x, const std::vector<int>& trees, const std::vector<std::vector<int>>& parts);
  // The probabilities of the classes 1, ..., num_classes of a classification: a column for each, n_star rows. The mean over the trees of the shares of the classes in the
  // leaf of the row, with the weights of the observations if there are any, but not those of the classes (Malley et al. 2012, Probability machines,
  // https://doi.org/10.3414/ME00-01-0052). Custom predictions of leaves and custom aggregations play no role. NaN where no tree predicts the row, as above. Throws if the
  // trees are not for these classes.
  std::vector<double> class_probabilities(const double* X, int n_star, int num_classes, int num_threads, const Poll& poll);
  std::vector<double> class_probabilities_if(const double* X, int n_star, int num_classes, int num_threads, const Poll& poll);  // as predict_if()
  std::vector<double> class_probabilities_out_of_bag(int num_classes, int num_threads, const Poll& poll);
  // Quantile regression forests (Meinshausen 2006, Quantile regression forests, https://www.jmlr.org/papers/v7/meinshausen06a.html), for a regression: a column for each of the alphas, which are in [0, 1], and
  // n_star rows. The weight of an observation is the mean over the trees of its share of the sample in the leaf of the row, as in Query::weights(), which are the weights with which a forest is an average of the
  // responses (equations 4 and 5). With weights of the observations, it is its share of their weight, as the prediction then is a weighted average too. The alpha quantile is the smallest response, among those
  // with a weight above 0, for which it and those below it have at least the weight alpha: inf{y: F(y) >= alpha} (equations 1 and 6). So quantiles are always responses, and never cross. The responses are those of
  // the training data. A leaf without a known one does not count; NaN if there is no other. What the leaves and the forest predict plays no role. Throws std::invalid_argument without a completed tree.
  // only_oob: X are the training data, and for each row only the trees count for which it is out of bag.
  std::vector<double> quantiles(const double* X, int n_star, const std::vector<double>& alphas, int num_threads, const Poll& poll, bool only_oob = false);
  // Shows the leaves of each row of X in all completed trees, for what is made from the weights of the observations: see add_shares() in yarf_weights.h. only_oob: X are the training data, and for each row only
  // the trees for which it is out of bag. Each block of rows gets a visitor of its own, which can keep memory from row to row; several run at the same time. Throws std::invalid_argument without a completed tree.
  void visit_leaves(const double* X, int n_star, bool only_oob, int num_threads, const Poll& poll, const std::function<LeavesVisitor()>& new_visitor);
  // Isolation forests (yarf_isolation.h): the lengths of the ways of these rows to their leaves, column-major as in predict(). only_oob: X are the training data, of which only the trees count that do not have the row in their
  // samples. A row whose value is missing at a split goes on on both sides, which count by their shares of the sample. The responses play no role. Throws std::invalid_argument without a completed tree.
  PathLengths path_lengths(const double* X, int n_star, bool only_oob, int num_threads, const Poll& poll) const;
  // Of each node of tree t, num_classes numbers: the shares of the classes in a leaf, from which these probabilities come
  std::vector<double> class_shares(int t, int num_classes) const;
  // The weight of a row in this tree, without that of its class, which does not count in probabilities
  double observation_weight(const Tree& tree, int row) const;
  // for importance() in yarf_importance.h, which checks the options: call that. In the order of the groups
  Importance importance_of_groups(const ImportanceOptions& options, int num_threads, const Poll& poll);
  LocalImportance regression_contributions(const double* X, int n_star, int num_classes, int num_threads, const Poll& poll);  // for local_mdi_plus(): call that
  // n_star x num_trees x num_outputs, column-major. NaN for trees that are not completed and, if only_oob, where a row is not out of bag
  void predict_all_trees(const double* X, int n_star, bool only_oob, double* out, int num_threads, const Poll& poll, int num_outputs = 1);
  // -1 for trees that are not completed and, if only_oob, where a row is not out of bag
  void predict_node_ids(const double* X, int n_star, bool only_oob, int* out, int num_threads, const Poll& poll);
  // The custom costs of the out-of-bag predictions y_hats (a column for each number) of these rows, or of all (nullptr). 0 where there is none.
  std::vector<double> oob_costs(const std::vector<double>& y_hats, int num_outputs, const std::vector<int>* rows);

  // For every row and tree (row + n_star * tree) the way to the leaf, as "LRT" with T for the end, and the cost of each node on it, by the custom
  // function if there is one
  void proximity(const double* X, int n_star, std::vector<std::string>& paths, std::vector<std::vector<double>>& costs,
                 int num_threads, const Poll& poll);

  // Trims and shrinks all trees that there are, and from then on those of refits (see yarf_leaves.h). The predictions are computed anew from the samples, so shrinking replaces what
  // was shrunk before, and lambda = 0 undoes it. Trimming cannot be undone. Throws std::invalid_argument if a result would not be that of trimming first and shrinking then:
  // for alpha > 0 if the trees are shrunk or trimmed already.
  void change_all_leaves(double alpha, double lambda, int num_threads);
  bool pruned_by_hand() const { return pruned_by_hand_; }  // by prune(). Such a forest cannot be fitted again, as the new trees would not be pruned.
  const Settings& settings() const { return settings_; }
  // the predictions of tree t for each node (by id), of which those of leaves are used. Only for one number for each leaf
  std::vector<double> leaf_predictions(int t) const { return flat_[t].y_preds; }
  void set_leaf_predictions(int t, const std::vector<double>& y_preds);

  // Makes a leaf of the nodes of tree t for which hooks.prune_if says so, from the root on. If a custom function throws, the tree can be half pruned.
  void prune(int t);
  // for each feature the number of nodes, or of trees, that split on it
  std::vector<int> attribute_counts(bool by_tree) const;
  void visit_features(int t, const std::function<void(int)>& visit) const;  // of all splits of a completed tree
  std::vector<int> interaction_counts() const;  // p x p, column-major, upper triangle
  std::string print_at(const Node& node);       // the custom text of a node; "" if there is none

  // The trees as bytes, which are the same on every machine. deserialize() puts them into a new model with the same data, samples, settings and custom
  // functions. It checks that the bytes make trees that can be used and throws if not; the model is then of no use.
  std::vector<unsigned char> serialize() const;
  void deserialize(const unsigned char* bytes, std::size_t size);

  // f(i) for i = 0, ..., n - 1, in any order. poll() runs on this thread about every 0.1 seconds. The first exception, of f or of poll, ends the work and
  // is thrown here once all threads have ended.
  static void parallel_for(int n, int num_threads, const Poll& poll, const std::function<void(int)>& f);

 private:
  // A tree for predictions, made by flatten(). For a tree without Node objects it has all that is known.
  struct FlatTree {
    std::vector<FlatNode> nodes;  // in the order of Tree::nodes. Empty if the tree has custom splits: it must be walked node by node.
    std::vector<double> y_preds;  // Node::y_pred of each
    // Only if the tree has splits of levels in groups: for each node 1 + the place in level_sets of its set, 0: none. The nodes are not enough to find a leaf then.
    std::vector<std::uint32_t> set_of_node;
    std::vector<LevelSet> level_sets;
    // which way does this value of the feature of node i go?
    bool goes_right(std::uint32_t i, double x) const {
      const FlatNode& node = nodes[i];
      if (is_missing(x)) {
        return (node.attribute_and_missing & 1) != 0;
      }
      return !set_of_node.empty() && set_of_node[i] != 0 ? !level_sets[set_of_node[i] - 1].has(x) : !(x <= node.split_value);
    }
    // The rest of what is known of the nodes, while the tree has no Node objects: see drop_nodes()
    std::vector<double> costs;
    std::vector<std::uint32_t> sizes;  // the highest bit: Node::split_on_missing
    std::vector<int> rows;             // the observations, leaf by leaf from left to right
  };
  // the trees that predict an observation
  struct TreesOfRow {
    std::vector<double> y_hats;  // num_outputs for each tree, one tree after the other
    std::vector<int> trees;
    std::vector<const Node*> leaves;
  };

  Forest forest_;
  Settings settings_;
  std::unique_ptr<const Sampler> sampler_;  // nullptr: the samples were given
  FeatureRanks ranks_;
  bool keeps_ranks_ = false;  // after building too, for update_from()
  std::atomic<std::size_t> bytes_for_updates_{0};  // of ranks_, blocks_ and oob_leaves_, if they are kept
  bool may_keep(std::size_t bytes);  // Is there room for so many bytes more? Then they are counted. Several threads can ask at the same time
  std::vector<FlatTree> flat_;  // for each tree, set before it is completed
  // Does the tree have no Node objects now? They are made again for whoever asks for them. A mutex for each tree.
  std::unique_ptr<std::atomic<bool>[]> dropped_;
  std::unique_ptr<std::mutex[]> node_mutexes_;
  std::atomic<bool> keep_nodes_{false};  // there is, or was, a custom function
  // of update_from()
  const ForestModel* old_ = nullptr;
  std::vector<int> new_rows_;  // for each row of the old forest
  bool new_rows_missing_ = false;  // does one of the rows that come have a missing value?
  std::vector<std::shared_ptr<const TreeBlocks>> blocks_;  // for each tree; nullptr: none
  // For each tree the leaves (positions in flat_) of the rows that are out of bag, in the order of the rows, and one number more: see predict_plain_out_of_bag(). Empty: not known
  std::vector<std::vector<std::uint32_t>> oob_leaves_;
  UpdateCounts update_counts_;
  Hooks hooks_;  // use a copy: hooks()
  const std::int64_t seed_;
  const std::vector<std::int64_t> tree_seeds_;
  // the samples as they were given, of the trees that a hook has prepared, for refits
  struct Samples {
    std::vector<int> bootstrap_indices, other_indices;
  };
  std::vector<std::unique_ptr<Samples>> given_;  // for each tree; nullptr: not prepared

  // the rounds of trees, if a hook prepares them
  std::mutex round_mutex_;  // for the three below
  std::condition_variable round_changed_;
  int num_rounds_prepared_ = 0;
  int num_trees_done_ = 0;
  bool preparing_ = false;  // one thread is at it
  // With penalties for features that are not used yet: which ones the first num_trees_looked_at_ trees use, and how many trees are completed without a gap. For round_mutex_ too
  std::vector<char> used_features_;
  int num_trees_looked_at_ = 0, num_in_a_row_ = 0;

  mutable std::mutex mutex_;  // for hooks_, error_ and the threads' last steps
  std::condition_variable finished_;
  std::vector<std::thread> threads_;
  std::atomic<int> num_running_{0};
  std::atomic<int> next_tree_{0};
  int limit_ = 0;  // the threads build the trees before this one. Changes only while there are no threads.
  std::atomic<bool> stop_{false};
  std::atomic<bool> converged_{false};
  std::atomic<bool> out_of_time_{false};
  bool pruned_by_hand_ = false;
  std::chrono::steady_clock::time_point deadline_;  // of max_seconds. Set before the threads start.
  std::atomic<double> completion_time_ms_{0};
  std::string error_;
  std::atomic<int> num_leaf_values_{0};  // how many numbers assignYhatToNode() gives; 0: not known yet

  // the out-of-bag cost after each tree
  std::atomic<bool> track_oob_costs_{false};
  // What tree_completed() needs of a tree and can find out without the others: made by the thread that has built it, while other trees are counted. Only for
  // trees without custom functions that predict one number. nullptr: not made, or counted already
  struct OobOfTree {
    std::vector<int> rows;       // those that are out of bag
    std::vector<double> y_hats;  // what the tree predicts for them
    std::vector<int> weights;    // of replicate_weights(), or empty
  };
  std::vector<std::unique_ptr<OobOfTree>> oob_of_trees_;  // for each tree. The one of a completed tree belongs to who has oob_mutex_.
  std::mutex completion_mutex_;                           // so that no tree is completed once the forest has converged
  std::atomic<int> num_waiting_{0};                       // the trees that somebody has to count, see tree_completed()
  mutable std::mutex oob_mutex_;  // for all that follows, but not num_missed_
  // Trees are counted in the order of their numbers, whatever the order in which they are completed: 0, ..., num_oob_seen_ - 1 are in what follows. So
  // the costs, and at which tree the forest has converged, do not depend on the number of threads.
  int num_oob_seen_ = 0;
  // The first so many trees have only the cost of all of them together: those up to the last one that was completed while nobody tracked the cost, and the next one
  int num_oob_together_ = 0;
  std::atomic<int> num_missed_{0};  // 1 + the number of the last tree that was completed while nobody tracked the cost, if count_trees() has not seen it yet; or 0
  // the out-of-bag predictions so far of each row: all of them for a custom aggregation, otherwise their number and sums or
  // how many there are of each class
  std::vector<TreesOfRow> oob_trees_;
  std::vector<int> oob_counts_;
  std::vector<double> oob_sums_;  // oob_num_outputs_ for each row
  int oob_num_outputs_ = 1;
  std::vector<std::vector<int>> oob_votes_;  // for each row, by class
  std::vector<double> oob_costs_by_iteration_;
  int num_trees_of_last_cost_ = 0;  // 0: not known, in a forest from a file
  // for the gap. A forest that is not a plain average gets resamples of its trees. Replicate 0 is the forest itself.
  double y_variance_ = 0;                        // with the weights of the observations
  std::vector<double> oob_sum_sq_;               // for each row: the squared deviations of its predictions from their mean
  std::vector<double> replicate_sums_;           // rows x replicates x oob_num_outputs_
  std::vector<int> replicate_counts_;            // rows x replicates or, for classes, rows x classes x replicates
  std::vector<int> replicate_positions_;         // for each row, its place in the two above, or -1 if it has none. Empty: all rows, in order
  int num_classes_ = 0;                          // with 0 for predictions that are no class
  Convergence convergence_;
  int next_resampling_ = 0;  // the number of trees at which the gap is computed again

  Hooks hooks() const;  // a copy
  void check_split_rule(const Hooks& hooks) const;  // throws std::invalid_argument if it does not fit the data or the custom functions
  void check_responses(const Hooks& hooks) const;   // the same for responses that are not finite, or whose squared errors are not
  void check_constraints(const Hooks& hooks) const;  // the same for monotone features, groups of features and penalties
  void run_worker(const Hooks& hooks);    // what each thread does. Throws nothing.
  std::vector<std::uint32_t> updated_oob_leaves(int t, const TakenOver& taken_over);  // from those of the old forest
  std::vector<double> predict_plain_out_of_bag(int num_threads, const Poll& poll);
  void forget_for_updates();  // what the next update could have used, as the trees are changed now
  bool can_update(int t) const;
  bool update(int t, const Hooks& hooks, BuildMemory& memory);  // the tree from that of the old forest, all but tree_completed(). false: stopped
  int take_tree();      // the number of the next tree to build; limit_ or more: none
  void prune_nodes(Tree& tree, const Hooks& hooks, const std::function<void(Node&)>& about_to_prune);
  void stop_all();                                 // the threads stop as soon as they notice
  bool wait_for_round(int t, const Hooks& hooks);  // false: stopped
  void prepare_tree(Tree& tree, const Hooks& hooks);  // calls the hook and checks what it has set
  bool wait_for_known_trees(int t, std::vector<char>& used);  // sets which features they use. false: stopped
  void tree_done();                                // counts a tree of the round
  void draw_sample(Tree& tree) const;    // if it has none yet
  void divide_sample(Tree& tree) const;  // of an honest tree, unless it is divided
  void check_samples(Tree& tree) const;  // and set is_oob
  void check_settings() const;           // throws if one cannot be
  double class_weight_of(int row) const;  // only if there are class weights
  void set_growing_weights();
  double null_model_cost(const Tree& tree) const;  // the default cost of a node with all rows, for the responses and weights of the tree
  void compute_fitted(int t, const Hooks& hooks);
  int num_outputs_of(int t, const Hooks& hooks) const;
  bool tree_completed(int completed_tree);  // completes it, with the out-of-bag cost and convergence, if they are wanted. False: it is not needed any more
  bool complete(int t);  // false: not needed any more
  std::unique_ptr<OobOfTree> oob_of_tree(int t, const Hooks& hooks) const;
  std::vector<double> oob_features(const std::vector<int>& oob_rows) const;
  void count_trees(const Hooks& hooks);  // needs oob_mutex_, as does the next one
  bool cost_of_trees_so_far(const Hooks& hooks);
  // the functions from here to cost_of() need oob_mutex_
  double current_oob_cost(const Hooks& hooks);
  void check_that_cost_is_known(const Hooks& hooks);
  // the out-of-bag prediction of row i from the trees so far
  void oob_aggregate(int i, const Hooks& hooks, Random& rng, std::vector<double>& y_hat);
  bool needs_resamples(const Hooks& hooks) const;
  std::vector<int> replicate_weights(int t) const;  // how often tree t is in each replicate
  std::size_t choose_replicate_rows();
  int replicate_position(int i) const { return replicate_positions_.empty() ? i : replicate_positions_[i]; }
  void add_to_replicates(int i, const std::vector<double>& y_hat, const std::vector<int>& weights);
  void update_convergence(const Hooks& hooks, int num_seen);
  double gap_of_average(int num_seen) const;
  double gap_of_resamples(const Hooks& hooks);
  double cost_of(const std::vector<double>& y_hat, int i, const Hooks& hooks) const;
  void join();
  void flatten(int t);  // throws if its leaves have another number of values than those before
  void drop_nodes(int t, BuildMemory* memory = nullptr);  // unless they have something that flat_ has not, or there is a custom function
  bool write_flat(int t, Writer& out) const;
  void write_tree(int t, Writer& out) const;
  void read_tree(int t, Reader& in, const Hooks& hooks);  // throws if the bytes make no tree that can be used
  std::vector<std::unique_ptr<Node>> make_nodes(int t) const;
  void restore_nodes(int t) const;  // for good
  // the leaves (positions in flat_[t]) of num_rows rows of p() values each
  void locate(int t, const double* rows, int num_rows, std::uint32_t* leaves) const;
  void leaves_of(int t, const double* rows, int num_rows, const Hooks& hooks, std::vector<const Node*>& leaves) const;
  // what a leaf predicts for x: num_outputs numbers
  void outputs_of(const Node& leaf, const double* x, const Hooks& hooks, int num_outputs, double* out) const;
  // the numbers of the custom aggregation, or the mean of each number (unless the trees vote). row: of the training data, or -1
  void aggregate(const TreesOfRow& of_row, int num_outputs, const double* x, int row, const Hooks& hooks, std::vector<double>& result);
  // passes: for each tree whether each of its nodes (by id) may predict; empty: the tree is not used. nullptr: all may.
  typedef std::vector<std::vector<char>> Passes;
  Passes passes_of(const double* X, int n_star, int num_threads, const Poll& poll);  // of hooks.predict_if
  std::vector<double> probabilities_of_rows(const double* X, int num_rows, bool only_oob, int num_classes, int num_threads, const Poll& poll,
                                            const Passes* passes = nullptr);
  std::vector<double> predict_rows(const double* X, int num_rows, bool only_oob, int num_threads, const Poll& poll, int* num_outputs,
                                   const Passes* passes = nullptr);
  // From here to on_rows() all is in yarf_importance.cpp
  double loss_of(const TreesOfRow& of_row, int num_outputs, const double* x, int row, const Hooks& hooks, std::vector<double>& y_hat);
  template <class Visit>
  std::uint32_t walk(int t, const double* x, const Hooks& hooks, Visit visit) const;
  // the importance of each group, before anything is sorted, and the mean out-of-bag loss of the forest as it is, unless the type leaves it MISSING
  struct ValuesOfGroups {
    double loss = MISSING;
    std::vector<double> values;
  };
  ValuesOfGroups values_of_groups(const ImportanceOptions& options, std::int64_t seed, int num_threads, const Poll& poll);  // of the type in the options
  // by how much the loss rises on average over the permutations (of the rows) when the features of each group are permuted
  ValuesOfGroups permuted_losses(const std::vector<std::vector<int>>& groups, const std::vector<std::vector<int>>& permutations, int num_threads, const Poll& poll);
  ValuesOfGroups impurity_decreases(const std::vector<std::vector<int>>& groups, bool out_of_bag, int num_threads, const Poll& poll);
  ValuesOfGroups projected_losses(const std::vector<std::vector<int>>& groups, int num_threads, const Poll& poll);
  ValuesOfGroups conditionally_permuted_losses(const ImportanceOptions& options, std::int64_t seed, int num_threads, const Poll& poll);
  ValuesOfGroups regression_decreases(const std::vector<std::vector<int>>& groups, int num_threads, const Poll& poll);
  double squared_error_out_of_bag(int num_threads, const Poll& poll);
  void check_drawn_and_unpruned() const;
  void change_rows(const OtherRows& rows, TrainingData& data, Settings& settings) const;  // both are those of this model before
  std::unique_ptr<ForestModel> with_samples(TrainingData data, std::vector<std::vector<int>> samples, std::vector<std::vector<int>> others, const std::vector<std::int64_t>& seeds, std::int64_t seed) const;
  std::unique_ptr<ForestModel> on_rows(const std::vector<int>& rows, int num_trees, std::int64_t seed, const std::vector<double>& feature_weights = {}) const;
  std::vector<double> predict_rows_from_leaves(const double* X, int num_rows, bool only_oob, const std::vector<int>& trees, int num_threads,
                                               const Poll& poll, int* num_outputs, const Passes* passes);
};

}  // namespace yarf

#endif
