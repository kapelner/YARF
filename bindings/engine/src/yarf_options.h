// The defaults of a model, and everything random that is drawn before its trees are built
#ifndef YARF_OPTIONS_H
#define YARF_OPTIONS_H

#include "yarf_forest.h"

namespace yarf {

constexpr int DEFAULT_NUM_TREES = 500;
constexpr int MAX_TREES = 10000;  // of a model that is built until it converges

// Breiman's defaults, as in the R package randomForest (Liaw and Wiener 2002, Classification and regression by randomForest, R News 2(3),
// 18-22): a third of the p features for a regression and their square root for a classification, but at least 1
int default_mtry(int p, bool is_a_regression);
// 5 for a regression, 1 for a classification
int default_nodesize(bool is_a_regression);

// What is tried if the user names no values: the default first, then in ascending order. For mtry the square root of p and parts of p from a tenth to all, and
// for nodesize from 1 to 80, but at most a fifth of the n observations, and 1%, 3% and 10% of n where that is at least 120. Large nodes matter for noisy data with few features,
// where a forest with a fixed nodesize does not get better as n grows (Chetverikov, Shaikh and Wilhelm 2026, Inconsistency of deep random forests, https://arxiv.org/abs/2612.06569).
std::vector<int> mtrys_to_try(int p, bool is_a_regression);
std::vector<int> nodesizes_to_try(int n, bool is_a_regression);
// The sizes of the bootstrap samples as parts of n: 1 and from 0.2 to 2, but larger than 1 only if num_trees trees are enough to compare the forests, see tune() in yarf_studies.h
std::vector<double> sample_fractions_to_try(int num_trees);
// 0 for no limit, and 8, 16, 32, ... up to a fifth of the n observations
std::vector<int> max_leaves_to_try(int n);
std::vector<int> max_depths_to_try();           // 0: no limit. The root has the depth 1
std::vector<int> min_leaf_sizes_to_try(int n);  // up to a tenth of the rows

// A seed for each tree, from the seed of the model
std::vector<std::int64_t> tree_seeds(std::int64_t seed, int num_trees);

// The generator that draws the sample of a tree. Its numbers have nothing in common with those that grow the tree, so the
// tree is the same if its sample is given instead.
Random sampling_rng(std::int64_t tree_seed);

// For each tree, `size` of the rows 0, ..., n - 1 with replacement (Breiman 2001, Random forests, https://doi.org/10.1023/A:1010933404324)
std::vector<int> bootstrap_sample(int n, int size, std::int64_t tree_seed);
// Instead of a fixed size: how often each row is in the sample is a Poisson number with the mean size / n, independent of the other rows (Oza and Russell 2001,
// Online bagging and boosting, https://proceedings.mlr.press/r3/oza01a.html). So `size` is only the expected size. The rows are in ascending order. A sample
// without any row is drawn again. Otherwise, with the same seed and size / n, more rows do not change how often the first ones are in the sample.
std::vector<int> poisson_bootstrap_sample(int n, int size, std::int64_t tree_seed);
// The same, but how often a row is in the sample depends only on the seed, on size / n and on the number of the row, which need not be its place: ascending numbers, one for each of the n rows, or none for 0, 1, ...
// So rows that come or go do not change how often the others are in the sample.
std::vector<int> numbered_bootstrap_sample(const std::vector<int>& numbers, int n, int size, std::int64_t tree_seed);
std::vector<std::vector<int>> bootstrap(int n, int size, const std::vector<std::int64_t>& tree_seeds, bool poisson = false);

// Checks groups such as strata: a number from 0 for each of n rows. Throws std::invalid_argument, which begins with `what`.
void check_groups(const std::vector<int>& groups, int n, const std::string& what);
inline int num_groups(const std::vector<int>& groups) { return groups.empty() ? 0 : 1 + *std::max_element(groups.begin(), groups.end()); }

// Draws the samples of the trees as the settings say:
// - sample_size rows, with replacement as bootstrap_sample() or without;
// - with strata, stratum_sizes[s] rows of each stratum s, or without these numbers its share of sample_size, rounded, but at least 1. Equal numbers for all classes
//   make balanced samples (Chen, Liaw and Breiman 2004, Using random forest to learn imbalanced data);
// - with clusters, whole clusters, all equally likely: their share of sample_size, rounded, but at least 1. So a sample has about sample_size rows;
// - with block_length, blocks of rows that follow each other: see block_sample().
class Sampler {
 public:
  // Throws std::invalid_argument if the settings do not fit the data or each other, or if there are fewer rows than are drawn without replacement
  Sampler(const TrainingData& data, const Settings& settings);
  std::vector<int> draw(std::int64_t tree_seed) const;
  const std::vector<int>& stratum_sizes() const { return group_sizes_; }  // how many rows are drawn from each stratum; empty without strata

 private:
  int n_, size_;
  bool replace_, poisson_, whole_groups_;
  int block_length_;
  bool circular_blocks_;
  bool numbered_;
  std::vector<int> row_numbers_;
  std::vector<std::vector<int>> groups_;  // the rows of each stratum or cluster; empty: neither
  std::vector<int> group_sizes_;          // how many rows to draw from each stratum
};

// For each tree, num_positive of the rows `positives`, then num_negative of the rows `negatives`, with replacement. Throws if rows are
// to be drawn from an empty list.
std::vector<std::vector<int>> stratified_bootstrap(const std::vector<int>& positives, const std::vector<int>& negatives,
                                                   int num_positive, int num_negative,
                                                   const std::vector<std::int64_t>& tree_seeds);

// The rows 0, ..., n - 1 in random order, from the seed of the model: the first ones are for validation and the rest for the test. With clusters (as in Settings),
// these are in random order and the rows of each follow each other.
std::vector<int> validation_order(int n, std::int64_t seed, const std::vector<int>& clusters = {});
// How many rows of this order to take for the first part, if `wanted` would be best but clusters must not be divided: the closest number, of two the smaller one.
// Neither part is empty unless this is wanted or there is only one cluster.
int validation_size(const std::vector<int>& order, const std::vector<int>& clusters, int wanted);

}  // namespace yarf

#endif
