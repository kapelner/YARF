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
// for nodesize from 1 to 80, but at most a fifth of the n observations.
std::vector<int> mtrys_to_try(int p, bool is_a_regression);
std::vector<int> nodesizes_to_try(int n, bool is_a_regression);
// The sizes of the bootstrap samples as parts of n: 1 and from 0.2 to 2, but larger than 1 only if num_trees trees are enough to compare the forests, see tune() in yarf_studies.h
std::vector<double> sample_fractions_to_try(int num_trees);
// 0 for no limit, and 8, 16, 32, ... up to a fifth of the n observations
std::vector<int> max_leaves_to_try(int n);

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
std::vector<std::vector<int>> bootstrap(int n, int size, const std::vector<std::int64_t>& tree_seeds, bool poisson = false);

// For each tree, num_positive of the rows `positives`, then num_negative of the rows `negatives`, with replacement. Throws if rows are
// to be drawn from an empty list.
std::vector<std::vector<int>> stratified_bootstrap(const std::vector<int>& positives, const std::vector<int>& negatives,
                                                   int num_positive, int num_negative,
                                                   const std::vector<std::int64_t>& tree_seeds);

// The rows 0, ..., n - 1 in random order, from the seed of the model: the first ones are for validation and the rest for the test
std::vector<int> validation_order(int n, std::int64_t seed);

}  // namespace yarf

#endif
