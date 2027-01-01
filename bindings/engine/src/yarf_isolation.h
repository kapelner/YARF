// Isolation forests: outliers are observations that few random splits separate from all others (Liu, Ting and Zhou 2008, Isolation forest, https://doi.org/10.1109/ICDM.2008.17)
//
// The trees are extremely randomized ones on small samples without replacement, with one feature and one split value for each node. With a response of random numbers, any split lowers the sum of squared errors, so
// each one that is drawn is made, and the response plays no role.
// That is so without missing values only: with some, a tree would choose by the response between the sides for them and a split of missing from present ones, which is alone at once if few values are missing, so all
// such rows would look like outliers. So the trees grow on data in which missing values are drawn from the known ones, and the way of a row with a missing value goes on on both sides.
// The lengths of the ways to the leaves are ForestModel::path_lengths(): see yarf_forest.h.
#ifndef YARF_ISOLATION_H
#define YARF_ISOLATION_H

#include "yarf_forest.h"

namespace yarf {

// n random numbers in [0, 1) for a forest with this seed. They are not those that draw the samples and trees.
std::vector<double> isolation_responses(int n, std::int64_t seed);

// To fill in feature j, a column of X: for each missing value, in the order of the rows, a random row (from 0) with a known one. Empty if there is none.
std::vector<int> isolation_donors(const std::vector<char>& is_missing, int j, std::int64_t seed);

// The mean depth of n observations, from 0 at the root, in a tree that random splits have divided until each is alone: c(n) of equation 1, which is 2 H(n - 1) - 2 (n - 1) / n with the harmonic number H, and 0 for one.
// The paper has log(i) + 0.5772 for H(i), which is far off for few observations: c(2) would be 0.15, but the depth is always 1. Here H is the exact sum. For n = 1, ..., max_n; element 0 is 0.
std::vector<double> average_path_lengths(int max_n);

}  // namespace yarf

#endif
