// How alike observations are to a forest, and what follows from it: outliers and maps
#ifndef YARF_PROXIMITY_H
#define YARF_PROXIMITY_H

#include "yarf_forest.h"

// Only completed trees count. All results are the same for any number of threads.
namespace yarf {

enum class Proximity {
  // the share of the trees where both are in the same leaf (Breiman 2001, Random forests, https://doi.org/10.1023/A:1010933404324)
  LEAF,
  // the same, but only among the trees for which both are out of bag
  OOB,
  // RF-GAP (Rhodes, Cutler and Moon 2023, Geometry- and accuracy-preserving random forest proximities, https://doi.org/10.1109/TPAMI.2023.3263774): among the trees for
  // which i is out of bag, the mean of the share that j has of the sample in the leaf of i. So the sum over j of proximity times response is the
  // out-of-bag prediction for i of a regression. Not symmetric, and 0 for i = j. The weights of the observations count, as they do in the leaves.
  GAP
};

// n1 x n2, column-major, into `out`. X1 and X2: n x p, column-major, or nullptr for the training data, of which rows1 (from 0) chooses some; empty: all.
// Only training data are ever in a sample, so others count as out of bag. NaN if there is no tree for a pair. std::invalid_argument for GAP with an X2.
void proximities(ForestModel& model, Proximity type, const double* X1, int n1, const std::vector<int>& rows1, const double* X2, int n2, double* out,
                 int num_threads, const Poll& poll);

// For each row of the training data how far it is from the others of its class, or from all in a regression: n divided by the sum of the squared proximities (LEAF
// or OOB), minus the median of the class and divided by its median absolute deviation (times 1.4826). From the manual of Breiman's program. The proximities are never all in
// memory. NaN if the class is missing.
std::vector<double> outlier_scores(ForestModel& model, Proximity type, int num_threads, const Poll& poll);

// Places in num_dimensions dimensions whose squared distances are as close as possible to 1 - proximity (LEAF): classical multidimensional scaling
// (Torgerson 1952, https://doi.org/10.1007/BF02288916). The largest coordinate of each dimension, by size, is positive.
struct ProximityMap {
  std::vector<double> points;       // n x num_dimensions, column-major
  std::vector<double> eigenvalues;  // of each dimension, from the largest
  double total = 0;                 // the sum of all eigenvalues, none of which is negative
};
// Works with the leaves of the observations, not with the n x n proximities, so its memory grows only with n times the number of trees. seed: of the start of the
// iterations, on which the result depends only beyond its sixth digit or so
ProximityMap proximity_map(ForestModel& model, int num_dimensions, std::int64_t seed, int num_threads, const Poll& poll);

}  // namespace yarf

#endif
