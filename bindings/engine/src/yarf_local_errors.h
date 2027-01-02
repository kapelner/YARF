// The distribution of the out-of-bag errors of observations that are similar to a new one
#ifndef YARF_LOCAL_ERRORS_H
#define YARF_LOCAL_ERRORS_H

#include "yarf_forest.h"

namespace yarf {

struct LocalErrors {
  // For each new row; NaN: no observation with an error is similar to it
  std::vector<double> quantiles;    // of the errors, a column for each of the probabilities
  std::vector<double> bias;         // minus the mean of the errors: by how much the prediction is too high
  std::vector<double> mean_square;  // of the errors
  std::vector<int> num_units;       // the observations with a weight above 0, or the clusters of these
  int num_errors = 0;               // the observations that can count: with a response, an out-of-bag prediction and a weight above 0
  int num_missing = 0;              // the others with a response and a weight, for which there is no out-of-bag prediction
};

// Lu and Hardin (2021), A unified framework for random forest prediction error estimation, https://arxiv.org/abs/1912.07435, section 4. The error of observation i is y_i - (its out-of-bag prediction). Its
// weight v_i(x) for a new row x is the number of trees in which i is out of bag and in the leaf of x, divided by the sum of these numbers over all observations (section 3). So a tree counts more
// if more observations are out of bag in the leaf, unlike in the weights of the predictions. Equation 1 is the distribution of the errors with these weights; its quantile for a probability is the smallest
// error such that the distribution there is at least the probability.
// Not in the paper: with weights of the observations, v_i(x) is multiplied by that of i; with clusters, an observation is out of bag if its whole cluster is.
//
// X: n_star x p, column-major. probabilities: above 0 and at most 1, may be empty.
// line: the errors are those of predictions that are corrected, as in oob_summary()
// Throws std::invalid_argument for a classification, for predictions with several numbers, for trees that can depend on each other (a hook prepare_tree), and if there is no error.
LocalErrors local_errors(ForestModel& model, const double* X, int n_star, const std::vector<double>& probabilities, int num_threads, const Poll& poll, bool line = false);

}  // namespace yarf

#endif
