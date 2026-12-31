// Local linear forests: a ridge regression at each new row, with the weights that a forest gives to the training observations
#ifndef YARF_LOCAL_LINEAR_H
#define YARF_LOCAL_LINEAR_H

#include "yarf_forest.h"

namespace yarf {

// Friedberg, Tibshirani, Athey and Wager (2020), Local linear forests, https://doi.org/10.1080/10618600.2020.1831930 (arXiv:1807.11408), equations 3 to 5. For the row x with the weights alpha_i of the observations
// (see yarf_weights.h; their sum is 1), the prediction is the m that minimizes
//   sum_i alpha_i (y_i - m - sum_j (x_ij - x_j) b_j)^2 + penalty * sum_j (s_j b_j)^2
// over m and b. Here s_j is the standard deviation of feature j in the training data, so that the units of the features do not matter; the paper has no s_j. As the intercept has no penalty, m is the weighted mean of
// the y_i plus the sum of b_j times (x_j - the weighted mean of the x_ij), which is how it is computed. An infinite penalty leaves the weighted mean, which is what a forest predicts.
// A value x_ij that is missing counts as the weighted mean of the others. If x_j is, the prediction is for the weighted mean.
// The splits of the forest are those that it has. The paper also proposes splits on the residuals of ridge regressions in the nodes, which are not here.

struct LocalLinearOptions {
  std::vector<int> features;  // from 0, ascending: those that the regressions may have
  // Only those of them that forward selection finds in one regression for all observations: the feature that lowers the squared error most is added, as long as this lowers n log(squared error) + log(n) times the number of
  // features (BIC). n is the number of clusters if there are any. (The paper takes the lasso, or "any other technique for automatic feature selection", section 2.4.)
  bool stepwise = false;
  double penalty = MISSING;  // MISSING: of local_penalties(), that with the lowest out-of-bag error
};
std::vector<double> local_penalties();  // from the largest, which is infinite

struct LocalLinearFit {
  std::vector<int> features;
  double penalty = MISSING;
  std::vector<double> penalties, errors;  // that were tried, and their root mean squared errors out of bag, or mean custom costs. Empty if the penalty was given
  double optimism = MISSING;              // of the mean squared error or cost of the best one, see PenaltyChoice. MISSING if the penalty was given
  // The out-of-bag predictions of the training data: the weights come from the trees for which the observation is out of bag, so neither its response nor those of its cluster are in its regression. The features for it were
  // chosen without a fifth of the data that has the observation and its cluster. NaN where no tree has the observation out of bag.
  std::vector<double> y_hat;
  std::vector<double> y_hat_mean;  // the same for an infinite penalty
};
// custom_cost: choose the penalty by the hook for the out-of-bag cost, not by the squared error. Throws std::invalid_argument for a classification, features or a penalty that cannot be, infinite values, and if
// there is no out-of-bag prediction to choose the penalty by.
LocalLinearFit fit_local_linear(ForestModel& model, const LocalLinearOptions& options, bool custom_cost, int num_threads, const Poll& poll);

struct LocalLinearPredictions {
  std::vector<double> y_hat;   // NaN where no tree predicts the row
  std::vector<double> slopes;  // b: a column for each of the features. 0 for one that has only one value among the observations with a weight
};
// X: column-major, n_star rows, all features of the forest
LocalLinearPredictions local_linear_predictions(ForestModel& model, const double* X, int n_star, const std::vector<int>& features, double penalty, int num_threads, const Poll& poll);

}  // namespace yarf

#endif
