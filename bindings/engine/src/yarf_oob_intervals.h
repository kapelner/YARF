// Prediction intervals from the out-of-bag errors of a regression
#ifndef YARF_OOB_INTERVALS_H
#define YARF_OOB_INTERVALS_H

#include "yarf_calibration.h"
#include "yarf_forest.h"

namespace yarf {

// The quantiles of the out-of-bag errors at (1 - level) / 2 and (1 + level) / 2
struct OobErrorQuantiles {
  double lower = MISSING, upper = MISSING;
  int num_errors = 0;   // the observations that count: with a response, an out-of-bag prediction and a weight above 0
  int num_units = 0;    // the clusters of these, or num_errors without clusters
  int num_missing = 0;  // the others with a response and a weight, for which there is no out-of-bag prediction
};

// Zhang, Zimmerman, Nettleton and Nordman (2019), Random forest prediction intervals, https://doi.org/10.1080/00031305.2019.1585288, section 2.3: D_i = y_i - (the out-of-bag prediction of i), with its sign.
// D_[n, g] is the quantile of their empirical distribution: the smallest D_i such that at least the share g of all errors is not larger. So it is always one of the errors.
// With weights of the observations, the share is one of the total weight: an observation with weight 2 counts like two with the same error.
//
// Throws std::invalid_argument if level is not between 0 and 1, for a classification, for predictions with several numbers, for trees that can depend on each other (a hook prepare_tree), and if there is no error.
// line: as in oob_summary()
OobErrorQuantiles oob_error_quantiles(ForestModel& model, double level, int num_threads, const Poll& poll, bool line = false);

// The same for other models with out-of-bag predictions y_hat of the responses y. NaN: there is none. weights, clusters: for each observation, or empty.
// Throws std::invalid_argument for a wrong level and if there is no error
OobErrorQuantiles quantiles_of_errors(const std::vector<double>& y, const std::vector<double>& y_hat, const std::vector<double>& weights, const std::vector<int>& clusters, double level);

// The smallest value such that at least the share `probability` (above 0) of the total weight belongs to values that are not larger. values: sorted, not empty
double weighted_quantile(const std::vector<std::pair<double, double>>& values_and_weights, double probability);

// The out-of-bag predictions, for errors that are made from them; NaN: there is none. what: the name of these errors, for the messages.
// Throws std::invalid_argument for a classification, for predictions with several numbers and for a hook prepare_tree. line: as in oob_summary()
std::vector<double> predictions_for_errors(ForestModel& model, const std::string& what, int num_threads, const Poll& poll, bool line = false);

struct OobIntervals {
  std::vector<double> values;  // rows x 3, column-major: the prediction of the whole forest, and this plus the lower and the upper quantile (their equation 2). NaN: no prediction
  OobErrorQuantiles errors;
};
// X: n_star x p, column-major. calibration: NONE or a LINE, on which the predictions and those out of bag are put
OobIntervals oob_intervals(ForestModel& model, const double* X, int n_star, double level, int num_threads, const Poll& poll, const Calibration& calibration = Calibration());

}  // namespace yarf

#endif
