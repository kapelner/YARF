// The errors of predictions that a model of several forests makes: they belong to no single forest, so yarf_oob.h does not know them
#ifndef YARF_ERRORS_H
#define YARF_ERRORS_H

#include "yarf_forest.h"

namespace yarf {

// Of a regression. Only rows with a response and a prediction count, also in the mean of the responses for the R^2. With weights of the observations, all sums are weighted.
struct ErrorSummary {
  int num_errors = 0;   // the rows that count
  int num_missing = 0;  // rows with a response but without a prediction
  std::vector<double> residuals;                    // of all rows, y - y_hat; NaN if one of them is missing
  double rmse = MISSING, mae = MISSING;             // the root of the mean of the squared errors, and the mean of the absolute ones
  double pseudo_rsq = MISSING;                      // 1 - the sum of the squared errors / that of the responses around their mean
};
// weights: empty or one for each row. Throws std::invalid_argument if the lengths differ.
ErrorSummary summarize_errors(const std::vector<double>& y, const std::vector<double>& y_hat, const std::vector<double>& weights);

}  // namespace yarf

#endif
