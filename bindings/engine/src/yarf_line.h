// Corrects the predictions of a regression forest, which are too close to the mean, by a straight line through those that are out of bag
#ifndef YARF_LINE_H
#define YARF_LINE_H

#include "yarf_calibration.h"
#include "yarf_forest.h"

namespace yarf {

// CalibrationMethod::LINE: the line with the least squared errors for the responses, given the out-of-bag predictions, as with corr.bias = TRUE in the R package randomForest (Liaw and Wiener 2002, Classification
// and regression by randomForest). Two things are different from there:
// - The slope is at least 0. It can only be negative by chance, or as an out-of-bag prediction is the mean of other responses and so the lower, the higher the response of its own observation is. In small data without any
//   signal, a line that falls steeply finds this, and its errors look small although it is wrong for new observations. With the slope 0, all predictions are the mean.
// - The line that an observation is judged by is fitted without it: see on_lines_without()
struct Line {
  double intercept = 0, slope = 1;
};

// Rows without a prediction or a response, or with the weight 0, do not count. weights: empty for none. Throws std::invalid_argument if no row is left.
Line fit_line(const std::vector<double>& y_hat, const std::vector<double>& y, const std::vector<double>& weights);

// Predictions that can be compared with y: each is on the line that was fitted without its row, or without all rows of its cluster, exactly as if that line had been fitted again. MISSING where the prediction is, or if
// no other row is left. What remains is that the out-of-bag predictions of the other rows come from trees that know the response of this one.
// clusters: 0, 1, ... for each row, or empty. gap: so many rows before and after each one are left out of its line too, as by Settings::oob_gap
std::vector<double> on_lines_without(const std::vector<double>& y_hat, const std::vector<double>& y, const std::vector<double>& weights, const std::vector<int>& clusters, int gap = 0);

// the out-of-bag predictions of a model, by on_lines_without(). y_hat: those of its forest. Throws if a prediction has several numbers, or for a classification
std::vector<double> on_lines_without(const ForestModel& model, const std::vector<double>& y_hat, int num_outputs);

// Puts predictions on the line, if the correction is one. Missing ones stay missing. differences: these are differences of predictions, so only the slope counts.
void put_on_line(const Calibration& calibration, std::vector<double>& y_hat, bool differences = false);

}  // namespace yarf

#endif
