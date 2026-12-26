// Summaries of the out-of-bag predictions of a forest
#ifndef YARF_OOB_H
#define YARF_OOB_H

#include "yarf_forest.h"

namespace yarf {

// How good the out-of-bag predictions are. With weights of the observations, the errors are weighted, except those of single classes and
// custom costs. What does not belong to the kind of model is empty or MISSING.
struct OobSummary {
  int num_missing = 0;        // rows without an out-of-bag prediction; everything below leaves them out, except as said at pseudo_rsq
  int num_outputs = 1;        // how many numbers a prediction has. If there are several, only a custom cost is summarized.
  std::vector<double> y_hat;  // of the rows asked for, a column for each number; NaN: missing

  // a regression
  std::vector<double> residuals;
  // The sums of the absolute and of the squared errors, 1 - l2 / (the total sum of squares), and the roots or means of both sums. The total sum of squares
  // is over all rows, also those without a prediction, so with few trees pseudo_rsq is too high.
  double l1 = MISSING, l2 = MISSING, pseudo_rsq = MISSING, rmse = MISSING, mae = MISSING;

  // a custom cost
  std::vector<double> costs;  // 0 where the prediction is missing
  double total_cost = MISSING, average_cost = MISSING, median_cost = MISSING;

  // a classification
  int num_classes = 0;
  std::vector<int> confusion;                    // actual x predicted, column-major
  std::vector<double> model_errors, use_errors;  // of each actual and of each predicted class; NaN: no observations
  // Predictions that are no class are in neither the matrix nor, without weights, the errors
  double misclassification = MISSING;
};

// num_classes: 0 for a regression. rows: only these (from 0), or nullptr for all; std::out_of_range if one does not exist. custom_cost: summarize the
// custom function for the cost, which the model must have
OobSummary oob_summary(ForestModel& model, int num_classes, const std::vector<int>* rows, bool custom_cost, int num_threads,
                       const Poll& poll);

// The number that stands for the whole summary: the average custom cost, the pseudo R^2 or the misclassification rate. Throws if the
// predictions have several numbers.
double oob_error(const OobSummary& s);
bool larger_error_is_better(const OobSummary& s);  // only for the pseudo R^2

}  // namespace yarf

#endif
