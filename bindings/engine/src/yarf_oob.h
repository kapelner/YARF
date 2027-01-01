// Summaries of the out-of-bag predictions of a forest
#ifndef YARF_OOB_H
#define YARF_OOB_H

#include "yarf_calibration.h"
#include "yarf_forest.h"
#include "yarf_threshold.h"

namespace yarf {

// How good the out-of-bag predictions are. With weights of the observations, the errors are weighted, except those of single classes and
// custom costs. What does not belong to the kind of model is empty or MISSING.
struct OobSummary {
  int num_missing = 0;        // rows without an out-of-bag prediction; everything below leaves them out, and the errors also rows without a response
  int num_outputs = 1;        // how many numbers a prediction has. If there are several, only a custom cost is summarized.
  std::vector<double> y_hat;  // of the rows asked for, a column for each number; NaN: missing

  // a regression
  std::vector<double> residuals;
  // The sums of the absolute and of the squared errors, 1 - l2 / (the total sum of squares of the same rows), and the roots or means of both sums
  double l1 = MISSING, l2 = MISSING, pseudo_rsq = MISSING, rmse = MISSING, mae = MISSING;

  // a custom cost
  std::vector<double> costs;  // 0 where the prediction is missing
  double total_cost = MISSING, average_cost = MISSING, median_cost = MISSING;

  // a classification
  int num_classes = 0;
  std::vector<int> confusion;                    // actual x predicted, column-major
  std::vector<double> model_errors, use_errors;  // of each actual and of each predicted class; NaN: no observations
  // of all rows with a prediction. One that is no class, as an aggregation may return, is an error, but is not in the matrix.
  double misclassification = MISSING;
};

// num_classes: 0 for a regression. rows: only these (from 0), or nullptr for all; std::out_of_range if one does not exist. custom_cost: summarize the
// custom function for the cost, which the model must have. threshold: if it has shares, the classes come from the probabilities by it, not from the votes of the trees.
// line: the predictions are corrected by CalibrationMethod::LINE, each by a line that was fitted without the row or its cluster
OobSummary oob_summary(ForestModel& model, int num_classes, const std::vector<int>* rows, bool custom_cost, int num_threads,
                       const Poll& poll, const ClassThreshold& threshold = ClassThreshold(), bool line = false);

// The class probabilities of the rows and how good they are. A row that no tree predicts out of bag, or without a response, is left out of the scores.
// With weights of the observations, the means are weighted.
struct ProbabilitySummary {
  std::vector<double> probabilities;  // of the rows asked for, a column for each class; NaN: missing
  int num_missing = 0;                // rows without a prediction
  // The mean of -log(p), where p is the probability of the actual class (Good 1952, Rational decisions, https://doi.org/10.1111/j.2517-6161.1952.tb00104.x). It is
  // infinite if one p is 0, which a forest often says of a rare case. So a p below LOWEST_PROBABILITY counts as that.
  double log_score = MISSING;
  int num_impossible = 0;  // the rows whose class had the probability 0
  // The mean over the rows of the sum over the classes of the squared difference between the probability and 1 for the actual class or 0 for the others, so
  // between 0 and 2 (Brier 1950, Verification of forecasts expressed in terms of probability, https://doi.org/10.1175/1520-0493(1950)078<0001:VOFEIT>2.0.CO;2)
  double brier_score = MISSING;
};
constexpr double LOWEST_PROBABILITY = 0x1p-52;  // 2.2e-16, as in scikit-learn's log_loss(): it counts as 36.04

// rows: as for oob_summary(). method: how the probabilities are corrected, if they are: with curves that were fitted without the row, by cross_calibrated() with this seed
ProbabilitySummary oob_probabilities(ForestModel& model, int num_classes, const std::vector<int>* rows, int num_threads, const Poll& poll,
                                     CalibrationMethod method = CalibrationMethod::NONE, std::int64_t seed = 0);

// The number that stands for the whole summary: the average custom cost, the pseudo R^2 or the misclassification rate. Throws if the
// predictions have several numbers.
double oob_error(const OobSummary& s);
bool larger_error_is_better(const OobSummary& s);  // only for the pseudo R^2

}  // namespace yarf

#endif
