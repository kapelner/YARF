// Corrects the probabilities of classes that are too close to 0 and 1, or too far from them, with those that are out of bag
#ifndef YARF_CALIBRATION_H
#define YARF_CALIBRATION_H

#include "yarf_forest.h"
#include "yarf_plots.h"

namespace yarf {

enum class CalibrationMethod {
  NONE = 0,
  // 1 / (1 + exp(-(intercept + slope p))), as Platt (1999, Probabilistic outputs for support vector machines), whose goals (N1 + 1) / (N1 + 2) and 1 / (N0 + 2) instead of 1 and 0 keep the curve from
  // becoming a step if the classes can be told apart. N1 and N0 are the numbers of both kinds, or their weights if the mean weight is 1.
  LOGISTIC = 1,
  // The curve that never falls with the least squared errors (Zadrozny and Elkan 2002, Transforming classifier scores into accurate multiclass probability estimates, https://doi.org/10.1145/775047.775151),
  // straight between its points
  ISOTONIC = 2,
  // For the predictions of a regression, not for probabilities: see yarf_line.h. There is one curve, with the intercept and the slope.
  LINE = 3
};

// From a probability of the forest to the corrected one
struct CalibrationCurve {
  // of LOGISTIC: the intercept and the slope. Of ISOTONIC: the points from left to right, first where they are and then their heights
  std::vector<double> numbers;
};

// For two classes there is one curve, for the second class. For more there is one for each class against all others, and what they give is divided by its sum. This is what scikit-learn does.
struct Calibration {
  CalibrationMethod method = CalibrationMethod::NONE;
  std::vector<CalibrationCurve> curves;
};

// probabilities: num_rows for each class, one class after the other. Rows with a missing probability or response, or with the weight 0, do not count. y: classes 1, 2, ... weights: empty for none.
// Throws std::invalid_argument if no row is left, and for LINE
Calibration fit_calibration(CalibrationMethod method, const std::vector<double>& probabilities, int num_classes, const std::vector<double>& y, const std::vector<double>& weights);
// Corrects them. Missing ones stay missing.
void calibrate(const Calibration& calibration, std::vector<double>& probabilities, int num_classes);
// throws std::invalid_argument if this is no calibration for so many classes. num_classes: 0 for a regression, which can only have a LINE
void check_calibration(const Calibration& calibration, int num_classes);

// Corrected probabilities that can be compared with y: each row gets those of curves that were fitted without its tenth of the data. Otherwise the curves would have been fitted to what they are judged by.
std::vector<double> cross_calibrated(CalibrationMethod method, const std::vector<double>& probabilities, int num_classes, const std::vector<double>& y, const std::vector<double>& weights,
                                     const std::vector<int>& clusters, std::int64_t seed);
// For each row which tenth it is in, at random from the seed. The rows of a cluster are in the same one. clusters: 0, 1, ... for each row, or empty
std::vector<int> calibration_folds(int n, const std::vector<int>& clusters, std::int64_t seed);

// How often a class occurs where the forest says so, before and after the correction: points that should lie on the diagonal. Each point has about the same number of rows, whose probabilities are next to each other.
struct CalibrationPlot {
  std::vector<std::string> classes;  // a panel for each; of two classes only the second one
  std::vector<int> panel, after;     // of each point. after: 0 before the correction, 1 after it
  std::vector<double> x, y;          // the mean probability, and the share of the class
  std::vector<int> count;
  Labels labels;
};
// before and after: as `probabilities` above. after may be empty. num_points: for each curve, but no more than there are different probabilities
CalibrationPlot calibration_plot(const std::vector<double>& before, const std::vector<double>& after, const std::vector<std::string>& classes, const std::vector<double>& y,
                                 const std::vector<double>& weights, int num_points);

}  // namespace yarf

#endif
