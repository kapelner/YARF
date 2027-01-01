// Forests for ordered classes: a regression forest for scores of the classes, whose predictions are cut into classes
#ifndef YARF_ORDINAL_H
#define YARF_ORDINAL_H

#include "yarf_forest.h"

namespace yarf {

// The forests with the scores 1, 2, 3, ... of Janitza, Tutz and Boulesteix (2016), https://doi.org/10.1016/j.csda.2015.10.005, and Hornung (2020), Ordinal forests, https://doi.org/10.1007/s00357-018-9302-x, but
// with cuts that are chosen. Hornung also searches for the scores, which was not better than such cuts: see benchmarking/ordered_classes.
// Classes are the numbers 1, ..., K here, MISSING for none. Everything is a mean over the observations with a known class, a prediction and a weight above 0, with their weights.

// What the predicted classes are judged by
enum class OrdinalMeasure {
  // Cohen (1968), Weighted kappa, https://doi.org/10.1037/h0026256: 1 - the mean distance of the predicted from the actual class / the same if both had nothing to do with each other.
  KAPPA_QUADRATIC = 0,  // squared distances, in classes
  KAPPA_LINEAR = 1,     // distances
  MAE = 2,              // the mean distance in classes: lower is better
  ACCURACY = 3,         // the share of right classes
  YOUDEN = 4,           // the mean over the classes that there are of sensitivity + specificity - 1 (equation 2 of Hornung)
  RPS = 5               // of probabilities, see ranked_probability_scores(): lower is better. Of predicted classes this is MAE, as a class is a probability of 1
};

// How a prediction becomes a class
enum class ClassRule {
  CUTS = 0,    // the prediction of the forest is cut where the measure is best out of bag
  MIDDLE = 1,  // it is cut in the middle between the scores
  MEDIAN = 2   // the lowest class k with P(y <= k) >= 1/2. The scores matter only for the splits
};

// The numbers s(1) < ... < s(K) for the classes; MISSING for a class without observations. And K - 1 cuts: a prediction x is in class 1 + the number of cuts below x, so x = cut is in the lower class.
// -Inf and Inf are for classes that are never predicted.
struct OrdinalScores {
  std::vector<double> scores, cuts;
};
// scores: K increasing finite numbers. The cuts are in the middle between the scores of the classes that there are
OrdinalScores given_scores(const std::vector<double>& scores, const std::vector<char>& there);
std::vector<char> classes_that_are_there(const std::vector<double>& y, const std::vector<double>& weights, int num_classes);

// The responses of the forest: the score of each class. 0 for a class whose score is MISSING, as all its observations have weight 0
std::vector<double> scores_of_classes(const std::vector<double>& y, const std::vector<double>& scores);

double class_of(double prediction, const std::vector<double>& cuts);
std::vector<double> classes_of(const std::vector<double>& predictions, const std::vector<double>& cuts);

// use: for each row whether it counts; empty: all. MISSING if there are no rows, and for both kappas if all are in one class
double measure_classes(OrdinalMeasure measure, const std::vector<double>& y, const std::vector<double>& predicted, const std::vector<double>& weights, int num_classes, const std::vector<char>& use = {});

// The cuts with the best possible value of the measure for these rows, found exactly, by dynamic programming. Only classes that the rows have are predicted
std::vector<double> best_cuts(OrdinalMeasure measure, const std::vector<double>& y, const std::vector<double>& predictions, const std::vector<double>& weights, int num_classes, const std::vector<char>& use = {});

// What the trees of a regression forest say of other numbers of its observations than its responses: here of the classes. A column for each class, with the mean over the trees of its share in the leaf, as in
// ForestModel::class_probabilities(). X: nullptr for the training data, each row by the trees that do not have it
std::vector<double> probabilities_of_classes(ForestModel& model, const std::vector<double>& y, int num_classes, const double* X, int num_rows, int num_threads, const Poll& poll);
std::vector<double> median_classes(const std::vector<double>& probabilities, int num_classes);
// For each row the sum over k of (P(y <= k) - I(y <= k))^2 (Epstein 1969, A scoring system for probability forecasts of ranked categories, https://doi.org/10.1175/1520-0450(1969)008<0985:ASSFPF>2.0.CO;2,
// as in equation 4 of Janitza, Tutz and Boulesteix 2016, https://doi.org/10.1016/j.csda.2015.10.005); MISSING where anything is
std::vector<double> ranked_probability_scores(const std::vector<double>& y, const std::vector<double>& probabilities, int num_classes);
double mean_over(const std::vector<double>& values, const std::vector<double>& weights);

struct OrdinalOptions {
  int num_classes = 2;
  OrdinalMeasure measure = OrdinalMeasure::KAPPA_QUADRATIC;
  ClassRule rule = ClassRule::CUTS;
};

// For each row its fold 0, 1, ..., of observations or whole clusters; std::invalid_argument if there are fewer observations or clusters
std::vector<int> folds_of(int n, std::int64_t seed, const std::vector<int>& clusters, int num_folds);

// What a forest says out of bag
struct OrdinalPredictions {
  std::vector<double> cuts;
  std::vector<double> predictions, classes, probabilities;  // classes: with these cuts, if they matter for the rule. The cuts may know the responses
  std::vector<double> honest_classes;  // the same with cuts that were chosen without the fold of the row
};
// scores: with the cuts for MIDDLE. fold: empty: no honest classes
OrdinalPredictions ordinal_out_of_bag(ForestModel& model, const std::vector<double>& y, const OrdinalScores& scores, const OrdinalOptions& options, const std::vector<int>& fold, int num_threads, const Poll& poll);

}  // namespace yarf

#endif
