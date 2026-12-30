// Predicts the class whose probability is the largest compared with its share of the data, so that rare classes are predicted more often
#ifndef YARF_THRESHOLD_H
#define YARF_THRESHOLD_H

#include "yarf_calibration.h"
#include "yarf_forest.h"

namespace yarf {

// How classes are predicted from the probabilities of a forest, instead of by the votes of its trees
struct ClassThreshold {
  std::vector<double> shares;                               // of the classes 1, 2, ...; empty: the trees vote
  CalibrationMethod calibration = CalibrationMethod::NONE;  // how the probabilities out of bag are corrected, as in oob_probabilities()
};

// The shares that the probabilities of a forest are compared with. A forest whose trees saw a class more often than it occurs says that it is more likely by the same factor, so the shares are those
// in the samples of the trees (O'Brien and Ishwaran 2019, A random forests quantile classifier for class imbalanced data, https://doi.org/10.1016/j.patcog.2019.01.036, section 3.4 and theorem 4):
// - of the known responses, by the weights of the observations, if the samples do not depend on the classes;
// - of the numbers drawn from each class, times its mean weight, if they are drawn from each class.
// corrected: the probabilities were calibrated, so they are those of the data, whatever the samples were.
// given: for each class a number from 0 to 1, with the sum 1, to be used instead; empty: none.
// Throws std::invalid_argument for a regression, if custom functions predict the classes, and if the samples were given or drawn from other strata, so that their effect on the classes is not known.
std::vector<double> threshold_shares(ForestModel& model, int num_classes, const std::vector<double>& given, bool corrected);

// For each row the class with the largest probability / share. For two classes, this is the rare one if its probability is at least its share, the q*-classifier (definition 6 there). For more it is an
// extension: the paper lets the classifiers of all pairs of classes vote. With the true probabilities and shares, no other rule has a lower balanced error, the mean of the error rates of the classes
// (for more classes: Menon et al. 2021, Long-tail learning via logit adjustment, https://arxiv.org/abs/2007.07314, equations 7 and 8).
// Of equal ratios, but for rounding, the class with the smallest share wins, and then the first one. A class with the share 0 is never predicted.
// probabilities: num_rows for each class, one class after the other. MISSING stays missing.
std::vector<double> classes_above_shares(const std::vector<double>& probabilities, const std::vector<double>& shares);

}  // namespace yarf

#endif
