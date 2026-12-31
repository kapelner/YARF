// Conformal intervals and sets of classes: the jackknife+-after-bootstrap, from the trees that do not have an observation
#ifndef YARF_CONFORMAL_H
#define YARF_CONFORMAL_H

#include "yarf_forest.h"

namespace yarf {

// Kim, Xu and Barber (2020, Predictive inference is free with the jackknife+-after-bootstrap, https://arxiv.org/abs/2002.09025), algorithm 2. With n observations, level = 1 - alpha and m_(-i) the prediction of
// the trees without observation i, whose error is R_i = |y_i - m_(-i)(x_i)|, the interval at x goes from the rank floor(alpha (n + 1)) of the m_(-i)(x) - R_i to the rank ceil((1 - alpha) (n + 1)) of the
// m_(-i)(x) + R_i, both counted from the smallest. A rank that does not exist gives an infinite limit: n is too small for the level.
//
// Theorem 1: a new y is in it with a probability of at least 1 - 2 alpha, over the training data and the new observation, if the number of trees is drawn from a binomial distribution. For a fixed number,
// theorem S1 has nearly the same for predictions that are means of many bounded trees, as those of a forest are.
//
// An observation that is in the samples of all trees has no m_(-i). The paper allows any fixed value in its place. Here both sides of each comparison count as equal, so that i gives the limits -Inf and Inf: the
// theorem holds as before, and nothing is made up.
//
// Clusters: the trees without the whole cluster, and all clusters weigh the same, each observation 1 / (the size of its cluster). This is the hierarchical jackknife+ (Lee, Barber and Willett, Distribution-free
// inference with hierarchical data, https://arxiv.org/abs/2306.06342, equation 20) for an observation of a new cluster. If each observation is a cluster, it is the same as without.
//
// Weights of the observations count in the trees only.
struct ConformalIntervals {
  std::vector<double> lower, upper;  // of each row
  int num_units = 0;                 // observations, or clusters
  int num_never_out = 0;             // those that no tree is without, or that have no prediction from the trees without them
  bool too_few = false;              // are there too few units for the level, so that all limits are infinite?
};

// Sets of classes from the same comparisons (section 4 of Kim et al., end; Gupta, Kuchibhotla and Ramdas 2022, Nested conformal prediction and quantile out-of-bag ensemble methods,
// https://doi.org/10.1016/j.patcog.2021.108496, theorem 2): class k is in the set at x unless s_(-i)(x, k) > s_(-i)(x_i, y_i) for at least (1 - alpha) (n + 1) observations i.
//
// The score s(x, k) is the total probability of the classes that are more probable than k at x. This is the score of adaptive prediction sets (Romano, Sesia and Candes 2020, Classification with valid and adaptive
// coverage, https://arxiv.org/abs/2006.02544), sum of the probabilities before k + u times that of k, with u = 0 instead of a random number. So nothing is random. With u = 1, the last class would always have
// the score 1, and a problem with two classes could have no sets but those of one kind for all x. The price is a coverage above the level if the most probable class alone reaches it.
// Classes with the same probability have the same score. A set without any class, which is possible but hardly occurs, gets the class that the fewest observations are against.
struct ConformalSets {
  std::vector<char> in_set;  // rows x classes, column-major
  int num_units = 0, num_never_out = 0;
  bool too_few = false;  // then all classes are in all sets
};

// X: n_star x p, column-major. level: at least 0.5 and below 1. Both throw std::invalid_argument for forests for which m_(-i) is not free of observation i, or which have no trees without some observations.
// A custom aggregation is asked for m_(-i)(x) for each i and each row, which takes long.
ConformalIntervals conformal_intervals(ForestModel& model, const double* X, int n_star, double level, int num_threads, const Poll& poll);
ConformalSets conformal_sets(ForestModel& model, const double* X, int n_star, int num_classes, double level, int num_threads, const Poll& poll);

// For each class, the total probability of those that are more probable by more than PROBABILITY_TIE, which is only there for rounding
constexpr double PROBABILITY_TIE = 1e-10;
void more_probable(const double* probabilities, int num_classes, double* scores);

}  // namespace yarf

#endif
