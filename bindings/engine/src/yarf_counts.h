// Counts with many zeros: a forest for zero or not and one for the counts above zero, whose distribution is a Poisson distribution without its zeros. Exposures, and how good predictions of counts are
#ifndef YARF_COUNTS_H
#define YARF_COUNTS_H

#include "yarf_forest.h"

namespace yarf {

// The model is that of Mathlouthi, Larocque and Fredette (2019), Random forests for homogeneous and non-homogeneous Poisson processes with excess zeros, https://doi.org/10.1177/0962280219888741. The
// equations are those of the working paper https://www.gerad.ca/papers/G-2015-77.pdf. P(Y = 0) = theta(x), and given Y > 0, Y is a Poisson number with the mean lambda(x) that is not zero (their equation 1).
// With an exposure e, such as the time that somebody was observed, its mean is e lambda(x). This is an extension: the paper has none.

// The mean of a Poisson number with the mean z, given that it is not zero: z / (1 - exp(-z)), and 1 for z = 0 (their equation 12)
double truncated_poisson_mean(double z);
// The z with this mean: its inverse. 0 for a mean of 1 or less. MISSING stays missing
double truncated_poisson_rate(double mean);

// Some counts above zero with their weights, and their exposures; empty: all 1
struct WeightedCounts {
  std::vector<double> weights, counts, exposures;
};
// The lambda with the largest likelihood: the sum of weight * (count - truncated_poisson_mean(exposure * lambda)) is 0. MISSING if there is no weight
double truncated_poisson_rate(const WeightedCounts& counts);

// The observations of the forest for the counts above zero. The exposures and what comes with them are only needed if there are exposures; the forest was then fitted to count / exposure.
struct PositiveCounts {
  std::vector<double> counts, exposures;
  std::vector<double> weights;  // of the observations, without the exposures; empty: all count the same
};

// Lambda for each row of X (n_star x p, column-major).
//
// Without exposures, the forest predicts the mean count above zero, and lambda is the one with this mean. With exposures there is no such mean. So lambda is that with the largest likelihood of all
// observations, each with its weight for the row: the mean over the trees of its share of the leaf (as in ForestModel::quantiles()). Without exposures this would give the same. The paper takes the mean of the
// lambdas of the trees instead, which is lower, as lambda is a concave function of the mean count: a leaf in which all counts are 1 has the lambda 0. The two are compared in benchmarking/counts.
//
// without: for each row a row of the forest, whose trees must not have it, nor its cluster; -1: all trees. Empty: all trees for all rows. MISSING if there is no tree.
// means: if not nullptr, the mean count above zero for these exposures (empty: 1), which is the prediction of the forest itself if it has no exposures
// Throws std::invalid_argument if the forest predicts several numbers.
std::vector<double> rates_above_zero(ForestModel& model, const PositiveCounts& data, const double* X, int n_star, const std::vector<int>& without, const std::vector<double>& exposures, std::vector<double>* means,
                                     int num_threads, const Poll& poll);

// `without` for the training data, so that each row only gets trees that know neither it nor its cluster. positives: the rows whose count is above zero, which are the rows of the forest. clusters: from 0, or empty
std::vector<int> positives_to_leave_out(int n, const std::vector<int>& positives, const std::vector<int>& clusters);

// What a model says about each row
struct CountPredictions {
  std::vector<double> means;   // of the count
  std::vector<double> rates;   // lambda
  std::vector<double> zero;    // the probability of zero
  std::vector<double> excess;  // of a zero that is not from the Poisson distribution, max(0, (zero - exp(-e lambda)) / (1 - exp(-e lambda))) (their section 4). Empty for a Poisson distribution
};
// zero: the probabilities of the first forest. rates, means_above: from rates_above_zero(). exposures: empty: 1
CountPredictions zero_altered_predictions(const std::vector<double>& zero, const std::vector<double>& rates, const std::vector<double>& means_above, const std::vector<double>& exposures);
// of a single forest for count / exposure
CountPredictions poisson_predictions(const std::vector<double>& rates, const std::vector<double>& exposures);

// How good they are. Rows without a prediction are left out. With weights, all are weighted.
struct CountErrors {
  int num_missing = 0;
  // the mean Poisson deviance 2 (y log(y / mean) - (y - mean)) (McCullagh and Nelder 1989), and that of the best constant rate, the sum of the counts / the sum of the exposures
  double deviance = MISSING, null_deviance = MISSING;
  // the mean of -log(the probability of the count), which judges the whole distribution and not only its mean
  double log_score = MISSING;
  // The rows whose count the model says cannot be. Both would be infinite. Their probability counts as LOWEST_PROBABILITY instead (see yarf_oob.h).
  int num_impossible = 0;
};
// truncated: from zero_altered_predictions(); false: from poisson_predictions(). exposures, weights: may be empty
CountErrors count_errors(const std::vector<double>& y, const std::vector<double>& exposures, const CountPredictions& predictions, bool truncated, const std::vector<double>& weights);

// log(y!) for a whole number
double log_factorial(double y);

}  // namespace yarf

#endif
