// Standard errors of predictions: how much the prediction of the forest would differ with other training data
#ifndef YARF_STANDARD_ERRORS_H
#define YARF_STANDARD_ERRORS_H

#include "yarf_forest.h"

namespace yarf {

// With n units (observations, or clusters), B trees, N_bi the number of times that unit i is in the sample of tree b, S_b the sum of these, t_b the prediction of tree b, t their mean and
// v = (1 / B) sum_b (t_b - t)^2. Each estimates the variance of t over training sets. The bias of the forest is not in it, nor the noise of a new response.
enum class StandardErrorMethod {
  // Infinitesimal jackknife (Efron 2014, Estimation and accuracy after model selection, https://doi.org/10.1080/01621459.2013.823775; Wager, Hastie and Efron 2014, Confidence intervals for random forests,
  // https://arxiv.org/abs/1311.4555):
  //   V = sum_i C_i^2 - (sum_i var_i) v / B, with C_i = (1 / B) sum_b M_bi (t_b - t), M_bi = f_b (N_bi - S_b / n) and var_i the variance of M_bi over the trees.
  // The second term is what the noise of B trees adds to the first one on average. Subtracting S_b / n changes nothing if all samples have the same size. If their sizes are random, as in a Poisson bootstrap, it
  // takes out how the prediction depends on them, which says nothing about the units.
  // With replacement f_b = 1, whatever the size of the samples: C_i is the derivative of the expected prediction in the probability that unit i is drawn.
  // Without, f_b = 1 / (1 - S_b / n): a sample then varies less than one from new data, whose units are not used up. For equal sizes this is the factor (n / (n - S))^2 for V. That of Wager and Athey (2018,
  // https://doi.org/10.1080/01621459.2017.1319839), n (n - 1) / (n - S)^2, is smaller by the share 1 / n.
  INFINITESIMAL_JACKKNIFE = 0,
  // Jackknife after bootstrap (Efron 1992, Jackknife-after-bootstrap standard errors and influence functions, https://doi.org/10.1111/j.2517-6161.1992.tb01866.x), with the correction of Wager et al.:
  //   V = (m - 1) / m sum_i (t_(-i) - t)^2 - c m v / B, but at least 0, with t_(-i) the mean of the trees without unit i, over the m units that some tree is without.
  // c = 1 / (share of the trees without a unit) - 1: the mean of a part of the trees differs from that of all by this times v / B. This is exp(S / n) - 1 with replacement, the e - 1 of the paper for S = n, and
  // S / (n - S) without. No factor is needed without replacement. For regressions only.
  JACKKNIFE_AFTER_BOOTSTRAP = 1
};

struct StandardErrorOptions {
  StandardErrorMethod method = StandardErrorMethod::INFINITESIMAL_JACKKNIFE;
  // Only for the infinitesimal jackknife. The variances of all rows are taken as true ones, which are not negative, with normal noise, and replaced by the posterior means of these: see calibrate_variances(). So
  // the standard error of a row depends on the other rows. Rows where all trees agree have no noise: they stay 0 and do not count.
  bool calibrate = false;
};

enum class CalibrationResult { NOT_ASKED = 0, DONE = 1, TOO_FEW_ROWS = 2, FAILED = 3 };
constexpr int MOST_ROWS_WITHOUT_CALIBRATION = 20;  // with so many rows (whose trees do not all agree) or fewer, their variances say too little about each other

struct StandardErrors {
  int num_outputs = 1;         // 1, or the classes
  std::vector<double> values;  // rows x outputs, column-major. NaN where the variance is negative or not every tree predicts the row
  int num_units = 0, num_trees = 0;
  int num_negative = 0;    // rows with a negative variance, of any class. It is NaN for the infinitesimal jackknife and 0 for the other one
  int num_incomplete = 0;  // rows that a tree does not predict, as it knows no response in their leaf
  CalibrationResult calibration = CalibrationResult::NOT_ASKED;
};

// X: n_star x p, column-major. num_classes: 0 for the predictions of a regression, otherwise the classes, for the probabilities of ForestModel::class_probabilities(). Throws std::invalid_argument for forests that
// the theory does not cover: whose prediction is not a mean of the trees, whose trees depend on each other, or whose samples are not drawn in one of the ways above.
StandardErrors standard_errors(ForestModel& model, const double* X, int n_star, int num_classes, const StandardErrorOptions& options, int num_threads, const Poll& poll);

// What the forest hands over to the computation, which knows nothing of forests otherwise
struct Resampling {
  int num_units = 0, num_trees = 0;
  bool replace = true;
  // the units (from 0) in the sample of tree b, each as often as it is there. Called by one thread
  std::function<void(int b, std::vector<int>& units)> units_of;
};
// The predictions of the trees for the rows begin, ..., end - 1: (end - begin) x trees x outputs, column-major
typedef std::function<void(int begin, int end, std::vector<double>& predictions)> TreePredictions;
// Those of these completed trees of a forest, in this order, for the n_star rows of X (column-major): of a regression with one number for each row, or with num_classes > 0 the shares of the classes in the leaf, NaN
// if none of its responses is known. To be called on one thread, as long as the arguments exist.
TreePredictions tree_predictions(ForestModel& model, const std::vector<int>& trees, const double* X, int n_star, int num_classes, int num_threads, const Poll& poll);
// seed: for the random half of the trees
StandardErrors standard_errors(const Resampling& resampling, const TreePredictions& predictions, int num_rows, int num_outputs, const StandardErrorOptions& options, std::int64_t seed, int num_threads,
                               const Poll& poll);

// The same for any other statistic of a forest for a regression that is a mean over its trees, such as the effects of a causal forest. predictions(trees): that of these trees, which are all completed ones
StandardErrors standard_errors_of(ForestModel& model, int n_star, int num_outputs, const StandardErrorOptions& options, int num_threads, const Poll& poll,
                                  const std::function<TreePredictions(const std::vector<int>& trees)>& predictions);

// The random half of the trees that the calibration compares with all of them: for each tree, is it in it? num_trees / 2 of them, rounded down
std::vector<char> half_of_trees(int num_trees, std::int64_t seed);

// The noise (as a variance) that a finite number of trees leaves in estimated variances, whose number of rows is that of `variances`, all known. of_half: the same estimates from the share `half` of the trees.
// quadratic: the mean of 2 (sum_i var_i v / B)^2 / n over the rows.
//
// An estimate is sum_i (c_i + e_i)^2 with noise e_i of variance u = var_i v / B, so its own noise has a part 2 sum c_i e_i with the variance a, unknown and of the order 1 / B, and a part sum (e_i^2 - u) with the
// variance q = 2 n u^2, of the order 1 / B^2, which is `quadratic`. e_i is the mean of the noise of the share h of the trees, with variance u / h, and that of the others, with u / (1 - h), so the difference
// between the estimates of that share and of all trees has the variance a (1 - h) / h + q (1 / h^2 - 1). For a half: a + 3 q. Its mean square over the rows gives a, which is not negative, and the noise is a + q.
double monte_carlo_noise(const std::vector<double>& variances, const std::vector<double>& of_half, double half, double quadratic);

// Replaces each of the variances, true ones plus normal noise with the variance `noise`, by the posterior mean of the true one. Their distribution has the density exp(polynomial of degree 5) between 0 and the
// largest estimate, and is itself estimated from all of them (Efron 2016, Empirical Bayes deconvolution estimates, https://doi.org/10.1093/biomet/asv068), by the largest likelihood with a small penalty for the
// coefficients, 1/2 of the sum of their squares. False, and nothing changes, if there is no positive estimate, no noise or no solution.
bool calibrate_variances(std::vector<double>& variances, double noise);

}  // namespace yarf

#endif
