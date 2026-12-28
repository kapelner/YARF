// Permutation tests, ROC curves and interactions
#ifndef YARF_STUDIES_H
#define YARF_STUDIES_H

#include "yarf_forest.h"

// What needs more than one forest, or orders what is known about one
namespace yarf {

// The errors (see oob_error()) of a model and of the same model for permuted data
struct PermutationTest {
  double observed = MISSING;
  std::vector<double> permuted;
  // (1 + the number of permuted errors that are at least as good as the observed one) / (1 + their number), so it is never 0 (Phipson and Smyth
  // 2010, Permutation p-values should never be zero, https://doi.org/10.2202/1544-6115.1585). MISSING if an error is.
  double p_value = MISSING;
};

// Permutes the rows of these columns of X, all in the same way, or y if there are none, and fits again each time with the same
// samples and seeds. seed: that of the model, or another one for other permutations. on_step(i) is called on this thread after permutation i = 0, 1, ... Features are counted from 0. Throws if the predictions have several
// numbers or a refit fails, and what on_step or poll throws.
PermutationTest permutation_test(ForestModel& model, int num_classes, bool custom_cost, const std::vector<int>& features,
                                 int num_permutations, std::int64_t seed, int num_threads,
                                 const std::function<void(int)>& on_step, const Poll& poll);

// Rates of a classification into 1, the positive class, and 2: true positives among the actual ones, false negatives, false
// positives, true negatives; positive predictive value, false discovery rate, false omission rate, negative predictive value
enum class Metric { TPR, FNR, FPR, TNR, PPV, FDR, FOMR, NPV };

// confusion: actual x predicted, 2 x 2, column-major. NaN if there is nothing to divide by.
double metric(const std::vector<int>& confusion, Metric m);

// one forest: its two metrics
struct RocPoint {
  double x = MISSING, y = MISSING;
  double p_pos = MISSING;  // the proportion of the positive class in the samples of the trees
};

struct RocOptions {
  Metric x = Metric::FPR, y = Metric::TPR;
  double min_proportion = 0.02;    // the smallest p_pos of either class
  double use_proportion = 1;       // the size of the samples of the trees, as a proportion of the number of observations
  double desired_interval = 0.05;  // between the metrics of neighbors
  // Proportions that differ by less than this are not told apart. Below the default, neither are those with equally many positives in the samples.
  double tolerance = 0.001;
  bool fine_y = false;             // refine along y too
  std::int64_t seed = 0;
};

// Fits the model for different proportions of the positive class, halving the distance between two proportions as long as their
// metrics differ by more than the desired interval. The result is in ascending order of x, NaN last. The model needs only be
// prepared, not built. Throws std::invalid_argument unless the responses have the classes 1 and 2. on_step gets the points so far, after each pair, on this thread.
std::vector<RocPoint> roc_search(const ForestModel& model, const RocOptions& options, int num_threads,
                                 const std::function<void(const std::vector<RocPoint>&)>& on_step, const Poll& poll);

// Values of the settings to compare
struct TuneOptions {
  std::vector<std::pair<int, int>> grid;  // mtry and nodesize. Of equally good ones, the first wins.
  // The first is the default: it stays until the end of the race, and wins unless the error of the best is lower by more than one standard error of the difference between
  // the two, row by row. So noise does not move the settings away from the default.
  bool first_is_default = false;
  int first_trees = 25;                   // of each forest in the first round
  int last_trees = 200;                   // of each forest that is left in the last round, at most
  double tolerance = 0;                   // > 0: the best forest does not get all trees, but stops at convergence
  std::int64_t seed = 0;                  // divides the rows into halves, or about so, if there are clusters
};

struct TuneCandidate {
  int mtry = 0, nodesize = 0;
  double first_error = MISSING;  // in the first round, in which all have equally many trees
  int num_trees = 0;       // when it was compared last
  double error = MISSING;  // then. Errors are the mean squared error, the misclassification rate or the average custom cost, out of bag
};

struct Tuning {
  std::vector<TuneCandidate> candidates;  // in the order of the grid
  int best = 0;                           // its number
  double error = MISSING;                 // of the best forest, when it is complete
  // How much too low the error of the best is because it was chosen for it: the same rows chose and judged. In the last round, one half of the rows chooses and
  // the other half judges, and the other way round. This is the mean of both errors, minus the error of the best in that round. Never negative.
  double optimism = MISSING;
  std::unique_ptr<ForestModel> model;  // the best forest
};

// How much memory the forests of a round may take. If it is not enough for all, each is built again in every round. That takes longer and changes no result.
extern std::size_t max_tuning_memory;

// Finds the best settings by a race: all forests get a few trees, the worse half drops out, the others get twice as many trees, and so on. The forests have the same samples
// and seeds. The model needs only be prepared, not built. Its mtry and nodesize do not matter unless they are in the grid. on_step(trees, forests) is called on this thread before
// each round. Throws if the predictions have several numbers without a custom cost, or if no row is out of bag.
Tuning tune(const ForestModel& model, const TuneOptions& options, int num_threads, const std::function<void(int, int)>& on_step, const Poll& poll);

// The area under the curve through these points, in any order, by Simpson's rule on the linear interpolation. Tied x: the mean of y. Points with a
// missing number are left out; std::invalid_argument if fewer than two different x remain.
double simpson_auc(const std::vector<double>& x, const std::vector<double>& y);

struct Interaction {
  int first = 0, second = 0;  // features, first <= second
  int count = 0;
};

// counts: of ForestModel::interaction_counts(). The most frequent first, ties in the order (0, 0), (0, 1), ...
std::vector<Interaction> rank_interactions(const std::vector<int>& counts, int p, bool without_self);

}  // namespace yarf

#endif
