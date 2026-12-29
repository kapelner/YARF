// Permutation tests, ROC curves and interactions
#ifndef YARF_STUDIES_H
#define YARF_STUDIES_H

#include "yarf_forest.h"
#include "yarf_importance.h"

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

// Two forests of small trees: one for the data, and one for data in which the rows of these features (or y, if there are none) are permuted once. If the features do not matter, it makes no difference which of the two
// a tree is from. So the difference of the out-of-bag errors of the two forests is compared with those after the trees were exchanged at random (Coleman, Peng and Mentch 2019, Scalable and efficient hypothesis testing with random
// forests, https://arxiv.org/abs/1904.07830, algorithm 1). The errors are squared, or for a classification those of the class probabilities (the Brier score). observed: how much larger the error of the second forest is;
// permuted: the same after each exchange. The trees of a forest share its data, so the test only holds for small samples and few trees. By default these are those of the paper: n^0.6 observations and 125 trees.
struct ExchangeOptions {
  int num_exchanges = 1000;
  int num_trees = 125;  // of each forest
  int sample_size = 0;  // 0: n^0.6
  std::int64_t seed = 0;
};
// Throws std::invalid_argument for forests that are no mean of numbers in the leaves, and as ForestModel::prepare_with_small_samples()
PermutationTest tree_exchange_test(ForestModel& model, const std::vector<int>& features, const ExchangeOptions& options, int num_threads, const Poll& poll);

// p-values for all features at once (Janitza, Celik and Boulesteix 2016, A computationally fast variable importance test for random forests for high-dimensional data, https://doi.org/10.1007/s11634-016-0276-4). The importance of
// a feature that tells nothing is as often below 0 as above, so those that are negative, the same with the other sign, and those that are 0 show how it is distributed. For this it must be measured on
// observations that no tree has seen: out of bag is not enough, as a feature that is correlated with the response by chance is so in and out of bag. So, as there, the observations are divided into halves (of whole clusters), a forest is built on
// each and judged on the other, and the mean is taken. Here the importance is ImportanceType::IMPURITY_OOB, there it is by permutation: in simulations, the p-values for noise were closer to uniform for classifications.
struct NegativeImportances {
  std::vector<double> importance;  // of each group
  std::vector<double> p_values;    // (1 + the number of values of the null distribution that are at least as large) / (1 + their number)
  int num_negative = 0;            // the fewer there are, the coarser the p-values
};
// groups: of features, as in ImportanceOptions; empty: the columns of the original data. Throws std::invalid_argument if no importance is negative, and as ForestModel::prepare_with_part().
NegativeImportances negative_importances_test(ForestModel& model, const std::vector<std::vector<int>>& groups, std::int64_t seed, int num_threads, const Poll& poll);

// Which features matter at all: Boruta (Kursa and Rudnicki 2010, Feature selection with the Boruta package, https://doi.org/10.18637/jss.v036.i11). Each round builds a forest with a shadow of each feature, a copy whose rows are permuted. A
// feature has a hit if it is more important than all shadows. If it does not matter, it has a hit in at most half of the rounds. So a feature is confirmed once it has significantly more hits than that, and
// rejected once it has significantly fewer, by binomial tests for which the p-values are multiplied by the number of features (Bonferroni). Rejected features leave the data, with their shadows. There are
// at least 5 shadows. Undecided features are tentative when the rounds are over.
struct SelectOptions {
  std::vector<std::vector<int>> groups;  // of features, which stay together; each is in one at most. Those in none are always in the forest, without a shadow. Empty: the columns of the original data
  ImportanceType type = ImportanceType::PERMUTATION;
  double alpha = 0.01;  // the level of the tests
  int max_rounds = 100;
  int num_trees = 0;  // 0: those of the model
  std::int64_t seed = 0;
};
struct Selection {
  enum Decision { TENTATIVE = 0, CONFIRMED = 1, REJECTED = 2 };
  std::vector<Decision> decisions;          // of each group
  std::vector<int> hits, rounds;            // and in how many rounds it took part
  std::vector<double> importance;           // the median over these
  std::vector<double> highest_shadow;       // of each round
};
// on_round(round from 1, the numbers of confirmed, rejected and tentative groups) is called on this thread after each. Throws what ForestModel::prepare_with_features() and importance() do.
Selection select_features(ForestModel& model, const SelectOptions& options, int num_threads, const std::function<void(int, int, int, int)>& on_round, const Poll& poll);
// The probability of at least k successes in n fair trials, or of at most k
double fair_trials_at_least(int k, int n);
inline double fair_trials_at_most(int k, int n) { return fair_trials_at_least(n - k, n); }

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

// The settings of a forest
struct TuneSettings {
  int mtry = 0, nodesize = 1;
  int sample_size = 0;  // > 0: of the bootstrap samples, which are drawn. 0: the samples of the model
  int max_leaves = -1;  // 0: no limit; -1: that of the model
};

// The values to try of each setting, and which of them is the default
struct TuneValues {
  std::vector<int> mtrys, nodesizes, sample_sizes = {0}, max_leaves = {-1};
  TuneSettings usual;
};

// All combinations of the values, mtry changing fastest, but the default first if it is among them. If there are more than max_num, only so many of them:
// the default and others at random, each with the same probability. When only some of the settings matter, random combinations find good ones with far fewer forests than a grid,
// as each has other values of those that matter (Bergstra and Bengio 2012, Random search for hyper-parameter optimization, https://jmlr.org/papers/v13/bergstra12a.html).
std::vector<TuneSettings> combinations_to_try(const TuneValues& values, int max_num, std::int64_t seed);

// Settings to compare
struct TuneOptions {
  std::vector<TuneSettings> grid;  // Of equally good ones, the first wins.
  // The first is the default: it stays until the end of the race, and wins unless the error of the best is lower by more than one standard error of the difference between
  // the two, row by row. So noise does not move the settings away from the default.
  bool first_is_default = false;
  int first_trees = 25;           // of each forest in the first round, if its samples are as large as the data; see tune() for others
  int last_trees = 200;           // the same in the last round, at most
  double tolerance = 0;           // > 0: the best forest does not get all trees, but stops at convergence
  std::int64_t seed = 0;          // divides the rows into halves, or about so, if there are clusters
};

struct TuneCandidate {
  TuneSettings settings;
  double first_error = MISSING;  // in the first round, in which all take part
  int round = 0;           // in which it was compared last, from 1; 0: never
  int num_trees = 0;       // then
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

// The share of the trees for which a row is out of bag, if their samples of this size are drawn from n rows with replacement: about exp(-size / n)
double oob_share(int n, int size);

// Finds the best settings by a race: all forests get a few trees, the worse half drops out, the others get twice as many trees, and so on. The forests have the same seeds, and
// the same samples unless their sizes differ. The model needs only be prepared, not built. Its mtry and nodesize do not matter unless they are in the grid. on_step(trees, forests) is called on this
// thread before each round. Throws if the predictions have several numbers without a custom cost, or if no row is out of bag.
//
// If the sizes of the samples differ, equally many trees would not be fair. The larger the samples, the fewer trees predict a row out of bag, and the higher the error of so small a forest: with
// samples of 2 n rows it has 14% of the trees, with n rows 37%, and with n / 2 rows 61%. So each forest gets as many trees as make all out-of-bag forests equally large, on average those of
// first_trees, ... trees with samples of n rows. This uses nothing but the number of trees, so it holds for means, votes, custom aggregations and custom costs alike. on_step gets the number for n rows. No
// forest gets more trees than the model has. If this is not enough for the largest samples, all have fewer.
Tuning tune(const ForestModel& model, const TuneOptions& options, int num_threads, const std::function<void(int, int)>& on_step, const Poll& poll);

// For a plot of the race against one of several settings: each value of the setting, in ascending order, and the median of the errors that go with it. Missing errors are left out.
struct MedianAt {
  double value = 0, median = MISSING;
};
std::vector<MedianAt> medians_by_value(const std::vector<double>& values, const std::vector<double>& errors);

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
