// How much the features matter to a forest: one entry function and one kind of result for all types of importance
#ifndef YARF_IMPORTANCE_H
#define YARF_IMPORTANCE_H

#include "yarf_forest.h"

namespace yarf {

// A new type needs a name in importance_types(), a function that fills in Importance::groups, loss and unit, and its case in importance(). Interfaces to other languages and
// the plot take the names and the result as they are.
enum class ImportanceType {
  // How much the out-of-bag loss of the forest rises when the features of a group are permuted (Breiman 2001, Random forests, https://doi.org/10.1023/A:1010933404324). Each
  // row gets the features of another one, the same in all trees, and is predicted by the trees for which it is out of bag. Then the forest aggregates, and its loss counts, not that
  // of single trees. So it is defined for every aggregation and cost.
  PERMUTATION,
  // The mean decrease in impurity, the "Gini importance" (Breiman, Friedman, Olshen and Stone 1984): how much the splits on the features of a group lower the squared error, or the Gini impurity of the
  // classes, in the samples of the trees, per observation. Only for comparison: it favors features with many values and deep trees, as the splits were chosen to lower the impurity of just these
  // observations (Strobl et al. 2007, Bias in random forest variable importance measures, https://doi.org/10.1186/1471-2105-8-25).
  IMPURITY,
  // The same decrease, measured out of bag: MDI-oob of Li, Wang, Basu, Kumbier and Yu (2019, A debiased MDI feature importance measure for random forests, https://arxiv.org/abs/1906.10845, equation 14).
  // A split moves the prediction of an observation from the mean m of the node to that of its daughter, d. The decrease in impurity is the mean of (d - m) y over the sample of the tree. The same mean over
  // the observations out of bag is about 0 for a feature that tells nothing, where m and d are still those of the sample. But the shares of the two daughters are not quite the same out of bag. So here y is taken
  // less its mean out of bag in the node, a covariance: then the expected value for such a feature is exactly 0, and a constant that is added to the response changes nothing. (With 200 observations,
  // the noise in test-importance.R had 3% of its decrease in the samples left with the formula of the paper, and none with this one.) For classes, y and the means have a number for each class, and the products are added up.
  IMPURITY_OOB,
  // How much the squared error of the forest out of bag rises if its trees ignore the splits on the features of a group: the Sobol-MDA of Bénard, Da Veiga and Scornet (2022, Mean decrease accuracy for
  // random forests: inconsistency, and a practical solution via the Sobol-MDA, https://doi.org/10.1093/biomet/asac017, algorithm 3; they divide it by the variance of the response). An observation goes to both sides
  // of such a split. It is predicted by the mean of those of the sample that end in the same set of leaves, or if there are none, that were in the same set of nodes on the last level where there were some. So nothing is
  // permuted, no prediction is for a place without data, and what a correlated feature tells as well does not count. It estimates how much worse the best prediction gets without the features (the total
  // Sobol index times the variance). For a classification, the same with the probabilities of the classes, whose squared error is the Brier score: the paper is about regressions.
  SOBOL,
  // The conditional permutation of Strobl, Boulesteix, Kneib, Augustin and Zeileis (2008, Conditional variable importance for random forests, https://doi.org/10.1186/1471-2105-9-307): in each tree, the features of a
  // group are permuted only among observations out of bag that are alike in the features that go with them, so no observation gets values that do not go with its others. Alike are those in the same cell of the
  // grid that all splits of the tree on these other features make, each through the whole space. As in the paper, the value is the mean over the trees of the rise of the loss of the single tree, not that of the forest,
  // as each tree has a grid of its own; for custom aggregations, that of a forest of this tree alone. Different here:
  // - The features that go with a group have a rank correlation of at least min_correlation with it, see there. The paper tests the association, so that more observations give more such features.
  // - No cell is divided if a part would have fewer than min_cell_size observations; the splits near the root come first. In a fully grown tree, the whole grid leaves nearly every observation alone in its cell. Then
  //   nothing could be permuted, and every feature would look useless. A size of 1 is the grid of the paper.
  CONDITIONAL,
  // MDI+ of Agarwal, Kenney, Tan, Tang and Yu (2023, Integrating random forests and generalized linear models for improved accuracy and interpretability, https://arxiv.org/abs/2307.01932, section 4.1). A tree is a linear
  // regression on its splits: a split of a node with the weights l and r on its sides has the column sqrt(r / l) on the left, -sqrt(l / r) on the right and 0 for observations outside of the node. The decrease in impurity of a
  // feature is how much its columns explain in the sample. MDI+ improves this regression: it is a ridge regression on all observations; it also has the features themselves, so that a linear effect does
  // not need many splits; and each observation is predicted without itself. The value is by how much the squared error is lower than that of the mean if only the columns of the group are used and all others have their means:
  // R^2 times the variance of the response. The mean over the trees; 0 for a tree that does not split on the group (the paper has minus infinity if no tree does).
  // - The penalty has the lowest error of these predictions, from 2^-6, 2^-4, ..., 2^20. It is in units of observations: the column of a split has the sum of squares l + r in the sample, and a feature is scaled to have the
  //   sum of squares n. This scale is a choice of YARF. Factors split in groups of levels only have their splits.
  // - Classes have a regression each, with one penalty, and their squared errors are added up. The paper has a logistic regression.
  // - Of clusters, all observations are left out together.
  // The time grows with the cube of the number of leaves, and the memory of a thread with the number of leaves times that of the observations.
  MDI_PLUS
};
constexpr double DEFAULT_MIN_CORRELATION = 0.2;
constexpr int DEFAULT_MIN_CELL_SIZE = 5;
bool permutes(ImportanceType type);  // does ImportanceOptions::num_permutations matter?
const std::vector<std::string>& importance_types();                   // their names, in the order of the enum
ImportanceType importance_type_called(const std::string& name);  // throws std::invalid_argument with the names that there are

struct ImportanceOptions {
  ImportanceType type = ImportanceType::PERMUTATION;
  std::vector<std::vector<int>> groups;  // of features (from 0), which are permuted together and may overlap. Empty: the columns of the original data
  int num_permutations = 0;              // the importance is the mean over so many. 0: 5 if the type permutes. An error for the other types
  // Only for CONDITIONAL, an error for the others. MISSING and 0: the defaults
  double min_correlation = MISSING;  // from 0, for all features, to 1
  int min_cell_size = 0;
  // For standard errors: so many forests like this one, each on another part of the observations, drawn without replacement. 0: no standard errors
  int num_subsamples = 0;
  int subsample_size = 0;  // 0: default_subsample_size()
  std::int64_t seed = 0;
};

// The loss is the mean over the observations that some tree predicts out of bag: of the squared errors for a regression, of the errors for a classification, both with
// the weights of the observations, or of the custom cost. If classes are tied for the most votes, the error is the probability that the draw between them is wrong.
//
// The Sobol-MDA has the squared error of the forest whose leaves predict the mean of their sample (with the split rule ABSOLUTE the median), or the shares of the classes, with the weights of the trees. Shrinking and the
// bounds of monotone features play no role, as the cells of projected trees have none. Custom costs do not either, and custom predictions and aggregations are errors.
//
// For the decrease in impurity and MDI+, the loss is the squared error too, also if there is a custom cost, or that of the class probabilities, the Brier score: in a sample, that of the shares of the classes is their Gini
// impurity. The split rule and custom costs of nodes play no role: this is what their splits do for the squared error. What the leaves predict plays none either, so shrinking changes nothing. The means have the
// weights that the trees were grown with, so those of the classes too, and the responses that prepareTree() may have changed. The loss is MISSING if nothing is out of bag, or if the predictions have several numbers.
struct Importance {
  struct Group {
    int number = 0;                   // in ImportanceOptions::groups, or of the column
    double value = MISSING;           // in units of the loss
    double standard_error = MISSING;  // if the type and the options give one
  };
  std::vector<Group> groups;  // from the highest to the lowest value; ties in the order of their numbers, unknown ones last
  double loss = MISSING;      // of the forest as it is
  std::string unit;           // of the loss and the values: "mean squared error", "misclassification rate", "average custom cost" or "Brier score"
};

int default_subsample_size(int n);
std::vector<std::vector<int>> original_columns(const TrainingData& data);  // the features of each column of the original data

// The forest must have a completed tree. Throws std::invalid_argument if no observation is out of bag, if the predictions have several numbers but there is no custom cost, or
// if there are to be subsamples but the samples of the trees were given, as nobody knows how to draw them from a part of the observations.
Importance importance(ForestModel& model, const ImportanceOptions& options, int num_threads, const Poll& poll);

// Local MDI+ of Liang, Rewolinski, Agarwal, Tang and Yu (2026, Local MDI+: local feature importances for tree-based models, https://arxiv.org/abs/2506.08928, section 3.3): what each feature adds to the prediction of single
// observations by the regressions of MDI_PLUS. Of a tree, a feature gets the sum over its columns of the coefficient times the value of the column, less its mean in the training data; 0 if the tree does not split on it. The values are the
// means over the trees. The coefficients are those of the regression on all observations of the training data: only the penalty is chosen by leaving them out.
//
// The baseline is the mean response of the regressions. With the values of a row it adds up to the mean prediction of the regressions, not to that of the forest.
//
// The players are the columns of the original data (TrainingData::feature_groups), so a factor is one player. As for MDI_PLUS, classes have squared errors, and what the leaves predict and custom aggregations play no role.
struct LocalImportance {
  int num_players = 0, num_outputs = 1;  // outputs: 1, or the classes
  std::vector<double> values;            // rows x players x outputs, column-major
  std::vector<double> baseline;          // of each output
};

// X: n_star x p, column-major. num_classes: 0 for a regression. Throws std::invalid_argument for custom splits that use several columns, for infinite values of a feature that a tree splits on, and for trees with other kinds of
// responses than the data.
LocalImportance local_mdi_plus(ForestModel& model, const double* X, int n_star, int num_classes, int num_threads, const Poll& poll);

}  // namespace yarf

#endif
