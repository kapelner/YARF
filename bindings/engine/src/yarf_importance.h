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
  PERMUTATION
};
const std::vector<std::string>& importance_types();                   // their names, in the order of the enum
ImportanceType importance_type_called(const std::string& name);  // throws std::invalid_argument with the names that there are

struct ImportanceOptions {
  ImportanceType type = ImportanceType::PERMUTATION;
  std::vector<std::vector<int>> groups;  // of features (from 0), which are permuted together and may overlap. Empty: the columns of the original data
  int num_permutations = 5;              // the importance is the mean over so many
  // For standard errors: so many forests like this one, each on another part of the observations, drawn without replacement. 0: no standard errors
  int num_subsamples = 0;
  int subsample_size = 0;  // 0: default_subsample_size()
  std::int64_t seed = 0;
};

// The loss is the mean over the observations that some tree predicts out of bag: of the squared errors for a regression, of the errors for a classification, both with
// the weights of the observations, or of the custom cost. If classes are tied for the most votes, the error is the probability that the draw between them is wrong.
struct Importance {
  struct Group {
    int number = 0;                   // in ImportanceOptions::groups, or of the column
    double value = MISSING;           // in units of the loss
    double standard_error = MISSING;  // if the type and the options give one
  };
  std::vector<Group> groups;  // from the highest to the lowest value; ties in the order of their numbers, unknown ones last
  double loss = MISSING;      // of the forest as it is
  std::string unit;           // of the loss and the values: "mean squared error", "misclassification rate" or "average custom cost"
};

int default_subsample_size(int n);

// The forest must have a completed tree. Throws std::invalid_argument if no observation is out of bag, if the predictions have several numbers but there is no custom cost, or
// if there are to be subsamples but the samples of the trees were given, as nobody knows how to draw them from a part of the observations.
Importance importance(ForestModel& model, const ImportanceOptions& options, int num_threads, const Poll& poll);

}  // namespace yarf

#endif
