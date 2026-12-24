#ifndef YARF_STUDIES_H
#define YARF_STUDIES_H

#include "yarf_forest.h"

// What needs more than one forest, or orders what is known about one
namespace yarf {

// The errors (see oob_error()) of a model and of the same model for permuted data
struct PermutationTest {
  double observed = MISSING;
  std::vector<double> permuted;
  double p_value = MISSING;  // (the number of permuted errors that are better than the observed one) / (their number + 1)
};

// Permutes the rows of these columns of X, all in the same way, or y if there are none, and fits again each time with the same
// samples and seeds. on_step(i) is called on this thread after permutation i = 0, 1, ...
PermutationTest permutation_test(ForestModel& model, int num_classes, bool custom_cost, const std::vector<int>& features,
                                 int num_permutations, std::int64_t seed, int num_threads,
                                 const std::function<void(int)>& on_step, const Poll& poll);

}  // namespace yarf

#endif
