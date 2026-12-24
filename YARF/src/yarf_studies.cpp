#include "yarf_forest.h"

#include "yarf_oob.h"
#include "yarf_options.h"
#include "yarf_studies.h"

#include <numeric>

namespace yarf {

PermutationTest permutation_test(ForestModel& model, int num_classes, bool custom_cost, const std::vector<int>& features,
                                 int num_permutations, std::int64_t seed, int num_threads,
                                 const std::function<void(int)>& on_step, const Poll& poll) {
  const TrainingData& data = model.data();
  for (int j : features) {
    if (j < 0 || j >= data.p) {
      throw std::out_of_range("permutation_test: there is no feature " + std::to_string(j + 1));
    }
  }
  const OobSummary summary = oob_summary(model, num_classes, nullptr, custom_cost, num_threads, poll);
  const bool larger_is_better = larger_error_is_better(summary);
  PermutationTest result;
  result.observed = oob_error(summary);
  int num_better = 0;
  // The refits have the samples and the seeds of the model, so that the error is the same function of the data in all of them. Only
  // then is the test exact: with other seeds, a model with lucky ones would look better than the permuted fits.
  const std::vector<std::int64_t> seeds = tree_seeds(seed, num_permutations);
  for (int b = 0; b < num_permutations; b++) {
    std::vector<int> permutation(data.n);
    std::iota(permutation.begin(), permutation.end(), 0);
    sampling_rng(seeds[b]).shuffle(permutation);
    Refit change;
    if (features.empty()) {
      for (int row : permutation) {
        change.y.push_back(data.y[row]);
      }
    } else {
      change.X.assign(data.X.data(), data.X.data() + data.X.size());
      for (int j : features) {
        for (int i = 0; i < data.n; i++) {
          change.X[static_cast<std::size_t>(j) * data.n + i] = data.X(permutation[i], j);
        }
      }
    }
    const std::unique_ptr<ForestModel> refit = model.refit(change, num_threads, poll);
    const double error = oob_error(oob_summary(*refit, num_classes, nullptr, custom_cost, num_threads, poll));
    result.permuted.push_back(error);
    num_better += (larger_is_better ? error > result.observed : error < result.observed) ? 1 : 0;
    on_step(b);
  }
  result.p_value = static_cast<double>(num_better) / (num_permutations + 1);
  return result;
}

}  // namespace yarf
