// Quantile regression forests: ForestModel::quantiles(), see yarf_forest.h
#include "yarf_forest.h"

#include "yarf_math.h"
#include "yarf_weights.h"

namespace yarf {

namespace {

// Cumulated weights are sums of numbers like 1 / 3, so one that is exactly alpha could be rounded to less and give the next response. So a weight that is short of it by this share of all counts as reaching it.
const double QUANTILE_TOLERANCE = 1e-12;

}  // namespace

std::vector<double> ForestModel::quantiles(const double* X, int n_star, const std::vector<double>& alphas, int num_threads, const Poll& poll, bool only_oob) {
  const TrainingData& data = forest_.data;
  if (!data.is_a_regression) {
    throw std::invalid_argument("only a regression has quantiles");
  }
  if (std::any_of(alphas.begin(), alphas.end(), [](double alpha) { return !(alpha >= 0 && alpha <= 1); })) {
    throw std::invalid_argument("the quantiles must be between 0 and 1");
  }
  // the distinct responses, and the place of each observation among them; -1: missing
  std::vector<double> responses;
  std::copy_if(data.y.data(), data.y.data() + n(), std::back_inserter(responses), [](double y) { return !is_missing(y); });
  std::sort(responses.begin(), responses.end());
  responses.erase(std::unique(responses.begin(), responses.end()), responses.end());
  std::vector<int> places(n());
  for (int i = 0; i < n(); i++) {
    places[i] = is_missing(data.y[i]) ? -1 : static_cast<int>(std::lower_bound(responses.begin(), responses.end(), data.y[i]) - responses.begin());
  }
  std::vector<std::size_t> ascending(alphas.size());
  for (std::size_t k = 0; k < alphas.size(); k++) {
    ascending[k] = k;
  }
  std::sort(ascending.begin(), ascending.end(), [&](std::size_t a, std::size_t b) { return alphas[a] < alphas[b]; });

  std::vector<double> result(alphas.size() * static_cast<std::size_t>(n_star), MISSING);
  visit_leaves(X, n_star, only_oob, num_threads, poll, [&]() -> LeavesVisitor {
    return [&, distribution = SparseSums(responses.size())](int i, const std::vector<LeafOfRow>& leaves) mutable {
      int num_used = 0;  // trees that know a response in the leaf
      for (const LeafOfRow& leaf : leaves) {
        num_used += add_shares(leaf, [&](int row) { return places[row] >= 0; }, [&](int row, double share) { distribution.add(places[row], share); }) ? 1 : 0;
      }
      if (num_used == 0) {
        return;
      }
      // One pass through the responses for all quantiles, in ascending order, so they cannot cross
      distribution.sort();
      Sum cumulated;
      std::size_t at = 0;
      cumulated.add(distribution.sums[distribution.used[0]]);
      for (std::size_t k : ascending) {
        while (at + 1 < distribution.used.size() && cumulated.value() < (alphas[k] - QUANTILE_TOLERANCE) * num_used) {
          cumulated.add(distribution.sums[distribution.used[++at]]);
        }
        result[k * static_cast<std::size_t>(n_star) + i] = responses[distribution.used[at]];
      }
      distribution.clear();
    };
  });
  return result;
}

}  // namespace yarf
