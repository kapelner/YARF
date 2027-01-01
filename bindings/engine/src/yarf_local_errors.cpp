// The out-of-bag errors of similar observations: see yarf_local_errors.h
#include "yarf_forest.h"

#include "yarf_local_errors.h"
#include "yarf_math.h"
#include "yarf_oob_intervals.h"

#include <numeric>

namespace yarf {

namespace {

const int LOCAL_ERRORS_ROWS = 4096;  // new rows at a time, so that the leaves of all of them need not be in memory together
const int LOCAL_ERRORS_BLOCK = 32;   // of these, for one thread

// For each leaf of a tree the observations that are out of bag there, by their places among the sorted errors
struct ErrorsOfLeaves {
  std::vector<std::uint32_t> starts;
  std::vector<int> places;
};

// places: of each observation, -1: it has no error. Observations have no leaf (-1) in trees whose sample they are in
std::vector<ErrorsOfLeaves> errors_of_leaves(ForestModel& model, const std::vector<int>& places, int num_threads, const Poll& poll) {
  const std::size_t n = places.size();
  std::vector<int> leaves(n * static_cast<std::size_t>(model.num_trees()));
  model.predict_node_ids(model.data().X.data(), model.n(), true, leaves.data(), num_threads, poll);
  std::vector<ErrorsOfLeaves> result(model.num_trees());
  ForestModel::parallel_for(model.num_trees(), num_threads, poll, [&](int t) {
    const int* leaf = leaves.data() + static_cast<std::size_t>(t) * n;
    std::vector<std::uint32_t> starts(static_cast<std::size_t>(2 + *std::max_element(leaf, leaf + n)), 0);
    for (std::size_t i = 0; i < n; i++) {
      if (leaf[i] >= 0 && places[i] >= 0) {
        starts[leaf[i] + 1]++;
      }
    }
    std::partial_sum(starts.begin(), starts.end(), starts.begin());
    std::vector<int> of_tree(starts.back());
    std::vector<std::uint32_t> next = starts;
    for (std::size_t i = 0; i < n; i++) {
      if (leaf[i] >= 0 && places[i] >= 0) {
        of_tree[next[leaf[i]]++] = places[i];
      }
    }
    result[t].starts = std::move(starts);
    result[t].places = std::move(of_tree);
  });
  return result;
}

}  // namespace

LocalErrors local_errors(ForestModel& model, const double* X, int n_star, const std::vector<double>& probabilities, int num_threads, const Poll& poll, bool line) {
  if (std::any_of(probabilities.begin(), probabilities.end(), [](double probability) { return !(probability > 0 && probability <= 1); })) {
    throw std::invalid_argument("the probabilities must be above 0 and at most 1");
  }
  const std::vector<double> y_hat = predictions_for_errors(model, "local errors", num_threads, poll, line);
  const TrainingData& data = model.data();
  const std::vector<int>& clusters = model.settings().clusters;
  LocalErrors result;
  std::vector<std::pair<double, int>> errors;  // ascending, with their observations
  for (int i = 0; i < data.n; i++) {
    if (is_missing(data.y[i]) || (!data.weights.empty() && data.weights[i] == 0)) {
      continue;
    }
    if (is_missing(y_hat[i])) {
      result.num_missing++;
    } else {
      errors.emplace_back(data.y[i] - y_hat[i], i);
    }
  }
  if (errors.empty()) {
    throw std::invalid_argument("no observation has an out-of-bag prediction, so there are no errors of similar observations");
  }
  std::sort(errors.begin(), errors.end());
  result.num_errors = static_cast<int>(errors.size());
  std::vector<int> places(data.n, -1);
  for (std::size_t place = 0; place < errors.size(); place++) {
    places[errors[place].second] = static_cast<int>(place);
  }
  const std::vector<ErrorsOfLeaves> trees = errors_of_leaves(model, places, num_threads, poll);

  const std::size_t num = static_cast<std::size_t>(n_star), p = static_cast<std::size_t>(model.p());
  result.quantiles.assign(num * probabilities.size(), MISSING);
  result.bias.assign(num, MISSING);
  result.mean_square.assign(num, MISSING);
  result.num_units.assign(num, 0);
  const int num_clusters = clusters.empty() ? 0 : 1 + *std::max_element(clusters.begin(), clusters.end());
  std::vector<double> rows;
  std::vector<int> leaves;
  for (int begin = 0; begin < n_star; begin += LOCAL_ERRORS_ROWS) {
    const int size = std::min(n_star - begin, LOCAL_ERRORS_ROWS);
    rows.resize(static_cast<std::size_t>(size) * p);
    for (std::size_t j = 0; j < p; j++) {
      std::copy_n(X + j * num + begin, size, rows.data() + j * static_cast<std::size_t>(size));
    }
    leaves.resize(static_cast<std::size_t>(size) * trees.size());
    model.predict_node_ids(rows.data(), size, false, leaves.data(), num_threads, poll);
    ForestModel::parallel_for((size + LOCAL_ERRORS_BLOCK - 1) / LOCAL_ERRORS_BLOCK, num_threads, poll, [&](int b) {
      std::vector<int> counts(errors.size(), 0), used, last_row(num_clusters, -1);
      std::vector<std::pair<double, double>> weighted;
      for (int i = b * LOCAL_ERRORS_BLOCK; i < std::min(size, (b + 1) * LOCAL_ERRORS_BLOCK); i++) {
        for (std::size_t t = 0; t < trees.size(); t++) {
          const int leaf = leaves[t * static_cast<std::size_t>(size) + i];
          const ErrorsOfLeaves& tree = trees[t];
          if (leaf < 0 || static_cast<std::size_t>(leaf) + 1 >= tree.starts.size()) {  // not completed, or no observation is out of bag there
            continue;
          }
          for (std::uint32_t at = tree.starts[leaf]; at < tree.starts[leaf + 1]; at++) {
            if (counts[tree.places[at]]++ == 0) {
              used.push_back(tree.places[at]);
            }
          }
        }
        if (used.empty()) {
          continue;
        }
        std::sort(used.begin(), used.end());
        const std::size_t row = static_cast<std::size_t>(begin + i);
        Sum total, sum, squares;
        weighted.clear();
        for (int place : used) {
          const double error = errors[place].first;
          const int observation = errors[place].second;
          const double weight = data.weights.empty() ? counts[place] : counts[place] * data.weights[observation];
          weighted.emplace_back(error, weight);
          total.add(weight);
          sum.add(weight * error);
          squares.add(weight * error * error);
          if (clusters.empty()) {
            result.num_units[row]++;
          } else if (last_row[clusters[observation]] != i) {
            last_row[clusters[observation]] = i;
            result.num_units[row]++;
          }
          counts[place] = 0;
        }
        used.clear();
        result.bias[row] = -sum.value() / total.value();
        result.mean_square[row] = squares.value() / total.value();
        for (std::size_t k = 0; k < probabilities.size(); k++) {
          result.quantiles[k * num + row] = weighted_quantile(weighted, probabilities[k]);
        }
      }
    });
  }
  return result;
}

}  // namespace yarf
