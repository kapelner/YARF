// Counts with many zeros: see yarf_counts.h
#include "yarf_forest.h"

#include "yarf_counts.h"
#include "yarf_math.h"
#include "yarf_oob.h"

namespace yarf {

namespace {

const int COUNTS_BLOCK = 2048;     // rows at a time
const double SMALL_RATE = 0.25;    // below it, 1 - exp(-z) would lose digits
const int MAX_NEWTON_STEPS = 200;  // about 10 are enough

// z / (1 - exp(-z)) and its derivative. The series is that of the Bernoulli numbers; what is left out is below 1e-16.
struct TruncatedMean {
  double value, slope;
};
TruncatedMean truncated_mean_of(double z) {
  if (z < SMALL_RATE) {
    const double s = z * z;
    return {1 + z / 2 + s * (1.0 / 12 - s * (1.0 / 720 - s * (1.0 / 30240 - s * (1.0 / 1209600 - s / 47900160)))),
            0.5 + z * (1.0 / 6 - s * (1.0 / 180 - s * (1.0 / 5040 - s * (1.0 / 151200 - s / 4790016))))};
  }
  const double e = exp_of(-z), not_zero = 1 - e;
  return {z / not_zero, (not_zero - z * e) / (not_zero * not_zero)};
}

double exposure_of(const std::vector<double>& exposures, std::size_t i) { return exposures.empty() ? 1 : exposures[i]; }

// The rows in each leaf of a tree, by the id of the node
typedef std::vector<std::vector<int>> CountsInLeaves;

CountsInLeaves rows_of_leaves(ForestModel& model, int t) {
  CountsInLeaves result(static_cast<std::size_t>(model.shape_of(t).num_nodes));
  model.with_nodes(t, [&](Node& root) {
    std::vector<const Node*> todo(1, &root);
    while (!todo.empty()) {
      const Node& node = *todo.back();
      todo.pop_back();
      if (node.is_leaf) {
        if (static_cast<std::size_t>(node.id) >= result.size()) {
          result.resize(static_cast<std::size_t>(node.id) + 1);
        }
        result[static_cast<std::size_t>(node.id)] = node.own_indices;
      } else {
        todo.push_back(node.right);
        todo.push_back(node.left);
      }
    }
  });
  return result;
}

std::vector<int> completed_trees_of(const ForestModel& model) {
  std::vector<int> trees;
  for (int t = 0; t < model.num_trees(); t++) {
    if (model.completed(t)) {
      trees.push_back(t);
    }
  }
  if (trees.empty()) {
    throw std::invalid_argument("there is no completed tree yet");
  }
  return trees;
}

void check_one_number(int num_outputs) {
  if (num_outputs != 1) {
    throw std::invalid_argument("the forest for the counts must predict one number for each observation, not " + std::to_string(num_outputs));
  }
}

// without exposures: what the forest predicts
std::vector<double> forest_means(ForestModel& model, const double* X, int n_star, const std::vector<int>& without, int num_threads, const Poll& poll) {
  int num_outputs = 1;
  std::vector<double> means = model.predict(X, n_star, num_threads, poll, &num_outputs);
  check_one_number(num_outputs);
  if (std::all_of(without.begin(), without.end(), [](int row) { return row < 0; })) {
    return means;
  }
  const std::vector<double> out_of_bag = model.predict_out_of_bag(num_threads, poll);
  const std::vector<int> trees = completed_trees_of(model);
  const std::size_t p = static_cast<std::size_t>(model.p());
  ForestModel::parallel_for(n_star, num_threads, poll, [&](int i) {
    const int row = without[static_cast<std::size_t>(i)];
    if (row < 0) {
      return;
    }
    std::vector<double> x(p);
    bool same = true;  // is it this row itself?
    for (std::size_t j = 0; j < p; j++) {
      x[j] = X[j * static_cast<std::size_t>(n_star) + static_cast<std::size_t>(i)];
      const double there = model.data().X(row, static_cast<Eigen::Index>(j));
      same = same && (x[j] == there || (is_missing(x[j]) && is_missing(there)));
    }
    if (same) {
      means[static_cast<std::size_t>(i)] = out_of_bag[static_cast<std::size_t>(row)];
      return;
    }
    std::vector<int> part;
    for (std::size_t k = 0; k < trees.size(); k++) {
      if (model.out_of_bag(trees[k])[static_cast<std::size_t>(row)] != 0) {
        part.push_back(static_cast<int>(k));
      }
    }
    means[static_cast<std::size_t>(i)] = part.empty() ? MISSING : model.predict_with_parts(x.data(), trees, {part})[0];
  });
  return means;
}

// with exposures: one equation for each row
std::vector<double> rates_of_neighbors(ForestModel& model, const PositiveCounts& data, const double* X, int n_star, const std::vector<int>& without, int num_threads, const Poll& poll) {
  const std::vector<int> trees = completed_trees_of(model);
  std::vector<CountsInLeaves> leaves(static_cast<std::size_t>(model.num_trees()));
  ForestModel::parallel_for(static_cast<int>(trees.size()), num_threads, poll, [&](int k) { leaves[static_cast<std::size_t>(trees[k])] = rows_of_leaves(model, trees[k]); });
  std::vector<double> rates(static_cast<std::size_t>(n_star), MISSING);
  const std::size_t p = static_cast<std::size_t>(model.p());
  for (int begin = 0; begin < n_star; begin += COUNTS_BLOCK) {
    const int size = std::min(COUNTS_BLOCK, n_star - begin);
    std::vector<double> block(static_cast<std::size_t>(size) * p);
    for (std::size_t j = 0; j < p; j++) {
      std::copy_n(X + j * static_cast<std::size_t>(n_star) + begin, size, block.begin() + static_cast<std::ptrdiff_t>(j * static_cast<std::size_t>(size)));
    }
    std::vector<int> ids(static_cast<std::size_t>(size) * static_cast<std::size_t>(model.num_trees()));
    model.predict_node_ids(block.data(), size, false, ids.data(), num_threads, poll);
    ForestModel::parallel_for(size, num_threads, poll, [&](int i) {
      const int row = without.empty() ? -1 : without[static_cast<std::size_t>(begin + i)];
      std::vector<double> weights(data.counts.size(), 0);
      for (int t : trees) {
        const int id = ids[static_cast<std::size_t>(t) * static_cast<std::size_t>(size) + static_cast<std::size_t>(i)];
        if (id < 0 || (row >= 0 && model.out_of_bag(t)[static_cast<std::size_t>(row)] == 0)) {
          continue;
        }
        const std::vector<int>& rows = leaves[static_cast<std::size_t>(t)][static_cast<std::size_t>(id)];
        double total = 0;
        for (int r : rows) {
          total += data.weights.empty() ? 1 : data.weights[static_cast<std::size_t>(r)];
        }
        for (int r : rows) {  // if all have the weight 0, they count the same, as in ForestModel::quantiles()
          weights[static_cast<std::size_t>(r)] += total > 0 ? (data.weights.empty() ? 1 : data.weights[static_cast<std::size_t>(r)]) / total : 1 / static_cast<double>(rows.size());
        }
      }
      WeightedCounts used;
      for (std::size_t r = 0; r < weights.size(); r++) {
        if (weights[r] > 0) {
          used.weights.push_back(weights[r]);
          used.counts.push_back(data.counts[r]);
          used.exposures.push_back(data.exposures[r]);
        }
      }
      rates[static_cast<std::size_t>(begin + i)] = truncated_poisson_rate(used);
    });
  }
  return rates;
}

// the logarithm of the probability of y: -Inf if it cannot be
double log_probability(double y, double mean) { return mean == 0 ? (y == 0 ? 0 : -std::numeric_limits<double>::infinity()) : (y == 0 ? 0 : y * log_of(mean)) - mean - log_factorial(y); }
double log_probability(double y, double zero, double z) {
  if (y == 0) {
    return log_of(zero);
  }
  const double power = y == 1 ? 0 : (y - 1) * log_of(z);  // z^y / (1 - exp(-z)) = z^(y - 1) * the mean above zero, also for z = 0
  return log_of(1 - zero) + power + log_of(truncated_poisson_mean(z)) - z - log_factorial(y);
}

}  // namespace

double truncated_poisson_mean(double z) { return is_missing(z) ? MISSING : truncated_mean_of(z).value; }

double truncated_poisson_rate(double mean) {
  if (is_missing(mean) || std::isinf(mean)) {
    return mean;
  }
  return mean > 1 ? truncated_poisson_rate(WeightedCounts{{1}, {mean}, {}}) : 0;
}

double truncated_poisson_rate(const WeightedCounts& counts) {
  Sum all, of_counts, of_exposures, above_one;
  for (std::size_t i = 0; i < counts.weights.size(); i++) {
    all.add(counts.weights[i]);
    of_counts.add(counts.weights[i] * counts.counts[i]);
    of_exposures.add(counts.weights[i] * exposure_of(counts.exposures, i));
    above_one.add(counts.weights[i] * (counts.counts[i] - 1));
  }
  if (!(all.value() > 0)) {
    return MISSING;
  }
  if (!(above_one.value() > 0)) {
    return 0;
  }
  // Newton's method. The mean is an increasing, convex function of the rate and above exposure * rate. So this start is not below the solution, and each step stays on that side of it.
  double rate = of_counts.value() / of_exposures.value();
  for (int step = 0; step < MAX_NEWTON_STEPS; step++) {
    Sum difference, slope;
    for (std::size_t i = 0; i < counts.weights.size(); i++) {
      const double exposure = exposure_of(counts.exposures, i);
      const TruncatedMean mean = truncated_mean_of(exposure * rate);
      difference.add(counts.weights[i] * (mean.value - counts.counts[i]));
      slope.add(counts.weights[i] * exposure * mean.slope);
    }
    const double next = std::max(0.0, rate - difference.value() / slope.value());
    if (!(next < rate)) {
      break;
    }
    rate = next;
  }
  return rate;
}

std::vector<double> rates_above_zero(ForestModel& model, const PositiveCounts& data, const double* X, int n_star, const std::vector<int>& without, const std::vector<double>& exposures, std::vector<double>* means,
                                     int num_threads, const Poll& poll) {
  if (!model.data().is_a_regression) {
    throw std::invalid_argument("the forest for the counts must be a regression");
  }
  if (data.exposures.empty()) {
    std::vector<double> of_forest = forest_means(model, X, n_star, without, num_threads, poll), rates;
    for (double mean : of_forest) {
      rates.push_back(truncated_poisson_rate(mean));
    }
    if (means != nullptr) {
      *means = std::move(of_forest);
    }
    return rates;
  }
  if (data.exposures.size() != static_cast<std::size_t>(model.n()) || data.counts.size() != data.exposures.size()) {
    throw std::invalid_argument("there must be a count and an exposure for each observation of the forest");
  }
  std::vector<double> rates = rates_of_neighbors(model, data, X, n_star, without, num_threads, poll);
  if (means != nullptr) {
    means->clear();
    for (std::size_t i = 0; i < rates.size(); i++) {
      means->push_back(truncated_poisson_mean(exposure_of(exposures, i) * rates[i]));
    }
  }
  return rates;
}

std::vector<int> positives_to_leave_out(int n, const std::vector<int>& positives, const std::vector<int>& clusters) {
  std::vector<int> result(static_cast<std::size_t>(n), -1);
  if (clusters.empty()) {
    for (std::size_t k = 0; k < positives.size(); k++) {
      result[static_cast<std::size_t>(positives[k])] = static_cast<int>(k);
    }
    return result;
  }
  std::vector<int> of_cluster(static_cast<std::size_t>(*std::max_element(clusters.begin(), clusters.end())) + 1, -1);
  for (std::size_t k = 0; k < positives.size(); k++) {
    of_cluster[static_cast<std::size_t>(clusters[static_cast<std::size_t>(positives[k])])] = static_cast<int>(k);
  }
  for (std::size_t i = 0; i < result.size(); i++) {
    result[i] = of_cluster[static_cast<std::size_t>(clusters[i])];
  }
  return result;
}

CountPredictions zero_altered_predictions(const std::vector<double>& zero, const std::vector<double>& rates, const std::vector<double>& means_above, const std::vector<double>& exposures) {
  CountPredictions result;
  result.zero = zero;
  result.rates = rates;
  for (std::size_t i = 0; i < zero.size(); i++) {
    result.means.push_back((1 - zero[i]) * means_above[i]);
    const double none = exp_of(-(exposure_of(exposures, i) * rates[i]));
    const double excess = none < 1 ? (zero[i] - none) / (1 - none) : 0;  // if the rate is 0, all zeros can be from the Poisson distribution
    result.excess.push_back(is_missing(zero[i]) || is_missing(none) ? MISSING : std::max(0.0, excess));
  }
  return result;
}

CountPredictions poisson_predictions(const std::vector<double>& rates, const std::vector<double>& exposures) {
  CountPredictions result;
  result.rates = rates;
  for (std::size_t i = 0; i < rates.size(); i++) {
    result.means.push_back(exposure_of(exposures, i) * rates[i]);
    result.zero.push_back(exp_of(-result.means[i]));
  }
  return result;
}

CountErrors count_errors(const std::vector<double>& y, const std::vector<double>& exposures, const CountPredictions& predictions, bool truncated, const std::vector<double>& weights) {
  CountErrors result;
  Sum total, of_counts, of_exposures;
  std::vector<std::size_t> known;
  for (std::size_t i = 0; i < y.size(); i++) {
    if (is_missing(predictions.means[i])) {
      result.num_missing++;
      continue;
    }
    if (predictions.means[i] < 0 || predictions.rates[i] < 0) {
      throw std::invalid_argument("a prediction for a count is negative, so it has no Poisson deviance");
    }
    const double weight = weights.empty() ? 1 : weights[i];
    known.push_back(i);
    total.add(weight);
    of_counts.add(weight * y[i]);
    of_exposures.add(weight * exposure_of(exposures, i));
  }
  if (!(total.value() > 0)) {
    return result;
  }
  const double rate = of_counts.value() / of_exposures.value(), lowest = log_of(LOWEST_PROBABILITY);
  // half of the deviance, not from the logarithms of the probabilities, which have log(y!) in them
  const auto unit_of = [](double count, double mean) { return (count == 0 ? 0 : count * (log_of(count) - log_of(mean))) - (count - mean); };
  Sum deviance, null_deviance, score;
  for (std::size_t i : known) {
    const double weight = weights.empty() ? 1 : weights[i], mean = predictions.means[i], exposure = exposure_of(exposures, i);
    const double of_mean = log_probability(y[i], mean);
    const double of_all = truncated ? log_probability(y[i], predictions.zero[i], exposure * predictions.rates[i]) : of_mean;
    result.num_impossible += std::isinf(of_mean) || std::isinf(of_all) ? 1 : 0;
    deviance.add(weight * 2 * (std::isinf(of_mean) ? log_probability(y[i], y[i]) - lowest : unit_of(y[i], mean)));
    null_deviance.add(weight * 2 * unit_of(y[i], exposure * rate));
    score.add(weight * -(std::isinf(of_all) ? lowest : of_all));
  }
  result.deviance = deviance.value() / total.value();
  result.null_deviance = null_deviance.value() / total.value();
  result.log_score = score.value() / total.value();
  return result;
}

double log_factorial(double y) {
  if (y < 20) {
    double product = 1;
    for (int k = 2; k <= y; k++) {
      product *= k;
    }
    return log_of(product);
  }
  // Stirling's series. What is left out is below 1e-14.
  const double HALF_LOG_2_PI = 0.91893853320467274178, inverse = 1 / y, s = inverse * inverse;
  return (y + 0.5) * log_of(y) - y + HALF_LOG_2_PI + inverse * (1.0 / 12 - s * (1.0 / 360 - s * (1.0 / 1260 - s / 1680)));
}

}  // namespace yarf
