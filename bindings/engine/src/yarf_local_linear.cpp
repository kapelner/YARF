// Local linear forests: see yarf_local_linear.h
#include "yarf_forest.h"

#include "yarf_linear.h"
#include "yarf_local_linear.h"

#include "yarf_math.h"
#include "yarf_offset.h"
#include "yarf_oob_gap.h"
#include "yarf_options.h"
#include "yarf_weights.h"

namespace yarf {

namespace {

const int NUM_SELECTION_FOLDS = 5;
const double LOWEST_LOCAL_PENALTY = 1e-8;  // with less, rounding could decide whether a regression can be solved
// What is smaller than this share of its variance is explained by the features that are chosen already, but for rounding
const double NOTHING_NEW = 1e-9;

// The features of the regressions, with mean 0 and variance 1 in the training data, row by row. NaN: missing
class LocalFeatures {
 public:
  LocalFeatures(const TrainingData& data, std::vector<int> features) : features_(std::move(features)) {
    const std::size_t n = static_cast<std::size_t>(data.n);
    for (std::size_t k = 0; k < features_.size(); k++) {
      if (features_[k] < 0 || features_[k] >= data.p || (k > 0 && features_[k] <= features_[k - 1])) {
        throw std::invalid_argument("the features of the local regressions must be different features of the forest, in ascending order");
      }
      const double* x = data.X.data() + static_cast<std::size_t>(features_[k]) * n;
      Sum total, sum, squares;
      double largest = 0;
      for (std::size_t i = 0; i < n; i++) {
        if (std::isinf(x[i])) {
          throw std::invalid_argument("feature " + data.feature_names.at(static_cast<std::size_t>(features_[k])) + " has infinite values, so no regression can use it");
        }
        if (!is_missing(x[i])) {
          const double weight = data.weights.empty() ? 1 : data.weights[i];
          total.add(weight);
          sum.add(weight * x[i]);
          largest = std::max(largest, std::abs(x[i]));
        }
      }
      const double mean = total.value() > 0 ? sum.value() / total.value() : 0;
      for (std::size_t i = 0; i < n; i++) {
        if (!is_missing(x[i])) {
          squares.add((data.weights.empty() ? 1 : data.weights[i]) * (x[i] - mean) * (x[i] - mean));
        }
      }
      const double deviation = total.value() > 0 ? std::sqrt(squares.value() / total.value()) : 0;
      means_.push_back(mean);
      factors_.push_back(deviation > 1e-10 * largest ? 1 / deviation : 0);  // 0: constant
    }
    values_ = standardized(data.X.data(), data.n);
  }

  std::size_t size() const { return features_.size(); }
  const double* row(int i) const { return values_.data() + static_cast<std::size_t>(i) * size(); }
  double factor(std::size_t k) const { return factors_[k]; }

  // of n rows with all features of the forest
  std::vector<double> standardized(const double* X, int n) const {
    std::vector<double> result(size() * static_cast<std::size_t>(n));
    for (std::size_t k = 0; k < size(); k++) {
      const double* x = X + static_cast<std::size_t>(features_[k]) * static_cast<std::size_t>(n);
      for (std::size_t i = 0; i < static_cast<std::size_t>(n); i++) {
        if (std::isinf(x[i])) {
          throw std::invalid_argument("a feature of the local regressions has an infinite value, for which they have no prediction");
        }
        result[i * size() + k] = (x[i] - means_[k]) * factors_[k];
      }
    }
    return result;
  }

 private:
  std::vector<int> features_;
  std::vector<double> means_, factors_, values_;
};

// The ridge regressions for one row, for any number of penalties. Keeps its memory from row to row
class LocalRegression {
 public:
  LocalRegression(const TrainingData& data, const LocalFeatures& features) : data_(data), features_(features), weights_(static_cast<std::size_t>(data.n)), gram_(0), left_(0) {}

  // x: the features of the row as in LocalFeatures, use: which of them. predictions: for each penalty. slopes: of the features in use for the last penalty, for the standardized features; or nullptr.
  // False if no tree has a known response for the row
  bool predict(const std::vector<LeafOfRow>& leaves, const double* x, const std::vector<int>& use, const std::vector<double>& penalties, std::vector<double>& predictions, std::vector<double>* slopes) {
    weights_.clear();
    int num_trees = 0;
    for (const LeafOfRow& leaf : leaves) {
      num_trees += add_shares(leaf, [&](int row) { return !is_missing(data_.y[row]); }, [&](int row, double share) { weights_.add(row, share); }) ? 1 : 0;
    }
    if (num_trees == 0) {
      return false;
    }
    weights_.sort();
    const std::size_t K = use.size();
    double total = 0, y_mean = 0;
    means_.assign(K, 0);
    totals_.assign(K, 0);
    for (int i : weights_.used) {
      const double weight = weights_.sums[i];
      const double* values = features_.row(i);
      total += weight;
      y_mean += weight * data_.y[i];
      for (std::size_t k = 0; k < K; k++) {
        const double value = values[use[k]];
        if (!is_missing(value)) {
          totals_[k] += weight;
          means_[k] += weight * value;
        }
      }
    }
    y_mean /= total;
    for (std::size_t k = 0; k < K; k++) {
      means_[k] = totals_[k] > 0 ? means_[k] / totals_[k] : 0;
    }
    const bool needs_slopes = std::any_of(penalties.begin(), penalties.end(), [](double penalty) { return std::isfinite(penalty); });
    if (needs_slopes) {
      if (gram_.size != K) {
        gram_ = Square(K);
      } else {
        std::fill(gram_.values.begin(), gram_.values.end(), 0);
      }
      right_.assign(K, 0);
      z_.resize(K);
      for (int i : weights_.used) {
        const double weight = weights_.sums[i] / total, error = data_.y[i] - y_mean;
        const double* values = features_.row(i);
        for (std::size_t k = 0; k < K; k++) {
          const double value = values[use[k]];
          z_[k] = is_missing(value) ? 0 : value - means_[k];
        }
        for (std::size_t k = 0; k < K; k++) {
          const double product = weight * z_[k];
          double* row = gram_.row(k);
          for (std::size_t l = 0; l <= k; l++) {
            row[l] += product * z_[l];
          }
          right_[k] += product * error;
        }
      }
    }
    predictions.clear();
    for (double penalty : penalties) {
      if (!std::isfinite(penalty)) {
        solution_.assign(K, 0);
      } else {
        left_ = gram_;
        for (std::size_t k = 0; k < K; k++) {
          left_(k, k) += penalty;
        }
        solution_ = right_;
        if (!solve_positive_definite(left_, solution_)) {
          throw std::runtime_error("a local regression cannot be solved with the penalty " + std::to_string(penalty) + ": take a larger one");
        }
      }
      double prediction = y_mean;
      for (std::size_t k = 0; k < K; k++) {
        const double value = x[use[k]];
        prediction += is_missing(value) ? 0 : solution_[k] * (value - means_[k]);
      }
      predictions.push_back(prediction);
    }
    if (slopes != nullptr) {
      *slopes = solution_;
    }
    return true;
  }

 private:
  const TrainingData& data_;
  const LocalFeatures& features_;
  SparseSums weights_;
  std::vector<double> means_, totals_, z_, right_, solution_;
  Square gram_, left_;
};

// The features, by their place among those that may be chosen, that forward selection finds in the rows that are not in this fold. num_units: observations or clusters
std::vector<int> stepwise_selection(const TrainingData& data, const LocalFeatures& features, const std::vector<int>& clusters, const std::vector<int>& fold_of_row, int fold, const Poll& poll) {
  const std::size_t K = features.size();
  std::vector<int> rows;
  std::vector<char> seen(clusters.empty() ? 0 : static_cast<std::size_t>(data.n), 0);  // no more clusters than rows
  int num_units = 0;
  for (int i = 0; i < data.n; i++) {
    if (is_missing(data.y[i]) || (!data.weights.empty() && !(data.weights[i] > 0)) || fold_of_row[i] == fold) {
      continue;
    }
    rows.push_back(i);
    if (clusters.empty() || !seen[clusters[i]]) {
      num_units++;
    }
    if (!clusters.empty()) {
      seen[clusters[i]] = 1;
    }
  }
  std::vector<int> result;
  if (rows.empty()) {
    return result;
  }
  // the products of the centered features and, in the last row, of the responses. A missing value is the mean
  std::vector<double> means(K + 1, 0), totals(K + 1, 0), z(K + 1);
  const auto value_of = [&](int i, std::size_t k) { return k == K ? data.y[i] : features.row(i)[k]; };
  for (int i : rows) {
    const double weight = data.weights.empty() ? 1 : data.weights[i];
    for (std::size_t k = 0; k <= K; k++) {
      const double value = value_of(i, k);
      if (!is_missing(value)) {
        means[k] += weight * value;
        totals[k] += weight;
      }
    }
  }
  for (std::size_t k = 0; k <= K; k++) {
    means[k] = totals[k] > 0 ? means[k] / totals[k] : 0;
  }
  Square products(K + 1);
  for (std::size_t r = 0; r < rows.size(); r++) {
    if (r % 1024 == 0) {
      poll();
    }
    const double weight = data.weights.empty() ? 1 : data.weights[rows[r]];
    for (std::size_t k = 0; k <= K; k++) {
      const double value = value_of(rows[r], k);
      z[k] = is_missing(value) ? 0 : value - means[k];
    }
    for (std::size_t k = 0; k <= K; k++) {
      const double product = weight * z[k];
      double* row = products.row(k);
      for (std::size_t l = 0; l <= k; l++) {
        row[l] += product * z[l];
      }
    }
  }
  std::vector<double> variances;
  for (std::size_t k = 0; k <= K; k++) {
    variances.push_back(products(k, k));
  }
  std::vector<char> chosen(K, 0);
  const auto product_of = [&](std::size_t k, std::size_t l) { return k >= l ? products(k, l) : products(l, k); };
  while (static_cast<int>(result.size()) + 2 < num_units && products(K, K) > NOTHING_NEW * variances[K]) {
    poll();
    std::size_t best = K;
    double largest = 0;
    for (std::size_t k = 0; k < K; k++) {
      if (!chosen[k] && products(k, k) > NOTHING_NEW * variances[k]) {
        const double gain = products(K, k) * products(K, k) / products(k, k);
        if (gain > largest) {
          largest = gain;
          best = k;
        }
      }
    }
    const double remaining = products(K, K) - largest;
    if (best == K || (remaining > 0 && num_units * log_of(products(K, K) / remaining) <= log_of(num_units))) {
      break;
    }
    chosen[best] = 1;
    result.push_back(static_cast<int>(best));
    // what this feature explains of the others and of the responses is taken out
    std::vector<double> column;
    for (std::size_t k = 0; k <= K; k++) {
      column.push_back(product_of(k, best));
    }
    for (std::size_t k = 0; k <= K; k++) {
      const double share = column[k] / column[best];
      double* row = products.row(k);
      for (std::size_t l = 0; l <= k; l++) {
        row[l] -= share * column[l];
      }
    }
  }
  std::sort(result.begin(), result.end());
  return result;
}

void check_local_penalty(double penalty) {
  if (!(penalty >= LOWEST_LOCAL_PENALTY)) {
    throw std::invalid_argument("the penalty of the local regressions must be at least 1e-8");
  }
}

}  // namespace

std::vector<double> local_penalties() { return offset_penalties(true); }

LocalLinearFit fit_local_linear(ForestModel& model, const LocalLinearOptions& options, bool custom_cost, int num_threads, const Poll& poll) {
  const TrainingData& data = model.data();
  if (!data.is_a_regression) {
    throw std::invalid_argument("local linear forests are for regressions only");
  }
  const bool chooses = is_missing(options.penalty);
  if (!chooses) {
    check_local_penalty(options.penalty);
  }
  const std::vector<int> clusters = dependent_groups(model.settings(), model.n());  // also pieces of a series in time
  const LocalFeatures features(data, options.features);
  const std::size_t n = static_cast<std::size_t>(data.n);

  // the features for the rows of each fold, and in the end for new rows
  std::vector<int> all(features.size());
  for (std::size_t k = 0; k < all.size(); k++) {
    all[k] = static_cast<int>(k);
  }
  std::vector<int> fold_of_row(n, 0);
  std::vector<std::vector<int>> use(1, all);
  if (options.stepwise) {
    const std::vector<int> order = validation_order(data.n, model.seed(), clusters);
    int begin = 0;
    for (int fold = 0; fold < NUM_SELECTION_FOLDS; fold++) {
      const int end = fold + 1 == NUM_SELECTION_FOLDS ? data.n : std::max(begin, validation_size(order, clusters, static_cast<int>(n * static_cast<std::size_t>(fold + 1) / NUM_SELECTION_FOLDS)));
      for (int k = begin; k < end; k++) {
        fold_of_row[order[k]] = fold;
      }
      begin = end;
    }
    use.clear();
    for (int fold = 0; fold <= NUM_SELECTION_FOLDS; fold++) {
      use.push_back(stepwise_selection(data, features, clusters, fold_of_row, fold, poll));
    }
  }

  LocalLinearFit result;
  for (int k : use.back()) {
    result.features.push_back(options.features[k]);
  }
  std::vector<double> penalties = chooses ? local_penalties() : std::vector<double>{std::numeric_limits<double>::infinity(), options.penalty};
  std::vector<std::vector<double>> y_hats(penalties.size(), std::vector<double>(n, MISSING));
  model.visit_leaves(data.X.data(), data.n, true, num_threads, poll, [&]() -> LeavesVisitor {
    return [&, regression = std::make_shared<LocalRegression>(data, features), predictions = std::vector<double>()](int i, const std::vector<LeafOfRow>& leaves) mutable {
      if (regression->predict(leaves, features.row(i), use[fold_of_row[i]], penalties, predictions, nullptr)) {
        for (std::size_t k = 0; k < predictions.size(); k++) {
          y_hats[k][i] = predictions[k];
        }
      }
    };
  });
  result.y_hat_mean = y_hats[0];
  if (!chooses) {
    result.penalty = options.penalty;
    result.y_hat = std::move(y_hats[1]);
    return result;
  }

  const std::vector<double> y(data.y.data(), data.y.data() + n);
  std::vector<std::vector<double>> errors;
  for (const std::vector<double>& y_hat : y_hats) {
    std::vector<double> of_penalty(n, MISSING);
    if (custom_cost) {
      const OffsetCosts costs = offset_costs(model, y, y_hat);
      for (std::size_t i = 0; i < n; i++) {
        of_penalty[i] = is_missing(y_hat[i]) ? MISSING : costs.costs[i];
      }
      result.errors.push_back(costs.average);
    } else {
      for (std::size_t i = 0; i < n; i++) {
        of_penalty[i] = (y[i] - y_hat[i]) * (y[i] - y_hat[i]);
      }
      result.errors.push_back(offset_errors(y, y_hat, data.weights).rmse);
    }
    errors.push_back(std::move(of_penalty));
  }
  if (std::all_of(result.errors.begin(), result.errors.end(), is_missing)) {
    throw std::invalid_argument("there are no out-of-bag errors to choose the penalty by: give a number");
  }
  const PenaltyChoice choice = choose_penalty(errors, custom_cost ? std::vector<double>() : data.weights, half_of_rows(data.n, model.seed(), clusters));
  result.penalties = penalties;
  result.penalty = penalties[choice.best];
  result.optimism = choice.optimism;
  result.y_hat = std::move(y_hats[choice.best]);
  return result;
}

LocalLinearPredictions local_linear_predictions(ForestModel& model, const double* X, int n_star, const std::vector<int>& features, double penalty, int num_threads, const Poll& poll) {
  const TrainingData& data = model.data();
  if (!data.is_a_regression) {
    throw std::invalid_argument("local linear forests are for regressions only");
  }
  check_local_penalty(penalty);
  const LocalFeatures of_training(data, features);
  const std::vector<double> of_new = of_training.standardized(X, n_star);
  const std::size_t K = features.size(), num = static_cast<std::size_t>(n_star);
  std::vector<int> use(K);
  for (std::size_t k = 0; k < K; k++) {
    use[k] = static_cast<int>(k);
  }
  const std::vector<double> penalties(1, penalty);
  LocalLinearPredictions result;
  result.y_hat.assign(num, MISSING);
  result.slopes.assign(num * K, MISSING);
  model.visit_leaves(X, n_star, false, num_threads, poll, [&]() -> LeavesVisitor {
    return [&, regression = std::make_shared<LocalRegression>(data, of_training), predictions = std::vector<double>(), slopes = std::vector<double>()](int i, const std::vector<LeafOfRow>& leaves) mutable {
      if (regression->predict(leaves, of_new.data() + static_cast<std::size_t>(i) * K, use, penalties, predictions, &slopes)) {
        result.y_hat[i] = predictions[0];
        for (std::size_t k = 0; k < K; k++) {
          result.slopes[k * num + i] = slopes[k] * of_training.factor(k);
        }
      }
    };
  });
  return result;
}

}  // namespace yarf
