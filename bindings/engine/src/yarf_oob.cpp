// Summaries of the out-of-bag predictions: see yarf_oob.h
#include "yarf_forest.h"

#include "yarf_line.h"
#include "yarf_math.h"
#include "yarf_oob.h"
#include "yarf_oob_gap.h"

namespace yarf {

namespace {

// the sum of the products, without those that are missing
double weighted_sum(const std::vector<double>& values, const std::vector<double>& weights) {
  Sum sum;
  for (std::size_t i = 0; i < values.size(); i++) {
    if (!is_missing(values[i])) {
      sum.add(weights[i] * values[i]);
    }
  }
  return sum.value();
}

// known: which rows have a prediction. All sums are over these rows only, also those of the responses. size: the total weight of those that have a response too
void summarize_weighted_regression(const std::vector<double>& y, const std::vector<double>& weights, const std::vector<char>& known, double size,
                                   OobSummary& s) {
  std::vector<double> absolute, squares, around_mean;
  for (std::size_t i = 0; i < y.size(); i++) {
    const double r = y[i] - s.y_hat[i];
    s.residuals.push_back(r);
    absolute.push_back(std::abs(r));
    squares.push_back(r * r);
  }
  s.l1 = weighted_sum(absolute, weights);
  s.l2 = weighted_sum(squares, weights);
  s.rmse = std::sqrt(s.l2 / size);
  s.mae = s.l1 / size;
  if (std::none_of(y.begin(), y.end(), is_missing)) {
    std::vector<double> known_y;
    for (std::size_t i = 0; i < y.size(); i++) {
      known_y.push_back(known[i] ? y[i] : MISSING);
    }
    const double mean = weighted_sum(known_y, weights) / size;
    for (double value : known_y) {
      around_mean.push_back((value - mean) * (value - mean));
    }
    s.pseudo_rsq = 1 - s.l2 / weighted_sum(around_mean, weights);
  }
}

// num_known: the number of rows with a prediction and a response, as in summarize_classes()
void summarize_regression(const std::vector<double>& y, const std::vector<char>& known, int num_known, OobSummary& s) {
  for (std::size_t i = 0; i < y.size(); i++) {
    s.residuals.push_back(y[i] - s.y_hat[i]);
  }
  s.l1 = sum_of(s.residuals, [](double r) { return std::abs(r); });
  s.l2 = sum_of(s.residuals, [](double r) { return r * r; });
  s.rmse = std::sqrt(s.l2 / num_known);
  s.mae = s.l1 / num_known;
  if (std::none_of(y.begin(), y.end(), is_missing)) {
    std::vector<double> known_y;
    for (std::size_t i = 0; i < y.size(); i++) {
      if (known[i]) {
        known_y.push_back(y[i]);
      }
    }
    const double mean = mean_of(known_y);
    s.pseudo_rsq = 1 - s.l2 / sum_of(known_y, [mean](double value) { return (value - mean) * (value - mean); });
  }
}

void summarize_classes(const std::vector<double>& y, int num_known, OobSummary& s) {
  const int K = s.num_classes;
  s.confusion.assign(static_cast<std::size_t>(K) * K, 0);
  const auto is_class = [K](double value) { return value >= 1 && value <= K && value == std::floor(value); };
  for (std::size_t i = 0; i < y.size(); i++) {
    if (is_class(y[i]) && is_class(s.y_hat[i])) {
      s.confusion[(static_cast<std::size_t>(s.y_hat[i]) - 1) * K + static_cast<std::size_t>(y[i]) - 1]++;
    }
  }
  for (int k = 0; k < K; k++) {
    int actual = 0, predicted = 0;
    for (int l = 0; l < K; l++) {
      actual += s.confusion[static_cast<std::size_t>(l) * K + k];
      predicted += s.confusion[static_cast<std::size_t>(k) * K + l];
    }
    const double both = s.confusion[static_cast<std::size_t>(k) * K + k];
    s.model_errors.push_back(1 - both / actual);
    s.use_errors.push_back(1 - both / predicted);
  }
  // not from the matrix, which has no place for predictions that are no class
  int wrong = 0;
  for (std::size_t i = 0; i < y.size(); i++) {
    wrong += is_missing(s.y_hat[i]) || is_missing(y[i]) || s.y_hat[i] == y[i] ? 0 : 1;
  }
  s.misclassification = static_cast<double>(wrong) / num_known;
}

}  // namespace

OobSummary oob_summary(ForestModel& model, int num_classes, const std::vector<int>* rows, bool custom_cost, int num_threads,
                       const Poll& poll, const ClassThreshold& threshold, bool line) {
  const VectorXd& all_y = model.data().y;
  std::vector<double> y(all_y.data(), all_y.data() + all_y.size()), weights = model.data().weights;
  OobSummary s;
  if (threshold.shares.empty()) {
    s.y_hat = model.predict_out_of_bag(num_threads, poll, &s.num_outputs);
  } else {
    s.y_hat = classes_above_shares(oob_probabilities(model, num_classes, nullptr, num_threads, poll, threshold.calibration, model.seed()).probabilities, threshold.shares);
  }
  if (line) {
    s.y_hat = on_lines_without(model, s.y_hat, s.num_outputs);
  }
  const std::size_t K = static_cast<std::size_t>(s.num_outputs);
  if (rows != nullptr) {
    std::vector<double> some_y, some_y_hat, some_weights;
    for (int row : *rows) {
      some_y.push_back(y.at(row));
      if (!weights.empty()) {
        some_weights.push_back(weights.at(row));
      }
    }
    for (std::size_t k = 0; k < K; k++) {
      for (int row : *rows) {
        some_y_hat.push_back(s.y_hat[k * y.size() + static_cast<std::size_t>(row)]);
      }
    }
    y = std::move(some_y);
    s.y_hat = std::move(some_y_hat);
    weights = std::move(some_weights);
  }
  std::vector<char> known(y.size(), 0);  // does any tree predict the row?
  for (std::size_t i = 0; i < y.size(); i++) {
    for (std::size_t k = 0; k < K; k++) {
      known[i] = known[i] || !is_missing(s.y_hat[k * y.size() + i]);
    }
  }
  s.num_missing = static_cast<int>(std::count(known.begin(), known.end(), 0));
  const int num_known = static_cast<int>(y.size()) - s.num_missing;
  // those whose errors are known, as they have a response too
  int num_judged = 0;
  double judged_weight = 0;
  for (std::size_t i = 0; i < y.size(); i++) {
    if (known[i] && !is_missing(y[i])) {
      num_judged++;
      judged_weight += weights.empty() ? 1 : weights[i];
    }
  }
  if (custom_cost) {
    s.costs = model.oob_costs(s.y_hat, s.num_outputs, rows);
    std::vector<double> costs;
    for (std::size_t i = 0; i < y.size(); i++) {
      if (known[i]) {
        costs.push_back(s.costs[i]);
      }
    }
    // a missing cost, as of a missing response, makes all three missing
    if (std::none_of(costs.begin(), costs.end(), is_missing)) {
      s.total_cost = sum_of(costs);
      s.average_cost = s.total_cost / num_known;
      s.median_cost = median_of(costs);
    }
  } else if (K > 1) {
    return s;  // the cost is unknown
  } else if (model.data().is_a_regression) {
    if (weights.empty()) {
      summarize_regression(y, known, num_judged, s);
    } else {
      summarize_weighted_regression(y, weights, known, judged_weight, s);
    }
  } else {
    s.num_classes = num_classes;
    summarize_classes(y, num_judged, s);
    if (!weights.empty()) {  // the confusion matrix stays one of counts
      double wrong = 0;
      for (std::size_t i = 0; i < y.size(); i++) {
        wrong += is_missing(s.y_hat[i]) || is_missing(y[i]) || s.y_hat[i] == y[i] ? 0 : weights[i];
      }
      s.misclassification = wrong / judged_weight;
    }
  }
  return s;
}

ProbabilitySummary oob_probabilities(ForestModel& model, int num_classes, const std::vector<int>* rows, int num_threads, const Poll& poll, CalibrationMethod method,
                                     std::int64_t seed) {
  const TrainingData& data = model.data();
  std::vector<double> all = model.class_probabilities_out_of_bag(num_classes, num_threads, poll);
  if (method != CalibrationMethod::NONE) {
    all = cross_calibrated(method, all, num_classes, std::vector<double>(data.y.data(), data.y.data() + data.n), data.weights, dependent_groups(model.settings(), data.n), seed);
  }
  std::vector<int> every;
  if (rows == nullptr) {
    for (int i = 0; i < data.n; i++) {
      every.push_back(i);
    }
    rows = &every;
  }
  const std::size_t num = rows->size(), n = static_cast<std::size_t>(data.n);
  ProbabilitySummary s;
  s.probabilities.resize(num * static_cast<std::size_t>(num_classes));
  Sum log_scores, brier_scores, sum_weights;
  for (std::size_t i = 0; i < num; i++) {
    const int row = (*rows)[i];
    if (row < 0 || row >= data.n) {
      throw std::out_of_range("there is no observation " + std::to_string(row + 1));
    }
    const double y = data.y[row], weight = data.weights.empty() ? 1 : data.weights[row];
    double distance = 0, p = MISSING;
    for (int k = 0; k < num_classes; k++) {
      const double of_class = all[static_cast<std::size_t>(k) * n + row], hit = y == k + 1 ? 1 : 0;
      s.probabilities[static_cast<std::size_t>(k) * num + i] = of_class;
      distance += (of_class - hit) * (of_class - hit);
      p = hit > 0 ? of_class : p;
    }
    s.num_missing += is_missing(distance) ? 1 : 0;
    if (is_missing(distance) || is_missing(y)) {
      continue;
    }
    s.num_impossible += p == 0 ? 1 : 0;
    log_scores.add(-weight * log_of(std::max(p, LOWEST_PROBABILITY)));
    brier_scores.add(weight * distance);
    sum_weights.add(weight);
  }
  if (sum_weights.value() > 0) {
    s.log_score = log_scores.value() / sum_weights.value();
    s.brier_score = brier_scores.value() / sum_weights.value();
  }
  return s;
}

double oob_error(const OobSummary& s) {
  if (s.num_outputs > 1) {
    throw std::invalid_argument("this needs one prediction for each observation, but the model predicts " + std::to_string(s.num_outputs) + " numbers");
  }
  if (!s.costs.empty()) {
    return s.average_cost;
  }
  return s.num_classes > 0 ? s.misclassification : s.pseudo_rsq;
}

bool larger_error_is_better(const OobSummary& s) { return s.costs.empty() && s.num_classes == 0; }

}  // namespace yarf
