// Prediction intervals from the out-of-bag errors: see yarf_oob_intervals.h
#include "yarf_forest.h"

#include "yarf_line.h"
#include "yarf_math.h"
#include "yarf_oob_intervals.h"

#include <set>

namespace yarf {

double weighted_quantile(const std::vector<std::pair<double, double>>& values_and_weights, double probability) {
  Sum total;
  for (const std::pair<double, double>& value : values_and_weights) {
    total.add(value.second);
  }
  // A share that is reached but for rounding is reached: (1 - 0.95) / 2 is a little above 0.025, and 40 times it above 1
  const double needed = (probability - 1e-12) * total.value();
  Sum sum;
  for (const std::pair<double, double>& value : values_and_weights) {
    sum.add(value.second);
    if (sum.value() >= needed) {
      return value.first;
    }
  }
  return values_and_weights.back().first;
}

OobErrorQuantiles quantiles_of_errors(const std::vector<double>& y, const std::vector<double>& y_hat, const std::vector<double>& weights, const std::vector<int>& clusters, double level) {
  if (!(level > 0 && level < 1)) {
    throw std::invalid_argument("the level of the intervals must be between 0 and 1");
  }
  OobErrorQuantiles result;
  std::vector<std::pair<double, double>> errors;  // with their weights
  std::set<int> of_clusters;
  for (std::size_t i = 0; i < y.size(); i++) {
    const double weight = weights.empty() ? 1 : weights[i], error = y[i] - y_hat.at(i);
    if (is_missing(y[i]) || weight == 0) {
      continue;
    }
    if (is_missing(error)) {
      result.num_missing++;
      continue;
    }
    errors.emplace_back(error, weight);
    if (!clusters.empty()) {
      of_clusters.insert(clusters[i]);
    }
  }
  if (errors.empty()) {
    throw std::invalid_argument("no observation has an out-of-bag prediction, so there are no errors to make intervals from");
  }
  std::sort(errors.begin(), errors.end());
  result.num_errors = static_cast<int>(errors.size());
  result.num_units = clusters.empty() ? result.num_errors : static_cast<int>(of_clusters.size());
  result.lower = weighted_quantile(errors, (1 - level) / 2);
  result.upper = weighted_quantile(errors, (1 + level) / 2);
  return result;
}

std::vector<double> predictions_for_errors(ForestModel& model, const std::string& what, int num_threads, const Poll& poll, bool line) {
  if (!model.data().is_a_regression) {
    throw std::invalid_argument(what + " are for regressions only");
  }
  if (model.current_hooks().prepare_tree != nullptr) {
    throw std::invalid_argument("there are no " + what + " with a 'prepare_tree_script', which can make trees depend on each other, so that a tree without an observation still knows its response");
  }
  int num_outputs = 1;
  std::vector<double> y_hat = model.predict_out_of_bag(num_threads, poll, &num_outputs);
  if (num_outputs > 1) {
    throw std::invalid_argument(what + " need one prediction for each observation, but the model predicts " + std::to_string(num_outputs) + " numbers");
  }
  return line ? on_lines_without(model, y_hat, num_outputs) : y_hat;
}

OobErrorQuantiles oob_error_quantiles(ForestModel& model, double level, int num_threads, const Poll& poll, bool line) {
  if (!(level > 0 && level < 1)) {
    throw std::invalid_argument("the level of the intervals must be between 0 and 1");
  }
  const std::vector<double> y_hat = predictions_for_errors(model, "intervals from out-of-bag errors", num_threads, poll, line);
  const TrainingData& data = model.data();
  return quantiles_of_errors(std::vector<double>(data.y.data(), data.y.data() + data.n), y_hat, data.weights, model.settings().clusters, level);
}

OobIntervals oob_intervals(ForestModel& model, const double* X, int n_star, double level, int num_threads, const Poll& poll, const Calibration& calibration) {
  OobIntervals result;
  result.errors = oob_error_quantiles(model, level, num_threads, poll, calibration.method == CalibrationMethod::LINE);  // first, as it knows which models have none
  result.values = model.predict(X, n_star, num_threads, poll);
  put_on_line(calibration, result.values);
  const std::size_t num = static_cast<std::size_t>(n_star);
  result.values.resize(3 * num);
  for (std::size_t i = 0; i < num; i++) {
    result.values[num + i] = result.values[i] + result.errors.lower;
    result.values[2 * num + i] = result.values[i] + result.errors.upper;
  }
  return result;
}

}  // namespace yarf
