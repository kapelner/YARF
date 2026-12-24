#include "yarf_forest.h"

#include "yarf_math.h"
#include "yarf_oob.h"

namespace yarf {

namespace {

void summarize_regression(const std::vector<double>& y, int num_known, OobSummary& s) {
  for (std::size_t i = 0; i < y.size(); i++) {
    s.residuals.push_back(y[i] - s.y_hat[i]);
  }
  s.l1 = sum_of(s.residuals, [](double r) { return std::abs(r); });
  s.l2 = sum_of(s.residuals, [](double r) { return r * r; });
  s.rmse = std::sqrt(s.l2 / num_known);
  s.mae = s.l1 / num_known;
  if (std::none_of(y.begin(), y.end(), is_missing)) {
    const double mean = mean_of(y);
    s.pseudo_rsq = 1 - s.l2 / sum_of(y, [mean](double value) { return (value - mean) * (value - mean); });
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
  int total = 0, right = 0;
  for (int k = 0; k < K; k++) {
    int actual = 0, predicted = 0;
    for (int l = 0; l < K; l++) {
      actual += s.confusion[static_cast<std::size_t>(l) * K + k];
      predicted += s.confusion[static_cast<std::size_t>(k) * K + l];
    }
    const double both = s.confusion[static_cast<std::size_t>(k) * K + k];
    s.model_errors.push_back(1 - both / actual);
    s.use_errors.push_back(1 - both / predicted);
    total += actual;
    right += static_cast<int>(both);
  }
  s.misclassification = static_cast<double>(total - right) / num_known;
}

}  // namespace

OobSummary oob_summary(ForestModel& model, int num_classes, const std::vector<int>* rows, bool custom_cost, int num_threads,
                       const Poll& poll) {
  const VectorXd& all_y = model.data().y;
  std::vector<double> y(all_y.data(), all_y.data() + all_y.size());
  OobSummary s;
  s.y_hat = model.predict_out_of_bag(num_threads, poll);
  if (rows != nullptr) {
    std::vector<double> some_y, some_y_hat;
    for (int row : *rows) {
      some_y.push_back(y.at(row));
      some_y_hat.push_back(s.y_hat.at(row));
    }
    y = std::move(some_y);
    s.y_hat = std::move(some_y_hat);
  }
  s.num_missing = static_cast<int>(std::count_if(s.y_hat.begin(), s.y_hat.end(), is_missing));
  const int num_known = static_cast<int>(y.size()) - s.num_missing;
  if (custom_cost) {
    s.costs = model.oob_costs(y, s.y_hat);
    std::vector<double> known;
    for (std::size_t i = 0; i < y.size(); i++) {
      if (!is_missing(s.y_hat[i])) {
        known.push_back(s.costs[i]);
      }
    }
    // a missing cost, as of a missing response, makes all three missing
    if (std::none_of(known.begin(), known.end(), is_missing)) {
      s.total_cost = sum_of(known);
      s.average_cost = s.total_cost / num_known;
      s.median_cost = median_of(known);
    }
  } else if (model.data().is_a_regression) {
    summarize_regression(y, num_known, s);
  } else {
    s.num_classes = num_classes;
    summarize_classes(y, num_known, s);
  }
  return s;
}

double oob_error(const OobSummary& s) {
  if (!s.costs.empty()) {
    return s.average_cost;
  }
  return s.num_classes > 0 ? s.misclassification : s.pseudo_rsq;
}

bool larger_error_is_better(const OobSummary& s) { return s.costs.empty() && s.num_classes == 0; }

}  // namespace yarf
