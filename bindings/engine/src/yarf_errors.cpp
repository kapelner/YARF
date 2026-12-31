// See yarf_errors.h
#include "yarf_forest.h"

#include "yarf_errors.h"
#include "yarf_math.h"

namespace yarf {

ErrorSummary summarize_errors(const std::vector<double>& y, const std::vector<double>& y_hat, const std::vector<double>& weights) {
  if (y_hat.size() != y.size() || (!weights.empty() && weights.size() != y.size())) {
    throw std::invalid_argument("there must be a prediction, and a weight if there are any, for each response");
  }
  ErrorSummary s;
  Sum total, responses, absolute, squares, around_mean;
  const auto weight_of = [&weights](std::size_t i) { return weights.empty() ? 1 : weights[i]; };
  for (std::size_t i = 0; i < y.size(); i++) {
    const double r = y[i] - y_hat[i];
    s.residuals.push_back(r);
    if (is_missing(r)) {
      s.num_missing += is_missing(y[i]) ? 0 : 1;
      continue;
    }
    s.num_errors++;
    total.add(weight_of(i));
    responses.add(weight_of(i) * y[i]);
    absolute.add(weight_of(i) * std::abs(r));
    squares.add(weight_of(i) * (r * r));
  }
  if (!(total.value() > 0)) {
    return s;
  }
  const double mean = responses.value() / total.value();
  for (std::size_t i = 0; i < y.size(); i++) {
    if (!is_missing(s.residuals[i])) {
      around_mean.add(weight_of(i) * ((y[i] - mean) * (y[i] - mean)));
    }
  }
  s.rmse = std::sqrt(squares.value() / total.value());
  s.mae = absolute.value() / total.value();
  s.pseudo_rsq = around_mean.value() > 0 ? 1 - squares.value() / around_mean.value() : MISSING;
  return s;
}

}  // namespace yarf
