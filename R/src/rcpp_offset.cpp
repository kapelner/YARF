// The interface to R of yarf_offset.h
#include "yarf_forest.h"

#include "rcpp_convert.h"
#include "rcpp_plots.h"
#include "yarf_offset.h"
#include "yarf_oob_intervals.h"

namespace {

std::vector<double> doubles(const Rcpp::NumericVector& from) { return std::vector<double>(from.begin(), from.end()); }

void check_interrupt() { Rcpp::checkUserInterrupt(); }

// with_indicator: from 1 in R
yarf::LinearColumns columns_of(const Rcpp::NumericMatrix& X, const Rcpp::List& training, const std::vector<int>& with_indicator) {
  yarf::LinearColumns columns(yarf_r::columns_from(training), yarf_r::from_0(with_indicator));
  if (static_cast<std::size_t>(X.ncol()) != columns.num_features()) {
    Rcpp::stop("the data has %d features but the linear part has %d", X.ncol(), static_cast<int>(columns.num_features()));
  }
  return columns;
}

}  // namespace

// Which columns of the data get an indicator for missing values, from 1. X: the matrix of the features, training: the columns that it comes from
// [[Rcpp::export(rng = false)]]
std::vector<int> cpp_offset_indicators(Rcpp::NumericMatrix X, Rcpp::List training) {
  std::vector<int> result = yarf::columns_with_missing_values(yarf_r::columns_from(training), X.begin(), X.nrow());
  for (int& column : result) {
    column++;
  }
  return result;
}

// A pointer to the regression for all penalties. clusters: integer() for none
// [[Rcpp::export(rng = false)]]
SEXP cpp_offset_regression(Rcpp::NumericMatrix X, Rcpp::List training, std::vector<int> with_indicator, Rcpp::NumericVector y, Rcpp::NumericVector weights, std::vector<int> clusters) {
  return Rcpp::XPtr<yarf::OffsetRegression>(new yarf::OffsetRegression(X.begin(), columns_of(X, training, with_indicator), doubles(y), doubles(weights), yarf_r::from_0(clusters), check_interrupt));
}

// [[Rcpp::export(rng = false)]]
std::vector<double> cpp_offset_penalties(bool of_the_sum) { return yarf::offset_penalties(of_the_sum); }

// The best penalty, and how much too low its error is because it was chosen for it. errors: a row for each observation and a column for each of the candidates. clusters: from 1, or integer()
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_offset_choose_penalty(Rcpp::NumericMatrix errors, std::vector<double> candidates, Rcpp::NumericVector weights, std::vector<int> clusters, double seed) {
  std::vector<std::vector<double>> of_penalties;
  for (int c = 0; c < errors.ncol(); c++) {
    of_penalties.emplace_back(errors.column(c).begin(), errors.column(c).end());
  }
  const yarf::PenaltyChoice choice = yarf::choose_penalty(of_penalties, doubles(weights), yarf::half_of_rows(errors.nrow(), static_cast<std::int64_t>(seed), yarf_r::from_0(clusters)));
  return Rcpp::List::create(Rcpp::_["penalty"] = candidates.at(choice.best), Rcpp::_["optimism"] = choice.optimism);
}

// the same for the regression alone
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_offset_best_penalty(SEXP regression, std::vector<int> clusters, double seed) {
  const Rcpp::XPtr<yarf::OffsetRegression> from(regression);
  const std::vector<double> candidates = yarf::offset_penalties(false);
  const yarf::PenaltyChoice choice = from->best_penalty(candidates, yarf::half_of_rows(from->n(), static_cast<std::int64_t>(seed), yarf_r::from_0(clusters)));
  return Rcpp::List::create(Rcpp::_["penalty"] = candidates.at(choice.best), Rcpp::_["optimism"] = choice.optimism);
}

// without: the predictions of the regression without the observation, or without its cluster
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_offset_fit(SEXP regression, double penalty) {
  const Rcpp::XPtr<yarf::OffsetRegression> from(regression);
  const yarf::OffsetRegression::Fit fit = from->fit(penalty);
  std::vector<double> residuals;
  for (std::size_t i = 0; i < fit.fitted.size(); i++) {
    residuals.push_back(from->y()[i] - fit.fitted[i]);
  }
  return Rcpp::List::create(Rcpp::_["constant"] = fit.part.constant, Rcpp::_["means"] = fit.part.means, Rcpp::_["coefficients"] = fit.part.coefficients, Rcpp::_["intercept"] = fit.part.intercept(),
                            Rcpp::_["residuals"] = residuals, Rcpp::_["without"] = fit.without);
}

// the names of the columns of the regression
// [[Rcpp::export(rng = false)]]
Rcpp::CharacterVector cpp_offset_names(Rcpp::NumericMatrix X, Rcpp::List training, std::vector<int> with_indicator) { return yarf_r::utf8(columns_of(X, training, with_indicator).names()); }

// the predictions of the sum for the training data. forest: fitted to the residuals for this penalty
// [[Rcpp::export(rng = false)]]
std::vector<double> cpp_offset_out_of_bag(SEXP regression, double penalty, SEXP forest, int num_cores) {
  const Rcpp::XPtr<yarf::OffsetRegression> from(regression);
  return from->out_of_bag(from->fit(penalty), yarf_r::forest_of(forest), num_cores, check_interrupt);
}

// [[Rcpp::export(rng = false)]]
std::vector<double> cpp_offset_linear(Rcpp::NumericMatrix X, Rcpp::List training, std::vector<int> with_indicator, double constant, std::vector<double> means, std::vector<double> coefficients) {
  yarf::LinearPart part;
  part.constant = constant;
  part.means = means;
  part.coefficients = coefficients;
  return yarf::linear_predictions(part, columns_of(X, training, with_indicator), X.begin(), X.nrow());
}

// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_offset_errors(Rcpp::NumericVector y, Rcpp::NumericVector y_hat, Rcpp::NumericVector weights) {
  const yarf::OffsetErrors errors = yarf::offset_errors(doubles(y), doubles(y_hat), doubles(weights));
  return Rcpp::List::create(Rcpp::_["num_missing"] = errors.num_missing, Rcpp::_["rmse"] = errors.rmse, Rcpp::_["mae"] = errors.mae, Rcpp::_["r_squared"] = errors.r_squared);
}

// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_offset_costs(SEXP forest, Rcpp::NumericVector y, Rcpp::NumericVector y_hat) {
  const yarf::OffsetCosts costs = yarf::offset_costs(yarf_r::forest_of(forest), doubles(y), doubles(y_hat));
  return Rcpp::List::create(Rcpp::_["costs"] = costs.costs, Rcpp::_["total"] = costs.total, Rcpp::_["average"] = costs.average, Rcpp::_["median"] = costs.median);
}

// fit: the predictions. values: a column each for them, the lower and the upper end, from the quantiles of the errors y - y_hat
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_offset_intervals(Rcpp::NumericVector fit, Rcpp::NumericVector y, Rcpp::NumericVector y_hat, Rcpp::NumericVector weights, std::vector<int> clusters, double level) {
  const yarf::OobErrorQuantiles errors = yarf::quantiles_of_errors(doubles(y), doubles(y_hat), doubles(weights), clusters, level);
  Rcpp::NumericMatrix values(static_cast<int>(fit.size()), 3);
  for (int i = 0; i < values.nrow(); i++) {
    values(i, 0) = fit[i];
    values(i, 1) = fit[i] + errors.lower;
    values(i, 2) = fit[i] + errors.upper;
  }
  return Rcpp::List::create(Rcpp::_["values"] = values, Rcpp::_["num_errors"] = errors.num_errors, Rcpp::_["num_units"] = errors.num_units, Rcpp::_["num_missing"] = errors.num_missing);
}
