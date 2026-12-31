// The interface to R of yarf_local_linear.h
#include "yarf_forest.h"

#include "rcpp_convert.h"
#include "yarf_local_linear.h"

// features: from 1, ascending. penalty: NA to choose it
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_local_linear_fit(SEXP forest, std::vector<int> features, bool stepwise, double penalty, bool custom_cost, int num_cores) {
  yarf::LocalLinearOptions options;
  options.features = yarf_r::from_0(features);
  options.stepwise = stepwise;
  options.penalty = penalty;
  yarf::LocalLinearFit fit = yarf::fit_local_linear(yarf_r::forest_of(forest), options, custom_cost, num_cores, [] { Rcpp::checkUserInterrupt(); });
  for (int& feature : fit.features) {
    feature++;
  }
  return Rcpp::List::create(Rcpp::_["features"] = fit.features, Rcpp::_["penalty"] = fit.penalty, Rcpp::_["penalties"] = fit.penalties, Rcpp::_["errors"] = fit.errors, Rcpp::_["optimism"] = fit.optimism,
                            Rcpp::_["y_hat"] = fit.y_hat, Rcpp::_["y_hat_mean"] = fit.y_hat_mean);
}

// X: the matrix of all features of the forest. slopes: a column for each of the features of the regressions
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_local_linear_predict(SEXP forest, Rcpp::NumericMatrix X, std::vector<int> features, double penalty, int num_cores) {
  yarf::ForestModel& model = yarf_r::forest_of(forest);
  if (X.ncol() != model.p()) {
    Rcpp::stop("the data has %d features but the forest has %d", X.ncol(), model.p());
  }
  const yarf::LocalLinearPredictions found = yarf::local_linear_predictions(model, X.begin(), X.nrow(), yarf_r::from_0(features), penalty, num_cores, [] { Rcpp::checkUserInterrupt(); });
  return Rcpp::List::create(Rcpp::_["y_hat"] = found.y_hat, Rcpp::_["slopes"] = Rcpp::NumericMatrix(X.nrow(), static_cast<int>(features.size()), found.slopes.begin()));
}
