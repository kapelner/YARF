// The interface to R of yarf_errors.h, and the quantiles of such errors (yarf_oob_intervals.h)
#include "yarf_forest.h"

#include "rcpp_convert.h"
#include "yarf_errors.h"
#include "yarf_oob_intervals.h"

// weights: empty for none
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_summarize_errors(std::vector<double> y, std::vector<double> y_hat, std::vector<double> weights) {
  const yarf::ErrorSummary s = yarf::summarize_errors(y, y_hat, weights);
  return Rcpp::List::create(Rcpp::_["num_errors"] = s.num_errors, Rcpp::_["num_missing"] = s.num_missing, Rcpp::_["residuals"] = s.residuals, Rcpp::_["rmse"] = s.rmse, Rcpp::_["mae"] = s.mae,
                            Rcpp::_["pseudo_rsq"] = s.pseudo_rsq);
}

// clusters: numbers, or empty for none
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_error_quantiles(std::vector<double> y, std::vector<double> y_hat, std::vector<double> weights, std::vector<int> clusters, double level) {
  const yarf::OobErrorQuantiles q = yarf::quantiles_of_errors(y, y_hat, weights, clusters, level);
  return Rcpp::List::create(Rcpp::_["lower"] = q.lower, Rcpp::_["upper"] = q.upper, Rcpp::_["num_errors"] = q.num_errors, Rcpp::_["num_units"] = q.num_units, Rcpp::_["num_missing"] = q.num_missing);
}
