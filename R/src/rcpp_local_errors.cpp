// The interface to R of yarf_local_errors.h
#include "yarf_forest.h"

#include "rcpp_convert.h"
#include "yarf_local_errors.h"

// X: the matrix of the features. quantiles: a column for each of the probabilities
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_local_errors(SEXP forest, Rcpp::NumericMatrix X, std::vector<double> probabilities, int num_cores) {
  yarf::ForestModel& model = yarf_r::forest_of(forest);
  if (X.ncol() != model.p()) {
    Rcpp::stop("the data has %d features but the forest has %d", X.ncol(), model.p());
  }
  const yarf::LocalErrors errors = yarf::local_errors(model, X.begin(), X.nrow(), probabilities, num_cores, [] { Rcpp::checkUserInterrupt(); });
  return Rcpp::List::create(Rcpp::_["quantiles"] = Rcpp::NumericMatrix(X.nrow(), static_cast<int>(probabilities.size()), errors.quantiles.begin()), Rcpp::_["bias"] = errors.bias, Rcpp::_["mean_square"] = errors.mean_square,
                            Rcpp::_["num_units"] = errors.num_units, Rcpp::_["num_errors"] = errors.num_errors, Rcpp::_["num_missing"] = errors.num_missing);
}
