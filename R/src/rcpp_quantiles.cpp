// The interface to R of ForestModel::quantiles()
#include "yarf_forest.h"

#include "rcpp_convert.h"

// X: the matrix of the features. The result has a column for each of the quantiles
// [[Rcpp::export(rng = false)]]
Rcpp::NumericMatrix cpp_forest_quantiles(SEXP forest, Rcpp::NumericMatrix X, std::vector<double> quantiles, int num_cores) {
  yarf::ForestModel& model = yarf_r::forest_of(forest);
  if (X.ncol() != model.p()) {
    Rcpp::stop("the data has %d features but the forest has %d", X.ncol(), model.p());
  }
  const std::vector<double> values = model.quantiles(X.begin(), X.nrow(), quantiles, num_cores, [] { Rcpp::checkUserInterrupt(); });
  return Rcpp::NumericMatrix(X.nrow(), static_cast<int>(quantiles.size()), values.begin());
}
