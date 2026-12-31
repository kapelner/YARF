// The interface to R of yarf_oob_intervals.h
#include "yarf_forest.h"

#include "rcpp_convert.h"
#include "yarf_oob_intervals.h"

// X: the matrix of the features. values: a column each for the prediction, the lower and the upper end
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_oob_intervals(SEXP forest, Rcpp::NumericMatrix X, double level, int num_cores) {
  yarf::ForestModel& model = yarf_r::forest_of(forest);
  if (X.ncol() != model.p()) {
    Rcpp::stop("the data has %d features but the forest has %d", X.ncol(), model.p());
  }
  const yarf::OobIntervals intervals = yarf::oob_intervals(model, X.begin(), X.nrow(), level, num_cores, [] { Rcpp::checkUserInterrupt(); });
  return Rcpp::List::create(Rcpp::_["values"] = Rcpp::NumericMatrix(X.nrow(), 3, intervals.values.begin()), Rcpp::_["num_errors"] = intervals.errors.num_errors, Rcpp::_["num_units"] = intervals.errors.num_units,
                            Rcpp::_["num_missing"] = intervals.errors.num_missing);
}
