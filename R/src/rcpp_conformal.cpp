// The interface to R of yarf_conformal.h
#include "yarf_forest.h"

#include "rcpp_convert.h"
#include "yarf_conformal.h"

// X: the matrix of the features. num_classes: 0 for a regression, whose values have the columns of the lower and the upper limits; otherwise a logical column for each class
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_conformal(SEXP forest, Rcpp::NumericMatrix X, int num_classes, double level, int num_cores) {
  yarf::ForestModel& model = yarf_r::forest_of(forest);
  if (X.ncol() != model.p()) {
    Rcpp::stop("the data has %d features but the forest has %d", X.ncol(), model.p());
  }
  const yarf::Poll poll = [] { Rcpp::checkUserInterrupt(); };
  const auto list_of = [](SEXP values, int num_units, int num_never_out, bool too_few) {
    return Rcpp::List::create(Rcpp::_["values"] = values, Rcpp::_["num_units"] = num_units, Rcpp::_["num_never_out"] = num_never_out, Rcpp::_["too_few"] = too_few);
  };
  if (num_classes > 0) {
    const yarf::ConformalSets sets = yarf::conformal_sets(model, X.begin(), X.nrow(), num_classes, level, num_cores, poll);
    Rcpp::LogicalMatrix values(X.nrow(), num_classes);
    std::copy(sets.in_set.begin(), sets.in_set.end(), values.begin());
    return list_of(values, sets.num_units, sets.num_never_out, sets.too_few);
  }
  const yarf::ConformalIntervals intervals = yarf::conformal_intervals(model, X.begin(), X.nrow(), level, num_cores, poll);
  Rcpp::NumericMatrix values(X.nrow(), 2);
  std::copy(intervals.lower.begin(), intervals.lower.end(), values.begin());
  std::copy(intervals.upper.begin(), intervals.upper.end(), values.begin() + X.nrow());
  return list_of(values, intervals.num_units, intervals.num_never_out, intervals.too_few);
}
