// The interface to R of yarf_threshold.h
#include "yarf_forest.h"

#include "rcpp_convert.h"
#include "yarf_threshold.h"

// given: empty for none
// [[Rcpp::export(rng = false)]]
std::vector<double> cpp_threshold_shares(SEXP forest, int num_classes, std::vector<double> given, bool corrected) {
  return yarf::threshold_shares(yarf_r::forest_of(forest), num_classes, given, corrected);
}

// probabilities: a column for each class. The result has the numbers of the classes, from 1
// [[Rcpp::export(rng = false)]]
std::vector<double> cpp_classes_above_shares(Rcpp::NumericMatrix probabilities, std::vector<double> shares) {
  return yarf::classes_above_shares(std::vector<double>(probabilities.begin(), probabilities.end()), shares);
}
