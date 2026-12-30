// The interface to R of yarf_shap.h, and of the importance for single observations in yarf_importance.h
#include "yarf_forest.h"

#include "rcpp_convert.h"
#include "yarf_importance.h"
#include "yarf_shap.h"

// X: the matrix of the features. num_classes: 0 for a regression. values: observations x columns of the data x classes, column-major
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_shap_values(SEXP forest, Rcpp::NumericMatrix X, int num_classes, int num_cores) {
  yarf::ForestModel& model = yarf_r::forest_of(forest);
  if (X.ncol() != model.p()) {
    Rcpp::stop("the data has %d features but the forest has %d", X.ncol(), model.p());
  }
  const yarf::ShapValues shap = yarf::shap_values(model, X.begin(), X.nrow(), num_classes, num_cores, [] { Rcpp::checkUserInterrupt(); });
  return Rcpp::List::create(Rcpp::_["values"] = shap.values, Rcpp::_["baseline"] = shap.baseline);
}

// X, num_classes and the result as for cpp_shap_values()
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_local_mdi_plus(SEXP forest, Rcpp::NumericMatrix X, int num_classes, int num_cores) {
  yarf::ForestModel& model = yarf_r::forest_of(forest);
  if (X.ncol() != model.p()) {
    Rcpp::stop("the data has %d features but the forest has %d", X.ncol(), model.p());
  }
  const yarf::LocalImportance local = yarf::local_mdi_plus(model, X.begin(), X.nrow(), num_classes, num_cores, [] { Rcpp::checkUserInterrupt(); });
  return Rcpp::List::create(Rcpp::_["values"] = local.values, Rcpp::_["baseline"] = local.baseline);
}
