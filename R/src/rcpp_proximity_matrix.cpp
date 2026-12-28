// The interface to R of yarf_proximity.h
#include "yarf_forest.h"

#include "rcpp_convert.h"
#include "yarf_proximity.h"

namespace {

yarf::Proximity proximity_called(const std::string& name) {
  return name == "gap" ? yarf::Proximity::GAP : name == "oob" ? yarf::Proximity::OOB : yarf::Proximity::LEAF;
}
const yarf::Poll until_interrupted = [] { Rcpp::checkUserInterrupt(); };

}  // namespace

// X1 and X2: matrices of the features, or NULL for the training data. rows1 (from 1): only these rows of X1; none: all. type: "leaf", "oob" or "gap"
// [[Rcpp::export(rng = false)]]
Rcpp::NumericMatrix cpp_proximities(SEXP forest, std::string type, SEXP X1, Rcpp::IntegerVector rows1, SEXP X2, int num_cores) {
  yarf::ForestModel& model = yarf_r::forest_of(forest);
  Rcpp::NumericMatrix first(0, 0), second(0, 0);
  if (!Rf_isNull(X1)) {
    first = Rcpp::NumericMatrix(X1);
  }
  if (!Rf_isNull(X2)) {
    second = Rcpp::NumericMatrix(X2);
  }
  if ((!Rf_isNull(X1) && first.ncol() != model.p()) || (!Rf_isNull(X2) && second.ncol() != model.p())) {
    Rcpp::stop("the data must have the features of the forest");
  }
  std::vector<int> rows(rows1.begin(), rows1.end());
  for (int& row : rows) {
    row--;
  }
  const int n1 = !rows.empty() ? static_cast<int>(rows.size()) : Rf_isNull(X1) ? model.n() : first.nrow();
  const int n2 = Rf_isNull(X2) ? model.n() : second.nrow();
  Rcpp::NumericMatrix result(Rcpp::no_init(n1, n2));
  yarf::proximities(model, proximity_called(type), Rf_isNull(X1) ? nullptr : first.begin(), first.nrow(), rows, Rf_isNull(X2) ? nullptr : second.begin(), second.nrow(),
                    result.begin(), num_cores, until_interrupted);
  return result;
}

// [[Rcpp::export(rng = false)]]
std::vector<double> cpp_outlier_scores(SEXP forest, std::string type, int num_cores) {
  return yarf::outlier_scores(yarf_r::forest_of(forest), proximity_called(type), num_cores, until_interrupted);
}

// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_proximity_map(SEXP forest, int num_dimensions, double seed, int num_cores) {
  yarf::ForestModel& model = yarf_r::forest_of(forest);
  const yarf::ProximityMap map = yarf::proximity_map(model, num_dimensions, static_cast<std::int64_t>(seed), num_cores, until_interrupted);
  return Rcpp::List::create(Rcpp::_["points"] = Rcpp::NumericMatrix(model.n(), num_dimensions, map.points.begin()),
                            Rcpp::_["eigenvalues"] = map.eigenvalues, Rcpp::_["total"] = map.total);
}
