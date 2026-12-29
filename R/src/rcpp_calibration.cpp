// The interface to R of yarf_calibration.h. Probabilities are matrices with a column for each class; y has the numbers of the classes.
#include "yarf_forest.h"

#include "rcpp_convert.h"
#include "rcpp_plots.h"
#include "yarf_calibration.h"

namespace {

std::vector<double> numbers_of(const Rcpp::NumericMatrix& matrix) { return std::vector<double>(matrix.begin(), matrix.end()); }

}  // namespace

// weights: empty for none
// [[Rcpp::export(rng = false)]]
Rcpp::RObject cpp_fit_calibration(int method, Rcpp::NumericMatrix probabilities, std::vector<double> y, std::vector<double> weights) {
  return yarf_r::list_of(yarf::fit_calibration(static_cast<yarf::CalibrationMethod>(method), numbers_of(probabilities), probabilities.ncol(), y, weights));
}

// [[Rcpp::export(rng = false)]]
Rcpp::NumericMatrix cpp_calibrate(Rcpp::NumericMatrix probabilities, Rcpp::RObject calibration) {
  std::vector<double> corrected = numbers_of(probabilities);
  yarf::calibrate(yarf_r::calibration_from(calibration), corrected, probabilities.ncol());
  return Rcpp::NumericMatrix(probabilities.nrow(), probabilities.ncol(), corrected.begin());
}

// after: with no rows if there is no correction
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_calibration_plot(Rcpp::NumericMatrix before, Rcpp::NumericMatrix after, std::vector<std::string> classes, std::vector<double> y, std::vector<double> weights, int num_points) {
  const yarf::CalibrationPlot p = yarf::calibration_plot(numbers_of(before), numbers_of(after), classes, y, weights, num_points);
  return Rcpp::List::create(Rcpp::_["points"] = Rcpp::DataFrame::create(Rcpp::_["panel"] = yarf_r::factor_of(p.panel, p.classes), Rcpp::_["when"] = yarf_r::factor_of(p.after, {"forest", "corrected"}),
                                                                        Rcpp::_["x"] = p.x, Rcpp::_["y"] = p.y, Rcpp::_["count"] = p.count),
                            Rcpp::_["x_limits"] = Rcpp::NumericVector::create(0, 1), Rcpp::_["y_limits"] = Rcpp::NumericVector::create(0, 1), Rcpp::_["labels"] = yarf_r::list_of(p.labels));
}
