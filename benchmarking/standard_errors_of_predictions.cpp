// For reference_packages.R: the standard errors of YARF for the predictions and samples of any bagged trees, such as those of another package. The R package has no function for this, so it is called in
// the engine of the installed package. Rcpp::sourceCpp() needs PKG_CPPFLAGS with bindings/engine/src and bindings/engine/include, and PKG_LIBS with the library of the package.
// [[Rcpp::depends(RcppEigen)]]
// [[Rcpp::plugins(cpp17)]]
#include <RcppEigen.h>

#include "yarf_standard_errors.h"

// predictions: rows x trees; samples: for each tree the observations (from 1) in its sample, of 1, ..., n
// [[Rcpp::export]]
std::vector<double> standard_errors_of_predictions(Rcpp::NumericMatrix predictions, Rcpp::List samples, int n, bool replace, bool jackknife, bool calibrate, double seed, int num_cores) {
  std::vector<std::vector<int>> rows;
  for (R_xlen_t b = 0; b < samples.size(); b++) {
    rows.push_back(Rcpp::as<std::vector<int>>(samples[b]));
    for (int& row : rows.back()) {
      row--;
      if (row < 0 || row >= n) {
        Rcpp::stop("the observations must be in 1, ..., n");
      }
    }
  }
  if (samples.size() != predictions.ncol()) {
    Rcpp::stop("there must be a sample for each tree");
  }
  yarf::Resampling resampling;
  resampling.num_units = n;
  resampling.num_trees = predictions.ncol();
  resampling.replace = replace;
  resampling.units_of = [&](int b, std::vector<int>& units) { units = rows[static_cast<std::size_t>(b)]; };
  const int num_rows = predictions.nrow();
  const double* from = predictions.begin();
  const yarf::TreePredictions some_rows = [&](int begin, int end, std::vector<double>& result) {
    result.clear();
    for (int b = 0; b < resampling.num_trees; b++) {
      const double* of_tree = from + static_cast<std::size_t>(b) * static_cast<std::size_t>(num_rows);
      result.insert(result.end(), of_tree + begin, of_tree + end);
    }
  };
  yarf::StandardErrorOptions options;
  options.method = jackknife ? yarf::StandardErrorMethod::JACKKNIFE_AFTER_BOOTSTRAP : yarf::StandardErrorMethod::INFINITESIMAL_JACKKNIFE;
  options.calibrate = calibrate;
  return yarf::standard_errors(resampling, some_rows, num_rows, 1, options, static_cast<std::int64_t>(seed), num_cores, [] { Rcpp::checkUserInterrupt(); }).values;
}
