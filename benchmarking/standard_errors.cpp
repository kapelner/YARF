// The engine's standard errors for the predictions and samples of any forest, for reference_packages.R, which links this to the engine in the installed package
// [[Rcpp::depends(RcppEigen)]]
#include "yarf_forest.h"
#include "yarf_standard_errors.h"

#include <Rcpp.h>

// predictions: rows x trees; samples: for each tree the observations (from 1) in its sample, out of n. NaN where the variance is negative
// [[Rcpp::export(rng = false)]]
std::vector<double> standard_errors_of(Rcpp::NumericMatrix predictions, Rcpp::List samples, int n, bool replace, bool jackknife_after_bootstrap, bool calibrate, double seed) {
  const int num_rows = predictions.nrow(), num_trees = predictions.ncol();
  if (samples.size() != num_trees) {
    Rcpp::stop("there must be a sample for each tree");
  }
  yarf::Resampling resampling;
  resampling.num_units = n;
  resampling.num_trees = num_trees;
  resampling.replace = replace;
  resampling.units_of = [&](int b, std::vector<int>& units) {
    units = Rcpp::as<std::vector<int>>(samples[b]);
    for (int& unit : units) {
      if (unit < 1 || unit > n) {
        throw std::out_of_range("the samples must be of the observations 1, ..., n");
      }
      unit--;
    }
  };
  const double* all = predictions.begin();
  const yarf::TreePredictions some_rows = [&](int begin, int end, std::vector<double>& result) {
    result.clear();
    for (int b = 0; b < num_trees; b++) {
      const double* of_tree = all + static_cast<std::size_t>(b) * num_rows;
      result.insert(result.end(), of_tree + begin, of_tree + end);
    }
  };
  yarf::StandardErrorOptions options;
  options.method = jackknife_after_bootstrap ? yarf::StandardErrorMethod::JACKKNIFE_AFTER_BOOTSTRAP : yarf::StandardErrorMethod::INFINITESIMAL_JACKKNIFE;
  options.calibrate = calibrate;
  // one thread, as the samples are R's
  return yarf::standard_errors(resampling, some_rows, num_rows, 1, options, static_cast<std::int64_t>(seed), 1, [] {}).values;
}
