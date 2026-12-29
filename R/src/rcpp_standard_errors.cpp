// The interface to R of yarf_standard_errors.h
#include "yarf_forest.h"

#include "rcpp_convert.h"
#include "yarf_standard_errors.h"

namespace {

Rcpp::List list_of_errors(const yarf::StandardErrors& errors, int num_rows) {
  return Rcpp::List::create(Rcpp::_["values"] = Rcpp::NumericMatrix(num_rows, errors.num_outputs, errors.values.begin()), Rcpp::_["num_units"] = errors.num_units, Rcpp::_["num_trees"] = errors.num_trees,
                            Rcpp::_["num_negative"] = errors.num_negative, Rcpp::_["num_incomplete"] = errors.num_incomplete, Rcpp::_["calibration"] = static_cast<int>(errors.calibration));
}

yarf::StandardErrorOptions options_of(int method, bool calibrate) {
  yarf::StandardErrorOptions options;
  options.method = static_cast<yarf::StandardErrorMethod>(method);
  options.calibrate = calibrate;
  return options;
}

}  // namespace

// X: the matrix of the features. num_classes: 0 for a regression. method and calibration: the numbers of yarf::StandardErrorMethod and yarf::CalibrationResult. values: a column for each class
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_standard_errors(SEXP forest, Rcpp::NumericMatrix X, int num_classes, int method, bool calibrate, int num_cores) {
  yarf::ForestModel& model = yarf_r::forest_of(forest);
  if (X.ncol() != model.p()) {
    Rcpp::stop("the data has %d features but the forest has %d", X.ncol(), model.p());
  }
  return list_of_errors(yarf::standard_errors(model, X.begin(), X.nrow(), num_classes, options_of(method, calibrate), num_cores, [] { Rcpp::checkUserInterrupt(); }), X.nrow());
}

// The same for any other bagged predictions, for comparisons with other packages. predictions: rows x trees; samples: for each tree the observations (from 1) in its sample
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_standard_errors_of_predictions(Rcpp::NumericMatrix predictions, Rcpp::List samples, int n, bool replace, int method, bool calibrate, double seed, int num_cores) {
  const std::vector<std::vector<int>> rows = yarf_r::rows_from(samples);
  if (rows.size() != static_cast<std::size_t>(predictions.ncol()) || std::any_of(rows.begin(), rows.end(), [n](const std::vector<int>& sample) {
        return std::any_of(sample.begin(), sample.end(), [n](int row) { return row < 0 || row >= n; });
      })) {
    Rcpp::stop("there must be a sample of the observations 1, ..., n for each tree");
  }
  yarf::Resampling resampling;
  resampling.num_units = n;
  resampling.num_trees = predictions.ncol();
  resampling.replace = replace;
  resampling.units_of = [&](int b, std::vector<int>& units) { units = rows[b]; };
  const int num_rows = predictions.nrow();
  const double* from = predictions.begin();
  const yarf::TreePredictions some_rows = [&](int begin, int end, std::vector<double>& result) {
    result.clear();
    for (int b = 0; b < resampling.num_trees; b++) {
      const double* of_tree = from + static_cast<std::size_t>(b) * num_rows;
      result.insert(result.end(), of_tree + begin, of_tree + end);
    }
  };
  return list_of_errors(yarf::standard_errors(resampling, some_rows, num_rows, 1, options_of(method, calibrate), static_cast<std::int64_t>(seed), num_cores, [] { Rcpp::checkUserInterrupt(); }), num_rows);
}
