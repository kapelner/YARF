// The interface to R of yarf_studies.h. The functions of R that are called at each step run on R's main thread, and their errors end the study.
#include "yarf_forest.h"

#include "rcpp_convert.h"
#include "yarf_importance.h"
#include "yarf_options.h"
#include "yarf_studies.h"

using yarf_r::forest_of;

namespace {

yarf::Metric metric_called(const std::string& name) {
  static const char* const names[] = {"tpr", "fnr", "fpr", "tnr", "ppv", "fdr", "fomr", "npv"};  // in the order of yarf::Metric
  for (int m = 0; m < 8; m++) {
    if (name == names[m]) {
      return static_cast<yarf::Metric>(m);
    }
  }
  Rcpp::stop("there is no metric called %s", name);
}

// the columns x, y and p_pos
Rcpp::NumericMatrix matrix_of(const std::vector<yarf::RocPoint>& points) {
  Rcpp::NumericMatrix M(static_cast<int>(points.size()), 3);
  for (int i = 0; i < M.nrow(); i++) {
    M(i, 0) = points[i].x;
    M(i, 1) = points[i].y;
    M(i, 2) = points[i].p_pos;
  }
  return M;
}

}  // namespace

// `features` (from 1): the columns of the matrix to permute; none: y. `on_step`: an R function of the number of the permutation
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_permutation_test(SEXP forest, int num_classes, bool custom_cost, std::vector<int> features, int num_permutations,
                                double seed, Rcpp::Function on_step, int num_cores) {
  for (int& j : features) {
    j--;
  }
  const yarf::PermutationTest test = yarf::permutation_test(
      forest_of(forest), num_classes, custom_cost, features, num_permutations, static_cast<std::int64_t>(seed), num_cores,
      [&](int b) { on_step(b + 1); }, [] { Rcpp::checkUserInterrupt(); });
  return Rcpp::List::create(Rcpp::_["observed"] = test.observed, Rcpp::_["permuted"] = test.permuted,
                            Rcpp::_["p_value"] = test.p_value);
}

// `forest` need not be built. `on_step`: an R function of the matrix of the points so far (x, y, p_pos)
// [[Rcpp::export(rng = false)]]
Rcpp::NumericMatrix cpp_roc_search(SEXP forest, std::string x, std::string y, double use_proportion, double min_proportion,
                                   double desired_interval, double tolerance, bool fine_y, double seed, Rcpp::Function on_step, int num_cores) {
  yarf::RocOptions options;
  options.x = metric_called(x);
  options.y = metric_called(y);
  options.use_proportion = use_proportion;
  options.min_proportion = min_proportion;
  options.desired_interval = desired_interval;
  options.tolerance = tolerance;
  options.fine_y = fine_y;
  options.seed = static_cast<std::int64_t>(seed);
  return matrix_of(yarf::roc_search(
      forest_of(forest), options, num_cores, [&](const std::vector<yarf::RocPoint>& points) { on_step(matrix_of(points)); },
      [] { Rcpp::checkUserInterrupt(); }));
}

// [[Rcpp::export(rng = false)]]
std::vector<std::string> cpp_importance_types() { return yarf::importance_types(); }

// `groups`: for each the columns of the matrix (from 1). In the result, the most important one is first, and `group` is its number (from 1).
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_importance(SEXP forest, std::string type, Rcpp::List groups, int num_permutations, int num_subsamples, int subsample_size, double seed, int num_cores) {
  yarf::ImportanceOptions options;
  options.type = yarf::importance_type_called(type);
  options.groups = yarf_r::rows_from(groups);
  options.num_permutations = num_permutations;
  options.num_subsamples = num_subsamples;
  options.subsample_size = subsample_size;
  options.seed = static_cast<std::int64_t>(seed);
  const yarf::Importance result = yarf::importance(forest_of(forest), options, num_cores, [] { Rcpp::checkUserInterrupt(); });
  std::vector<int> group;
  std::vector<double> value, standard_error;
  for (const yarf::Importance::Group& of_group : result.groups) {
    group.push_back(of_group.number + 1);
    value.push_back(of_group.value);
    standard_error.push_back(of_group.standard_error);
  }
  return Rcpp::List::create(Rcpp::_["group"] = group, Rcpp::_["value"] = value, Rcpp::_["standard_error"] = standard_error, Rcpp::_["loss"] = result.loss,
                            Rcpp::_["unit"] = result.unit);
}

// the area under the curve through these points, in any order
// [[Rcpp::export(rng = false)]]
double cpp_simpson_auc(std::vector<double> x, std::vector<double> y) { return yarf::simpson_auc(x, y); }

// the pairs of features (from 1) and their counts, the most frequent first
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_rank_interactions(std::vector<int> counts, int p, bool without_self) {
  std::vector<int> first, second, count;
  for (const yarf::Interaction& interaction : yarf::rank_interactions(counts, p, without_self)) {
    first.push_back(interaction.first + 1);
    second.push_back(interaction.second + 1);
    count.push_back(interaction.count);
  }
  return Rcpp::List::create(Rcpp::_["first"] = first, Rcpp::_["second"] = second, Rcpp::_["count"] = count);
}

// `mtrys` and `nodesizes` belong together: one pair for each candidate. tolerance: 0, or the best forest stops at convergence. `on_step`: an R function of the number of
// trees and of forests. The forest in the result is a pointer as from cpp_forest_new().
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_tune(SEXP forest, std::vector<int> mtrys, std::vector<int> nodesizes, bool first_is_default, double tolerance, double seed,
                    Rcpp::Function on_step, int num_cores) {
  yarf::TuneOptions options;
  options.first_is_default = first_is_default;
  for (std::size_t c = 0; c < mtrys.size(); c++) {
    options.grid.push_back({mtrys[c], nodesizes.at(c)});
  }
  options.tolerance = tolerance;
  options.seed = static_cast<std::int64_t>(seed);
  yarf::Tuning tuning = yarf::tune(forest_of(forest), options, num_cores, [&](int trees, int forests) { on_step(trees, forests); }, [] { Rcpp::checkUserInterrupt(); });
  std::vector<int> num_trees;
  std::vector<double> errors, first_errors;
  for (const yarf::TuneCandidate& candidate : tuning.candidates) {
    num_trees.push_back(candidate.num_trees);
    errors.push_back(candidate.error);
    first_errors.push_back(candidate.first_error);
  }
  return Rcpp::List::create(Rcpp::_["num_trees"] = num_trees, Rcpp::_["errors"] = errors, Rcpp::_["first_errors"] = first_errors, Rcpp::_["best"] = tuning.best + 1, Rcpp::_["error"] = tuning.error,
                            Rcpp::_["optimism"] = tuning.optimism, Rcpp::_["forest"] = yarf_r::pointer_to(std::move(tuning.model)));
}

// what is tried if the user names no values, the default first
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_values_to_try(int n, int p, bool is_a_regression) {
  return Rcpp::List::create(Rcpp::_["mtry"] = yarf::mtrys_to_try(p, is_a_regression), Rcpp::_["nodesize"] = yarf::nodesizes_to_try(n, is_a_regression));
}
