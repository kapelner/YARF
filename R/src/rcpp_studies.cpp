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

// `features` (from 1): the columns of the matrix to permute; none: y
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_tree_exchange_test(SEXP forest, std::vector<int> features, int num_exchanges, double seed, int num_cores) {
  for (int& j : features) {
    j--;
  }
  yarf::ExchangeOptions options;
  options.num_exchanges = num_exchanges;
  options.seed = static_cast<std::int64_t>(seed);
  const yarf::PermutationTest test = yarf::tree_exchange_test(forest_of(forest), features, options, num_cores, [] { Rcpp::checkUserInterrupt(); });
  return Rcpp::List::create(Rcpp::_["observed"] = test.observed, Rcpp::_["permuted"] = test.permuted, Rcpp::_["p_value"] = test.p_value);
}

// groups: for each the columns of the matrix (from 1). on_round: an R function of the round and of how many are confirmed, rejected and tentative
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_select_features(SEXP forest, Rcpp::List groups, std::string type, double alpha, int max_rounds, int num_trees, double seed, Rcpp::Function on_round, int num_cores) {
  yarf::SelectOptions options;
  options.groups = yarf_r::rows_from(groups);
  options.type = yarf::importance_type_called(type);
  options.alpha = alpha;
  options.max_rounds = max_rounds;
  options.num_trees = num_trees;
  options.seed = static_cast<std::int64_t>(seed);
  const yarf::Selection result = yarf::select_features(forest_of(forest), options, num_cores,
      [&](int round, int confirmed, int rejected, int tentative) { on_round(round, confirmed, rejected, tentative); }, [] { Rcpp::checkUserInterrupt(); });
  return Rcpp::List::create(Rcpp::_["decision"] = std::vector<int>(result.decisions.begin(), result.decisions.end()), Rcpp::_["hits"] = result.hits, Rcpp::_["rounds"] = result.rounds,
                            Rcpp::_["importance"] = result.importance, Rcpp::_["highest_shadow"] = result.highest_shadow);
}

// `sets`: of columns of the original data, from 1
// [[Rcpp::export(rng = false)]]
std::vector<double> cpp_prevalence_on_paths(SEXP forest, Rcpp::List sets, int of_class, int num_cores) {
  return yarf::prevalence_on_paths(forest_of(forest), yarf_r::rows_from(sets), of_class, num_cores, [] { Rcpp::checkUserInterrupt(); });
}

// of_class: from 1; 0: all. The features of the sets are columns of the original data, from 1
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_stable_interactions(SEXP forest, int num_iterations, int num_bootstraps, int num_intersections, int depth, int of_class, double seed, int num_cores) {
  yarf::InteractionOptions options;
  options.num_iterations = num_iterations;
  options.num_bootstraps = num_bootstraps;
  options.num_intersections = num_intersections;
  options.depth = depth;
  options.of_class = of_class;
  options.seed = static_cast<std::int64_t>(seed);
  const yarf::StableInteractions result = yarf::stable_interactions(forest_of(forest), options, num_cores, [] { Rcpp::checkUserInterrupt(); });
  Rcpp::List features(result.sets.size());
  std::vector<double> stability, prevalence, by_chance;
  for (std::size_t s = 0; s < result.sets.size(); s++) {
    std::vector<int> numbers = result.sets[s].features;
    for (int& g : numbers) {
      g++;
    }
    features[s] = numbers;
    stability.push_back(result.sets[s].stability);
    prevalence.push_back(result.sets[s].prevalence);
    by_chance.push_back(result.sets[s].by_chance);
  }
  return Rcpp::List::create(Rcpp::_["features"] = features, Rcpp::_["stability"] = stability, Rcpp::_["prevalence"] = prevalence, Rcpp::_["by_chance"] = by_chance,
                            Rcpp::_["losses"] = result.losses, Rcpp::_["weights"] = result.weights);
}

// of all columns of the original data
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_negative_importances_test(SEXP forest, double seed, int num_cores) {
  const yarf::NegativeImportances test = yarf::negative_importances_test(forest_of(forest), {}, static_cast<std::int64_t>(seed), num_cores, [] { Rcpp::checkUserInterrupt(); });
  return Rcpp::List::create(Rcpp::_["importance"] = test.importance, Rcpp::_["p_value"] = test.p_values, Rcpp::_["num_negative"] = test.num_negative);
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

// [[Rcpp::export(rng = false)]]
bool cpp_importance_permutes(std::string type) { return yarf::permutes(yarf::importance_type_called(type)); }

// `groups`: for each the columns of the matrix (from 1). num_permutations 0, min_correlation NaN, min_cell_size 0: what is usual for the type. In the result, the most important one is first, and `group` is its number (from 1).
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_importance(SEXP forest, std::string type, Rcpp::List groups, int num_permutations, double min_correlation, int min_cell_size, int num_subsamples, int subsample_size, double seed, int num_cores) {
  yarf::ImportanceOptions options;
  options.type = yarf::importance_type_called(type);
  options.groups = yarf_r::rows_from(groups);
  options.num_permutations = num_permutations;
  options.min_correlation = min_correlation;
  options.min_cell_size = min_cell_size;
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

// The settings belong together: one of each for each candidate. sample_size 0, redraws 0 or 1, and -1 for the last four: as in the forest. tolerance: 0, or the best
// forest stops at convergence. `on_step`: an R function of the number of trees and of forests. The forest in the result is a pointer as from cpp_forest_new().
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_tune(SEXP forest, std::vector<int> mtrys, std::vector<int> nodesizes, std::vector<int> sample_sizes, std::vector<int> max_leaves, std::vector<int> redraws, std::vector<int> max_depths, std::vector<int> min_leaf_sizes, bool first_is_default, double tolerance,
                    double seed, Rcpp::Function on_step, int num_cores) {
  yarf::TuneOptions options;
  options.first_is_default = first_is_default;
  for (std::size_t c = 0; c < mtrys.size(); c++) {
    options.grid.push_back({mtrys[c], nodesizes.at(c), sample_sizes.at(c), max_leaves.at(c), redraws.at(c), max_depths.at(c), min_leaf_sizes.at(c)});
  }
  options.tolerance = tolerance;
  options.seed = static_cast<std::int64_t>(seed);
  yarf::Tuning tuning = yarf::tune(forest_of(forest), options, num_cores, [&](int trees, int forests) { on_step(trees, forests); }, [] { Rcpp::checkUserInterrupt(); });
  std::vector<int> rounds, num_trees;
  std::vector<double> errors, first_errors;
  for (const yarf::TuneCandidate& candidate : tuning.candidates) {
    rounds.push_back(candidate.round);
    num_trees.push_back(candidate.num_trees);
    errors.push_back(candidate.error);
    first_errors.push_back(candidate.first_error);
  }
  return Rcpp::List::create(Rcpp::_["round"] = rounds, Rcpp::_["num_trees"] = num_trees, Rcpp::_["errors"] = errors, Rcpp::_["first_errors"] = first_errors, Rcpp::_["best"] = tuning.best + 1,
                            Rcpp::_["error"] = tuning.error, Rcpp::_["optimism"] = tuning.optimism, Rcpp::_["forest"] = yarf_r::pointer_to(std::move(tuning.model)));
}

// what is tried if the user names no values, the default first. max_leaves and max_depth 0: no limit
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_values_to_try(int n, int p, int num_trees, bool is_a_regression) {
  return Rcpp::List::create(Rcpp::_["mtry"] = yarf::mtrys_to_try(p, is_a_regression), Rcpp::_["nodesize"] = yarf::nodesizes_to_try(n, is_a_regression),
                            Rcpp::_["sample_fraction"] = yarf::sample_fractions_to_try(num_trees), Rcpp::_["max_leaves"] = yarf::max_leaves_to_try(n),
                            Rcpp::_["max_depth"] = yarf::max_depths_to_try(), Rcpp::_["min_leaf_size"] = yarf::min_leaf_sizes_to_try(n));
}

// The combinations of these values, the default (one number for each setting) first if it is among them, and at most max_num. The numbers are as for cpp_tune().
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_combinations_to_try(std::vector<int> mtry, std::vector<int> nodesize, std::vector<int> sample_size, std::vector<int> max_leaves, std::vector<int> redraw_constant, std::vector<int> max_depth, std::vector<int> min_leaf_size,
                                      std::vector<int> usual, int max_num, double seed) {
  yarf::TuneValues values;
  values.mtrys = mtry;
  values.nodesizes = nodesize;
  values.sample_sizes = sample_size;
  values.max_leaves = max_leaves;
  values.redraw_constant = redraw_constant;
  values.max_depths = max_depth;
  values.min_leaf_sizes = min_leaf_size;
  values.usual = {usual.at(0), usual.at(1), usual.at(2), usual.at(3), usual.at(4), usual.at(5), usual.at(6)};
  std::vector<int> mtrys, nodesizes, sample_sizes, all_max_leaves, redraws, max_depths, min_leaf_sizes;
  for (const yarf::TuneSettings& settings : yarf::combinations_to_try(values, max_num, static_cast<std::int64_t>(seed))) {
    mtrys.push_back(settings.mtry);
    nodesizes.push_back(settings.nodesize);
    sample_sizes.push_back(settings.sample_size);
    all_max_leaves.push_back(settings.max_leaves);
    redraws.push_back(settings.redraw_constant);
    max_depths.push_back(settings.max_depth);
    min_leaf_sizes.push_back(settings.min_leaf_size);
  }
  return Rcpp::List::create(Rcpp::_["mtry"] = mtrys, Rcpp::_["nodesize"] = nodesizes, Rcpp::_["sample_size"] = sample_sizes, Rcpp::_["max_leaves"] = all_max_leaves,
                            Rcpp::_["redraw_constant"] = redraws, Rcpp::_["max_depth"] = max_depths, Rcpp::_["min_leaf_size"] = min_leaf_sizes);
}
