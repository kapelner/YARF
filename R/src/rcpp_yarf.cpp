// The interface to R of the forest. Only the files rcpp_*.cpp use R.
//
// The functions are called by the R code of the package, which has checked the arguments. They run on R's main thread. Rcpp turns C++ exceptions into
// errors of R. `forest` is always the pointer that cpp_forest_new() returned. Trees are counted from 0, as are the ids of nodes, but observations and
// features from 1.
#include "yarf_forest.h"

#include "yarf_custom_functions.h"

#include "rcpp_convert.h"
#include "yarf_data.h"
#include "yarf_leaves.h"
#include "yarf_oob.h"
#include "yarf_options.h"

#include <Rcpp.h>

#include "yarf_build_flags.h"

using yarf::ForestModel;
using yarf::Node;

namespace {

// throws if the user has interrupted R
void poll() { Rcpp::checkUserInterrupt(); }

ForestModel& get(SEXP forest) { return yarf_r::forest_of(forest); }

yarf::MatrixXd copy_matrix(const Rcpp::NumericMatrix& M) {
  return Eigen::Map<const yarf::MatrixXd>(M.begin(), M.nrow(), M.ncol());
}

void check_features(ForestModel& model, const Rcpp::NumericMatrix& X) {
  if (X.ncol() != model.p()) {
    Rcpp::stop("the data has %d features but the forest has %d", X.ncol(), model.p());
  }
}

// How samples are drawn, from what sampling_of() returns: replace, strata, by_class, stratum_sizes and clusters. Strata and clusters are counted from 1.
void set_sampling(yarf::Settings& settings, int sample_size, const Rcpp::List& sampling) {
  settings.sample_size = sample_size;
  settings.replace = Rcpp::as<bool>(sampling["replace"]);
  settings.poisson_bootstrap = Rcpp::as<bool>(sampling["poisson"]);
  settings.draws_by_node = Rcpp::as<bool>(sampling["draws_by_node"]);
  settings.row_numbers = Rcpp::as<std::vector<int>>(sampling["row_numbers"]);
  settings.max_bytes_for_updates = Rcpp::as<double>(sampling["max_bytes_for_updates"]);
  settings.stratify_by_class = Rcpp::as<bool>(sampling["by_class"]);
  settings.strata = Rcpp::as<std::vector<int>>(sampling["strata"]);
  settings.stratum_sizes = Rcpp::as<std::vector<int>>(sampling["stratum_sizes"]);
  settings.clusters = Rcpp::as<std::vector<int>>(sampling["clusters"]);
  for (std::vector<int>* groups : {&settings.strata, &settings.clusters, &settings.row_numbers}) {
    for (int& group : *groups) {
      group--;
    }
  }
}

}  // namespace

// A forest without trees. feature_columns: for each column of X the column of the original data it comes from (from 1). other_indices: an empty list if
// there are none. always_try: columns of X from 0. The seeds are whole numbers below 2^53, as R has no larger integers.
// feature_levels: for each feature the levels, if it is a factor whose levels are split in groups; an empty list if there is none.
// [[Rcpp::export(rng = false)]]
SEXP cpp_forest_new(Rcpp::NumericMatrix X, Rcpp::NumericVector y, Rcpp::NumericMatrix Xother,
                    std::vector<std::string> feature_names, std::vector<std::string> other_data_names,
                    std::vector<int> feature_columns, std::vector<std::string> feature_group_names,
                    Rcpp::List bootstrap_indices, Rcpp::List other_indices, Rcpp::NumericVector tree_seeds, double seed,
                    bool is_a_regression, int mtry, int nodesize, bool stop_at_convergence, double tolerance,
                    bool missing_by_quantile, int max_leaves, int trees_per_round, std::vector<double> weights, int sample_size, Rcpp::List sampling, double max_seconds,
                    double trim_alpha, double shrink_lambda,
                    int max_depth, int min_leaf_size, std::vector<double> class_weights, std::vector<double> feature_weights, std::vector<int> always_try,
                    Rcpp::List splitting, Rcpp::List feature_levels) {
  yarf::TrainingData data;
  data.n = X.nrow();
  data.p = X.ncol();
  data.is_a_regression = is_a_regression;
  data.X = copy_matrix(X);
  data.y = Eigen::Map<const yarf::VectorXd>(y.begin(), y.size());
  data.Xother = copy_matrix(Xother);
  data.feature_names = feature_names;
  data.other_data_names = other_data_names;
  data.weights = weights;
  data.class_weights = class_weights;
  for (R_xlen_t j = 0; j < feature_levels.size(); j++) {
    data.levels.push_back(Rcpp::as<std::vector<std::string>>(feature_levels[j]));
  }
  for (int& column : feature_columns) {
    column--;
  }
  data.feature_groups = yarf::feature_groups(feature_columns, static_cast<int>(feature_group_names.size()));
  data.feature_group_names = feature_group_names;
  if (y.size() != X.nrow() || Xother.nrow() != X.nrow()) {
    Rcpp::stop("X, y and Xother must have the same number of observations");
  }
  if (mtry < 0 || mtry > data.p) {  // 0: only custom splits
    Rcpp::stop("mtry must be in 0, ..., p");
  }
  if ((sample_size <= 0 && bootstrap_indices.size() != tree_seeds.size()) ||
      (other_indices.size() > 0 && other_indices.size() != tree_seeds.size())) {
    Rcpp::stop("there must be indices for every tree");
  }
  yarf::Settings settings;
  settings.mtry = mtry;
  settings.nodesize = nodesize;
  settings.stop_at_convergence = stop_at_convergence;
  settings.tolerance = tolerance;
  settings.missing_by_quantile = missing_by_quantile;
  settings.max_leaves = max_leaves;
  settings.trees_per_round = trees_per_round;
  settings.max_seconds = max_seconds;
  settings.trim_alpha = trim_alpha;
  settings.shrink_lambda = shrink_lambda;
  set_sampling(settings, sample_size, sampling);
  settings.max_depth = max_depth;
  settings.min_leaf_size = min_leaf_size;
  settings.feature_weights = feature_weights;
  settings.always_try = always_try;
  yarf_r::set_splitting(settings, splitting);
  const std::vector<std::int64_t> seeds(tree_seeds.begin(), tree_seeds.end());
  return yarf_r::pointer_to(std::unique_ptr<ForestModel>(new ForestModel(std::move(data), settings, yarf_r::rows_from(bootstrap_indices), yarf_r::rows_from(other_indices),
                                   seeds, static_cast<std::int64_t>(seed))));
}

// R finds the functions of the package only by the objects of NAMESPACE, not by names as text
// [[Rcpp::init]]
void force_symbols(DllInfo* dll) { R_forceSymbols(dll, TRUE); }

// a seed for each tree, from that of the model
// [[Rcpp::export(rng = false)]]
Rcpp::NumericVector cpp_tree_seeds(double seed, int num_trees) {
  const std::vector<std::int64_t> seeds = yarf::tree_seeds(static_cast<std::int64_t>(seed), num_trees);
  return Rcpp::NumericVector(seeds.begin(), seeds.end());
}

namespace {
std::vector<int> from_0(Rcpp::IntegerVector numbers) {
  std::vector<int> result(numbers.begin(), numbers.end());
  for (int& number : result) {
    number--;
  }
  return result;
}
}  // namespace

// the rows (from 1) in random order, from the seed of the model: the first ones are for validation. clusters: the cluster of each row, from 1, or empty
// [[Rcpp::export(rng = false)]]
Rcpp::IntegerVector cpp_validation_order(int n, double seed, Rcpp::IntegerVector clusters) {
  const std::vector<int> order = yarf::validation_order(n, static_cast<std::int64_t>(seed), from_0(clusters));
  return Rcpp::IntegerVector(order.begin(), order.end()) + 1;
}

// how many rows of this order are for validation, if `wanted` would be best but no cluster may be divided
// [[Rcpp::export(rng = false)]]
int cpp_validation_size(Rcpp::IntegerVector order, Rcpp::IntegerVector clusters, int wanted) {
  return yarf::validation_size(from_0(order), from_0(clusters), wanted);
}

// a list with the rows (from 1) of the sample of each tree. sampling: as for cpp_forest_new()
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_draw_samples(Rcpp::NumericVector y, bool is_a_regression, int sample_size, Rcpp::List sampling, Rcpp::NumericVector tree_seeds) {
  yarf::TrainingData data;
  data.n = static_cast<int>(y.size());
  data.is_a_regression = is_a_regression;
  data.y = Eigen::Map<const yarf::VectorXd>(y.begin(), y.size());
  yarf::Settings settings;
  set_sampling(settings, sample_size, sampling);
  const yarf::Sampler sampler(data, settings);
  std::vector<std::vector<int>> samples;
  for (double seed : tree_seeds) {
    samples.push_back(sampler.draw(static_cast<std::int64_t>(seed)));
  }
  return yarf_r::list_of(samples);
}

// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_defaults(int p, bool is_a_regression) {
  return Rcpp::List::create(Rcpp::_["mtry"] = yarf::default_mtry(p, is_a_regression),
                            Rcpp::_["nodesize"] = yarf::default_nodesize(is_a_regression),
                            Rcpp::_["num_trees"] = yarf::DEFAULT_NUM_TREES, Rcpp::_["max_trees"] = yarf::MAX_TREES);
}

// the weights of the classes 1, ..., num_classes that make all of them count the same. weights: of the observations, or none
// [[Rcpp::export(rng = false)]]
std::vector<double> cpp_balanced_class_weights(std::vector<double> y, int num_classes, std::vector<double> weights) {
  return yarf::balanced_class_weights(y, num_classes, weights);
}

// Replaces the custom functions with these names by those of cpp_compile_custom_functions(); NULL removes them
// [[Rcpp::export(rng = false)]]
void cpp_forest_set_hooks(SEXP forest, std::vector<std::string> names, SEXP compiled) {
  yarf::Hooks none;
  const yarf::Hooks& from = Rf_isNull(compiled) ? none : *Rcpp::XPtr<yarf::Hooks>(compiled).checked_get();
  get(forest).set_hooks([&](yarf::Hooks& hooks) {
    for (const std::string& name : names) {
      yarf::copy_hook(hooks, from, name);
    }
  });
}

// wait: return when the forest is finished, otherwise at once
// [[Rcpp::export(rng = false)]]
void cpp_forest_build(SEXP forest, int num_cores, bool wait) {
  ForestModel& model = get(forest);
  model.build(num_cores);
  if (wait) {
    model.wait(poll);
  }
}

// copies the trees `which` (from 1) of the forest `from` to the places `to`: see ForestModel::copy_tree()
// [[Rcpp::export(rng = false)]]
void cpp_forest_copy_trees(SEXP forest, SEXP from, std::vector<int> which, std::vector<int> to) {
  for (std::size_t k = 0; k < which.size(); k++) {
    get(forest).copy_tree(get(from), which[k] - 1, to.at(k) - 1);
  }
}

// Can the trees of such a forest be updated for other observations, as far as its settings and custom functions say?
// [[Rcpp::export(rng = false)]]
bool cpp_forest_is_plain(SEXP forest) { return get(forest).is_plain(); }

// Before the forest is built: its trees are updated from those of `from` where that is possible. kept: the rows (from 1) of `from` that are the first ones of this one. Is it possible?
// [[Rcpp::export(rng = false)]]
bool cpp_forest_update_from(SEXP forest, SEXP from, std::vector<int> kept) {
  for (int& row : kept) {
    row--;
  }
  return get(forest).update_from(get(from), kept);
}

// What was done then: see yarf::UpdateCounts. All are 0 if the trees were built. bytes: what the bounds for the next update take
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_forest_update_counts(SEXP forest) {
  const yarf::UpdateCounts& counts = get(forest).update_counts();
  return Rcpp::List::create(Rcpp::_["nodes"] = static_cast<double>(counts.nodes), Rcpp::_["confirmed"] = static_cast<double>(counts.confirmed),
                            Rcpp::_["searched"] = static_cast<double>(counts.searched), Rcpp::_["in_vain"] = static_cast<double>(counts.in_vain), Rcpp::_["bytes"] = static_cast<double>(get(forest).bytes_of_blocks()),
                            Rcpp::_["bytes_of_ranks"] = static_cast<double>(get(forest).ranks().bytes()), Rcpp::_["bytes_of_leaves"] = static_cast<double>(get(forest).bytes_of_oob_leaves()),
                            Rcpp::_["walked"] = static_cast<double>(counts.walked));
}

// waits until a forest that is being built is finished
// [[Rcpp::export(rng = false)]]
void cpp_forest_wait(SEXP forest) { get(forest).wait(poll); }

// How far the building is. completion_time: seconds since 1970; error: "" if there is none; gap: see yarf::Convergence
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_forest_status(SEXP forest) {
  ForestModel& model = get(forest);
  // building first: once it is false, the rest does not change any more
  const bool building = model.is_building();
  const yarf::Convergence convergence = model.convergence();
  return Rcpp::List::create(Rcpp::_["building"] = building, Rcpp::_["num_trees_completed"] = model.progress(),
                            Rcpp::_["stopped"] = model.stopped(), Rcpp::_["converged"] = model.converged(), Rcpp::_["out_of_time"] = model.out_of_time(), Rcpp::_["pruned_by_hand"] = model.pruned_by_hand(),
                            Rcpp::_["completion_time"] = model.completion_time_ms() / 1000,
                            Rcpp::_["error"] = model.error(),
                            Rcpp::_["gap"] = yarf::is_missing(convergence.gap) ? NA_REAL : convergence.gap,
                            Rcpp::_["num_trees_needed"] = convergence.num_trees_needed == 0 ? NA_INTEGER : convergence.num_trees_needed);
}

// [[Rcpp::export(rng = false)]]
void cpp_forest_stop(SEXP forest) { get(forest).stop_building(); }

// [[Rcpp::export(rng = false)]]
void cpp_forest_track_oob_costs(SEXP forest, bool on) { get(forest).track_oob_costs(on); }

// [[Rcpp::export(rng = false)]]
std::vector<double> cpp_forest_oob_costs_by_iteration(SEXP forest) { return get(forest).oob_costs_by_iteration(); }

// how many trees the last of these costs is for
// [[Rcpp::export(rng = false)]]
int cpp_forest_num_trees_of_last_cost(SEXP forest) { return get(forest).num_trees_of_last_cost(); }

// a matrix with a column for each number of a prediction
// [[Rcpp::export(rng = false)]]
Rcpp::NumericMatrix cpp_forest_predict(SEXP forest, Rcpp::NumericMatrix X, int num_cores) {
  ForestModel& model = get(forest);
  check_features(model, X);
  int num_outputs = 1;
  const std::vector<double> y_hats = model.predict(X.begin(), X.nrow(), num_cores, poll, &num_outputs);
  return Rcpp::NumericMatrix(X.nrow(), num_outputs, y_hats.begin());
}

// how many numbers a tree predicts for an observation; NA if there is no tree yet
// [[Rcpp::export(rng = false)]]
int cpp_forest_num_outputs(SEXP forest) {
  ForestModel& model = get(forest);
  return model.progress() == 0 ? NA_INTEGER : model.num_outputs();
}

// as cpp_forest_predict(); NaN for the rows for which no tree passes the custom function predict_if
// [[Rcpp::export(rng = false)]]
Rcpp::NumericMatrix cpp_forest_predict_if(SEXP forest, Rcpp::NumericMatrix X, int num_cores) {
  ForestModel& model = get(forest);
  check_features(model, X);
  int num_outputs = 1;
  const std::vector<double> y_hats = model.predict_if(X.begin(), X.nrow(), num_cores, poll, &num_outputs);
  return Rcpp::NumericMatrix(X.nrow(), num_outputs, y_hats.begin());
}

// `rows` (from 1): only these rows, or NULL. `custom_cost`: summarize the custom out-of-bag cost. shares and calibration_method: see yarf::ClassThreshold
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_forest_oob_summary(SEXP forest, int num_classes, Rcpp::Nullable<Rcpp::IntegerVector> rows, bool custom_cost,
                                  std::vector<double> shares, int calibration_method, int num_cores) {
  std::vector<int> from_0;
  if (rows.isNotNull()) {
    for (int row : Rcpp::IntegerVector(rows)) {
      from_0.push_back(row - 1);
    }
  }
  const yarf::OobSummary s =
      yarf::oob_summary(get(forest), num_classes, rows.isNotNull() ? &from_0 : nullptr, custom_cost, num_cores, poll,
                        yarf::ClassThreshold{shares, static_cast<yarf::CalibrationMethod>(calibration_method)});
  return Rcpp::List::create(
      Rcpp::_["num_missing"] = s.num_missing, Rcpp::_["num_outputs"] = s.num_outputs, Rcpp::_["y_hat"] = s.y_hat, Rcpp::_["residuals"] = s.residuals, Rcpp::_["l1"] = s.l1,
      Rcpp::_["l2"] = s.l2, Rcpp::_["pseudo_rsq"] = s.pseudo_rsq, Rcpp::_["rmse"] = s.rmse, Rcpp::_["mae"] = s.mae,
      Rcpp::_["costs"] = s.costs, Rcpp::_["total_cost"] = s.total_cost, Rcpp::_["average_cost"] = s.average_cost,
      Rcpp::_["median_cost"] = s.median_cost, Rcpp::_["confusion"] = s.confusion, Rcpp::_["model_errors"] = s.model_errors,
      Rcpp::_["use_errors"] = s.use_errors, Rcpp::_["misclassification"] = s.misclassification);
}

// The probabilities of the classes 1, ..., num_classes, a column for each. only_if: only with the trees that pass the custom function predict_if
// [[Rcpp::export(rng = false)]]
Rcpp::NumericMatrix cpp_forest_probabilities(SEXP forest, Rcpp::NumericMatrix X, int num_classes, bool only_if, int num_cores) {
  ForestModel& model = get(forest);
  check_features(model, X);
  const std::vector<double> p = only_if ? model.class_probabilities_if(X.begin(), X.nrow(), num_classes, num_cores, poll)
                                        : model.class_probabilities(X.begin(), X.nrow(), num_classes, num_cores, poll);
  return Rcpp::NumericMatrix(X.nrow(), num_classes, p.begin());
}

// Out of bag, with their scores: see yarf::ProbabilitySummary. `rows` (from 1): only these rows, or NULL
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_forest_oob_probabilities(SEXP forest, int num_classes, Rcpp::Nullable<Rcpp::IntegerVector> rows, int calibration_method, double seed, int num_cores) {
  std::vector<int> from_0;
  if (rows.isNotNull()) {
    for (int row : Rcpp::IntegerVector(rows)) {
      from_0.push_back(row - 1);
    }
  }
  const yarf::ProbabilitySummary s = yarf::oob_probabilities(get(forest), num_classes, rows.isNotNull() ? &from_0 : nullptr, num_cores, poll,
                                                                static_cast<yarf::CalibrationMethod>(calibration_method), static_cast<std::int64_t>(seed));
  return Rcpp::List::create(Rcpp::_["probabilities"] = Rcpp::NumericMatrix(static_cast<int>(s.probabilities.size()) / num_classes, num_classes, s.probabilities.begin()),
                            Rcpp::_["log_score"] = s.log_score, Rcpp::_["brier_score"] = s.brier_score, Rcpp::_["num_impossible"] = s.num_impossible);
}

// NaN for trees that are not completed and, if only_oob, where an observation is not out of bag
// [[Rcpp::export(rng = false)]]
Rcpp::NumericVector cpp_forest_predict_all_trees(SEXP forest, Rcpp::NumericMatrix X, bool only_oob, int num_cores) {
  ForestModel& model = get(forest);
  check_features(model, X);
  if (only_oob && X.nrow() != model.n()) {
    Rcpp::stop("out-of-bag predictions are for the training data");
  }
  // observations x trees x the numbers of a prediction, if there are several
  const int num_outputs = model.num_outputs();
  Rcpp::NumericVector y_hats(static_cast<R_xlen_t>(X.nrow()) * model.num_trees() * num_outputs);
  y_hats.attr("dim") = num_outputs == 1 ? Rcpp::IntegerVector::create(X.nrow(), model.num_trees())
                                        : Rcpp::IntegerVector::create(X.nrow(), model.num_trees(), num_outputs);
  model.predict_all_trees(X.begin(), X.nrow(), only_oob, y_hats.begin(), num_cores, poll, num_outputs);
  return y_hats;
}

// observations x trees: the id of the leaf; -1 where cpp_forest_predict_all_trees() has NaN
// [[Rcpp::export(rng = false)]]
Rcpp::IntegerMatrix cpp_forest_node_ids(SEXP forest, Rcpp::NumericMatrix X, bool only_oob, int num_cores) {
  ForestModel& model = get(forest);
  check_features(model, X);
  Rcpp::IntegerMatrix ids(X.nrow(), model.num_trees());
  model.predict_node_ids(X.begin(), X.nrow(), only_oob, ids.begin(), num_cores, poll);
  return ids;
}

// All nodes of tree t (from 0), parents first and left before right; ids are those of cpp_forest_node_ids(). Features are counted from 1.
// left_levels: the names of the levels that go left if those of a factor are split in groups, otherwise NULL. custom_features and custom_values: of the custom splits, NULL for all other nodes. The split_attribute of a custom split is NA.
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_tree_nodes(SEXP forest, int t) {
  yarf::Tree& tree = get(forest).tree(t);
  std::vector<int> id, parent, left, right, depth, split_attribute, size;
  std::vector<std::string> location;
  std::vector<bool> is_leaf, split_on_missing, send_missing_data_right;
  std::vector<double> split_value, y_pred, cost, parent_cost;
  Rcpp::List custom_features(tree.nodes.size()), custom_values(tree.nodes.size()), left_levels(tree.nodes.size());
  R_xlen_t num = 0;
  std::vector<std::pair<const Node*, std::string>> todo(1, std::make_pair(tree.root, std::string()));
  while (!todo.empty()) {
    const Node& node = *todo.back().first;
    const std::string at = todo.back().second;
    todo.pop_back();
    id.push_back(node.id);
    parent.push_back(node.parent == nullptr ? NA_INTEGER : node.parent->id);
    left.push_back(node.is_leaf ? NA_INTEGER : node.left->id);
    right.push_back(node.is_leaf ? NA_INTEGER : node.right->id);
    location.push_back(at.empty() ? "P" : at);
    depth.push_back(node.depth);
    is_leaf.push_back(node.is_leaf);
    const bool custom = !node.is_leaf && node.custom_split != nullptr;
    split_attribute.push_back(node.is_leaf || custom ? NA_INTEGER : node.split_attribute + 1);
    split_value.push_back(node.is_leaf || custom || node.split_on_missing ? NA_REAL : node.split_value);
    if (custom) {
      const std::vector<int>& features = node.custom_split->features;
      custom_features[num] = Rcpp::IntegerVector(Rcpp::IntegerVector(features.begin(), features.end()) + 1);
      custom_values[num] = Rcpp::wrap(node.custom_split->values);
    }
    if (!node.is_leaf && !node.left_levels.empty()) {
      left_levels[num] = yarf_r::names_of_levels(*tree.data, node.split_attribute, node.left_levels);
    }
    num++;
    split_on_missing.push_back(node.split_on_missing);
    send_missing_data_right.push_back(node.send_missing_data_right);
    y_pred.push_back(yarf::is_missing(node.y_pred) ? NA_REAL : node.y_pred);
    cost.push_back(node.cost());
    parent_cost.push_back(node.parentCost());
    size.push_back(node.nodeSize());
    if (!node.is_leaf) {
      todo.push_back(std::make_pair(node.right, at + "R"));
      todo.push_back(std::make_pair(node.left, at + "L"));
    }
  }
  // pruning leaves nodes behind that are in no tree. The class makes as.data.frame() take a list as one column.
  if (num < custom_features.size()) {
    custom_features.erase(custom_features.begin() + num, custom_features.end());
    custom_values.erase(custom_values.begin() + num, custom_values.end());
    left_levels.erase(left_levels.begin() + num, left_levels.end());
  }
  custom_features.attr("class") = custom_values.attr("class") = left_levels.attr("class") = "AsIs";
  return Rcpp::List::create(
      Rcpp::_["id"] = id, Rcpp::_["parent"] = parent, Rcpp::_["left"] = left, Rcpp::_["right"] = right,
      Rcpp::_["location"] = location, Rcpp::_["depth"] = depth, Rcpp::_["is_leaf"] = is_leaf,
      Rcpp::_["split_attribute"] = split_attribute, Rcpp::_["split_value"] = split_value,
      Rcpp::_["split_on_missing"] = split_on_missing, Rcpp::_["send_missing_data_right"] = send_missing_data_right,
      Rcpp::_["y_pred"] = y_pred, Rcpp::_["cost"] = cost, Rcpp::_["parent_cost"] = parent_cost, Rcpp::_["size"] = size,
      Rcpp::_["custom_features"] = custom_features, Rcpp::_["custom_values"] = custom_values, Rcpp::_["left_levels"] = left_levels);
}

// for each training observation, is it out of bag for tree t (from 0)?
// [[Rcpp::export(rng = false)]]
Rcpp::LogicalVector cpp_forest_is_oob(SEXP forest, int t) {
  const std::vector<char>& is_oob = get(forest).tree(t).is_oob;
  return Rcpp::LogicalVector(is_oob.begin(), is_oob.end());
}

// the training observations (from 1) in a node
// [[Rcpp::export(rng = false)]]
Rcpp::IntegerVector cpp_node_indices(SEXP forest, int t, int id) {
  yarf::Tree& tree = get(forest).tree(t);
  if (id < 0 || id >= static_cast<int>(tree.nodes.size())) {
    Rcpp::stop("there is no such node");
  }
  const std::vector<int> rows = tree.nodes[id]->indices();
  Rcpp::IntegerVector indices(rows.begin(), rows.end());
  return indices + 1;
}

// what a completed tree was grown from (rows from 1): its sample, or of an honest tree the half that chose the splits; the other indices, or the half that estimated the leaves; and which rows are out of bag
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_samples_of_tree(SEXP forest, int t) {
  const yarf::Tree& tree = get(forest).tree(t);
  const Rcpp::IntegerVector sample(tree.bootstrap_indices.begin(), tree.bootstrap_indices.end()), others(tree.other_indices.begin(), tree.other_indices.end());
  return Rcpp::List::create(Rcpp::_["bootstrap_indices"] = sample + 1, Rcpp::_["other_indices"] = others + 1, Rcpp::_["is_oob"] = Rcpp::LogicalVector(tree.is_oob.begin(), tree.is_oob.end()));
}

// the other_indices (from 1) of the tree that are in a node
// [[Rcpp::export(rng = false)]]
Rcpp::IntegerVector cpp_node_other_indices(SEXP forest, int t, int id) {
  yarf::Tree& tree = get(forest).tree(t);
  if (id < 0 || id >= static_cast<int>(tree.nodes.size())) {
    Rcpp::stop("there is no such node");
  }
  const std::vector<int> rows = tree.nodes[id]->other_node_indices();
  Rcpp::IntegerVector indices(rows.begin(), rows.end());
  return indices + 1;
}

// the texts of the custom print functions for the nodes `ids` of tree t
// [[Rcpp::export(rng = false)]]
std::vector<std::string> cpp_tree_node_texts(SEXP forest, int t, std::vector<int> ids) {
  ForestModel& model = get(forest);
  yarf::Tree& tree = model.tree(t);
  std::vector<std::string> texts;
  for (int id : ids) {
    texts.push_back(model.print_at(*tree.nodes.at(id)));
  }
  return texts;
}

// for each tree the number of nodes, of leaves and the largest depth; NA for trees that are not completed
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_forest_tree_sizes(SEXP forest) {
  ForestModel& model = get(forest);
  Rcpp::IntegerVector num_nodes(model.num_trees(), NA_INTEGER), num_leaves(model.num_trees(), NA_INTEGER),
      max_depths(model.num_trees(), NA_INTEGER);
  for (int t = 0; t < model.num_trees(); t++) {
    if (!model.completed(t)) {
      continue;
    }
    const ForestModel::TreeShape shape = model.shape_of(t);
    num_nodes[t] = shape.num_nodes;
    num_leaves[t] = shape.num_leaves;
    max_depths[t] = shape.max_depth;
  }
  return Rcpp::List::create(Rcpp::_["num_nodes"] = num_nodes, Rcpp::_["num_leaves"] = num_leaves,
                            Rcpp::_["max_depths"] = max_depths);
}

// for each feature the number of splits on it, or of trees that split on it
// [[Rcpp::export(rng = false)]]
std::vector<int> cpp_forest_attribute_counts(SEXP forest, bool by_tree) { return get(forest).attribute_counts(by_tree); }

// features x features, only the upper triangle: see ForestModel::interaction_counts()
// [[Rcpp::export(rng = false)]]
Rcpp::IntegerMatrix cpp_forest_interaction_counts(SEXP forest) {
  ForestModel& model = get(forest);
  const std::vector<int> counts = model.interaction_counts();
  return Rcpp::IntegerMatrix(model.p(), model.p(), counts.begin());
}

// path: observations x trees, the way to the leaf as "LRT"; vals: for each observation and tree the costs of the nodes on it
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_forest_proximity(SEXP forest, Rcpp::NumericMatrix X, int num_cores) {
  ForestModel& model = get(forest);
  check_features(model, X);
  const int n = X.nrow(), num_trees = model.num_trees();
  std::vector<std::string> paths;
  std::vector<std::vector<double>> costs;
  model.proximity(X.begin(), n, paths, costs, num_cores, poll);
  Rcpp::CharacterMatrix path(n, num_trees);
  std::copy(paths.begin(), paths.end(), path.begin());
  Rcpp::List vals(n);
  for (int i = 0; i < n; i++) {
    Rcpp::List by_tree(num_trees);
    for (int t = 0; t < num_trees; t++) {
      by_tree[t] = costs[static_cast<std::size_t>(t) * n + i];
    }
    vals[i] = by_tree;
  }
  return Rcpp::List::create(Rcpp::_["path"] = path, Rcpp::_["vals"] = vals);
}

// Trims all trees with alpha and shrinks them with lambda; 0: not. See ForestModel::change_all_leaves()
// [[Rcpp::export(rng = false)]]
void cpp_forest_change_leaves(SEXP forest, double alpha, double lambda, int num_cores) { get(forest).change_all_leaves(alpha, lambda, num_cores); }

// the out-of-bag errors of the forest with each of these alphas and lambdas, which belong together. The forest stays as it is.
// [[Rcpp::export(rng = false)]]
std::vector<double> cpp_forest_errors_of_leaves(SEXP forest, std::vector<double> alphas, std::vector<double> lambdas, int num_cores) {
  std::vector<yarf::LeafSettings> settings;
  for (std::size_t k = 0; k < alphas.size(); k++) {
    settings.push_back(yarf::LeafSettings{alphas[k], lambdas.at(k)});
  }
  yarf::check_leaves_can_change(get(forest).data(), get(forest).current_hooks(), get(forest).settings().split_rule,
                                *std::max_element(alphas.begin(), alphas.end()) > 0);
  return yarf::errors_of_leaves(get(forest), settings, num_cores, poll);
}

// prunes these trees (from 0, which must exist) with the custom function prune_if; those that are not completed are left out
// [[Rcpp::export(rng = false)]]
void cpp_forest_prune(SEXP forest, std::vector<int> trees) {
  ForestModel& model = get(forest);
  for (int t : trees) {
    if (model.completed(t)) {
      model.prune(t);
    }
  }
}

// [[Rcpp::export(rng = false)]]
Rcpp::RawVector cpp_forest_serialize(SEXP forest) {
  const std::vector<unsigned char> bytes = get(forest).serialize();
  return Rcpp::RawVector(bytes.begin(), bytes.end());
}

// puts saved trees into a new forest with the same data, settings and custom functions
// [[Rcpp::export(rng = false)]]
void cpp_forest_deserialize(SEXP forest, Rcpp::RawVector bytes) {
  get(forest).deserialize(bytes.begin(), static_cast<std::size_t>(bytes.size()));
}

// is this pointer dead, as after loading a model from a file?
// [[Rcpp::export(rng = false)]]
bool cpp_forest_is_dead(SEXP forest) { return TYPEOF(forest) != EXTPTRSXP || R_ExternalPtrAddr(forest) == nullptr; }

// how the package was compiled, see configure, and which kernels this processor uses
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_build_info() {
  return Rcpp::List::create(Rcpp::_["portable"] = std::string(YARF_BUILD_PORTABLE) == "1",
                            Rcpp::_["link_time_optimization"] = std::string(YARF_BUILD_LTO) == "1",
                            Rcpp::_["profile_guided_optimization"] = YARF_BUILD_PGO, Rcpp::_["flags"] = YARF_BUILD_FLAGS,
                            Rcpp::_["compiler"] = __VERSION__, Rcpp::_["kernels"] = yarf::kernels().name);
}
