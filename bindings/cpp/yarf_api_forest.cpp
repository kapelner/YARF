// What is known of a model and its trees: progress, out-of-bag results, nodes, and the text of its summary. And the changes of its trees
#include "yarf_forest.h"

#include "yarf_api_internal.hpp"
#if __has_include("yarf_build_flags.h")
#include "yarf_build_flags.h"
#endif
#include "yarf_leaves.h"
#include "yarf_oob.h"
#include "yarf_plots.h"
#include "yarf_studies.h"

#include <cmath>

namespace yarf {
namespace api {

Value limits_or_none(double low, double high) { return is_missing(low) || is_missing(high) ? Value() : Value::numbers_of({low, high}); }

namespace {

// a number as cat() of R shows it: at most 7 digits, and in the shorter one of both notations
std::string forest_cat(double x) {
  if (!std::isfinite(x) || x == 0) {
    return significant(x, 7);
  }
  char text[64];
  std::snprintf(text, sizeof text, "%.6e", x);
  const std::string all = text;
  const std::size_t e = all.find('e');
  std::string digits = all.substr(0, e);
  digits.erase(digits.find_last_not_of('0') + 1);
  if (!std::isdigit(static_cast<unsigned char>(digits.back()))) {
    digits.pop_back();  // the decimal mark
  }
  const int exponent = std::atoi(all.c_str() + e + 1), sign = x < 0 ? 1 : 0;
  const int num_digits = static_cast<int>(digits.size()) - sign - (static_cast<int>(digits.size()) - sign > 1 ? 1 : 0);
  const int right = std::max(0, num_digits - 1 - exponent);
  const int fixed = std::max(exponent, 0) + 1 + (right > 0 ? right + 1 : 0);
  const int scientific = num_digits + (num_digits > 1 ? 1 : 0) + (std::abs(exponent) >= 100 ? 5 : 4);
  if (fixed > scientific) {
    return digits + all.substr(e);
  }
  std::snprintf(text, sizeof text, "%.*f", right, x);
  return text;
}
std::string forest_cat(double x, int decimals) { return forest_cat(round_half_even(x, decimals)); }

ErrorKind forest_error_kind(const Core& core) { return core.has_script("oob_cost") ? ErrorKind::CUSTOM : core.is_a_regression() ? ErrorKind::REGRESSION : ErrorKind::CLASSIFICATION; }

Value forest_curve(const Curve& curve) {
  if (curve.x.empty()) {
    return Value();
  }
  return Value::list()
      .add("x", Value::numbers_of(curve.x))
      .add("y", Value::numbers_of(curve.y))
      .add("x_limits", limits_or_none(curve.x_limits.low, curve.x_limits.high))
      .add("y_limits", limits_or_none(curve.y_limits.low, curve.y_limits.high));
}

int forest_tree(const Core& core, const Reader& read) {
  if (!read.given("tree")) {
    refuse("'tree' is needed: the number of a tree.");
  }
  const std::vector<int> tree = read.indices("tree", core.forest->num_trees(), "trees");
  if (tree.size() != 1) {
    refuse("'tree' must be one number.");
  }
  return tree[0];
}

Value forest_flags(const std::vector<char>& flags) { return Value::array(Value::Kind::FLAG, flags); }

}  // namespace

// --- while it is built ---

Results Model::status() const {
  const ForestModel& forest = *core().forest;
  // building first: once it is false, the rest does not change any more
  const bool building = forest.is_building();
  const Convergence convergence = forest.convergence();
  return Value::list()
      .add("building", Value::flag(building))
      .add("num_trees_completed", Value::whole(forest.progress()))
      .add("stopped", Value::flag(forest.stopped()))
      .add("converged", Value::flag(forest.converged()))
      .add("out_of_time", Value::flag(forest.out_of_time()))
      .add("pruned_by_hand", Value::flag(forest.pruned_by_hand()))
      .add("completion_time", Value::number(forest.completion_time_ms() / 1000))
      .add("error", Value::text(forest.error()))
      .add("gap", Value::number(convergence.gap))
      .add("num_trees_needed", Value::whole(convergence.num_trees_needed == 0 ? MISSING : convergence.num_trees_needed));
}

Results Model::progress(const Arguments& arguments, const Caller& caller) const {
  const Reader read(arguments, "YARF_progress()");
  const bool tell = read.flag("console_message", false);
  read.finish();
  const Core& core = this->core();
  const Results status = this->status();
  const double completed = status.at("num_trees_completed").as_number(), gap = status.at("gap").as_number(), needed = status.at("num_trees_needed").as_number();
  const bool converged = status.at("converged").as_flag(), out_of_time = status.at("out_of_time").as_flag();
  const int num_trees = core.forest->num_trees();
  const double tolerance = core.used.at("tolerance").as_number();
  const bool until_convergence = core.used.at("fit_until_convergence").as_flag();
  const double progress = completed / num_trees;
  const double elapsed = ((progress < 1 && !out_of_time ? seconds_since_1970() : status.at("completion_time").as_number()) - core.started) / 60;
  Value remaining;
  std::string text;
  if (out_of_time) {
    text = "The time for this model (max_seconds = " + forest_cat(core.used.at("max_seconds").as_number()) +
           concat(") was over after ", completed, " of at most ", num_trees, " trees.\nWith the same seed, num_trees = ", completed, " and no time limit give the same forest.\n");
  } else if (status.at("stopped").as_flag() && !converged) {
    text = until_convergence ? concat("Construction of this model was halted at ", completed, " trees.\n")
                             : concat("Construction of this model was halted at ", completed, " trees before all ", num_trees, " trees were constructed.\n");
  } else if (converged) {
    text = concat("This model converged in ", completed, " ",
                  is_missing(gap) ? "trees (as decided by the convergence_script)\nwithin"
                                  : "trees (estimated gap to infinitely many trees: " + significant(gap, 2) + " with tolerance " + forest_cat(tolerance) + ")\nwithin",
                  " ", forest_cat(elapsed, 1), " min.\n");
  } else {
    if (completed >= 1 && progress < 1) {
      double expected = num_trees;
      if (until_convergence && !is_missing(needed)) {
        expected = std::min(expected, std::max(needed, completed));
      }
      remaining = Value::number(elapsed * expected / completed - elapsed);
    }
    text = concat(completed, " / ", num_trees, " trees completed (", forest_cat(progress * 100, 1), "% done in ", forest_cat(elapsed, 1), "min).\n");
    if (!remaining.is_none()) {
      text += "Estimated time until completion: " + forest_cat(remaining.as_number(), 1) + "min.\n";
    } else if (progress < 1) {
      text += "No time estimate for completion until the first tree is constructed.\n";
    }
    if (until_convergence && !is_missing(needed)) {
      text += "Not converged: the estimated gap to infinitely many trees is " + significant(gap, 2) + ". A tolerance of " + forest_cat(tolerance) + concat(" needs about ", needed, " trees.\n");
    }
  }
  Results result = Value::list();
  result.add("num_trees_completed", Value::whole(completed))
      .add("progress", Value::number(progress))
      .add("done", Value::flag(progress == 1))
      .add("time_elapsed_in_min", Value::number(elapsed))
      .add("time_remaining_estimate", remaining);
  if (until_convergence) {
    result.add("gap", Value::number(gap)).add("num_trees_needed", Value::whole(needed));
  }
  const std::string& error = status.at("error").as_text();
  if (!error.empty()) {
    warn(caller, "The construction of this model failed: " + error);
  }
  if (tell) {
    print(caller, text);
  }
  result.add("text", Value::text(text));
  return result;
}

void Model::wait(const Caller& caller) const {
  const Core& core = this->core();
  core.forest->wait(poll_of(caller));
  check_output_names(core);
}

void Model::stop() const { core().forest->stop_building(); }

void Model::track_oob_costs(bool on) const { core().forest->track_oob_costs(on); }

Results Model::convergence(const Arguments& arguments, const Caller& caller) const {
  const Core& core = this->core();
  const Reader read(arguments, "YARF_convergence()");
  const int trail = read.count("trail_pts", 50, 0);
  read.finish();
  const std::vector<double> costs = core.forest->oob_costs_by_iteration();
  const int num_costs = static_cast<int>(costs.size()), last = core.forest->num_trees_of_last_cost();
  std::vector<double> num_trees;
  for (int k = 0; k < num_costs; k++) {
    num_trees.push_back(last - num_costs + k + 1);
  }
  Results result = Value::list();
  result.add("oob_cost_by_iteration", Value::numbers_of(costs)).add("num_trees", Value::array(Value::Kind::WHOLE, num_trees));
  if (num_costs > 0) {
    const ErrorCurve curve = error_curve(costs, last, trail, forest_error_kind(core));
    result.add("all", forest_curve(curve.all)).add("recent", forest_curve(curve.recent));
    result.add("labels", Value::list()
                             .add("title", Value::text(curve.labels.title))
                             .add("subtitle", Value::text(curve.labels.subtitle))
                             .add("x", Value::text(curve.labels.x))
                             .add("y", Value::text(curve.labels.y)));
  }
  if (num_costs == 0 && !core.forest->is_building()) {
    print(caller, "There are no errors to plot: with a custom aggregation they are only computed while this function runs, and the model is complete.\n");
  }
  warn_of_votes(*corrections_, "The error after each tree is", caller);
  return result;
}

// --- what is in it ---

Results Model::describe() const {
  const Core& core = this->core();
  const ForestModel& forest = *core.forest;
  const Settings& settings = forest.settings();
  Results result = core.used;
  for (const CustomFunctionSpec& spec : custom_function_specs()) {
    const std::vector<std::string>& of_fit = fit_arguments();
    if (std::find(of_fit.begin(), of_fit.end(), spec.argument) != of_fit.end()) {
      const auto script = core.scripts.find(spec.hook);
      result.add(spec.argument, script == core.scripts.end() ? Value() : Value::text(script->second));
    }
  }
  std::vector<std::string> factors;
  for (const DataColumn& column : core.columns) {
    if (!column.levels.empty()) {
      factors.push_back(column.name);
    }
  }
  std::vector<double> tree_seeds(core.tree_seeds.begin(), core.tree_seeds.end());
  result.add("shared_scripts", core.shared_scripts.empty() ? Value() : Value::text(core.shared_scripts))
      .add("pred_type", Value::text(core.is_a_regression() ? "regression" : "classification"))
      .add("t0", Value::number(core.started))
      .add("y_levels", core.is_a_regression() ? Value() : Value::texts_of(core.y_levels))
      .add("num_y_levels", Value::whole(core.num_classes()))
      .add("n", Value::whole(forest.n()))
      .add("p", Value::whole(forest.p()))
      .add("training_data_features", Value::texts_of(feature_names()))
      .add("predictors_which_are_factors", Value::texts_of(factors))
      .add("validation_test_indices", Value::array(Value::Kind::INDEX, validation_order(forest.n(), core.seed, groups_that_stay(core))))
      .add("mtry_used", Value::whole(settings.mtry))
      .add("nodesize_used", Value::whole(settings.nodesize))
      .add("class_weights_used", forest.data().class_weights.empty() ? Value() : Value::numbers_of(forest.data().class_weights))
      .add("sample_size", forest.draws_samples() ? Value::whole(settings.sample_size) : Value())
      .add("tree_seeds", Value::numbers_of(std::move(tree_seeds)))
      .add("model_seed", Value::number(static_cast<double>(core.seed)))
      .add("pruning", core.pruning)
      .add("shrinkage", core.shrinkage);
  return result;
}

Value Model::data() const { return table_of(columns_with_values(core())); }

Value Model::features() const {
  const TrainingData& data = core().forest->data();
  return Value::numbers_of(std::vector<double>(data.X.data(), data.X.data() + data.X.size())).set_dim({data.n, data.p}, {{}, data.feature_names});
}

Value Model::responses() const {
  const Core& core = this->core();
  const VectorXd& y = core.forest->data().y;
  std::vector<double> values(y.data(), y.data() + y.size());
  if (core.is_a_regression()) {
    return Value::numbers_of(std::move(values));
  }
  for (double& k : values) {
    k -= 1;
  }
  return Value::factor(std::move(values), core.y_levels);
}

Value Model::bootstrap_indices(int num_trees) const {
  const Core& core = this->core();
  const std::size_t all = core.tree_seeds.size(), num = num_trees < 0 ? all : std::min(all, static_cast<std::size_t>(num_trees));
  Value samples = Value::list();
  if (!core.forest->draws_samples()) {
    for (std::size_t t = 0; t < std::min(num, core.bootstrap_indices.size()); t++) {
      samples.append(Value::array(Value::Kind::INDEX, core.bootstrap_indices[t]));
    }
    return samples;
  }
  const Sampler sampler(core.forest->data(), core.forest->settings());
  for (std::size_t t = 0; t < num; t++) {
    samples.append(Value::array(Value::Kind::INDEX, sampler.draw(core.tree_seeds[t])));
  }
  return samples;
}

Value Model::other_indices() const {
  const Core& core = this->core();
  if (core.other_indices.empty()) {
    return Value();
  }
  Value result = Value::list();
  for (const std::vector<int>& rows : core.other_indices) {
    result.append(Value::array(Value::Kind::INDEX, rows));
  }
  return result;
}

std::vector<std::string> Model::feature_names() const { return core().forest->data().feature_names; }

std::vector<int> Model::feature_columns() const { return core().of_column; }

bool Model::samples_are_drawn() const { return core().forest->draws_samples(); }

// --- out of bag ---

Results Model::oob_results(const Arguments& arguments, const Caller& caller) const {
  Core& core = this->core();
  const Reader read(arguments, "YARF_update_with_oob_results()");
  const bool probabilities = read.flag("probabilities", false);
  const std::vector<int> some = read.indices("indices", core.forest->n(), "observations");
  const std::vector<int>* const rows = read.given("indices") ? &some : nullptr;
  // without this argument, the custom cost that the model has; "": none
  const auto current = core.scripts.find("oob_cost");
  std::string script = read.text("oob_cost_calculation_script", current == core.scripts.end() ? "" : current->second);
  read.finish();
  if (probabilities) {
    check_probabilities(core, caller);
  }
  if (!script.empty()) {
    script = read_script(script, "oob_cost_calculation_script", custom_function_spec("oob_cost").function);
    if (current == core.scripts.end() || current->second != script) {
      set_scripts(core, {{"oob_cost", script}}, caller);
    }
  }
  const bool custom_cost = !script.empty();
  const int K = core.num_classes();
  OobSummary oob = oob_summary(*core.forest, K, rows, custom_cost, caller.num_threads, poll_of(caller), threshold_of(core, *corrections_),
                               line_of(core, *corrections_).method == CalibrationMethod::LINE);
  Results result = Value::list();
  result.add("oob_cost_calculation_script", custom_cost ? Value::text(script) : Value());
  result.add("num_trees_completed", Value::whole(core.forest->progress()));
  result.add("num_oob_obs_missing", Value::whole(oob.num_missing));
  const int num_judged = rows == nullptr ? core.forest->n() : static_cast<int>(rows->size()), gap = core.forest->settings().oob_gap;
  if (gap > 0 && oob.num_missing > num_judged / 2) {
    warn(caller, concat(oob.num_missing, " of ", num_judged, " observations have no out-of-bag prediction, as each tree has seen one that is at most 'oob_gap' = ", gap,
                        " before or after them. Use 'clusters' made of blocks, and more trees: see the section on time series in the help on YARF()."));
  }
  const std::size_t num_rows = oob.y_hat.size() / static_cast<std::size_t>(oob.num_outputs);
  Value y_oob = Value::numbers_of(oob.y_hat);
  if (oob.num_outputs > 1) {
    check_output_names(core);
    std::vector<std::vector<std::string>> names;
    if (static_cast<int>(core.output_names.size()) == oob.num_outputs) {
      names = {{}, core.output_names};
    }
    y_oob.set_dim({static_cast<int>(num_rows), oob.num_outputs}, names);
  }
  if (custom_cost) {
    result.add("y_oob", y_oob)
        .add("y_oob_costs", Value::numbers_of(oob.costs))
        .add("y_oob_total_cost", Value::number(oob.total_cost))
        .add("y_oob_average_cost", Value::number(oob.average_cost))
        .add("y_oob_median_cost", Value::number(oob.median_cost));
  } else if (oob.num_outputs > 1) {
    result.add("y_oob", y_oob)
        .add("y_oob_costs", Value::numbers_of(std::vector<double>(num_rows, MISSING)))
        .add("y_oob_total_cost", Value::number(MISSING))
        .add("y_oob_average_cost", Value::number(MISSING))
        .add("y_oob_median_cost", Value::number(MISSING));
    note(caller, "The out-of-bag cost of predictions with several numbers is unknown. An 'oob_cost_calculation_script' can define it.");
  } else if (core.is_a_regression()) {
    result.add("y_oob", y_oob)
        .add("residuals", Value::numbers_of(oob.residuals))
        .add("L1_err_oob", Value::number(oob.l1))
        .add("L2_err_oob", Value::number(oob.l2))
        .add("pseudo_rsq_oob", Value::number(oob.pseudo_rsq))
        .add("rmse_oob", Value::number(oob.rmse))
        .add("mae_oob", Value::number(oob.mae));
  } else {
    std::vector<double> classes = oob.y_hat;
    for (double& k : classes) {
      k = k >= 1 && k <= K && k == std::floor(k) ? k - 1 : MISSING;
    }
    // the counts, with the errors of each actual class on the right, those of each predicted class below and the overall error in the corner
    const std::size_t k = static_cast<std::size_t>(K), size = k + 1;
    std::vector<double> matrix(size * size, MISSING);
    std::vector<std::string> row_names, column_names;
    for (std::size_t a = 0; a < k; a++) {
      for (std::size_t p = 0; p < k; p++) {
        matrix[a + p * size] = oob.confusion.at(a + p * k);
      }
      matrix[a + k * size] = round_half_even(oob.model_errors.at(a), 3);
      matrix[k + a * size] = round_half_even(oob.use_errors.at(a), 3);
      row_names.push_back("actual " + core.y_levels[a]);
      column_names.push_back("predicted " + core.y_levels[a]);
    }
    matrix[size * size - 1] = round_half_even(oob.misclassification, 3);
    row_names.push_back("use errors");
    column_names.push_back("model errors");
    result.add("y_oob", Value::factor(std::move(classes), core.y_levels))
        .add("misclassification_error", Value::number(oob.misclassification))
        .add("classification_accuracy", Value::number(1 - oob.misclassification))
        .add("confusion_matrix", Value::numbers_of(std::move(matrix)).set_dim({K + 1, K + 1}, {row_names, column_names}));
  }
  if (probabilities) {
    ProbabilitySummary s = oob_probabilities(*core.forest, K, rows, caller.num_threads, poll_of(caller), calibration_of(core, *corrections_).method, core.seed);
    const int n = static_cast<int>(s.probabilities.size()) / K;
    result.add("prob_oob", Value::numbers_of(std::move(s.probabilities)).set_dim({n, K}, {{}, core.y_levels}))
        .add("log_score_oob", Value::number(s.log_score))
        .add("brier_score_oob", Value::number(s.brier_score))
        .add("num_zero_prob_oob", Value::whole(s.num_impossible));
  }
  return result;
}

namespace {

std::string forest_title_of_test(int n, int num_validation) { return concat("FINAL Test Results (", rounded(100.0 * (n - num_validation) / n, 1), "% of the data) for...\n"); }

Results forest_part(const Model& model, const Value& rows, bool probabilities, const std::string& title, const Caller& caller) {
  const Results results = model.oob_results(Arguments().set("indices", rows).set("probabilities", probabilities), caller);
  print(caller, title + model.summary(results));
  return results;
}

}  // namespace

Results Model::validation_rows(const Arguments& arguments) const {
  const Core& core = this->core();
  const Reader read(arguments, "YARF_update_with_oob_validation_results()");
  const double proportion = read.number("validation_proportion", 0.8, 0, 1);
  read.finish();
  if (!(proportion > 0)) {
    refuse("'validation_proportion' must be above 0.");
  }
  const int n = core.forest->n();
  const std::vector<int> clusters = groups_that_stay(core);
  const std::vector<int> order = validation_order(n, core.seed, clusters);
  const int num = validation_size(order, clusters, static_cast<int>(std::nearbyint(n * proportion)));
  return Value::list()
      .add("validation", Value::array(Value::Kind::INDEX, std::vector<int>(order.begin(), order.begin() + num)))
      .add("test", Value::array(Value::Kind::INDEX, std::vector<int>(order.begin() + num, order.end())))
      .add("n_validation", Value::whole(num))
      .add("title_of_validation", Value::text(concat("Validation Results (", rounded(100 * (clusters.empty() ? proportion : static_cast<double>(num) / n), 1), "% of the data) for...\n")))
      .add("title_of_test", Value::text(forest_title_of_test(n, num)));
}

Results Model::validation_results(const Arguments& arguments, const Caller& caller) const {
  const Reader read(arguments, "YARF_update_with_oob_validation_results()");
  const bool probabilities = read.flag("probabilities", false);
  read.also({"validation_proportion"});
  read.finish();
  Arguments of_rows = arguments;
  of_rows.remove("probabilities");
  const Results part = validation_rows(of_rows);
  Results results = forest_part(*this, part.at("validation"), probabilities, part.at("title_of_validation").as_text(), caller);
  // without this number there are no test results
  return results.add("n_validation", part.at("n_validation"));
}

Results Model::test_results(const Arguments& arguments, const Caller& caller) const {
  const Core& core = this->core();
  const Reader read(arguments, "YARF_update_with_oob_test_results()");
  const int n = core.forest->n(), num = read.count("n_validation", 0, 0, n);
  const bool probabilities = read.flag("probabilities", corrections_->probabilities), again = read.flag("test_data_revealed", false);
  read.finish();
  if (!read.given("n_validation")) {
    refuse("You must first run \"yarf_mod = YARF_update_with_oob_validation_results(yarf_mod, .)\" to establish a validation subset.");
  }
  if (again) {
    warn(caller, "You have already peeked at the test data!!!");
  }
  const std::vector<int> order = validation_order(n, core.seed, groups_that_stay(core));
  const Value rows = Value::array(Value::Kind::INDEX, std::vector<int>(order.begin() + num, order.end()));
  Results results = forest_part(*this, rows, probabilities, forest_title_of_test(n, num), caller);
  return results.add("test_data_revealed", Value::flag(true));
}

Results Model::finish(const Arguments& arguments, const Caller& caller) const {
  const Core& core = this->core();
  const Reader read(arguments, "finish()");
  const bool wanted = read.flag("calculate_oob_error", core.used.at("calculate_oob_error").as_flag() && (corrections_->waited || core.used.at("wait").as_flag())), probabilities = read.flag("probabilities", corrections_->probabilities);
  read.finish();
  Results results = Value::list();
  if (!wanted) {
    return core.forest->is_building() ? results : results.add("num_trees_completed", Value::whole(core.forest->progress()));
  }
  if (corrections_->tell) {
    print(caller, "Calculating OOB error...");
  }
  results = oob_results(Arguments().set("probabilities", probabilities), caller);
  if (corrections_->tell) {
    print(caller, "done.\n");
  }
  return results;
}

// --- changes of the trees ---

namespace {

// Trims (parameter "alpha") or shrinks ("lambda") the trees with the best of these values
Results forest_choose_leaves(Core& core, const std::string& parameter, std::vector<double> values, const Caller& caller) {
  if (values.empty()) {
    refuse("'", parameter, "' must have at least one number.");
  }
  std::sort(values.begin(), values.end());
  if (std::adjacent_find(values.begin(), values.end()) != values.end()) {
    refuse("The numbers in '", parameter, "' must be different.");
  }
  ForestModel& forest = *core.forest;
  if (forest.is_building()) {
    refuse("The model is still being built. Wait for it with YARF_wait().");
  }
  const Settings& settings = forest.settings();
  const bool trims = parameter == "alpha";
  if (trims && settings.shrink_lambda > 0) {
    refuse("Prune before you shrink: undo the shrinkage first, with YARF_shrink(model, 0).");
  }
  if (trims && settings.trim_alpha > 0) {
    refuse("This model was pruned with alpha = ", settings.trim_alpha, " already. Build it again to try another one.");
  }
  const SplitRule rule = settings.split_rule;
  if (rule == SplitRule::ABSOLUTE || (trims && (rule == SplitRule::POISSON || rule == SplitRule::RANK))) {
    refuse(trims ? "prune = \"alpha\" judges splits by squared errors, so it is not for models with" : "Only averages can be shrunk, not the medians of", " split_rule = \"", core.used.at("split_rule").as_text(), "\".");
  }
  std::vector<double> errors(values.size(), MISSING);
  std::size_t best = 0;
  if (values.size() > 1) {
    std::vector<LeafSettings> candidates;
    for (double value : values) {
      candidates.push_back(trims ? LeafSettings{value, 0} : LeafSettings{0, value});
    }
    check_leaves_can_change(forest.data(), forest.current_hooks(), rule, trims && values.back() > 0);
    errors = errors_of_leaves(forest, candidates, caller.num_threads, poll_of(caller));
    best = values.size();
    for (std::size_t k = 0; k < values.size(); k++) {  // of equal ones the smallest
      if (!is_missing(errors[k]) && (best == values.size() || errors[k] < errors[best])) {
        best = k;
      }
    }
    if (best == values.size()) {
      refuse("No observation is out of bag, so '", parameter, "' cannot be chosen. Give one value.");
    }
  }
  forest.change_all_leaves(trims ? values[best] : 0, trims ? 0 : values[best], caller.num_threads);
  core.num_prunings++;
  Results result = Value::list();
  result.add(parameter, Value::number(values[best]));
  result.add("results", values.size() == 1 ? Value() : Value::list().add(parameter, Value::numbers_of(values)).add("error", Value::numbers_of(errors)));
  (trims ? core.pruning : core.shrinkage) = result;
  return result;
}

// The results of a function that has changed the trees, with the corrections of predictions fitted again to what the trees say now, for set_corrections()
Results forest_with_corrections(const Model& model, Results results, const Caller& caller) {
  Corrections corrections = ModelAccess::corrections(model);
  if (corrections.calibration.method == CalibrationMethod::NONE) {
    return results;
  }
  corrections = fit_corrections(model.core(), corrections.calibration_method, corrections, caller);
  return results.add("corrections", ModelAccess::make(ModelAccess::share(model), corrections).corrections());
}

}  // namespace

Results Model::shrink(const Arguments& arguments, const Caller& caller) const {
  Core& core = this->core();
  const Reader read(arguments, "YARF_shrink()");
  std::vector<double> lambda = {0, 0.1, 1, 10, 50, 100, 500};
  if (read.given("lambda")) {
    lambda = read.numbers("lambda", 0);
  }
  read.finish();
  return forest_with_corrections(*this, forest_choose_leaves(core, "lambda", lambda, caller), caller);
}

Results Model::prune(const Arguments& arguments, const Caller& caller) const {
  Core& core = this->core();
  const Reader read(arguments, "prune_YARF_model()");
  const std::string script = read.text("prune_if_script", ""), prune = read.choice("prune", "script", {"script", "alpha"});
  std::vector<double> alpha;
  if (read.given("alpha")) {
    alpha = read.numbers("alpha", 0);
  } else {
    for (int i = 0; i <= 30; i++) {
      alpha.push_back(i * 0.1);
    }
  }
  if (prune == "alpha") {
    if (!script.empty() || read.given("trees_to_prune")) {
      refuse("With prune = \"alpha\", all trees are pruned by an information criterion: 'prune_if_script' and 'trees_to_prune' cannot be given.");
    }
    read.finish();
    return forest_with_corrections(*this, forest_choose_leaves(core, "alpha", alpha, caller), caller);
  }
  if (read.given("alpha")) {
    refuse("'alpha' has no effect without prune = \"alpha\".");
  }
  if (script.empty()) {
    refuse("'prune_if_script' is needed to prune");
  }
  ForestModel& forest = *core.forest;
  std::vector<int> trees = read.indices("trees_to_prune", forest.num_trees(), "trees");
  if (!read.given("trees_to_prune")) {
    for (int t = 0; t < forest.num_trees(); t++) {
      trees.push_back(t);
    }
  }
  read.finish();
  set_scripts(core, {{"prune_if", read_script(script, "prune_if_script", custom_function_spec("prune_if").function)}}, caller);
  for (int t : trees) {
    if (forest.completed(t)) {
      forest.prune(t);
    }
  }
  core.num_prunings++;
  // the correction of the probabilities is fitted again, for set_corrections()
  Corrections corrections = *corrections_;
  if (corrections.calibration.method != CalibrationMethod::NONE) {
    corrections = fit_corrections(core, corrections.calibration_method, corrections, caller);
  }
  return Value::list().add("corrections", ModelAccess::make(core_, corrections).corrections());
}

void Model::set_custom_functions(const Arguments& scripts, const Caller& caller) const {
  Core& core = this->core();
  const Reader read(scripts, "YARF");
  std::map<std::string, std::string> changes;
  for (const CustomFunctionSpec& spec : custom_function_specs()) {
    const Value* given = read.find(spec.argument);
    if (given != nullptr) {
      if (!given->is_text() || given->size() != 1) {
        refuse("'", spec.argument, "' must be one character string: C++ code, the path to a file with it, or js(...)");
      }
      changes[spec.hook] = read_script(given->as_text(), spec.argument, spec.function);
    } else if (scripts.all().find(spec.argument) != nullptr) {
      changes[spec.hook] = "";
    }
  }
  read.finish();
  if (changes.count("aggregation") > 0 && !changes["aggregation"].empty() && !corrections_->threshold.is_none()) {
    refuse("This model predicts its classes by a threshold: remove it first, with YARF_threshold(model, \"none\").");
  }
  if (changes.count("aggregation") > 0 && has_line(*corrections_)) {
    refuse("The line of YARF_calibrate() belongs to the present aggregation. Remove it first, with YARF_calibrate(model, method = \"none\"), and correct the predictions of the new one.");
  }
  set_scripts(core, changes, caller);
}

// --- counts ---

Value Model::variable_counts(const Arguments& arguments) const {
  const Core& core = this->core();
  const Reader read(arguments, "query_variable_counts()");
  const bool by_tree = read.choice("type", "splits", {"splits", "trees"}) == "trees", proportions = read.flag("proportions", false);
  read.finish();
  if (proportions) {
    const std::vector<int> counts = core.forest->attribute_counts(by_tree);
    std::vector<double> shares;
    double sum = 0;
    for (int count : counts) {
      sum += count;
    }
    for (int count : counts) {
      shares.push_back(count / sum);
    }
    return Value::numbers_of(shares).set_names(feature_names());
  }
  return Value::array(Value::Kind::WHOLE, core.forest->attribute_counts(by_tree)).set_names(feature_names());
}

Results Model::interaction_counts(const Arguments& arguments) const {
  const Core& core = this->core();
  const Reader read(arguments, "first_order_interaction_investigator()");
  const bool without_self = read.flag("only_non_self_interactions", false);
  read.finish();
  const int p = core.forest->p();
  const std::vector<int> counts = core.forest->interaction_counts();
  std::vector<double> matrix(counts.begin(), counts.end());
  for (int j = 0; j < p && without_self; j++) {
    matrix[static_cast<std::size_t>(j) * static_cast<std::size_t>(p + 1)] = MISSING;
  }
  const std::vector<std::string> names = feature_names();
  std::vector<int> first, second, count;
  std::vector<std::string> pairs;
  for (const Interaction& pair : rank_interactions(counts, p, without_self)) {
    first.push_back(pair.first);
    second.push_back(pair.second);
    count.push_back(pair.count);
    pairs.push_back(names[static_cast<std::size_t>(pair.first)] + " x " + names[static_cast<std::size_t>(pair.second)]);
  }
  return Value::list()
      .add("interaction_counts", Value::array(Value::Kind::WHOLE, matrix).set_dim({p, p}, {names, names}))
      .add("name", Value::texts_of(pairs))
      .add("first", Value::array(Value::Kind::INDEX, first))
      .add("second", Value::array(Value::Kind::INDEX, second))
      .add("count", Value::array(Value::Kind::WHOLE, count));
}

// --- single trees ---

Results Model::tree_sizes() const {
  const ForestModel& forest = *core().forest;
  const std::size_t num_trees = static_cast<std::size_t>(forest.num_trees());
  std::vector<double> nodes(num_trees, MISSING), leaves(num_trees, MISSING), depths(num_trees, MISSING);
  for (std::size_t t = 0; t < num_trees; t++) {
    if (forest.completed(static_cast<int>(t))) {
      const ForestModel::TreeShape shape = forest.shape_of(static_cast<int>(t));
      nodes[t] = shape.num_nodes;
      leaves[t] = shape.num_leaves;
      depths[t] = shape.max_depth;
    }
  }
  return Value::list()
      .add("num_nodes", Value::array(Value::Kind::WHOLE, nodes))
      .add("num_leaves", Value::array(Value::Kind::WHOLE, leaves))
      .add("max_depths", Value::array(Value::Kind::WHOLE, depths));
}

// All nodes, parents first and left before right. The ids are those of node_ids(), from 0 in every language
Results Model::tree_nodes(const Arguments& arguments) const {
  const Core& core = this->core();
  const Reader read(arguments, "tree_nodes()");
  const int t = forest_tree(core, read);
  read.finish();
  Tree& tree = core.forest->tree(t);
  std::vector<double> id, parent, left, right, depth, is_leaf, split_attribute, split_value, split_on_missing, missing_right, y_pred, cost, parent_cost, size;
  std::vector<std::string> location;
  Value custom_features = Value::list(), custom_values = Value::list(), left_levels = Value::list();
  std::vector<std::pair<const Node*, std::string>> todo(1, std::make_pair(tree.root, std::string()));
  while (!todo.empty()) {
    const Node& node = *todo.back().first;
    const std::string at = todo.back().second;
    todo.pop_back();
    const bool custom = !node.is_leaf && node.custom_split != nullptr;
    id.push_back(node.id);
    parent.push_back(node.parent == nullptr ? MISSING : static_cast<double>(node.parent->id));
    left.push_back(node.is_leaf ? MISSING : static_cast<double>(node.left->id));
    right.push_back(node.is_leaf ? MISSING : static_cast<double>(node.right->id));
    location.push_back(at.empty() ? "P" : at);
    depth.push_back(node.depth);
    is_leaf.push_back(node.is_leaf ? 1 : 0);
    split_attribute.push_back(node.is_leaf || custom ? MISSING : static_cast<double>(node.split_attribute));
    split_value.push_back(node.is_leaf || custom || node.split_on_missing ? MISSING : node.split_value);
    split_on_missing.push_back(node.split_on_missing ? 1 : 0);
    missing_right.push_back(node.send_missing_data_right ? 1 : 0);
    y_pred.push_back(node.y_pred);
    cost.push_back(node.cost());
    parent_cost.push_back(node.parentCost());
    size.push_back(node.nodeSize());
    custom_features.append(custom ? Value::array(Value::Kind::INDEX, node.custom_split->features) : Value());
    custom_values.append(custom ? Value::numbers_of(node.custom_split->values) : Value());
    std::vector<std::string> levels;
    if (!node.is_leaf && !node.left_levels.empty()) {
      const std::vector<std::string>& names = tree.data->levels.at(static_cast<std::size_t>(node.split_attribute));
      for (int level : node.left_levels.levels()) {
        levels.push_back(names.at(static_cast<std::size_t>(level) - 1));
      }
      left_levels.append(Value::texts_of(levels));
    } else {
      left_levels.append(Value());
    }
    if (!node.is_leaf) {
      todo.push_back(std::make_pair(node.right, at + "R"));
      todo.push_back(std::make_pair(node.left, at + "L"));
    }
  }
  const auto whole = [](const std::vector<double>& x) { return Value::array(Value::Kind::WHOLE, x); };
  const auto flags = [](const std::vector<double>& x) { return Value::array(Value::Kind::FLAG, x); };
  return Value::list()
      .add("id", whole(id))
      .add("parent", whole(parent))
      .add("left", whole(left))
      .add("right", whole(right))
      .add("location", Value::texts_of(location))
      .add("depth", whole(depth))
      .add("is_leaf", flags(is_leaf))
      .add("split_attribute", Value::array(Value::Kind::INDEX, split_attribute))
      .add("split_value", Value::numbers_of(split_value))
      .add("split_on_missing", flags(split_on_missing))
      .add("send_missing_data_right", flags(missing_right))
      .add("y_pred", Value::numbers_of(y_pred))
      .add("cost", Value::numbers_of(cost))
      .add("parent_cost", Value::numbers_of(parent_cost))
      .add("size", whole(size))
      .add("custom_features", custom_features)
      .add("custom_values", custom_values)
      .add("left_levels", left_levels);
}

Results Model::tree_samples(const Arguments& arguments) const {
  const Core& core = this->core();
  const Reader read(arguments, "tree_samples()");
  const int t = forest_tree(core, read);
  read.finish();
  const Tree& tree = core.forest->tree(t);
  return Value::list()
      .add("bootstrap_indices", Value::array(Value::Kind::INDEX, tree.bootstrap_indices))
      .add("other_indices", Value::array(Value::Kind::INDEX, tree.other_indices))
      .add("is_oob", forest_flags(tree.is_oob));
}

// node: an id of tree_nodes()
ComparedNodes compare(const Node& first, const Node& second) {
  ComparedNodes result;
  const Node *up = &first, *other = &second;
  // the deeper one goes up until they meet, at the root at the latest
  while (up != other) {
    (up->depth >= other->depth ? up : other) = up->depth >= other->depth ? up->parent : other->parent;
  }
  result.shared = up;
  result.location1 = first.stringLocation();
  result.location2 = second.stringLocation();
  result.shared_location = up->parent == nullptr && !up->is_leaf ? "" : up->stringLocation();
  result.depth_diff1 = static_cast<int>(result.location1.size()) - static_cast<int>(result.shared_location.size());
  result.depth_diff2 = static_cast<int>(result.location2.size()) - static_cast<int>(result.shared_location.size());
  return result;
}

Results Model::compare_nodes(const Arguments& arguments) const {
  const Core& core = this->core();
  const Reader read(arguments, "compare_nodes()");
  const int t = forest_tree(core, read), ids[2] = {read.count("node1", -1, 0), read.count("node2", -1, 0)};
  read.finish();
  const Tree& tree = core.forest->tree(t);
  for (int id : ids) {
    if (id < 0 || id >= static_cast<int>(tree.nodes.size())) {
      refuse("there is no such node");
    }
  }
  const Node &a = *tree.nodes[static_cast<std::size_t>(ids[0])], &b = *tree.nodes[static_cast<std::size_t>(ids[1])];
  const ComparedNodes both = compare(a, b);
  const Node& shared = *both.shared;
  return Value::list()
      .add("node1_location", Value::text(both.location1))
      .add("node2_location", Value::text(both.location2))
      .add("same_node", Value::flag(&a == &b))
      .add("node1_depth", Value::whole(a.depth))
      .add("node2_depth", Value::whole(b.depth))
      .add("node1_cost", Value::number(a.cost()))
      .add("node2_cost", Value::number(b.cost()))
      .add("node1_parent_cost", Value::number(a.parentCost()))
      .add("node2_parent_cost", Value::number(b.parentCost()))
      .add("node1_size", Value::whole(a.nodeSize()))
      .add("node2_size", Value::whole(b.nodeSize()))
      .add("shared_node_location", Value::text(both.shared_location))
      .add("node1_depth_diff", Value::whole(both.depth_diff1))
      .add("node2_depth_diff", Value::whole(both.depth_diff2))
      .add("shared_node", Value::whole(shared.id))
      .add("shared_node_depth", Value::whole(shared.depth))
      .add("shared_node_cost", Value::number(shared.cost()))
      .add("shared_node_parent_cost", Value::number(shared.parentCost()))
      .add("shared_node_size", Value::whole(shared.nodeSize()));
}

Results Model::node_rows(const Arguments& arguments) const {
  const Core& core = this->core();
  const Reader read(arguments, "node_rows()");
  const int t = forest_tree(core, read), id = read.count("node", -1, 0);
  read.finish();
  const Tree& tree = core.forest->tree(t);
  if (id < 0 || id >= static_cast<int>(tree.nodes.size())) {
    refuse("there is no such node");
  }
  const Node& node = *tree.nodes[static_cast<std::size_t>(id)];
  return Value::list()
      .add("rows", Value::array(Value::Kind::INDEX, node.indices()))
      .add("other_rows", Value::array(Value::Kind::INDEX, node.other_node_indices()))
      .add("text", Value::text(core.forest->print_at(node)));
}

// path: observations x trees, the way to the leaf as "LRT". costs: for each observation a list with those of the nodes on it for each tree
Results Model::paths(const Arguments& arguments, const Caller& caller) const {
  const Core& core = this->core();
  const Reader read(arguments, "paths()");
  const Value* new_data = read.find("new_data");
  read.finish();
  std::vector<double> x;
  int n = core.forest->n();
  if (new_data != nullptr) {
    const Value features = new_features(*new_data, caller);
    x = features.numbers();
    n = features.dim()[0];
  } else {
    const TrainingData& data = core.forest->data();
    x.assign(data.X.data(), data.X.data() + data.X.size());
  }
  const int num_trees = core.forest->num_trees();
  std::vector<std::string> paths;
  std::vector<std::vector<double>> costs;
  core.forest->proximity(x.data(), n, paths, costs, caller.num_threads, poll_of(caller));
  Value of_rows = Value::list();
  for (int i = 0; i < n; i++) {
    Value of_trees = Value::list();
    for (int t = 0; t < num_trees; t++) {
      of_trees.append(Value::numbers_of(costs[static_cast<std::size_t>(t) * static_cast<std::size_t>(n) + static_cast<std::size_t>(i)]));
    }
    of_rows.append(std::move(of_trees));
  }
  return Value::list().add("path", Value::texts_of(std::move(paths)).set_dim({n, num_trees})).add("costs", std::move(of_rows));
}

// --- the summary ---

namespace {

int forest_width(const std::string& text) {  // in characters of UTF-8
  return static_cast<int>(std::count_if(text.begin(), text.end(), [](char c) { return (static_cast<unsigned char>(c) & 0xC0) != 0x80; }));
}

// a matrix with names as R prints a data frame: a column has as many decimals as one of its numbers needs, and what is wider than 80 characters goes below
std::string forest_table(const Value& matrix) {
  const std::size_t num_rows = static_cast<std::size_t>(matrix.dim()[0]), num_columns = static_cast<std::size_t>(matrix.dim()[1]);
  const std::vector<std::string>&row_names = matrix.names_along(0), &column_names = matrix.names_along(1);
  std::vector<std::vector<std::string>> cells(num_columns);
  std::vector<int> widths;
  for (std::size_t j = 0; j < num_columns; j++) {
    const double* x = matrix.numbers().data() + j * num_rows;
    int decimals = 0, width = forest_width(column_names[j]);
    for (std::size_t i = 0; i < num_rows; i++) {
      if (std::isfinite(x[i]) && x[i] != 0) {
        char text[64];
        std::snprintf(text, sizeof text, "%.6e", x[i]);
        std::string digits = text;
        const int exponent = std::atoi(digits.c_str() + digits.find('e') + 1);
        digits.erase(digits.find('e'));
        digits.erase(digits.find_last_not_of('0') + 1);
        decimals = std::max(decimals, static_cast<int>(digits.size()) - 2 - (x[i] < 0 ? 1 : 0) - exponent);
      }
    }
    for (std::size_t i = 0; i < num_rows; i++) {
      char text[400];
      std::snprintf(text, sizeof text, "%.*f", decimals, x[i]);
      cells[j].push_back(std::isnan(x[i]) ? "NA" : text);
      width = std::max(width, forest_width(cells[j].back()));
    }
    widths.push_back(width);
  }
  int of_names = 0;
  for (const std::string& name : row_names) {
    of_names = std::max(of_names, forest_width(name));
  }
  const auto blanks = [](int num) { return std::string(static_cast<std::size_t>(std::max(num, 0)), ' '); };
  std::string result;
  for (std::size_t begin = 0; begin < num_columns;) {
    std::size_t end = begin;
    int width = of_names;
    do {
      width += 1 + widths[end++];
    } while (end < num_columns && width + 1 + widths[end] <= 80);
    result += blanks(of_names);
    for (std::size_t j = begin; j < end; j++) {
      result += blanks(1 + widths[j] - forest_width(column_names[j])) + column_names[j];
    }
    result += "\n";
    for (std::size_t i = 0; i < num_rows; i++) {
      result += row_names[i] + blanks(of_names - forest_width(row_names[i]));
      for (std::size_t j = begin; j < end; j++) {
        result += blanks(1 + widths[j] - forest_width(cells[j][i])) + cells[j][i];
      }
      result += "\n";
    }
    begin = end;
  }
  return result;
}

}  // namespace

std::string Model::summary(const Results& oob_results) const {
  Core& core = this->core();
  const ForestModel& forest = *core.forest;
  const Corrections& corrections = *corrections_;
  const bool regression = core.is_a_regression();
  std::string text = std::string("YARF v") + YARF_VERSION;
  text += regression ? " for regression\n" : " for classification\n";
  if (core.use_missing_data()) {
    text += "Missing data feature ON.\n";
  }
  if (forest.settings().honest) {
    text += "Honest trees: one half of the sample of each chooses its splits, the other one estimates its leaves.\n";
  }
  if (forest.settings().oob_gap > 0) {
    text += concat("Out of bag are observations with none of the sample among the ", forest.settings().oob_gap, " before and after them.\n");
  }
  // fewer than num_trees, as told below
  text += concat(forest.converged() || forest.out_of_time() ? "" : concat(forest.num_trees(), " trees, "), "training data n = ", forest.n(), " and p = ", forest.p(), " \n");
  if (!corrections.threshold.is_none()) {
    const std::vector<double> shares = shares_of(core, corrections, corrections.calibration.method != CalibrationMethod::NONE);
    std::vector<std::string> first;
    for (std::size_t k = 0; k < std::min<std::size_t>(10, shares.size()); k++) {
      first.push_back(core.y_levels[k] + " " + significant(shares[k], 3));
    }
    text += std::string("Predicts the class with the largest probability compared with ") + (corrections.threshold.is_numeric() ? "the shares that were given" : "its share") + ": " + joined(first) +
            (shares.size() > 10 ? ", ..." : "") + ".\n";
  }
  if (has_line(corrections)) {
    const std::vector<double>& line = corrections.calibration.curves[0].numbers;
    text += "Predictions are corrected by YARF_calibrate(): " + significant(line[0], 4) + " + " + significant(line[1], 4) + " * prediction of the forest.\n";
  }
  const Results progress = this->progress(Arguments(), Caller());
  text += progress.at("done").as_flag() ? "Model construction completed within " + forest_cat(progress.at("time_elapsed_in_min").as_number(), 2) + " minutes.\n" : progress.at("text").as_text();
  if (!oob_results.has("y_oob")) {
    return text + "Run the 'YARF_update_with_oob_results' function to get out of sample\nperformance estimates using the out of bag predictions.\n";
  }
  const auto number = [&](const char* name) {
    const Value* found = oob_results.find(name);
    return found == nullptr || found->size() == 0 ? MISSING : found->as_number();
  };
  const double missing = number("num_oob_obs_missing"), reporting = round_half_even((forest.n() - missing) / forest.n() * 100, 2);
  if (reporting == 0) {
    return text + "No OOB results to show (no trees have been fit as of yet).\n";
  }
  text += missing > 0 ? "OOB results on " + forest_cat(reporting) + concat("% of the observations (", missing, " missing)") : "OOB results on all observations";
  const auto line = [&](const char* label, const char* name, int decimals) { text += std::string("  ") + label + ": " + forest_cat(number(name), decimals) + " \n"; };
  if (oob_results.has("oob_cost_calculation_script")) {
    text += " for your custom cost function:\n";
    line("average cost", "y_oob_average_cost", 5);
    line("median cost", "y_oob_median_cost", 5);
    line("total cost", "y_oob_total_cost", 5);
  } else if (oob_results.at("y_oob").dim().size() == 2) {
    text += concat(": the cost of predictions with ", oob_results.at("y_oob").dim()[1], " numbers is unknown\n");
  } else if (regression) {
    text += ":\n";
    line("R^2", "pseudo_rsq_oob", 5);
    line("RMSE", "rmse_oob", 3);
    line("MAE", "mae_oob", 3);
    line("L2", "L2_err_oob", 2);
    line("L1", "L1_err_oob", 2);
  } else {
    text += " as a confusion matrix:\n" + forest_table(oob_results.at("confusion_matrix")) + "    Accuracy: " + forest_cat(number("classification_accuracy") * 100, 3) + "%\n";
  }
  if (oob_results.has("prob_oob")) {
    const double num_zero = number("num_zero_prob_oob");
    text += std::string("  class probabilities") +
            (corrections.calibration.method == CalibrationMethod::NONE ? "" : ", with a " + corrections.calibration_method + " correction that did not see the observation") + ":\n";
    text += "    log score: " + forest_cat(number("log_score_oob"), 5) + (num_zero > 0 ? concat(" (", num_zero, " with probability 0)") : "") + " \n";
    text += "    Brier score: " + forest_cat(number("brier_score_oob"), 5) + " \n";
  }
  return text;
}

Results build_info() {
  Results info = Value::list();
  info.add("version", Value::text(YARF_VERSION));
#ifdef YARF_BUILD_PORTABLE  // in yarf_build_flags.h, if the build writes one
  info.add("portable", Value::flag(std::string(YARF_BUILD_PORTABLE) == "1"));
#endif
#ifdef YARF_BUILD_LTO
  info.add("link_time_optimization", Value::flag(std::string(YARF_BUILD_LTO) == "1"));
#endif
#ifdef YARF_BUILD_PGO
  info.add("profile_guided_optimization", Value::text(YARF_BUILD_PGO));
#endif
#ifdef YARF_BUILD_FLAGS
  info.add("flags", Value::text(YARF_BUILD_FLAGS));
#endif
#ifdef __VERSION__
  info.add("compiler", Value::text(__VERSION__));
#endif
  info.add("kernels", Value::text(kernels().name));
  return info;
}

}  // namespace api
}  // namespace yarf
