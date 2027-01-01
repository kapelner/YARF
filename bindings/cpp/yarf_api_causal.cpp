// Causal forests: see yarf_models.hpp, and for what is computed yarf_causal.h
#include "yarf_forest.h"

#include "yarf_api_internal.hpp"
#include "yarf_causal.h"
#include "yarf_math.h"
#include "yarf_models.hpp"

#include <cmath>

namespace yarf {
namespace api {

namespace {

// Fixed after a comparison with grf on other simulations than those of the benchmark: see docs/superpowers/specs/2027-01-01-causal-forests-design.md
const int CAUSAL_NUM_TREES = 2000, CAUSAL_NODESIZE = 20, CAUSAL_MIN_LEAF_SIZE = 10, CAUSAL_FIRST_NODESIZE = 6;
const double CAUSAL_LOW_PROPENSITY = 0.05;

const char* const CAUSAL_TARGETS[] = {"all", "treated", "control", "overlap"};

// n finite numbers, or one for all if `one`
std::vector<double> causal_numbers(const Value& value, std::size_t n, const std::string& name, bool one = false) {
  if (!(value.is_numeric() || (value.kind() == Value::Kind::FLAG && !one))) {
    refuse("'", name, "' must be numeric.", name == "y" ? " For a response with two classes, give 1 for one of them and 0 for the other: the effect is then the difference of two probabilities." : "");
  }
  std::vector<double> numbers = value.numbers();
  if (one && numbers.size() == 1) {
    numbers.assign(n, numbers[0]);
  }
  if (numbers.size() != n) {
    refuse("'", name, "' must have ", one ? "one value, or " : "", "one for each of the ", n, " observations, and it has ", numbers.size(), ".");
  }
  if (std::any_of(numbers.begin(), numbers.end(), [](double x) { return !std::isfinite(x); })) {
    refuse("'", name, "' must not have missing or infinite values. Please leave these observations out.");
  }
  return numbers;
}

struct CausalTreatment {
  std::vector<double> numbers;
  std::vector<std::string> arms;  // the names of the untreated and the treated; empty: a treatment that is a number
};
CausalTreatment causal_treatment(const Value& value, std::size_t n) {
  CausalTreatment treatment;
  if (value.is_factor() || value.is_text()) {
    DataColumn column = column_of(value, "treatment", false, true);
    drop_unused_levels(column);
    if (column.levels.size() != 2) {
      refuse("'treatment' must have two levels, and it has ", column.levels.size(), ". Effects of several treatments are not available: compare two of them at a time.");
    }
    for (double x : column.values) {
      treatment.numbers.push_back(x - 1);
    }
    treatment.arms = column.levels;
  } else {
    treatment.numbers = value.numbers();
  }
  treatment.numbers = causal_numbers(treatment.arms.empty() ? value : Value::numbers_of(treatment.numbers), n, "treatment");
  const std::set<double> different(treatment.numbers.begin(), treatment.numbers.end());
  if (different.size() < 2) {
    refuse("All observations have the same 'treatment', so there is nothing to compare.");
  }
  if (treatment.arms.empty() && different == std::set<double>{0, 1}) {
    treatment.arms = {"0", "1"};
  }
  return treatment;
}

// Throws for arguments of YARF() that make no sense for the forest for the effects ("...") or for a first one (the name of its list)
void causal_refuse(const Value& given, const std::string& of) {
  const bool effects = of == "...";
  typedef std::vector<std::pair<const char*, const char*>> Reasons;
  Reasons reasons = {{"Xy", "give 'X' and 'y'"},
                     {"fit_until_convergence", "the number of trees is given"},
                     {"convergence_script", "the number of trees is given"},
                     {"tolerance", "the number of trees is given"},
                     {"class_weights", "there are no classes"},
                     {"allow_missingness_in_y", "the responses must be known"},
                     {"output_names", "each forest predicts one number"},
                     {"blocks", "an honest tree and the standard errors need observations, or clusters, that are independent"},
                     {"circular_blocks", "an honest tree and the standard errors need observations, or clusters, that are independent"},
                     {"oob_gap", "an honest tree and the standard errors need observations, or clusters, that are independent"},
                     {"times", "an honest tree and the standard errors need observations, or clusters, that are independent"}};
  const Reasons of_effects = {{"node_assign_script", "what a leaf predicts is the effect"},
                              {"leaf_predict_script", "what a leaf predicts is the effect"},
                              {"aggregation_script", "the effect comes from the weights of the observations, and not from the predictions of the trees"},
                              {"prepare_tree_script", "the effect would not know of the responses and weights that it gives to a tree"},
                              {"oob_cost_calculation_script", "the effect of a single observation is never seen, so its error is not known"},
                              {"calculate_oob_error", "the effects out of bag are always calculated"},
                              {"monotone", "the effects are slopes in neighborhoods, which would not keep to it"}};
  const Reasons of_first = {{"X", "it is the same for all forests"},
                            {"Xother", "it is the same for all forests: give it to YARF_causal()"},
                            {"y", "it is the response or the treatment"},
                            {"weights", "they are the same for all forests: give them to YARF_causal()"},
                            {"clusters", "they are the same for all forests: give them to YARF_causal()"},
                            {"use_missing_data", "it is the same for all forests: give it to YARF_causal()"},
                            {"replace_missing_data_with_x_j_bar", "it is the same for all forests: give it to YARF_causal()"},
                            {"calculate_oob_error", "its out-of-bag predictions are what the forest is for"}};
  const Reasons& more = effects ? of_effects : of_first;
  reasons.insert(reasons.end(), more.begin(), more.end());
  for (std::size_t i = 0; i < given.size(); i++) {
    const std::string& name = given.names()[i];
    const Value& value = given.items()[i];
    if (value.is_none() || (value.kind() == Value::Kind::FLAG && value.size() == 1 && value.as_number() == (name == "calculate_oob_error" ? 1 : 0))) {
      continue;  // the default
    }
    for (const auto& reason : reasons) {
      if (name == reason.first) {
        const bool script = effects && name.size() > 7 && name.compare(name.size() - 7, 7, "_script") == 0 && name != "convergence_script";
        refuse("'", name, "' cannot be ", effects ? "an argument of YARF_causal()" : "in '" + of + "'", ": ", reason.second, ".", script ? " It can be in 'outcome_forest' and 'propensity_forest'." : "");
      }
    }
    if (effects && name == "split_rule" && !(value.is_text() && value.size() == 1 && value.as_text() == "extratrees")) {
      refuse("The forest for the effects has the usual 'split_rule' or \"extratrees\", as the others do not look for differences between slopes. 'outcome_forest' can have another one.");
    }
  }
  const Value* const wait = given.find("wait");
  if (wait != nullptr && wait->kind() == Value::Kind::FLAG && wait->as_number() == 0) {
    refuse("'wait = FALSE' is not possible, as each forest needs those before it.");
  }
}

// of the forest for the effects or a first one: many features in each node, as honest trees with few have a large bias (benchmarking/honest). min(p, ceiling(sqrt(p) + 20)), as in grf
void causal_set_mtry(Arguments& arguments, int p) {
  if (!arguments.has("mtry") && !arguments.has("mtry_script")) {
    arguments.set("mtry", std::min(p, static_cast<int>(std::ceil(std::sqrt(static_cast<double>(p)) + 20))));
  }
}
void causal_set_default(Arguments& arguments, const char* name, const Value& usual) {
  if (!arguments.has(name)) {
    arguments.set(name, usual);
  }
}

Model causal_fit_forest(const Arguments& arguments, const Caller& caller) {
  Model model = Model::fit(arguments, caller);
  model.core().forest->wait(poll_of(caller));
  return model;
}

std::vector<double> causal_differences(const std::vector<double>& x, const std::vector<double>& x_hat) {
  std::vector<double> result = x;
  for (std::size_t i = 0; i < x.size(); i++) {
    result[i] -= x_hat[i];
  }
  return result;
}

// for averages
CausalObservations causal_observations(const Core& core, const Results& results) {
  if (!results.has("effects_oob")) {
    refuse("This is no model of YARF_causal().");
  }
  CausalObservations data;
  const auto numbers = [&](const char* name) { return results.has(name) ? results.at(name).numbers() : std::vector<double>(); };
  data.y = numbers("y");
  data.w = numbers("treatment");
  data.y_hat = numbers("y_hat");
  data.w_hat = numbers("propensity");
  data.effects = numbers("effects_oob");
  data.variances = numbers("treatment_variance");
  data.weights = numbers("weights");
  data.clusters = core.forest->settings().clusters;
  return data;
}

// the share of the observations that are nearly always in one arm
double causal_without_overlap(const Results& results) {
  if (!results.has("arms")) {
    return 0;
  }
  double num = 0, all = 0;
  for (double e : results.at("propensity").numbers()) {
    if (!std::isnan(e)) {
      all++;
      num += e < CAUSAL_LOW_PROPENSITY || e > 1 - CAUSAL_LOW_PROPENSITY ? 1 : 0;
    }
  }
  return num / all;
}

std::string causal_text_of_average(const Results& average) {
  const std::string target = average.at("target").as_text();
  const auto number = [&](const char* name) { return significant(average.at(name).as_number(), 4); };
  return concat("Average effect", target == "all" ? "" : target == "treated" ? " for the treated" : target == "control" ? " for the untreated" : ", weighted by the variance of the treatment (overlap)", ": ", number("estimate"),
                ", standard error ", significant(average.at("se").as_number(), 3), ", ", significant(100 * average.at("level").as_number(), 4), "% confidence interval ", number("lwr"), " to ", number("upr"), "\n");
}

std::string causal_text_of_p(double p) { return p < 0.0001 ? "p < 0.0001" : "p = " + significant(p, 3); }

}  // namespace

CausalModel CausalModel::assemble(Model forest, Results results) {
  CausalModel model;
  model.forest_ = std::move(forest);
  model.results_ = std::move(results);
  return model;
}

CausalModel CausalModel::fit(const Arguments& arguments, const Caller& caller) {
  const Reader read(arguments, "YARF_causal() passes '...' on to YARF(), which");
  read.also(fit_arguments());
  const Value *const treatment_given = read.find("treatment"), *const y_hat_given = read.find("y_hat"), *const propensity_given = read.find("propensity"), *const y_given = read.find("y");
  const std::vector<std::string> first_names = {"outcome_forest", "propensity_forest"};
  std::vector<Value> of_first;
  for (const std::string& name : first_names) {
    const Value* const list = read.find(name);
    of_first.push_back(list == nullptr ? Value::list() : *list);
    if (!of_first.back().is_list() && of_first.back().size() > 0) {
      refuse("'", name, "' must be a list of arguments of YARF() with their names.");
    }
    if (!of_first.back().is_list()) {
      of_first.back() = Value::list();
    }
    const std::set<std::string> known(fit_arguments().begin(), fit_arguments().end());
    std::set<std::string> seen;
    for (const std::string& argument : of_first.back().names()) {
      if (argument.empty() || !seen.insert(argument).second) {
        refuse("'", name, "' must be a list of arguments of YARF() with their names, each once.");
      }
      if (known.count(argument) == 0) {
        refuse("YARF() has no argument '", argument, "', which is in '", name, "'.");
      }
    }
    causal_refuse(of_first.back(), name);
  }
  read.finish();
  causal_refuse(arguments.all(), "...");
  if (treatment_given == nullptr || y_given == nullptr || !arguments.has("X")) {
    refuse("YARF_causal() needs 'X', 'y' and 'treatment'.");
  }
  if (!arguments.find("X")->is_list()) {
    refuse("'X' must be a table with a column for each feature.");
  }
  const std::size_t n = static_cast<std::size_t>(num_rows(*arguments.find("X")));
  const std::vector<double> y = causal_numbers(*y_given, n, "y");
  const CausalTreatment treatment = causal_treatment(*treatment_given, n);
  const bool verbose = read.flag("verbose", true);
  const double seed = arguments.has("seed") ? std::trunc(read.number("seed", 0)) : draw_seed(caller);
  const auto seed_of = [&](int forest) { return Value::number(std::fmod(seed + forest, 2147483648.0)); };  // the same seed would give all forests the same samples

  Arguments of_effects = arguments;
  for (const char* name : {"treatment", "y_hat", "propensity", "outcome_forest", "propensity_forest"}) {
    of_effects.remove(name);
  }
  of_effects.set("verbose", false).set("calculate_oob_error", false).set("seed", seed_of(0));
  causal_set_default(of_effects, "honest", Value::flag(true));
  causal_set_default(of_effects, "num_trees", Value::whole(CAUSAL_NUM_TREES));
  causal_set_default(of_effects, "min_leaf_size", Value::whole(CAUSAL_MIN_LEAF_SIZE));
  if (!arguments.has("make_node_to_leaf_script")) {
    causal_set_default(of_effects, "nodesize", Value::whole(CAUSAL_NODESIZE));
  }
  Caller silent = caller;
  silent.print = nullptr;
  silent.warn = nullptr;
  Arguments shared;
  shared.first_index = arguments.first_index;
  for (const char* name : {"X", "Xother", "weights", "clusters", "use_missing_data", "replace_missing_data_with_x_j_bar"}) {
    if (const Value* const value = arguments.find(name)) {
      shared.set(name, *value);
    }
  }
  shared.set("verbose", false);
  // the checks of the data and the matrix of the features, by a forest that is not built
  Arguments of_whole = shared;
  of_whole.set("y", Value::numbers_of(y)).set("num_trees", 1).set("seed", seed_of(0));
  if (const Value* const factors = arguments.find("factors")) {
    of_whole.set("factors", *factors);
  }
  const Model whole = Model::prepare(of_whole, silent);
  const TrainingData& data = whole.core().forest->data();
  if (static_cast<std::size_t>(data.n) != n) {
    refuse("Observations with missing features were left out. Please leave them out of 'X', 'y' and 'treatment' yourself, or let the trees use them (use_missing_data = TRUE).");
  }
  const std::vector<double> weights = data.weights;
  causal_set_mtry(of_effects, data.p);

  // --- the first two forests ---
  const auto first_forest = [&](const std::vector<double>& response, const Value& own, int number, const std::string& what) {
    if (verbose) {
      print(caller, "Fitting a forest for the " + what + " ...");
    }
    Arguments of_forest = shared;
    for (std::size_t i = 0; i < own.size(); i++) {
      of_forest.set(own.names()[i], own.items()[i]);
    }
    of_forest.set("y", Value::numbers_of(response)).set("calculate_oob_error", false);
    causal_set_default(of_forest, "honest", Value::flag(true));
    causal_set_default(of_forest, "seed", seed_of(number));
    if (!of_forest.has("make_node_to_leaf_script")) {
      causal_set_default(of_forest, "nodesize", Value::whole(CAUSAL_FIRST_NODESIZE));
    }
    causal_set_mtry(of_forest, data.p);
    const Model forest = causal_fit_forest(of_forest, caller);
    int num_outputs = 1;
    std::vector<double> y_oob = forest.core().forest->predict_out_of_bag(caller.num_threads, poll_of(caller), &num_outputs);
    if (num_outputs > 1) {
      refuse("The forest for the ", what, " must predict one number for an observation, and it predicts ", num_outputs, ".");
    }
    if (std::all_of(y_oob.begin(), y_oob.end(), [](double x) { return std::isnan(x); })) {
      refuse("The forest for the ", what, " has no out-of-bag predictions. Give it more trees, or smaller samples.");
    }
    if (verbose) {
      print(caller, "done.\n");
    }
    return y_oob;
  };
  for (std::size_t k = 0; k < 2; k++) {
    if ((k == 0 ? y_hat_given : propensity_given) != nullptr && of_first[k].size() > 0) {
      refuse("'", first_names[k], "' has no effect if '", k == 0 ? "y_hat" : "propensity", "' is given.");
    }
  }
  const bool two_arms = !treatment.arms.empty();
  std::vector<double> propensity, y_hat;
  if (propensity_given != nullptr) {  // before the other forest, as it can be wrong
    propensity = causal_numbers(*propensity_given, n, "propensity", true);
    if (two_arms && std::any_of(propensity.begin(), propensity.end(), [](double e) { return !(e >= 0 && e <= 1); })) {
      refuse("'propensity' must be between 0 and 1: it is the probability of the treatment.");
    }
  }
  y_hat = y_hat_given != nullptr ? causal_numbers(*y_hat_given, n, "y_hat", true) : first_forest(y, of_first[0], 1, "response");
  if (propensity_given == nullptr) {
    propensity = first_forest(treatment.numbers, of_first[1], 2, "treatment");
  }
  int num_unknown = 0;
  for (std::size_t i = 0; i < n; i++) {
    if (std::isnan(y_hat[i]) || std::isnan(propensity[i])) {
      y_hat[i] = propensity[i] = MISSING;
      num_unknown++;
    }
  }
  if (num_unknown > 0) {
    warn(caller, concat(num_unknown, " of ", n, " observations have no out-of-bag prediction of the response or the treatment, so they are not used. More trees in the first two forests help."));
  }
  const std::vector<double> y_left = causal_differences(y, y_hat), w_left = causal_differences(treatment.numbers, propensity);

  // --- how much a treatment that is a number varies given the features ---
  Value variance;
  if (!two_arms) {
    std::vector<double> squares;
    for (double w : w_left) {
      squares.push_back(std::isnan(w) ? 0 : w * w);
    }
    variance = Value::numbers_of(first_forest(squares, Value::list().add("nodesize", Value::whole(CAUSAL_NODESIZE)).add("min_leaf_size", Value::whole(CAUSAL_MIN_LEAF_SIZE)), 3, "variance of the treatment"));
  }

  // --- the effects ---
  const SlopeResponses responses = slopes_as_responses(y_left, w_left, weights);
  of_effects.set("y", Value::numbers_of(responses.y)).set("weights", Value::numbers_of(responses.weights));
  if (verbose) {
    print(caller, "Fitting a forest for the effects ...");
  }
  CausalModel model;
  model.forest_ = causal_fit_forest(of_effects, caller);
  ForestModel& forest = *model.forest_.core().forest;
  const std::vector<double> effects = causal_effects(forest, forest.data().X.data(), static_cast<int>(n), true, y_left, w_left, weights, caller.num_threads, poll_of(caller));
  if (verbose) {
    print(caller, "done.\n");
  }
  Results& results = model.results_;
  results.add("effects_oob", Value::numbers_of(effects))
      .add("y", Value::numbers_of(y))
      .add("treatment", Value::numbers_of(treatment.numbers))
      .add("arms", two_arms ? Value::texts_of(treatment.arms) : Value())
      .add("y_hat", Value::numbers_of(y_hat))
      .add("propensity", Value::numbers_of(propensity))
      .add("treatment_variance", variance)
      .add("weights", weights.empty() ? Value() : Value::numbers_of(weights))
      .add("clusters", forest.settings().clusters.empty() ? Value() : Value::array(Value::Kind::INDEX, forest.settings().clusters))
      .add("n", Value::whole(static_cast<double>(n)));
  const double share = causal_without_overlap(results);
  if (share > 0) {
    warn(caller, concat(significant(100 * share, 2), "% of the observations have a propensity below ", CAUSAL_LOW_PROPENSITY, " or above ", 1 - CAUSAL_LOW_PROPENSITY,
                        ": nearly all observations like them are in the same arm. Their effects, and averages with them, are uncertain. YARF_average_effect(target = \"overlap\") gives them little weight."));
  }
  return model;
}

Value CausalModel::predict(const Arguments& arguments, const Caller& caller) const {
  const Reader read(arguments, "predict() for a YARF_causal model");
  const Value* const new_data = read.find("new_data");
  const bool se = read.flag("se", false), calibrate = read.flag("se_calibrate", false);
  read.finish();
  if (new_data == nullptr || !new_data->is_list()) {
    refuse("'new_data' must be a table with the columns of X.");
  }
  if (!se && read.given("se_calibrate")) {
    refuse("'se_calibrate' has no effect without 'se = TRUE'.");
  }
  const Core& core = forest_.core();
  completed_trees(core);  // or an error
  const Value X = forest_.new_features(*new_data, caller, true);
  const int rows = X.dim()[0];
  const CausalObservations data = causal_observations(core, results_);
  const std::vector<double> y_left = causal_differences(data.y, data.y_hat), w_left = causal_differences(data.w, data.w_hat);
  const Value effects = Value::numbers_of(causal_effects(*core.forest, X.numbers().data(), rows, false, y_left, w_left, data.weights, caller.num_threads, poll_of(caller)));
  if (!se) {
    return effects;
  }
  StandardErrorOptions options;
  options.calibrate = calibrate;
  const StandardErrors errors = causal_standard_errors(*core.forest, X.numbers().data(), rows, y_left, w_left, data.weights, options, caller.num_threads, poll_of(caller));
  warn_of_standard_errors(core, errors, rows, false, caller);
  return Value::list().add("fit", effects).add("se.fit", Value::numbers_of(errors.values));
}

Results CausalModel::average_effect(const Arguments& arguments, const Caller& caller) const {
  const Reader read(arguments, "YARF_average_effect()");
  const std::vector<std::string> targets(std::begin(CAUSAL_TARGETS), std::end(CAUSAL_TARGETS));
  const std::string target = read.choice("target", "all", targets);
  const double level = read.number("level", 0.95, 0, 1);
  read.finish();
  if (level == 0 || level == 1) {
    refuse("'level' must be above 0 and below 1.");
  }
  if (!results_.has("arms") && (target == "treated" || target == "control")) {
    refuse("target = \"", target, "\" is for a treatment with two arms, and this one is a number. Take \"all\" or \"overlap\".");
  }
  const AverageEffect found = yarf::average_effect(causal_observations(forest_.core(), results_), static_cast<CausalTarget>(std::find(targets.begin(), targets.end(), target) - targets.begin()));
  if (found.num_bounded > 0) {
    warn(caller, concat(found.num_bounded, " observations are in an arm in which they had a propensity below ", LOWEST_PROPENSITY, ". It counts as ", LOWEST_PROPENSITY,
                        ", or a single one of them could decide the average. Do not rely on it: take target = \"overlap\", or leave out the observations that nobody can be compared with."));
  }
  const double away = normal_quantile_of((1 + level) / 2) * found.standard_error;
  Results results = Value::list();
  results.add("estimate", Value::number(found.estimate)).add("se", Value::number(found.standard_error)).add("lwr", Value::number(found.estimate - away)).add("upr", Value::number(found.estimate + away));
  results.add("target", Value::text(target)).add("level", Value::number(level)).add("n", Value::whole(found.num_rows));
  results.add("text", Value::text(causal_text_of_average(results)));
  return results;
}

namespace {

const int CAUSAL_FOLDS = 5;

// The rows of a table or of a vector
template <class Numbers>
std::vector<double> causal_rows_of(const Numbers& values, const std::vector<int>& rows) {
  std::vector<double> some;
  for (int row : rows) {
    some.push_back(values[static_cast<std::size_t>(row)]);
  }
  return some;
}
Value causal_table_rows(std::vector<DataColumn> columns, const std::vector<int>& rows) {
  for (DataColumn& column : columns) {
    column.values = causal_rows_of(column.values, rows);
  }
  return table_of(columns);
}

// A forest for the effects with the settings of this one, fitted to these rows only
Model causal_forest_of_rows(const Core& core, const std::vector<int>& rows, const SlopeResponses& responses, int num_trees, double seed, const Caller& caller) {
  Arguments all;  // counts from 0
  all.set("X", causal_table_rows(columns_with_values(core), rows));
  if (!core.other_columns.empty()) {
    all.set("Xother", causal_table_rows(core.other_columns, rows));
  }
  all.set("y", Value::numbers_of(responses.y)).set("weights", Value::numbers_of(responses.weights));
  for (const char* name : {"honest", "mtry", "nodesize", "max_leaves", "max_depth", "min_leaf_size", "factors", "split_rule", "num_random_splits", "interaction_constraints", "feature_penalty", "feature_weights", "always_try",
                           "redraw_constant", "use_missing_data", "no_missing_data_split_rule"}) {
    all.set(name, core.used.at(name));
  }
  const Settings& settings = core.forest->settings();
  if (settings.sample_size > 0) {  // samples that are the same share of the rows
    all.set("replace", settings.replace).set("sample_fraction", static_cast<double>(settings.sample_size) / core.forest->n());
  }
  if (!settings.clusters.empty()) {
    all.set("clusters", Value::array(Value::Kind::NUMBER, causal_rows_of(settings.clusters, rows)));
  }
  for (const auto& script : core.scripts) {
    all.set(custom_function_spec(script.first).argument, script.second);
  }
  if (!core.shared_scripts.empty()) {
    all.set("shared_scripts", core.shared_scripts);
  }
  all.set("num_trees", num_trees).set("seed", Value::number(seed)).set("verbose", false).set("calculate_oob_error", false);
  return causal_fit_forest(all, caller);
}

// The columns of the linear description: the features of these columns of the data, without the first level of a factor and without features that do not vary
std::vector<int> causal_described(const Core& core, const Value* given, int first_index) {
  std::vector<int> columns;
  if (given != nullptr) {
    columns = columns_called(*given, core.column_names(), "features", first_index);
  } else if (core.columns.size() <= 10) {
    for (std::size_t j = 0; j < core.columns.size(); j++) {
      columns.push_back(static_cast<int>(j));
    }
  }
  const TrainingData& data = core.forest->data();
  std::vector<int> features;
  std::set<int> factors;
  for (int j : features_of_columns(core, columns)) {
    const Feature& feature = core.features[static_cast<std::size_t>(j)];
    if (feature.level == GROUPED) {
      refuse("The linear description needs numbers, and '", core.columns[static_cast<std::size_t>(feature.column)].name, "' is a factor that the forest splits in groups. Name other 'features'.");
    }
    if (feature.level > 0 && factors.insert(feature.column).second) {
      continue;
    }
    std::set<double> different;
    for (int i = 0; i < data.n && different.size() < 2; i++) {
      if (!is_missing(data.X(i, j))) {
        different.insert(data.X(i, j));
      }
    }
    if (different.size() == 2) {
      features.push_back(j);
    }
  }
  return features;
}

}  // namespace

Results CausalModel::heterogeneity(const Arguments& arguments, const Caller& caller) const {
  const Reader read(arguments, "YARF_heterogeneity()");
  const Value* const features_given = read.find("features");
  const int num_trees = read.count("num_trees", 500);
  read.finish();
  const Core& core = forest_.core();
  completed_trees(core);  // or an error
  const CausalObservations data = causal_observations(core, results_);
  const std::vector<int> described = causal_described(core, features_given, arguments.first_index);

  // --- the test ---
  const std::vector<double> y = causal_differences(data.y, data.y_hat), w = causal_differences(data.w, data.w_hat);
  const std::vector<double>& weights = data.weights;
  const int n = core.forest->n();
  // whole clusters are in a fold, in a random order that the seed of the forest decides
  std::map<int, int> fold_of_unit;
  std::vector<int> units = data.clusters;
  for (int i = 0; units.size() < static_cast<std::size_t>(n); i++) {
    units.push_back(i);
  }
  std::vector<std::vector<int>> folds(CAUSAL_FOLDS);
  std::vector<int> fold(static_cast<std::size_t>(n));
  for (int row : validation_order(n, core.seed, data.clusters)) {
    const int next = static_cast<int>(fold_of_unit.size()) % CAUSAL_FOLDS;
    fold[static_cast<std::size_t>(row)] = fold_of_unit.insert({units[static_cast<std::size_t>(row)], next}).first->second;
  }
  if (fold_of_unit.size() < 4 * CAUSAL_FOLDS) {
    refuse("There are only ", fold_of_unit.size(), " ", core.units(), ". The test divides them into ", CAUSAL_FOLDS, " parts and needs at least ", 4 * CAUSAL_FOLDS, ".");
  }
  for (int i = 0; i < n; i++) {
    folds[static_cast<std::size_t>(fold[static_cast<std::size_t>(i)])].push_back(i);
  }
  const std::size_t rows_of_X = static_cast<std::size_t>(n);
  const double* const X = core.forest->data().X.data();
  std::vector<int> before = folds[0];
  std::vector<double> statistics;
  Sum total;
  double num_used = 0;
  for (std::size_t k = 1; k < folds.size(); k++) {
    const std::vector<int>& rows = folds[k];
    std::sort(before.begin(), before.end());
    const auto of_rows = [&](const std::vector<double>& values, const std::vector<int>& some) { return values.empty() ? std::vector<double>() : causal_rows_of(values, some); };
    const std::vector<double> y_before = of_rows(y, before), w_before = of_rows(w, before), weights_before = of_rows(weights, before);
    double statistic = MISSING;
    SlopeResponses responses;
    bool varies = true;
    try {
      responses = slopes_as_responses(y_before, w_before, weights_before);
    } catch (const std::invalid_argument&) {
      varies = false;  // the treatment, which does not depend on the responses
    }
    if (varies) {
      const Model forest = causal_forest_of_rows(core, before, responses, num_trees, std::fmod(static_cast<double>(core.seed) + 10 + static_cast<double>(k), 2147483648.0), caller);
      std::vector<double> x;
      for (std::size_t j = 0; j < core.features.size(); j++) {
        for (int row : rows) {
          x.push_back(X[j * rows_of_X + static_cast<std::size_t>(row)]);
        }
      }
      const std::vector<double> effects = causal_effects(*forest.core().forest, x.data(), static_cast<int>(rows.size()), false, y_before, w_before, weights_before, caller.num_threads, poll_of(caller));
      std::vector<int> clusters;
      if (!data.clusters.empty()) {
        for (int row : rows) {
          clusters.push_back(data.clusters[static_cast<std::size_t>(row)]);
        }
      }
      statistic = effect_differences(of_rows(y, rows), of_rows(w, rows), effects, of_rows(weights, rows), clusters);
    }
    statistics.push_back(statistic);
    if (!std::isnan(statistic)) {
      total.add(statistic);
      num_used++;
    }
    before.insert(before.end(), rows.begin(), rows.end());
  }
  const double statistic = num_used > 0 ? total.value() / std::sqrt(num_used) : 0, p = num_used > 0 ? normal_tail(statistic) : 1;

  // --- the best linear description ---
  Value table;
  int num_described = 0;
  if (!described.empty()) {
    int num_bounded = 0;
    const std::vector<double> scores = effect_scores(data, &num_bounded);
    std::vector<std::vector<double>> columns(1, std::vector<double>(static_cast<std::size_t>(n), 1));
    std::vector<std::string> names = {"(average)"};
    for (int j : described) {
      const double* const x = X + static_cast<std::size_t>(j) * rows_of_X;
      columns.emplace_back(x, x + n);
      names.push_back(core.features[static_cast<std::size_t>(j)].name);
    }
    // around their means, so that the first coefficient is an average effect
    std::vector<char> counts(static_cast<std::size_t>(n), 1);
    for (std::size_t i = 0; i < counts.size(); i++) {
      for (const std::vector<double>& column : columns) {
        counts[i] = counts[i] && std::isfinite(column[i]);
      }
      counts[i] = counts[i] && !std::isnan(scores[i]) && (weights.empty() || weights[i] > 0);
    }
    for (std::size_t j = 1; j < columns.size(); j++) {
      Sum sum, size;
      for (std::size_t i = 0; i < counts.size(); i++) {
        if (counts[i]) {
          sum.add((weights.empty() ? 1 : weights[i]) * columns[j][i]);
          size.add(weights.empty() ? 1 : weights[i]);
        }
      }
      for (double& x : columns[j]) {
        x -= sum.value() / size.value();
      }
    }
    const RobustRegression regression = robust_regression(columns, scores, weights, data.clusters);
    num_described = regression.num_rows;
    std::vector<double> z, p_values;
    for (std::size_t j = 0; j < columns.size(); j++) {
      z.push_back(regression.coefficients[j] / regression.standard_errors[j]);
      p_values.push_back(2 * normal_tail(std::abs(z.back())));
    }
    table = Value::list().add("feature", Value::texts_of(names)).add("estimate", Value::numbers_of(regression.coefficients)).add("se", Value::numbers_of(regression.standard_errors)).add("z", Value::numbers_of(z));
    table.add("p", Value::numbers_of(p_values));
  }

  std::string text = concat("Do the effects differ between observations? z = ", rounded(statistic, 2), ", ", causal_text_of_p(p), " (one-sided)\n");
  text += p < 0.05 ? "  They do: where forests predicted larger effects, they were larger.\n" : "  Not shown here: forests found no differences that came again in observations they had not seen. That does not prove that there are none.\n";
  if (num_used == 0) {
    text += "  No forest predicted different effects, so there was nothing to test.\n";
  }
  if (!table.is_none()) {
    text += concat("Best linear description of the effects (n = ", num_described, "):\n");
    std::size_t width = 7;
    for (const std::string& name : table.at("feature").texts()) {
      width = std::max(width, name.size());
    }
    const auto line = [&](const std::string& name, const std::vector<std::string>& cells) {
      std::string result = "  " + name + std::string(width > name.size() ? width - name.size() : 0, ' ');
      for (const std::string& cell : cells) {
        result += std::string(cell.size() < 11 ? 11 - cell.size() : 1, ' ') + cell;
      }
      return result + "\n";
    };
    text += line("feature", {"estimate", "se", "z", "p"});
    for (std::size_t j = 0; j < table.at("feature").size(); j++) {
      text += line(table.at("feature").texts()[j], {significant(table.at("estimate").numbers()[j], 3), significant(table.at("se").numbers()[j], 3), rounded(table.at("z").numbers()[j], 2),
                                                    significant(table.at("p").numbers()[j], 2)});
    }
  } else if (features_given == nullptr && core.columns.size() > 10) {
    text += "With more than 10 columns, name the 'features' for a linear description of the effects.\n";
  }
  return Value::list().add("statistic", Value::number(statistic)).add("p_value", Value::number(p)).add("statistics", Value::numbers_of(statistics)).add("table", table).add("n", Value::whole(num_described)).add("text", Value::text(text));
}

std::string CausalModel::summary() const {
  const Core& core = forest_.core();
  const bool two_arms = results_.has("arms");
  const CausalObservations data = causal_observations(core, results_);
  std::string text = concat("Causal forest: the effect of a treatment on a response, for each observation\ntraining data n = ", results_.at("n").as_number(), " with ", core.columns.size(), " columns, and ", core.forest->progress(),
                            core.forest->settings().honest ? " honest" : "", " trees\n");
  double low = std::numeric_limits<double>::infinity(), high = -low, treated = 0;
  for (std::size_t i = 0; i < data.w_hat.size(); i++) {
    if (!std::isnan(data.w_hat[i])) {
      low = std::min(low, data.w_hat[i]);
      high = std::max(high, data.w_hat[i]);
    }
    treated += data.w[i];
  }
  if (two_arms) {
    const std::vector<std::string>& arms = results_.at("arms").texts();
    const double share = causal_without_overlap(results_);
    text += concat("treatment: ", arms[1], " (", treated, ") against ", arms[0], " (", static_cast<double>(data.w.size()) - treated, ")\npropensities from ", significant(low, 3), " to ", significant(high, 3),
                   share > 0 ? concat("; ", significant(100 * share, 2), "% are below ", CAUSAL_LOW_PROPENSITY, " or above ", 1 - CAUSAL_LOW_PROPENSITY, ", where there is hardly anybody to compare with") : "", "\n");
  } else {
    text += concat("treatment: a number. The effects are for 1 more of it\n");
  }
  std::vector<double> effects;
  for (double effect : data.effects) {
    if (!std::isnan(effect)) {
      effects.push_back(effect);
    }
  }
  if (!effects.empty()) {
    std::sort(effects.begin(), effects.end());
    const auto at = [&](double share) { return significant(effects[static_cast<std::size_t>(share * static_cast<double>(effects.size() - 1) + 0.5)], 3); };
    text += concat("Effects of the observations, out of bag: lowest ", at(0), ", quartiles ", at(0.25), ", ", at(0.5), " and ", at(0.75), ", highest ", at(1), "\n");
  }
  if (effects.size() < data.effects.size()) {
    text += concat("  ", data.effects.size() - effects.size(), " have none\n");
  }
  text += causal_text_of_average(average_effect(Arguments().set("target", causal_without_overlap(results_) > 0 ? "overlap" : "all"), Caller()));
  return text + "Whether the effects really differ: YARF_heterogeneity()\n";
}

}  // namespace api
}  // namespace yarf
