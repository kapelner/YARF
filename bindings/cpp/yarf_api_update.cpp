// The model for other observations: YARF_update()
#include "yarf_forest.h"

#include "yarf_api_internal.hpp"

#include <cmath>

namespace yarf {
namespace api {

namespace {

const char* class_in_words(bool texts) { return texts ? "character or factor" : "numeric or logical"; }

// Old and new levels in one order: the new ones come last, unless they are given as a factor that has all the old ones in their order. Texts that were sorted stay so, as in Model::fit().
std::vector<std::string> join_levels(const std::vector<std::string>& old, const DataColumn& added, bool texts) {
  const auto is_in = [](const std::vector<std::string>& levels, const std::string& level) { return std::find(levels.begin(), levels.end(), level) != levels.end(); };
  std::vector<std::string> known, joined = old;
  for (const std::string& level : added.levels) {
    (is_in(old, level) ? known : joined).push_back(level);
  }
  if (texts) {
    if (std::is_sorted(old.begin(), old.end())) {
      std::sort(joined.begin(), joined.end());
    }
    return joined;
  }
  return known == old ? added.levels : joined;
}

// The rows `kept` of a column, and then the new values. argument: what these are, for messages
DataColumn with_new_values(const DataColumn& old, const std::vector<int>& kept, const Value& given, const std::string& argument) {
  DataColumn column = old;
  column.values.clear();
  for (int row : kept) {
    column.values.push_back(old.values[static_cast<std::size_t>(row)]);
  }
  const bool has_levels = old.is_factor || !old.levels.empty();
  const bool none_known = !given.is_text() && std::all_of(given.numbers().begin(), given.numbers().end(), [](double x) { return is_missing(x); });
  if (given.is_list() || (!none_known && has_levels != (given.is_text() || given.is_factor()))) {
    refuse("'", argument, "' has values of class ", given.is_list() ? "list" : class_in_words(given.is_text() || given.is_factor()), ", and those of the model are of class ", class_in_words(has_levels), ".");
  }
  if (none_known || !has_levels) {
    column.values.insert(column.values.end(), given.numbers().begin(), given.numbers().end());
    return column;
  }
  const DataColumn added = column_of(given, argument, false, true);
  column.levels = join_levels(old.levels, added, given.is_text());
  const auto code_of = [&](const std::string& level) { return 1 + static_cast<double>(std::find(column.levels.begin(), column.levels.end(), level) - column.levels.begin()); };
  std::set<std::string> unknown;
  for (double code : added.values) {
    const std::string level = is_missing(code) ? "" : added.levels[static_cast<std::size_t>(code) - 1];
    if (!is_missing(code) && std::find(old.levels.begin(), old.levels.end(), level) == old.levels.end()) {
      unknown.insert(level);
    }
    column.values.push_back(is_missing(code) ? MISSING : code_of(level));
  }
  if (!old.is_factor && !unknown.empty() && !(given.is_ordered() && column.levels == added.levels)) {
    refuse("'", argument, "' has levels that the model does not know (", joined(std::vector<std::string>(unknown.begin(), unknown.end())),
           "), and their place in the order is not known. Make it an ordered factor with all levels.");
  }
  std::size_t i = 0;
  for (int row : kept) {
    const double code = old.values[static_cast<std::size_t>(row)];
    column.values[i++] = is_missing(code) ? MISSING : code_of(old.levels[static_cast<std::size_t>(code) - 1]);
  }
  return column;
}

// The same for a table. The columns are found by their names
Value with_new_rows(const std::vector<DataColumn>& old, const std::vector<int>& kept, const Value* given, const std::string& argument, const Caller& caller) {
  std::vector<std::string> missing, ignored;
  for (const DataColumn& column : old) {
    if (given != nullptr && given->find(column.name) == nullptr) {
      missing.push_back(column.name);
    }
  }
  if (!missing.empty()) {
    refuse("'", argument, "' does not have these columns of the training data: ", joined(missing), ".");
  }
  for (std::size_t j = 0; given != nullptr && j < given->size(); j++) {
    const std::string& name = given->names()[j];
    if (std::none_of(old.begin(), old.end(), [&](const DataColumn& column) { return column.name == name; })) {
      ignored.push_back(name);
    }
  }
  if (!ignored.empty()) {
    warn(caller, concat("'", argument, "' has columns that the training data do not have, which are ignored: ", joined(ignored), "."));
  }
  std::vector<DataColumn> columns;
  for (const DataColumn& column : old) {
    columns.push_back(with_new_values(column, kept, given == nullptr ? Value() : *given->find(column.name), concat(argument, "$", column.name)));
  }
  return table_of(columns);
}

// The number of observations in a table, whose columns must be equally long. 0 without one
int rows_of_new(const Value* table, const std::string& argument) {
  if (table == nullptr) {
    return 0;
  }
  columns_of(*table, argument);  // checks them
  return num_rows(*table);
}

// Strata or clusters of all observations, or NONE
Value with_new_groups(const std::vector<DataColumn>& old, const std::vector<int>& kept, const Value& given, const std::string& argument) {
  if (old.empty()) {
    return Value();
  }
  Value groups = given;
  if (given.is_numeric() || given.kind() == Value::Kind::FLAG) {  // as in Model::fit()
    const std::set<double> different(given.numbers().begin(), given.numbers().end());
    std::vector<std::string> levels;
    std::vector<double> codes;
    for (double value : different) {
      levels.push_back(given.kind() == Value::Kind::FLAG ? (value != 0 ? "TRUE" : "FALSE") : significant(value, 15));
    }
    for (double value : given.numbers()) {
      codes.push_back(static_cast<double>(std::distance(different.begin(), different.find(value))));
    }
    groups = Value::factor(codes, levels);
  }
  return value_of(with_new_values(old[0], kept, groups, argument));
}

// The argument n_max_per_tree, or NONE if it was not given. Files of older versions only know the size of the samples
Value largest_sample(const Core& core) {
  if (core.used.has("n_max_per_tree")) {
    return core.used.at("n_max_per_tree");
  }
  const Settings& settings = core.forest->settings();
  if (!settings.stratum_sizes.empty()) {
    return Value();
  }
  const double fraction = core.used.has("sample_fraction") ? core.used.at("sample_fraction").as_number() : settings.honest ? 0.5 : settings.replace ? 1 : 0.632;
  const double usual = std::max(1.0, std::nearbyint(fraction * core.forest->n()));
  return settings.sample_size == usual || core.used.has("sample_fraction") ? Value() : Value::whole(settings.sample_size);
}

// With draws_by_node, how often an observation is in a Poisson bootstrap sample depends on its number, so that it does not change if others are taken out. The new observations get the numbers after the last one.
// From 0; empty: these are 0, 1, ..., or do not matter
std::vector<int> numbers_of_rows(const ForestModel& forest, const std::vector<int>& kept, int num_new) {
  const Settings& settings = forest.settings();
  if (!settings.draws_by_node || !settings.poisson_bootstrap) {
    return {};
  }
  const std::vector<int>& old = settings.row_numbers;
  const int last = old.empty() ? forest.n() - 1 : old.back();
  if (last >= std::numeric_limits<int>::max() - num_new - 1) {
    refuse("The observations of this model have used up all numbers. Build it again.");
  }
  std::vector<int> numbers;
  for (int row : kept) {
    numbers.push_back(old.empty() ? row : old[static_cast<std::size_t>(row)]);
  }
  for (int k = 1; k <= num_new; k++) {
    numbers.push_back(last + k);
  }
  return numbers.back() == static_cast<int>(numbers.size()) - 1 ? std::vector<int>() : numbers;
}

// The threshold for the classes that there are now. Shares that were given are for certain classes, and nobody has said what they are for others
Value threshold_for(const Value& threshold, const std::vector<std::string>& y_levels) {
  if (!threshold.is_numeric()) {
    return threshold;
  }
  const std::vector<std::string>& names = threshold.names();
  if (std::set<std::string>(names.begin(), names.end()) != std::set<std::string>(y_levels.begin(), y_levels.end())) {
    refuse("The threshold of this model has numbers for the classes ", joined(names), ", but the classes would be ", joined(y_levels), ". Remove it first, with YARF_threshold(model, \"none\"), and set it again for the new model.");
  }
  std::vector<double> numbers;
  for (const std::string& level : y_levels) {
    numbers.push_back(threshold.numbers()[static_cast<std::size_t>(std::find(names.begin(), names.end(), level) - names.begin())]);
  }
  return Value::numbers_of(numbers).set_names(y_levels);
}

// Throws if the settings of a model do not say what its trees would be for other observations
void check_can_be_updated(const Core& core) {
  if (core.used.has("part_of")) {
    refuse("This forest is a part of a model of ", core.used.at("part_of").as_text(),
           "(). Its responses are what the other part leaves over, which would be something else with other observations, so YARF_update() cannot update it. Fit the whole model again.");
  }
  if (core.forest->pruned_by_hand()) {
    refuse("The trees were pruned by a function of your own, and those for other observations would not be. Update the model first, and prune then.");
  }
  if (!core.forest->draws_samples() || !core.other_indices.empty()) {
    refuse("The samples of this model were given ('bootstrap_indices' or 'other_indices', as YARFCART() does too), so there are none for other observations. Build it again with new ones.");
  }
  if (core.used.at("replace_missing_data_with_x_j_bar").as_flag()) {
    refuse("Missing values of this model were replaced by averages, which would be others now, and the model does not know any more where they were. Build it again.");
  }
}

}  // namespace

Model Model::update(const Arguments& arguments, const Caller& caller) const {
  const Core& core = this->core();
  const Reader read(arguments, "YARF_update()");
  const Value *X_new = read.find("X_new"), *y_new = read.find("y_new"), *Xother_new = read.find("Xother_new");
  const double cache = read.number("stream_max_memory_cache", core.used.at("stream_max_memory_cache").as_number(), 0, std::numeric_limits<double>::infinity(), false);
  read.also({"weights_new", "strata_new", "clusters_new"});
  const ForestModel& forest = *core.forest;
  const int n = forest.n(), num_new = rows_of_new(X_new, "X_new"), num_other = rows_of_new(Xother_new, "Xother_new");
  const std::vector<int> removed = read.indices("remove", n, "observations");
  read.finish();
  const int num_completed = static_cast<int>(completed_trees(core).size());
  check_can_be_updated(core);
  if (std::set<int>(removed.begin(), removed.end()).size() != removed.size()) {
    refuse("'remove' has an observation twice.");
  }
  if (num_new == 0 && removed.empty()) {
    refuse("There is nothing to update: give new observations in 'X_new' and 'y_new', or the numbers of those to take out in 'remove'.");
  }
  if (num_new == 0 && y_new != nullptr && y_new->size() > 0) {
    refuse("'y_new' has responses, but 'X_new' has no observations for them.");
  }
  std::vector<char> gone(static_cast<std::size_t>(n), 0);
  for (int row : removed) {
    gone[static_cast<std::size_t>(row)] = 1;
  }
  std::vector<int> kept;
  for (int i = 0; i < n; i++) {
    if (gone[static_cast<std::size_t>(i)] == 0) {
      kept.push_back(i);
    }
  }
  if (kept.empty() && num_new == 0) {
    refuse("No observations are left.");
  }

  // --- the data ---
  const TrainingData& data = forest.data();
  if (num_new > 0) {
    if (y_new == nullptr) {
      refuse("'y_new' is missing: the responses of the new observations.");
    }
    if (y_new->size() != static_cast<std::size_t>(num_new)) {
      refuse("'y_new' must have a response for each of the ", num_new, " new observations.");
    }
    if (!core.is_a_regression() && !(y_new->is_factor() || y_new->is_text())) {
      refuse("This model is a classification, so 'y_new' must be a factor, or have the names of the classes.");
    }
    if (core.is_a_regression() && !y_new->is_numeric()) {
      refuse("This model is a regression, so 'y_new' must be numeric.");
    }
    if (core.other_columns.empty() != (Xother_new == nullptr)) {
      refuse(Xother_new != nullptr ? "'Xother_new' is given, but the model has no 'Xother'." : "The model has 'Xother', so 'Xother_new' is needed, with a row for each new observation.");
    }
    if (Xother_new != nullptr && num_other != num_new) {
      refuse("'Xother_new' must have a row for each of the ", num_new, " new observations.");
    }
  }
  // what the new observations need if the others have it, and only then
  const auto of_new = [&](const std::string& name, bool has) {
    const std::string argument = name + "_new";
    const Value* given = read.find(argument);
    if (!has && given != nullptr) {
      refuse("'", argument, "' is given, but the model has no '", name, "'.");
    }
    if (!has || num_new == 0) {
      return Value();
    }
    const bool right = given != nullptr && !given->is_list() && given->size() == static_cast<std::size_t>(num_new) &&
                       (given->is_text() || std::none_of(given->numbers().begin(), given->numbers().end(), [](double x) { return is_missing(x); }));
    if (!right) {
      refuse("The model has '", name, "', so '", argument, "' is needed, with a value for each of the ", num_new, " new observations.");
    }
    return *given;
  };
  const Value *features = num_new > 0 ? X_new : nullptr, *others = num_new > 0 ? Xother_new : nullptr;
  Arguments all;  // for prepare(). They count from 0, and no number of a row or column in them comes from the user
  all.set("X", with_new_rows(columns_with_values(core), kept, features, "X_new", caller));
  if (!core.other_columns.empty()) {
    all.set("Xother", with_new_rows(core.other_columns, kept, others, "Xother_new", caller));
  }
  DataColumn y;
  y.is_factor = !core.is_a_regression();
  y.levels = core.y_levels;
  y.values.assign(data.y.data(), data.y.data() + data.y.size());
  all.set("y", value_of(with_new_values(y, kept, num_new > 0 ? *y_new : Value(), "y_new")));
  const Value weights_new = of_new("weights", core.used.has("weights"));
  if (core.used.has("weights")) {
    std::vector<double> weights;
    for (int row : kept) {
      weights.push_back(data.weights[static_cast<std::size_t>(row)]);
    }
    if (!weights_new.is_none() && !weights_new.is_numeric()) {
      refuse("'weights_new' must be numbers.");
    }
    weights.insert(weights.end(), weights_new.numbers().begin(), weights_new.numbers().end());
    all.set("weights", Value::numbers_of(weights));
  }
  all.set("strata", with_new_groups(core.strata, kept, of_new("strata", !core.strata.empty()), "strata_new"));
  all.set("clusters", with_new_groups(core.clusters, kept, of_new("clusters", !core.clusters.empty()), "clusters_new"));

  // --- the arguments of the model ---
  const Settings& settings = forest.settings();
  const bool is_partial = forest.stopped() && !forest.converged();  // by stop() or max_seconds
  for (const char* name : {"allow_missingness_in_y", "num_trees", "honest", "mtry", "nodesize", "max_leaves", "max_depth", "min_leaf_size", "factors", "split_rule", "num_random_splits", "monotone",
                           "interaction_constraints", "feature_penalty", "class_weights", "feature_weights", "always_try", "redraw_constant", "draws_by_node", "output_names", "trees_per_round", "use_missing_data",
                           "blocks", "circular_blocks", "oob_gap", "no_missing_data_split_rule", "sample_fraction", "sample_sizes", "fit_until_convergence", "tolerance"}) {
    all.set(name, core.used.at(name));
  }
  if (core.used.has("mtry") && settings.mtry == forest.p()) {
    all.set("mtry", "all");  // the number of features can change with the levels of factors
  }
  if (core.used.at("balanced_sample_sizes").as_flag()) {
    all.set("sample_sizes", "balanced");
  }
  if (is_partial) {
    all.set("num_trees", num_completed);
    all.set("fit_until_convergence", false);
  }
  all.set("n_max_per_tree", largest_sample(core));
  all.set("replace", settings.replace);
  all.set("poisson_bootstrap", settings.poisson_bootstrap);
  all.set("stream_max_memory_cache", cache);
  all.set("seed", Value::number(static_cast<double>(core.seed)));
  all.set("verbose", false);
  const std::vector<std::string>& known = fit_arguments();
  for (const auto& script : core.scripts) {
    const std::string argument = custom_function_spec(script.first).argument;
    if (std::find(known.begin(), known.end(), argument) != known.end() && !(is_partial && script.first == "converged")) {
      all.set(argument, script.second);
    }
  }
  if (!core.shared_scripts.empty()) {
    all.set("shared_scripts", core.shared_scripts);
  }
  Caller silent = caller;
  silent.print = nullptr;
  const Model prepared = prepare(all, silent);
  Core& updated = prepared.core();

  // --- what prepare() does not know: a merged forest has other seeds, the leaves may be changed after all trees are built, and the rows keep their numbers ---
  Settings changed = updated.forest->settings();
  changed.trim_alpha = settings.trim_alpha;
  changed.shrink_lambda = settings.shrink_lambda;
  changed.row_numbers = numbers_of_rows(forest, kept, num_new);
  const std::size_t same = std::min(core.tree_seeds.size(), updated.tree_seeds.size());
  std::copy_n(core.tree_seeds.begin(), same, updated.tree_seeds.begin());
  const Hooks hooks = updated.forest->current_hooks();
  updated.forest.reset(new ForestModel(updated.forest->data(), changed, {}, {}, updated.tree_seeds, updated.seed));
  if (!updated.scripts.empty()) {
    updated.forest->set_hooks([&](Hooks& own) { own = hooks; });
  }
  for (const char* name : {"seed", "verbose", "serialize", "debug_log"}) {
    updated.used.set(name, core.used.at(name));
  }
  updated.used.set("wait", Value::flag(true));
  if (!changed.row_numbers.empty()) {
    updated.used.set("row_numbers", value_of_row_numbers(changed.row_numbers));
  }
  updated.pruning = settings.trim_alpha > 0 ? core.pruning : Value();
  updated.shrinkage = settings.shrink_lambda > 0 ? core.shrinkage : Value();
  const Corrections& ours = ModelAccess::corrections(*this);
  Corrections corrections;
  corrections.threshold = threshold_for(ours.threshold, updated.y_levels);
  corrections.probabilities = ours.probabilities;
  corrections.waited = true;

  updated.forest->update_from(forest, kept);  // if that is possible, the engine takes over what is the same in the old trees. The result does not depend on it
  updated.forest->build(caller.num_threads);
  updated.forest->wait(poll_of(caller));
  check_output_names(updated);
  if (!ours.calibration_method.empty()) {
    corrections = fit_corrections(updated, ours.calibration_method, corrections, caller);
  }
  return ModelAccess::make(ModelAccess::share(prepared), corrections);
}

Value value_of_row_numbers(const std::vector<int>& numbers) {
  std::vector<double> from_1;
  for (int number : numbers) {
    from_1.push_back(static_cast<double>(number) + 1);
  }
  return Value::array(Value::Kind::WHOLE, from_1);
}

Results Model::update_counts() const {
  const ForestModel& forest = *core().forest;
  const UpdateCounts& counts = forest.update_counts();
  const auto whole = [](double x) { return Value::whole(x); };
  return Value::list()
      .add("nodes", whole(static_cast<double>(counts.nodes)))
      .add("confirmed", whole(static_cast<double>(counts.confirmed)))
      .add("searched", whole(static_cast<double>(counts.searched)))
      .add("in_vain", whole(static_cast<double>(counts.in_vain)))
      .add("walked", whole(static_cast<double>(counts.walked)))
      .add("bytes", whole(static_cast<double>(forest.bytes_of_blocks())))
      .add("bytes_of_ranks", whole(static_cast<double>(forest.ranks().bytes())))
      .add("bytes_of_leaves", whole(static_cast<double>(forest.bytes_of_oob_leaves())));
}

}  // namespace api
}  // namespace yarf
