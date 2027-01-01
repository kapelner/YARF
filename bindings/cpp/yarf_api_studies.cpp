// Studies of a model: importance and its tests, interactions, selection, rules and proximities
#include "yarf_forest.h"

#include "yarf_api_internal.hpp"
#include "yarf_api_tables.hpp"
#include "yarf_importance.h"
#include "yarf_proximity.h"
#include "yarf_rules.h"
#include "yarf_studies.h"

#include <cmath>
#include <numeric>

namespace yarf {
namespace api {

namespace {

// groups of columns of X, in which features are taken together
struct StudiesGroups {
  std::vector<std::string> names;
  std::vector<std::vector<int>> features;
  std::vector<std::vector<std::string>> columns;  // the names of the columns of each
};

// covariates: names or numbers of columns, or a list of groups of them, which may have names. nullptr: each column
StudiesGroups studies_groups_of(const Core& core, const Value* covariates, int first_index) {
  std::vector<Value> groups;
  std::vector<std::string> given_names;
  if (covariates == nullptr) {
    for (const std::string& name : core.column_names()) {
      groups.push_back(Value::text(name));
    }
  } else {
    given_names = covariates->names();
    if (covariates->is_list()) {
      groups = covariates->items();
    } else {
      for (int k = 0; k < static_cast<int>(covariates->size()); k++) {
        groups.push_back(tables::elements(*covariates, {k}));
      }
    }
  }
  if (groups.empty()) {
    refuse("'covariates' must have at least one covariate.");
  }
  StudiesGroups result;
  for (std::size_t g = 0; g < groups.size(); g++) {
    const std::vector<int> places = tables::places_of(core, groups[g], first_index);
    if (std::set<int>(places.begin(), places.end()).size() != places.size()) {
      refuse("A group in 'covariates' has the same column twice.");
    }
    result.features.push_back(features_of_columns(core, places));
    result.columns.push_back(tables::names_at(core, places));
    result.names.push_back(g < given_names.size() && !given_names[g].empty() ? given_names[g] : joined(result.columns.back()));
  }
  return result;
}

Value studies_lists_of(const std::vector<std::vector<std::string>>& texts) {
  Value result = Value::list();
  for (const std::vector<std::string>& some : texts) {
    result.append(Value::texts_of(some));
  }
  return result;
}

template <class Item>
std::vector<Item> studies_in_order(const std::vector<Item>& items, const std::vector<int>& order) {
  std::vector<Item> result;
  for (int i : order) {
    result.push_back(items[static_cast<std::size_t>(i)]);
  }
  return result;
}

// is x to come before y, the largest first and missing ones last?
bool studies_larger(double x, double y) { return std::isnan(y) ? !std::isnan(x) : x > y; }

std::vector<int> studies_places(std::size_t n) {
  std::vector<int> places(n);
  std::iota(places.begin(), places.end(), 0);
  return places;
}

bool studies_other_samples(const Model& model) { return model.samples_are_drawn() && model.core().other_indices.empty(); }

Proximity studies_proximity_called(const std::string& name) { return name == "gap" ? Proximity::GAP : name == "oob" ? Proximity::OOB : Proximity::LEAF; }

}  // namespace

Results Model::importance(const Arguments& arguments, const Caller& caller) const {
  Core& core = this->core();
  const Reader read(arguments, "YARF_importance()");
  ImportanceOptions options;
  const std::string type = read.choice("type", "permutation", importance_types());
  options.type = importance_type_called(type);
  options.num_permutations = read.count("num_permutations", 0);
  options.num_subsamples = read.count("num_subsamples", 0, 0);
  options.subsample_size = read.count("subsample_size", 0);
  options.seed = read.seed("seed", core.seed);
  options.min_correlation = read.number("min_correlation", MISSING, 0, 1);
  options.min_cell_size = read.count("min_cell_size", 0);
  const Value* covariates = read.find("covariates");
  read.finish();
  if (type != "conditional" && (read.given("min_correlation") || read.given("min_cell_size"))) {
    refuse("'min_correlation' and 'min_cell_size' have an effect only with type = \"conditional\".");
  }
  if (!permutes(options.type)) {
    if (read.given("num_permutations")) {
      refuse("'num_permutations' has no effect with type = \"", type, "\", which permutes nothing.");
    }
    if (options.num_subsamples == 0 && read.given("seed")) {
      refuse("'seed' has no effect with type = \"", type, "\" without 'num_subsamples', as nothing is random then.");
    }
  }
  if (options.num_subsamples == 0 && read.given("subsample_size")) {
    refuse("'subsample_size' has no effect without 'num_subsamples'.");
  }
  if (options.num_subsamples == 1) {
    refuse("Standard errors need at least two subsamples.");
  }
  if (options.num_subsamples > 0 && !studies_other_samples(*this)) {
    refuse("The 'bootstrap_indices' or 'other_indices' of this model were given or come from a file, so YARF cannot draw samples from a part of the observations: there are no standard errors.");
  }
  if (options.num_subsamples > 0) {
    refuse_in_time(core, "Standard errors of importances");
  }
  const StudiesGroups groups = studies_groups_of(core, covariates, read.first_index());
  if (permutes(options.type)) {  // the others have squared errors of the probabilities
    warn_of_votes(ModelAccess::corrections(*this), "The error that rises is", caller);
  }
  options.groups = groups.features;
  const Importance result = yarf::importance(*core.forest, options, caller.num_threads, poll_of(caller));
  std::vector<int> order;
  std::vector<double> values, errors;
  for (const Importance::Group& group : result.groups) {
    order.push_back(group.number);
    values.push_back(group.value);
    errors.push_back(group.standard_error);
  }
  return Value::list()
      .add("table", Value::list()
                        .add("name", Value::texts_of(studies_in_order(groups.names, order)))
                        .add("importance", Value::numbers_of(values))
                        .add("standard_error", Value::numbers_of(errors))
                        .add("features", studies_lists_of(studies_in_order(groups.columns, order))))
      .add("type", Value::text(type))
      .add("loss", Value::number(result.loss))
      .add("unit", Value::text(result.unit));
}

// The result has two components that R's has not: `covariates` and `error_kind`, for plot_importance_test()
Results Model::importance_test(const Arguments& arguments, const Caller& caller) const {
  Core& core = this->core();
  const Reader read(arguments, "cov_importance_test()");
  const std::string method = read.choice("method", "refit", {"refit", "exchange", "negative"});
  const int num_permutations = read.count("num_permutation_samples", method == "refit" ? 100 : 1000);
  const bool plot = read.flag("plot", method == "refit");
  const std::int64_t seed = read.seed("seed", core.seed);
  const Value* covariates = read.find("covariates");
  read.finish();
  if (plot && method != "refit") {
    refuse("There is a plot only for method = \"refit\".");
  }
  if (method == "negative" && read.given("num_permutation_samples")) {
    refuse("'num_permutation_samples' has no effect with method = \"negative\", which permutes nothing.");
  }
  const std::vector<int> places = covariates == nullptr ? std::vector<int>() : tables::places_of(core, *covariates, read.first_index());
  const std::vector<int> features = features_of_columns(core, places);
  if (method != "refit" && !samples_are_drawn()) {
    refuse("The 'bootstrap_indices' of this model were given or come from a file, so YARF cannot draw other samples: only method = \"refit\" is possible.");
  }
  if (!places.empty() && features.empty()) {
    refuse("These covariates have no values, so no tree can split them: ", joined(tables::names_at(core, places)));
  }
  warn_of_votes(ModelAccess::corrections(*this), "The error that is tested is", caller);

  if (method == "negative") {
    const NegativeImportances test = negative_importances_test(*core.forest, {}, seed, caller.num_threads, poll_of(caller));
    if (test.num_negative < 50) {
      warn(caller, concat("Only ", test.num_negative, " variables have a negative importance, so the p-values are coarse. This method is for many variables of which most do not matter."));
    }
    std::vector<int> order = covariates == nullptr ? studies_places(core.columns.size()) : places;
    std::stable_sort(order.begin(), order.end(), [&](int i, int j) {
      const std::size_t a = static_cast<std::size_t>(i), b = static_cast<std::size_t>(j);
      return test.p_values[a] != test.p_values[b] ? test.p_values[a] < test.p_values[b] : studies_larger(test.importance[a], test.importance[b]);
    });
    const Value table = tables::rows_of(
        Value::list().add("name", Value::texts_of(core.column_names())).add("importance", Value::numbers_of(test.importance)).add("pval", Value::numbers_of(test.p_values)), order);
    print(caller, tables::text_of(table, 3, true, 20));
    if (order.size() > 20) {
      print(caller, concat("... and ", order.size() - 20, " more\n"));
    }
    return Value::list().add("table", table).add("num_negative", Value::whole(test.num_negative));
  }

  if (!core.clusters.empty()) {
    warn(caller, "The observations are permuted as if they had no clusters, so the p-value can be too small.");
  } else if (!groups_that_stay(core).empty()) {
    warn(caller, "The observations are permuted as if they had no order in time, so the p-value can be too small.");
  }
  const std::vector<std::string> names = tables::names_at(core, places);
  const bool custom_cost = core.has_script("oob_cost");
  PermutationTest test;
  if (method == "exchange") {
    ExchangeOptions options;
    options.num_exchanges = num_permutations;
    options.seed = seed;
    test = tree_exchange_test(*core.forest, features, options, caller.num_threads, poll_of(caller));
  } else {
    print(caller, permutation_title(names) + " \n");
    // the error in the true, unpermuted model is the yardstick for those of the permuted ones
    test = permutation_test(*core.forest, core.num_classes(), custom_cost, features, num_permutations, seed, caller.num_threads,
                            [&](int b) {
                              print(caller, (b + 1) % 50 == 0 ? ".\n" : ".");
                              if (caller.on_step) {
                                caller.on_step("permutation", Value::list().add("number", tables::index(std::vector<int>{b})));
                              }
                            },
                            poll_of(caller));
    print(caller, "\n");
  }
  print(caller, "p_val = " + significant(test.p_value, 7) + " \n");
  return Value::list()
      .add("permutation_samples_of_error", Value::numbers_of(test.permuted))
      .add("observed_error_estimate", Value::number(test.observed))
      .add("pval", Value::number(test.p_value))
      .add("covariates", Value::texts_of(names))
      .add("error_kind", Value::text(custom_cost ? "custom" : core.is_a_regression() ? "regression" : "classification"));
}

namespace {

// the argument `class` as the number of the class, from 1; 0: not given
int studies_class(const Core& core, const Value* of_class) {
  if (of_class == nullptr) {
    return 0;
  }
  if (core.is_a_regression()) {
    refuse("'class' is only for classifications.");
  }
  const std::string name = of_class->size() != 1 ? "" : of_class->is_text() ? of_class->as_text() : of_class->is_factor() ? of_class->levels().at(static_cast<std::size_t>(of_class->as_number())) : significant(of_class->as_number(), 15);
  const auto found = std::find(core.y_levels.begin(), core.y_levels.end(), name);
  if (found == core.y_levels.end()) {
    refuse("'class' must be one of \"", joined(core.y_levels, "\", \""), "\".");
  }
  return static_cast<int>(found - core.y_levels.begin()) + 1;
}

}  // namespace

Value Model::prevalence(const Arguments& arguments, const Caller& caller) const {
  const Core& core = this->core();
  const Reader read(arguments, "prevalence()");
  const Value *sets = read.find("sets"), *of_class = read.find("class");
  read.finish();
  if (sets == nullptr || !sets->is_list() || sets->size() == 0) {
    refuse("'sets' must be a list with the names or numbers of the columns of X in each set.");
  }
  std::vector<std::vector<int>> columns;
  for (const Value& set : sets->items()) {
    columns.push_back(columns_called(set, core.column_names(), "sets", read.first_index()));
  }
  completed_trees(core);  // or an error
  return Value::numbers_of(prevalence_on_paths(*core.forest, columns, studies_class(core, of_class), caller.num_threads, poll_of(caller)));
}

Results Model::interactions(const Arguments& arguments, const Caller& caller) const {
  Core& core = this->core();
  const Reader read(arguments, "YARF_interactions()");
  InteractionOptions options;
  options.num_iterations = read.count("num_iterations", 3);
  options.num_bootstraps = read.count("num_bootstraps", 20);
  options.num_intersections = read.count("num_intersections", 500);
  options.depth = read.count("depth", 5, 1, 20);
  options.seed = read.seed("seed", core.seed);
  const Value* of_class = read.find("class");
  read.finish();
  options.of_class = studies_class(core, of_class);
  refuse_in_time(core, "Stable interactions");
  if (!studies_other_samples(*this)) {
    refuse("The 'bootstrap_indices' or 'other_indices' of this model were given or come from a file, so YARF cannot build forests on other samples.");
  }
  const StableInteractions result = stable_interactions(*core.forest, options, caller.num_threads, poll_of(caller));
  std::vector<std::string> names;
  std::vector<int> sizes;
  std::vector<double> stability, prevalence, by_chance;
  std::vector<std::vector<std::string>> features;
  for (const StableInteractions::Set& set : result.sets) {
    features.push_back(tables::names_at(core, set.features));
    names.push_back(joined(features.back(), " x "));
    sizes.push_back(static_cast<int>(set.features.size()));
    stability.push_back(set.stability);
    prevalence.push_back(set.prevalence);
    by_chance.push_back(set.by_chance);
  }
  return Value::list()
      .add("table", Value::list()
                        .add("name", Value::texts_of(names))
                        .add("size", tables::whole(sizes))
                        .add("stability", Value::numbers_of(stability))
                        .add("prevalence", Value::numbers_of(prevalence))
                        .add("by_chance", Value::numbers_of(by_chance))
                        .add("features", studies_lists_of(features)))
      .add("losses", Value::numbers_of(result.losses))
      .add("weights", Value::numbers_of(result.weights).set_names(core.column_names()));
}

Results Model::select(const Arguments& arguments, const Caller& caller) const {
  Core& core = this->core();
  const Reader read(arguments, "YARF_select()");
  SelectOptions options;
  const std::string type = read.choice("type", "permutation", importance_types());
  options.type = importance_type_called(type);
  options.alpha = read.number("alpha", 0.01, 0, 1);
  options.max_rounds = read.count("max_rounds", 100);
  options.seed = read.seed("seed", core.seed);
  const bool verbose = read.flag("verbose", false);
  const Value* covariates = read.find("covariates");
  read.finish();
  const StudiesGroups groups = studies_groups_of(core, covariates, read.first_index());
  std::set<std::string> used;
  std::vector<std::string> twice;
  for (const std::vector<std::string>& columns : groups.columns) {
    for (const std::string& column : columns) {
      if (!used.insert(column).second && std::find(twice.begin(), twice.end(), column) == twice.end()) {
        twice.push_back(column);
      }
    }
  }
  if (!twice.empty()) {
    refuse("Each covariate can be in one group only. In several are: ", joined(twice));
  }
  if (permutes(options.type)) {
    warn_of_votes(ModelAccess::corrections(*this), "The error that rises is", caller);
  }
  options.groups = groups.features;
  const Selection result = select_features(*core.forest, options, caller.num_threads,
                                           [&](int round, int confirmed, int rejected, int tentative) {
                                             if (verbose) {
                                               print(caller, concat("round ", round, ": ", confirmed, " confirmed, ", rejected, " rejected, ", tentative, " tentative\n"));
                                             }
                                             if (caller.on_step) {
                                               caller.on_step("round", Value::list()
                                                                           .add("round", Value::whole(round))
                                                                           .add("confirmed", Value::whole(confirmed))
                                                                           .add("rejected", Value::whole(rejected))
                                                                           .add("tentative", Value::whole(tentative)));
                                             }
                                           },
                                           poll_of(caller));
  const auto rank = [&](int i) {
    const Selection::Decision decision = result.decisions[static_cast<std::size_t>(i)];
    return decision == Selection::CONFIRMED ? 0 : decision == Selection::TENTATIVE ? 1 : 2;
  };
  std::vector<int> order = studies_places(groups.names.size());
  std::stable_sort(order.begin(), order.end(), [&](int i, int j) {
    return rank(i) != rank(j) ? rank(i) < rank(j) : studies_larger(result.importance[static_cast<std::size_t>(i)], result.importance[static_cast<std::size_t>(j)]);
  });
  std::vector<std::string> decisions, selected, tentative;
  for (int i : order) {
    const std::string& name = groups.names[static_cast<std::size_t>(i)];
    decisions.push_back(rank(i) == 0 ? "confirmed" : rank(i) == 1 ? "tentative" : "rejected");
    if (rank(i) == 0) {
      selected.push_back(name);
    } else if (rank(i) == 1) {
      tentative.push_back(name);
    }
  }
  return Value::list()
      .add("selected", Value::texts_of(selected))
      .add("tentative", Value::texts_of(tentative))
      .add("table", Value::list()
                        .add("name", Value::texts_of(studies_in_order(groups.names, order)))
                        .add("decision", Value::texts_of(decisions))
                        .add("importance", Value::numbers_of(studies_in_order(result.importance, order)))
                        .add("hits", tables::whole(studies_in_order(result.hits, order)))
                        .add("rounds", tables::whole(studies_in_order(result.rounds, order))))
      .add("highest_shadow", Value::numbers_of(result.highest_shadow))
      .add("type", Value::text(type));
}

Results Model::rules(const Arguments& arguments, const Caller& caller) const {
  Core& core = this->core();
  const Reader read(arguments, "YARF_rules()");
  RuleOptions options;
  options.depth = read.count("depth", 2);
  options.num_quantiles = read.count("num_quantiles", 10, 2);
  options.num_trees = read.count("num_trees", 1000);
  options.max_rules = read.count("max_rules", 25);
  options.min_frequency = read.number("min_frequency", MISSING, 0, 1);
  options.num_folds = read.count("num_folds", 10, 2);
  options.seed = read.seed("seed", core.seed);
  read.finish();
  if (!core.is_a_regression() && core.num_classes() != 2) {
    refuse("There are rules only for regressions and for classifications with two classes.");
  }
  if (core.forest->settings().honest) {
    refuse("The rules are chosen and estimated from the same observations, so they are not honest. Extract them from a forest with honest = FALSE.");
  }
  refuse_in_time(core, "Rules");
  if (!studies_other_samples(*this)) {
    refuse("The 'bootstrap_indices' or 'other_indices' of this model were given or come from a file, so YARF cannot draw others.");
  }
  std::vector<char> is_level;
  for (int column : core.of_column) {
    is_level.push_back(core.columns[static_cast<std::size_t>(column)].levels.empty() ? 0 : 1);
  }
  const RuleList list = extract_rules(*core.forest, options, caller.num_threads, poll_of(caller));
  std::vector<std::string> text;
  std::vector<double> frequency, weight, if_true, if_false, value;
  std::vector<int> num_true, rule, feature, below, missing_holds;
  for (std::size_t r = 0; r < list.rules.size(); r++) {
    const Rule& one = list.rules[r];
    text.push_back(yarf::text_of(one, core.forest->data().feature_names, is_level));
    frequency.push_back(one.frequency);
    weight.push_back(one.weight);
    if_true.push_back(one.if_true);
    if_false.push_back(one.if_false);
    num_true.push_back(one.num_true);
    for (const Condition& condition : one.conditions) {
      rule.push_back(static_cast<int>(r));
      feature.push_back(condition.feature);
      value.push_back(condition.value);
      below.push_back(condition.below ? 1 : 0);
      missing_holds.push_back(condition.missing_holds ? 1 : 0);
    }
  }
  Value tried;
  if (!read.given("min_frequency")) {
    std::vector<double> frequencies, unexplained, stability;
    std::vector<int> num_rules;
    for (const RuleList::Tried& one : list.tried) {
      frequencies.push_back(one.min_frequency);
      num_rules.push_back(one.num_rules);
      unexplained.push_back(one.unexplained);
      stability.push_back(one.stability);
    }
    tried = Value::list()
                .add("min_frequency", Value::numbers_of(frequencies))
                .add("num_rules", tables::whole(num_rules))
                .add("unexplained", Value::numbers_of(unexplained))
                .add("stability", Value::numbers_of(stability));
  }
  return Value::list()
      .add("rules", Value::list()
                        .add("rule", Value::texts_of(text))
                        .add("frequency", Value::numbers_of(frequency))
                        .add("weight", Value::numbers_of(weight))
                        .add("if_true", Value::numbers_of(if_true))
                        .add("if_false", Value::numbers_of(if_false))
                        .add("num_true", tables::whole(num_true)))
      .add("explains", Value::text(core.is_a_regression() ? "the prediction" : "the probability of \"" + core.y_levels.back() + "\""))
      .add("constant", Value::number(list.constant))
      .add("min_frequency", Value::number(list.min_frequency))
      .add("penalty", Value::number(list.penalty))
      .add("tried", tried)
      .add("conditions", Value::list()
                             .add("rule", tables::index(rule))
                             .add("feature", tables::index(feature))
                             .add("value", Value::numbers_of(value))
                             .add("below", tables::flags(below))
                             .add("missing_holds", tables::flags(missing_holds)));
}

Value Model::predict_rules(const Results& rules, const Arguments& arguments, const Caller& caller) const {
  Core& core = this->core();
  const Reader read(arguments, "predict()");
  const std::string type = read.choice("type", "response", {"response", "prob", "rules"});
  const Value* new_data = read.find("new_data");
  read.finish();
  if (type == "prob" && core.is_a_regression()) {
    refuse("There are probabilities only for classifications.");
  }
  if (!rules.is_list() || !rules.has("rules") || !rules.has("conditions")) {
    refuse("These are no rules: they must be the result of YARF_rules().");
  }
  const Value &table = rules.at("rules"), &conditions = rules.at("conditions");
  RuleList list;
  list.constant = rules.at("constant").as_number();
  const std::vector<double>& weights = table.at("weight").numbers();
  for (std::size_t r = 0; r < weights.size(); r++) {
    Rule rule;
    rule.weight = weights[r];
    rule.if_true = table.at("if_true").numbers().at(r);
    rule.if_false = table.at("if_false").numbers().at(r);
    list.rules.push_back(rule);
  }
  const std::vector<int> of_rule = tables::from_0(conditions.at("rule"), read.first_index()), of_feature = tables::from_0(conditions.at("feature"), read.first_index());
  const int p = core.forest->p();
  for (std::size_t c = 0; c < of_rule.size(); c++) {
    if (of_rule[c] < 0 || of_rule[c] >= static_cast<int>(list.rules.size()) || of_feature.at(c) < 0 || of_feature[c] >= p) {
      refuse("a condition is for a rule or a feature that does not exist");
    }
    list.rules[static_cast<std::size_t>(of_rule[c])].conditions.push_back(
        Condition{of_feature[c], conditions.at("value").numbers().at(c), conditions.at("below").numbers().at(c) != 0, conditions.at("missing_holds").numbers().at(c) != 0});
  }
  const Value X = new_data == nullptr ? features() : new_features(*new_data, caller);
  const int n = X.dim().at(0);
  std::vector<double> y_hat(static_cast<std::size_t>(n)), holds(static_cast<std::size_t>(n) * list.rules.size()), x(static_cast<std::size_t>(p));
  for (int i = 0; i < n; i++) {
    for (int j = 0; j < p; j++) {
      x[static_cast<std::size_t>(j)] = X.numbers()[static_cast<std::size_t>(i) + static_cast<std::size_t>(n) * static_cast<std::size_t>(j)];
    }
    y_hat[static_cast<std::size_t>(i)] = list.predict(x.data());
    for (std::size_t r = 0; r < list.rules.size(); r++) {
      const std::vector<Condition>& all = list.rules[r].conditions;
      holds[static_cast<std::size_t>(i) + static_cast<std::size_t>(n) * r] =
          std::all_of(all.begin(), all.end(), [&x](const Condition& condition) { return condition.holds(x[static_cast<std::size_t>(condition.feature)]); }) ? 1 : 0;
    }
  }
  if (type == "rules") {
    return tables::flags(holds).set_dim({n, static_cast<int>(list.rules.size())}, {{}, table.at("rule").texts()});
  }
  if (core.is_a_regression()) {
    return Value::numbers_of(y_hat);
  }
  std::vector<double> codes;
  for (double& probability : y_hat) {
    if (!std::isnan(probability)) {
      probability = std::min(1.0, std::max(0.0, probability));
    }
    codes.push_back(std::isnan(probability) ? probability : probability >= 0.5 ? 1 : 0);
  }
  return type == "prob" ? Value::numbers_of(y_hat) : Value::factor(codes, core.y_levels);
}

Value Model::proximity(const Arguments& arguments, const Caller& caller) const {
  Core& core = this->core();
  const Reader read(arguments, "YARF_proximity()");
  const std::string type = read.choice("type", "leaf", {"leaf", "oob", "gap"});
  const double max_gb = read.number("max_gb", 4, 0, std::numeric_limits<double>::infinity(), false);
  const Value *X1 = read.find("X1"), *X2 = read.find("X2");
  read.also({"rows"});
  read.finish();
  for (const Value* X : {X1, X2}) {
    if (X != nullptr && !X->is_list()) {
      refuse("'", X == X1 ? "X1" : "X2", "' must be a table with a name for each column.");
    }
  }
  if (type == "gap" && X2 != nullptr) {
    refuse("The proximities of type \"gap\" are to the training data, so 'X2' cannot be given.");
  }
  const int n = core.forest->n(), n1 = X1 == nullptr ? n : num_rows(*X1), n2 = X2 == nullptr ? n : num_rows(*X2);
  if (n1 == 0 || n2 == 0) {
    refuse("There are no observations to compare.");
  }
  const std::vector<int> rows = read.indices("rows", n1, "observations");
  if (read.given("rows") && rows.empty()) {
    refuse("'rows' must have at least one row.");
  }
  const int num_first = rows.empty() ? n1 : static_cast<int>(rows.size());
  const double gigabytes = 8.0 * num_first * n2 / 1073741824.0;
  if (gigabytes > max_gb) {
    refuse("The matrix would take ", significant(gigabytes, 3), " GB. Take fewer 'rows' at a time, or allow it with 'max_gb'.");
  }
  const auto matrix_of = [&](const Value* X, const char* name) {
    if (X == nullptr) {
      return Value();
    }
    if (!core.use_missing_data()) {
      for (const std::string& column : core.column_names()) {
        const Value* values = X->find(column);
        if (values != nullptr && std::any_of(values->numbers().begin(), values->numbers().end(), [](double x) { return std::isnan(x); })) {
          refuse("'", name, "' has missing values, which this model cannot handle.");
        }
      }
    }
    return new_features(*X, caller);
  };
  const Value first = matrix_of(X1, "X1"), second = matrix_of(X2, "X2");
  std::vector<double> result(static_cast<std::size_t>(num_first) * static_cast<std::size_t>(n2));
  proximities(*core.forest, studies_proximity_called(type), first.is_none() ? nullptr : first.numbers().data(), first.is_none() ? 0 : n1, rows, second.is_none() ? nullptr : second.numbers().data(),
              second.is_none() ? 0 : n2, result.data(), caller.num_threads, poll_of(caller));
  return tables::matrix(std::move(result), num_first, n2);
}

Value Model::outliers(const Arguments& arguments, const Caller& caller) const {
  Core& core = this->core();
  const Reader read(arguments, "YARF_outliers()");
  const std::string type = read.choice("type", "leaf", {"leaf", "oob"});
  read.finish();
  return Value::numbers_of(outlier_scores(*core.forest, studies_proximity_called(type), caller.num_threads, poll_of(caller)));
}

Results Model::map(const Arguments& arguments, const Caller& caller) const {
  Core& core = this->core();
  const Reader read(arguments, "YARF_map()");
  const int num_dimensions = read.count("num_dimensions", 2), n = core.forest->n();
  read.finish();
  if (num_dimensions >= n) {
    refuse("'num_dimensions' must be smaller than the number of observations.");
  }
  const ProximityMap map = proximity_map(*core.forest, num_dimensions, core.seed, caller.num_threads, poll_of(caller));
  std::vector<std::string> names;
  std::vector<double> shares;
  for (int d = 0; d < num_dimensions; d++) {
    names.push_back(concat("dimension ", d + 1));
    shares.push_back(map.eigenvalues[static_cast<std::size_t>(d)] / map.total);
  }
  return Value::list().add("points", tables::matrix(map.points, n, num_dimensions, names)).add("eigenvalues", Value::numbers_of(map.eigenvalues)).add("share", Value::numbers_of(shares));
}

}  // namespace api
}  // namespace yarf
