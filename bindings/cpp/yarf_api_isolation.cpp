// Isolation forests: see yarf_models.hpp and yarf_isolation.h
#include "yarf_forest.h"

#include "yarf_api_internal.hpp"
#include "yarf_api_tables.hpp"
#include "yarf_isolation.h"
#include "yarf_math.h"
#include "yarf_models.hpp"

#include <cmath>

namespace yarf {
namespace api {

namespace {

// --- arguments ---

// those of fit() that make sense without a response. The first ones compare splits
const std::vector<std::string>& isolation_comparing() {
  static const std::vector<std::string> names = {"split_candidates_script", "split_direction_script", "choose_split_script", "cost_single_node_calc_script", "cost_both_children_calc_script"};
  return names;
}
const std::vector<std::string>& isolation_others() {
  static const std::vector<std::string> names = {"mtry_script", "make_node_to_leaf_script", "split_priority_script", "after_node_birth_function_script", "prepare_tree_script", "trees_per_round", "shared_scripts", "Xother",
                                                 "clusters", "feature_weights", "bootstrap_indices", "nodesize", "max_seconds", "serialize", "mtry", "num_random_splits", "max_leaves"};
  return names;
}

const char* isolation_reason(const std::string& name) {
  static const char* const own_samples = "for samples of your own, there are 'bootstrap_indices'";
  static const char* const without_replacement = "samples are drawn without replacement, as no split can part two copies of an observation";
  static const char* const both_sides = "observations with a missing value go on on both sides of a split";
  static const char* const replace_before = "observations with a missing value go on on both sides of a split. To replace the values, do so before";
  static const char* const no_predictions = "nothing is predicted: the scores are made of the lengths of the ways";
  static const char* const in_time = "the samples do not know the order of time. For observations that belong together, there are 'clusters'";
  static const std::map<std::string, const char*> reasons = {
      {"y", "there is no response"},
      {"Xy", "there is no response, so give 'X'"},
      {"data", "there is no response and no formula, so give 'X'"},
      {"replace", without_replacement},
      {"poisson_bootstrap", without_replacement},
      {"sample_fraction", "give 'sample_size', a number of observations"},
      {"n_max_per_tree", "give 'sample_size'"},
      {"strata", own_samples},
      {"sample_sizes", own_samples},
      {"blocks", in_time},
      {"circular_blocks", in_time},
      {"oob_gap", in_time},
      {"times", in_time},
      {"weights", "an observation counts for a leaf or not"},
      {"class_weights", "there are no classes"},
      {"honest", "the splits do not look at a response, so there is nothing to be honest about"},
      {"other_indices", "the leaves estimate nothing"},
      {"split_rule", "the splits are random"},
      {"split_vals_script", "the split values are random. Your own splits can come from a 'split_candidates_script'"},
      {"monotone", "nothing is predicted"},
      {"factors", "the order of the levels would come from random numbers"},
      {"always_try", "the features are drawn at random. See 'feature_weights'"},
      {"feature_penalty", "the splits are random"},
      {"redraw_constant", "features are always drawn until one varies"},
      {"min_leaf_size", "a random split that leaves fewer would not be made, and the node would be a leaf by chance"},
      {"missing_direction_script", both_sides},
      {"use_missing_data", replace_before},
      {"replace_missing_data_with_x_j_bar", replace_before},
      {"calculate_oob_error", "there are no errors without a response"},
      {"wait", "the scores need all trees"},
      {"fit_until_convergence", "nothing is predicted whose error could converge"},
      {"aggregation_script", no_predictions},
      {"node_assign_script", no_predictions},
      {"leaf_predict_script", no_predictions}};
  const auto found = reasons.find(name);
  return found == reasons.end() ? "it has no meaning without a response" : found->second;
}

bool isolation_is_one(const Value& value) { return value.is_numeric() && value.size() == 1 && value.as_number() == 1; }

void isolation_check(const Reader& read, const std::vector<std::string>& own) {
  const Arguments& arguments = read.arguments();
  std::set<std::string> possible(own.begin(), own.end());
  possible.insert(isolation_comparing().begin(), isolation_comparing().end());
  possible.insert(isolation_others().begin(), isolation_others().end());
  for (const std::string& name : arguments.all().names()) {
    if (possible.count(name) == 0 && arguments.has(name)) {
      refuse("YARF_isolation() does not take '", name, "': ", isolation_reason(name), ".");
    }
  }
  const bool compared = std::any_of(isolation_comparing().begin(), isolation_comparing().end(), [&](const std::string& name) { return arguments.has(name); });
  for (const char* name : {"mtry", "num_random_splits"}) {
    if (!compared && arguments.has(name) && !isolation_is_one(*arguments.find(name))) {
      refuse("'", name, "' makes several random splits compete, but only custom functions can compare them: one for the costs, for candidates or for the choice.");
    }
  }
  if (arguments.has("max_leaves") && !arguments.has("split_priority_script") && !arguments.has("cost_single_node_calc_script") && !arguments.has("cost_both_children_calc_script")) {
    refuse("'max_leaves' needs a 'split_priority_script' or costs of your own, which say which nodes are split first.");
  }
  if (const Value* nodesize = arguments.find("nodesize")) {
    if (!nodesize->is_numeric() || nodesize->size() != 1 || !(nodesize->as_number() >= 2)) {
      refuse("'nodesize' must be at least 2, as one observation cannot be divided.");
    }
  }
}

// --- features ---

// Each missing value becomes a random known one of its column. Columns without any stay as they are
Value isolation_filled(const Value& X, std::int64_t seed, bool& any_missing) {
  Value filled = Value::list();
  any_missing = false;
  for (std::size_t j = 0; j < X.size(); j++) {
    Value column = X.items()[j];
    std::vector<double>& numbers = column.numbers();  // none of texts, which are never missing
    std::vector<char> missing;
    for (double x : numbers) {
      missing.push_back(is_missing(x) ? 1 : 0);
    }
    if (std::find(missing.begin(), missing.end(), 1) != missing.end()) {
      any_missing = true;
      const std::vector<int> donors = isolation_donors(missing, static_cast<int>(j), seed);
      std::size_t next = 0;
      for (std::size_t i = 0; i < numbers.size() && !donors.empty(); i++) {
        if (missing[i] != 0) {
          numbers[i] = numbers[static_cast<std::size_t>(donors[next++])];
        }
      }
    }
    filled.add(X.names()[j], std::move(column));
  }
  return filled;
}

// Weights for the columns of X so that a factor, each level of which is a feature, is drawn as often as a number. NONE if all are 1. only_data: X, y and feature_weights
Value isolation_one_for_each_column(Arguments only_data) {
  only_data.set("num_trees", 1).set("verbose", false).set("seed", 1);
  const Model planned = Model::prepare(only_data, Caller());
  const Core& core = planned.core();
  const Value& given = core.used.at("feature_weights");
  std::vector<double> weights = given.is_none() ? std::vector<double>(core.columns.size(), 1.0) : given.numbers();
  const std::vector<std::vector<int>> features = feature_groups(core.of_column, static_cast<int>(weights.size()));
  for (std::size_t j = 0; j < weights.size(); j++) {
    weights[j] /= static_cast<double>(std::max<std::size_t>(features[j].size(), 1));
  }
  if (core.of_column.size() == 1 || std::all_of(weights.begin(), weights.end(), [](double x) { return x == 1; })) {
    return Value();
  }
  return Value::numbers_of(weights);
}

// ceiling(log2(size)), exactly
int isolation_most_splits(int size) {
  int splits = 0;
  while ((std::int64_t{1} << splits) < size) {
    splits++;
  }
  return splits;
}

// the number of observations in the largest of the samples that were given
int isolation_sample_size(const Reader& read, int num_trees, int n) {
  if (read.given("sample_size")) {
    refuse("'sample_size' has no effect with 'bootstrap_indices', which are the samples.");
  }
  const std::vector<std::vector<int>> samples = read.lists_of_rows("bootstrap_indices", num_trees, n);
  if (samples.size() != static_cast<std::size_t>(num_trees)) {
    refuse("'bootstrap_indices' must have an element for each of the ", num_trees, " trees, not ", samples.size(), ".");
  }
  std::size_t largest = 0;
  for (const std::vector<int>& sample : samples) {
    if (std::set<int>(sample.begin(), sample.end()).size() != sample.size()) {
      refuse("A sample in 'bootstrap_indices' has an observation twice. No split can part the two, so its ways would be too long.");
    }
    largest = std::max(largest, sample.size());
  }
  return static_cast<int>(largest);
}

// --- texts ---

// the numbers with their names above them, as R prints a summary()
std::string isolation_summary_of(std::vector<double> x) {
  const std::size_t n = x.size();
  x.erase(std::remove_if(x.begin(), x.end(), [](double score) { return is_missing(score); }), x.end());
  std::sort(x.begin(), x.end());
  Sum sum;
  for (double score : x) {
    sum.add(score);
  }
  const auto quantile = [&x](double p) {
    const double at = p * static_cast<double>(x.size() - 1);
    const std::size_t below = static_cast<std::size_t>(at);
    return x[below] + (at - static_cast<double>(below)) * (x[std::min(below + 1, x.size() - 1)] - x[below]);
  };
  std::vector<std::string> names = {"Min.", "1st Qu.", "Median", "Mean", "3rd Qu.", "Max."};
  std::vector<std::string> numbers = tables::aligned_numbers({x[0], quantile(0.25), quantile(0.5), sum.value() / static_cast<double>(x.size()), quantile(0.75), x.back()}, 3);
  if (x.size() < n) {
    names.push_back("NA's");
    numbers.push_back(concat(n - x.size()));
  }
  std::string above, below;
  for (std::size_t k = 0; k < names.size(); k++) {
    const std::size_t width = std::max<std::size_t>(7, numbers[k].size());
    above += std::string(width - names[k].size(), ' ') + names[k] + " ";
    below += std::string(width - numbers[k].size(), ' ') + numbers[k] + " ";
  }
  return above + "\n" + below + "\n";
}

// factors as texts, which have a place in a line
Value isolation_as_texts(const Value& column) {
  if (!column.is_factor()) {
    return column;
  }
  std::vector<std::string> texts;
  for (double code : column.numbers()) {
    texts.push_back(is_missing(code) ? "NA" : column.levels().at(static_cast<std::size_t>(code)));
  }
  return Value::texts_of(texts);
}

}  // namespace

IsolationModel IsolationModel::fit(const Arguments& arguments, const Caller& caller) {
  const Reader read(arguments, "YARF_isolation()");
  const std::vector<std::string> own = {"X", "num_trees", "sample_size", "max_depth", "seed", "verbose"};
  read.also(fit_arguments());
  read.also(own);
  read.also({"data"});
  read.finish();
  isolation_check(read, own);
  const Value* X = read.find("X");
  const int n = X == nullptr || !X->is_list() || X->size() == 0 ? 0 : num_rows(*X);
  if (n < 4) {
    refuse("'X' must be a table with at least 4 rows and one column.");
  }
  const int num_trees = read.count("num_trees", 500);
  const bool samples_given = read.given("bootstrap_indices"), verbose = read.flag("verbose", true);
  const int sample_size = samples_given ? isolation_sample_size(read, num_trees, n) : read.count("sample_size", std::min(256, n / 2));
  if (sample_size < 2 || sample_size > n) {
    refuse("A sample must have at least 2 and at most all ", n, " observations.");
  }
  const int max_depth = read.count("max_depth", isolation_most_splits(sample_size) + 1);
  if (max_depth < 2) {
    refuse("'max_depth' must be at least 2: with 1, a tree is only its root.");
  }
  const double seed = read.given("seed") ? std::trunc(read.number("seed", 0)) : draw_seed(caller);

  bool any_missing = false;
  Arguments of_forest;
  of_forest.first_index = arguments.first_index;
  of_forest.set("X", isolation_filled(*X, static_cast<std::int64_t>(seed), any_missing)).set("y", Value::numbers_of(isolation_responses(n, static_cast<std::int64_t>(seed))));
  const bool weighted = !arguments.has("mtry_script");  // which chooses the features itself
  Value feature_weights;
  if (weighted) {
    Arguments only_data = of_forest;
    if (const Value* given = read.find("feature_weights")) {
      only_data.set("feature_weights", *given);
    }
    feature_weights = isolation_one_for_each_column(only_data);
  }
  of_forest.set("num_trees", num_trees).set("seed", Value::number(seed)).set("verbose", verbose).set("max_depth", max_depth).set("split_rule", "extratrees").set("calculate_oob_error", false);
  if (!samples_given) {
    of_forest.set("n_max_per_tree", sample_size).set("replace", false);
  }
  of_forest.set("mtry", 1).set("nodesize", 2).set("redraw_constant", weighted);
  for (const std::vector<std::string>* names : {&isolation_comparing(), &isolation_others()}) {
    for (const std::string& name : *names) {
      if (arguments.has(name)) {
        of_forest.set(name, *arguments.find(name));
      }
    }
  }
  if (weighted) {
    of_forest.set("feature_weights", feature_weights);
  }
  IsolationModel model;
  model.forest_ = Model::fit(of_forest, caller);
  const Core& core = model.forest_.core();
  core.forest->wait(poll_of(caller));

  // the trees grew on data without missing values, but the ways are those of the data as they are
  const Value with_missing = any_missing ? model.forest_.new_features(*X, caller, true) : Value();
  const PathLengths paths = core.forest->path_lengths(any_missing ? with_missing.numbers().data() : core.forest->data().X.data(), n, true, caller.num_threads, poll_of(caller));
  const auto without = std::count(paths.num_trees.begin(), paths.num_trees.end(), 0);
  if (without > 0) {
    warn(caller, concat(without, " of ", n, " observations are in the samples of all trees, so they have no out-of-bag score. Take smaller samples or more trees. predict(fit, X) gives scores by all trees, as in the paper."));
  }
  model.results_.add("score_oob", Value::numbers_of(paths.scores))
      .add("path_length_oob", Value::numbers_of(paths.means))
      .add("num_trees_oob", tables::whole(paths.num_trees))
      .add("sample_size", Value::whole(sample_size))
      .add("max_depth", Value::whole(max_depth))
      .add("X", *X);
  return model;
}

IsolationModel IsolationModel::assemble(Model forest, Results results) {
  IsolationModel model;
  model.forest_ = std::move(forest);
  model.results_ = std::move(results);
  return model;
}

Value IsolationModel::predict(const Arguments& arguments, const Caller& caller) const {
  const Reader read(arguments, "predict() for an isolation forest");
  const Value* new_data = read.find("new_data");
  const std::string type = read.choice("type", "score", {"score", "path_length"});
  read.finish();
  const Core& core = forest_.core();
  const Value X = forest_.new_features(new_data == nullptr ? Value() : *new_data, caller, true);
  PathLengths paths = core.forest->path_lengths(X.numbers().data(), X.dim()[0], false, caller.num_threads, poll_of(caller));
  return Value::numbers_of(std::move(type == "score" ? paths.scores : paths.means));
}

std::string IsolationModel::summary(const Arguments& arguments) const {
  const Reader read(arguments, "The summary of an isolation forest");
  const int num = read.count("num", 5, 0);
  read.finish();
  const ForestModel& forest = *forest_.core().forest;
  const Value& X = results_.at("X");
  const Results info = build_info();
  std::string text = concat(info.has("version") ? "YARF v" + info.at("version").as_text() : "YARF", ", isolation forest\n", forest.progress(), " trees on samples of ", results_.at("sample_size").as_number(),
                            ", training data n = ", forest.n(), " and p = ", X.size(), "\n");
  const std::vector<double>& scores = results_.at("score_oob").numbers();
  std::vector<int> order;
  for (std::size_t i = 0; i < scores.size(); i++) {
    if (!is_missing(scores[i])) {
      order.push_back(static_cast<int>(i));
    }
  }
  if (order.empty()) {
    return text + "No observation has an out-of-bag score.\n";
  }
  text += "Out-of-bag scores (near 1: outliers; usual observations have about 0.5 or less):\n" + isolation_summary_of(scores);
  std::stable_sort(order.begin(), order.end(), [&scores](int a, int b) { return scores[static_cast<std::size_t>(a)] > scores[static_cast<std::size_t>(b)]; });
  order.resize(std::min(order.size(), static_cast<std::size_t>(num)));
  if (order.empty()) {
    return text;
  }
  std::vector<double> rows, rounded_scores;
  for (int i : order) {
    rows.push_back(i + read.first_index());
    rounded_scores.push_back(round_half_even(scores[static_cast<std::size_t>(i)], 3));
  }
  Value highest = Value::list().add("row", tables::whole(rows)).add("score", Value::numbers_of(rounded_scores));
  for (std::size_t j = 0; j < std::min<std::size_t>(X.size(), 6); j++) {
    highest.add(X.names()[j], isolation_as_texts(tables::elements(X.items()[j], order)));
  }
  return text + "The highest:\n" + tables::text_of(highest);
}

}  // namespace api
}  // namespace yarf
