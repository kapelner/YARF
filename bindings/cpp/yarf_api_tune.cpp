// The search for settings, and ROC curves
#include "yarf_forest.h"

#include "yarf_api_internal.hpp"
#include "yarf_api_tables.hpp"
#include "yarf_models.hpp"
#include "yarf_studies.h"

#include <cmath>
#include <numeric>

namespace yarf {
namespace api {

namespace {

const std::vector<std::string>& tuning_settings() {
  static const std::vector<std::string> names = {"mtry", "nodesize", "sample_fraction", "max_leaves", "max_depth", "min_leaf_size", "redraw_constant"};
  return names;
}

// each once, in the order of their first appearance
template <class Number>
std::vector<Number> tuning_unique(const std::vector<Number>& values) {
  std::vector<Number> result;
  for (const Number& value : values) {
    if (std::find(result.begin(), result.end(), value) == result.end()) {
      result.push_back(value);
    }
  }
  return result;
}

// Whole numbers of at least `lowest`. Infinite ones, if they are allowed, are 0 in the result: no limit
std::vector<int> tuning_whole_numbers(const Reader& read, const std::string& name, int lowest, double highest, bool infinite) {
  const std::vector<double> numbers = read.numbers(name, lowest, infinite ? std::numeric_limits<double>::infinity() : highest, !infinite);
  if (numbers.empty()) {
    refuse("'", name, "' must have at least one value.");
  }
  std::vector<int> result;
  for (double x : numbers) {
    if (std::isinf(x)) {
      result.push_back(0);
    } else if (x != std::floor(x)) {
      refuse("The numbers in '", name, "' must be whole, and one is ", x, ".");
    } else {
      result.push_back(static_cast<int>(std::min(x, static_cast<double>(std::numeric_limits<int>::max()))));
    }
  }
  return tuning_unique(result);
}

std::vector<int> tuning_mtrys(const Value& given, int p) {
  std::vector<double> numbers = given.numbers();
  for (const std::string& text : given.texts()) {
    char* end = nullptr;
    const double x = std::strtod(text.c_str(), &end);
    numbers.push_back(text == "all" ? p : end == text.c_str() || *end != '\0' ? MISSING : x);
  }
  std::vector<int> result;
  for (double x : numbers) {
    if (!(x >= 1 && x <= p && x == std::floor(x))) {
      refuse("'mtry' must be \"all\" or whole numbers from 1 to the number of features, ", p, ".");
    }
    result.push_back(static_cast<int>(x));
  }
  if (result.empty()) {
    refuse("'mtry' must have at least one value.");
  }
  return tuning_unique(result);
}

double tuning_no_limit(int value) { return value > 0 ? value : std::numeric_limits<double>::infinity(); }

std::string tuning_text(const Value& value) {
  return value.is_none() ? "" : value.is_text() ? value.as_text() : value.kind() == Value::Kind::FLAG ? (value.as_flag() ? "TRUE" : "FALSE") : significant(value.as_number(), 15);
}

}  // namespace

Tuned tune(const Arguments& arguments, const Caller& caller) {
  const Reader read(arguments, "YARF_tune()");
  read.also(fit_arguments());
  const std::vector<std::string> chosen = read.given("tune") ? read.texts("tune") : std::vector<std::string>{"mtry", "nodesize"};
  const std::vector<std::string> possible = {"mtry", "nodesize", "num_trees", "sample_fraction", "max_leaves", "max_depth", "min_leaf_size", "redraw_constant"};
  for (const std::string& name : chosen) {
    if (std::find(possible.begin(), possible.end(), name) == possible.end()) {
      refuse("'tune' can have \"", joined(possible, "\", \""), "\", but not \"", name, "\".");
    }
  }
  if (chosen.empty()) {
    refuse("'tune' must have at least one setting.");
  }
  const auto tunes = [&](const char* name) { return std::find(chosen.begin(), chosen.end(), name) != chosen.end(); };
  const bool verbose = read.flag("verbose", true);
  int num_combinations = read.count("num_combinations", 0);
  read.finish();
  for (const char* name : {"wait", "fit_until_convergence", "calculate_oob_error"}) {
    if (arguments.all().find(name) != nullptr) {
      refuse("YARF_tune() decides '", name, "' itself. To tune the number of trees, add \"num_trees\" to 'tune'.");
    }
  }
  if (read.given("max_seconds")) {
    refuse("YARF_tune() compares forests with equally many trees, so 'max_seconds' cannot be given.");
  }
  // what is tuned, the argument that does not go with it, and why
  const char* changes = "changes how often an observation is out of bag, which tuning 'sample_fraction' must know";
  for (const std::vector<const char*>& forbidden : std::vector<std::vector<const char*>>{{"mtry", "mtry_script", "replaces 'mtry'"},
                                                                                           {"redraw_constant", "mtry_script", "chooses all features that are tried"},
                                                                                           {"nodesize", "make_node_to_leaf_script", "replaces 'nodesize'"},
                                                                                           {"sample_fraction", "bootstrap_indices", "replaces 'sample_fraction'"},
                                                                                           {"sample_fraction", "n_max_per_tree", "replaces 'sample_fraction'"},
                                                                                           {"sample_fraction", "strata", changes},
                                                                                           {"sample_fraction", "sample_sizes", changes},
                                                                                           {"sample_fraction", "clusters", changes},
                                                                                           {"sample_fraction", "other_indices", changes},
                                                                                           {"sample_fraction", "blocks", changes},
                                                                                           {"sample_fraction", "oob_gap", changes}}) {
    if (tunes(forbidden[0]) && read.given(forbidden[1])) {
      refuse("'", forbidden[1], "' ", forbidden[2], ". So '", forbidden[0], "' cannot be tuned: leave it out of 'tune'.");
    }
  }
  if (tunes("redraw_constant") && read.given("redraw_constant")) {
    refuse("'redraw_constant' is in 'tune', so both TRUE and FALSE are tried, and it cannot be given.");
  }
  if (tunes("sample_fraction") && read.flag("honest", false)) {
    refuse("'honest = TRUE' draws samples without replacement, which changes how often an observation is out of bag, and tuning 'sample_fraction' must know that. So 'sample_fraction' cannot be tuned: leave it out of 'tune'.");
  }
  if (tunes("sample_fraction") && !read.flag("replace", true)) {
    refuse("'replace = FALSE' changes how often an observation is out of bag, which tuning 'sample_fraction' must know. So 'sample_fraction' cannot be tuned: leave it out of 'tune'.");
  }
  for (const char* setting : {"mtry", "nodesize", "sample_fraction", "max_leaves", "max_depth", "min_leaf_size"}) {
    if (!tunes(setting) && read.given(setting) && read.find(setting)->size() > 1) {
      refuse("There are several values of '", setting, "', but it is not in 'tune'.");
    }
  }
  if (read.given("tolerance") && !tunes("num_trees")) {
    refuse("'tolerance' has no effect unless \"num_trees\" is in 'tune'.");
  }
  const double most = std::numeric_limits<int>::max();
  const auto given_and_tuned = [&](const char* name) { return tunes(name) && read.given(name); };
  std::vector<int> nodesizes, max_leaves, max_depths, min_leaf_sizes;
  if (given_and_tuned("nodesize")) {
    nodesizes = tuning_whole_numbers(read, "nodesize", 1, most, false);
  }
  std::vector<double> fractions = read.numbers("sample_fraction", 0);
  if (read.given("sample_fraction") && (fractions.empty() || *std::min_element(fractions.begin(), fractions.end()) <= 0)) {
    refuse("The numbers in 'sample_fraction' must be above 0.");
  }
  if (given_and_tuned("max_leaves")) {
    max_leaves = tuning_whole_numbers(read, "max_leaves", 1, most, true);
  }
  if (given_and_tuned("max_depth")) {
    max_depths = tuning_whole_numbers(read, "max_depth", 1, most, true);
  }
  if (given_and_tuned("min_leaf_size")) {
    min_leaf_sizes = tuning_whole_numbers(read, "min_leaf_size", 1, most, false);
  }

  // a forest without trees, whose settings are those of all candidates
  Arguments base = arguments;
  base.remove("tune");
  base.remove("num_combinations");
  for (const std::string& setting : tuning_settings()) {
    if (tunes(setting.c_str())) {
      base.remove(setting);
    }
  }
  base.set("fit_until_convergence", tunes("num_trees"));
  base.set("verbose", false);
  Model model = Model::prepare(base, caller);
  Core& core = model.core();
  const int n = core.forest->n(), p = core.forest->p();
  const bool is_a_regression = core.is_a_regression();
  const Settings& settings = core.forest->settings();
  TuneValues values;
  // for the engine, sample_size 0 and -1 for the last four are for what the forest has, and max_leaves 0 and max_depth 0 are for no limit
  if (!tunes("mtry")) {
    values.mtrys = {settings.mtry};
    values.usual.mtry = settings.mtry;
  } else {
    values.mtrys = read.given("mtry") ? tuning_mtrys(*read.find("mtry"), p) : mtrys_to_try(p, is_a_regression);
    values.usual.mtry = default_mtry(p, is_a_regression);
  }
  if (!tunes("nodesize")) {
    values.nodesizes = {settings.nodesize};
    values.usual.nodesize = settings.nodesize;
  } else {
    values.nodesizes = nodesizes.empty() ? nodesizes_to_try(n, is_a_regression) : nodesizes;
    values.usual.nodesize = default_nodesize(is_a_regression);
  }
  if (tunes("sample_fraction")) {
    if (fractions.empty()) {
      fractions = sample_fractions_to_try(core.forest->num_trees());
    }
    values.sample_sizes.clear();
    std::vector<double> different;
    for (double fraction : fractions) {
      const double size = std::max(1.0, std::nearbyint(fraction * n));
      if (size > most) {
        refuse("The samples are too large.");
      }
      if (std::find(values.sample_sizes.begin(), values.sample_sizes.end(), static_cast<int>(size)) == values.sample_sizes.end()) {
        values.sample_sizes.push_back(static_cast<int>(size));
        different.push_back(fraction);
      }
    }
    fractions = different;
    values.usual.sample_size = n;
  }
  if (tunes("max_leaves")) {
    values.max_leaves = max_leaves.empty() ? max_leaves_to_try(n) : max_leaves;
    values.usual.max_leaves = 0;
  }
  if (tunes("max_depth")) {
    values.max_depths = max_depths.empty() ? max_depths_to_try() : max_depths;
    values.usual.max_depth = 0;
  }
  if (tunes("min_leaf_size")) {
    values.min_leaf_sizes = min_leaf_sizes.empty() ? min_leaf_sizes_to_try(n) : min_leaf_sizes;
    values.usual.min_leaf_size = 1;
  }
  if (tunes("redraw_constant")) {
    values.redraw_constant = {0, 1};
    values.usual.redraw_constant = 0;
  }
  if (num_combinations == 0) {
    num_combinations = tunes("sample_fraction") || tunes("max_leaves") || tunes("max_depth") || tunes("min_leaf_size") ? 60 : std::numeric_limits<int>::max();
  }

  // the default is the first, if it is among them: it wins unless another combination is clearly better
  TuneOptions options;
  options.grid = combinations_to_try(values, num_combinations, core.seed);
  const TuneSettings &first = options.grid.at(0), &usual = values.usual;
  options.first_is_default = first.mtry == usual.mtry && first.nodesize == usual.nodesize && first.sample_size == usual.sample_size && first.max_leaves == usual.max_leaves &&
                             first.redraw_constant == usual.redraw_constant && first.max_depth == usual.max_depth && first.min_leaf_size == usual.min_leaf_size;
  options.tolerance = tunes("num_trees") ? settings.tolerance : 0;
  options.seed = core.seed;
  if (verbose) {
    print(caller, concat("YARF tunes ", joined(tuning_unique(chosen)), ": ", options.grid.size(), options.grid.size() == 1 ? " combination\n" : " combinations\n"));
  }
  const auto on_step = [&](int trees, int forests) {
    if (caller.on_step) {
      caller.on_step("tuning", Value::list().add("num_trees", Value::whole(trees)).add("num_forests", Value::whole(forests)));
    }
    if (!verbose) {
      return;
    }
    if (forests > 1) {
      print(caller, concat("  ", forests, " forests of ", trees, " trees", tunes("sample_fraction") ? " (more for larger samples, fewer for smaller ones)" : "", "\n"));
    } else if (tunes("num_trees")) {
      print(caller, concat("  the best forest, until it converges (at most ", trees, " trees)\n"));
    } else {
      print(caller, concat("  the best forest, with ", trees, " trees\n"));
    }
  };
  Tuning tuning = yarf::tune(*core.forest, options, caller.num_threads, on_step, poll_of(caller));

  // the model is as YARF() would have made it with the best values
  const std::size_t winner = static_cast<std::size_t>(tuning.best);
  const TuneSettings& best = options.grid[winner];
  const auto as_given = [&](const char* name) { return read.given(name) ? *read.find(name) : Value(); };
  core.used.set("mtry", tunes("mtry") ? Value::whole(best.mtry) : as_given("mtry"));
  core.used.set("nodesize", tunes("nodesize") ? Value::whole(best.nodesize) : as_given("nodesize"));
  if (tunes("sample_fraction")) {  // the size of the samples follows from it, also for other observations: see Model::update()
    core.used.set("sample_fraction", Value::number(fractions[static_cast<std::size_t>(std::find(values.sample_sizes.begin(), values.sample_sizes.end(), best.sample_size) - values.sample_sizes.begin())]));
  }
  if (tunes("max_leaves")) {
    core.used.set("max_leaves", best.max_leaves > 0 ? Value::whole(best.max_leaves) : Value());
  }
  if (tunes("max_depth")) {
    core.used.set("max_depth", best.max_depth > 0 ? Value::whole(best.max_depth) : Value());
  }
  if (tunes("min_leaf_size")) {
    core.used.set("min_leaf_size", best.min_leaf_size > 1 ? Value::whole(best.min_leaf_size) : Value());
  }
  if (tunes("redraw_constant")) {
    core.used.set("redraw_constant", Value::flag(best.redraw_constant == 1));
  }
  core.used.set("verbose", Value::flag(verbose));
  core.used.set("calculate_oob_error", Value::flag(true));
  core.used.set("wait", Value::flag(true));
  core.forest = std::move(tuning.model);
  check_output_names(core);

  const bool custom_cost = core.has_script("oob_cost"), root = is_a_regression && !custom_cost;
  const auto unit = [root](double error) { return root ? std::sqrt(error) : error; };
  std::vector<double> of_setting[7], rounds, num_trees, errors, first_errors;
  for (std::size_t c = 0; c < options.grid.size(); c++) {
    const TuneSettings& one = options.grid[c];
    const TuneCandidate& candidate = tuning.candidates[c];
    of_setting[0].push_back(one.mtry);
    of_setting[1].push_back(one.nodesize);
    of_setting[2].push_back(tunes("sample_fraction") ? fractions[static_cast<std::size_t>(std::find(values.sample_sizes.begin(), values.sample_sizes.end(), one.sample_size) - values.sample_sizes.begin())] : MISSING);
    of_setting[3].push_back(tuning_no_limit(one.max_leaves));
    of_setting[4].push_back(tuning_no_limit(one.max_depth));
    of_setting[5].push_back(one.min_leaf_size);
    of_setting[6].push_back(one.redraw_constant == 1 ? 1 : 0);
    rounds.push_back(candidate.round == 0 ? MISSING : candidate.round);
    num_trees.push_back(candidate.round == 0 ? MISSING : candidate.num_trees);
    errors.push_back(unit(candidate.error));
    first_errors.push_back(unit(candidate.first_error));
  }
  Value table = Value::list(), of_best = Value::list();
  for (std::size_t s = 0; s < 7; s++) {
    const std::string& name = tuning_settings()[s];
    if (s >= 2 && !tunes(name.c_str())) {
      continue;
    }
    const bool limit = s == 3 || s == 4;
    const Value::Kind kind = s == 6 ? Value::Kind::FLAG : s == 2 || limit ? Value::Kind::NUMBER : Value::Kind::WHOLE;
    table.add(name, Value::array(kind, of_setting[s]));
    of_best.add(name, limit ? core.used.at(name) : tables::elements(table.items().back(), {tuning.best}));
  }
  if (tunes("sample_fraction")) {
    table.add("round", tables::whole(rounds));
  }
  table.add("num_trees", tables::whole(num_trees)).add("error", Value::numbers_of(errors)).add("first_error", Value::numbers_of(first_errors));
  of_best.add("num_trees", Value::whole(core.forest->progress()));
  std::vector<int> order(options.grid.size());
  std::iota(order.begin(), order.end(), 0);
  std::stable_sort(order.begin(), order.end(), [&](int i, int j) {
    const std::size_t a = static_cast<std::size_t>(i), b = static_cast<std::size_t>(j);
    const int round_a = tuning.candidates[a].round, round_b = tuning.candidates[b].round;
    if ((a == winner) != (b == winner)) {
      return a == winner;
    }
    if (round_a != round_b) {
      return round_a > round_b;
    }
    return std::isnan(errors[b]) ? !std::isnan(errors[a]) : errors[a] < errors[b];
  });
  Tuned result;
  result.model = model;
  result.results = Value::list()
                       .add("best", of_best)
                       .add("results", tables::rows_of(table, order))
                       .add("error", Value::number(unit(tuning.error)))
                       .add("corrected_error", Value::number(unit(tuning.error + tuning.optimism)))
                       .add("error_type", Value::text(custom_cost ? "average cost" : root ? "RMSE" : "misclassification rate"))
                       // of each forest in the first round, for plot_tuning(). 0: samples of different sizes have different numbers of trees
                       .add("first_trees", Value::whole(tunes("sample_fraction") ? 0 : std::min(25, core.forest->num_trees())));
  return result;
}

std::string summary_of_tuning(const Results& results, int num_rows) {
  const Value &best = results.at("best"), &table = results.at("results");
  const auto limit_as_text = [&](const char* limit, const char* of) {
    const Value* value = best.find(limit);
    return value == nullptr ? "" : value->is_none() ? concat(", no limit of the ", of) : concat(", ", limit, " = ", tuning_text(*value));
  };
  const auto if_there = [&](const char* name) { return best.has(name) ? concat(", ", name, " = ", tuning_text(best.at(name))) : std::string(); };
  std::string text = concat("The best forest has mtry = ", tuning_text(best.at("mtry")), ", nodesize = ", tuning_text(best.at("nodesize")), if_there("sample_fraction"), limit_as_text("max_leaves", "leaves"),
                            limit_as_text("max_depth", "depth"), if_there("min_leaf_size"), if_there("redraw_constant"), " and ", tuning_text(best.at("num_trees")), " trees.\n");
  const int num_all = static_cast<int>(table.items().at(0).size());
  text += concat("Out-of-bag ", results.at("error_type").as_text(), ": ", significant(results.at("error").as_number(), 4),
                 num_all > 1 ? concat(", or ", significant(results.at("corrected_error").as_number(), 4), " corrected for the choice") : "", "\n");
  if (num_all <= 1) {
    return text;
  }
  text += concat("The race (errors ", table.has("round") ? "of the same round" : "with the same number of trees", " are comparable):\n");
  Value shown = Value::list();
  for (std::size_t j = 0; j < table.size(); j++) {
    const std::string& name = table.names()[j];
    if (name == "first_error") {
      continue;
    }
    if (name != "max_leaves" && name != "max_depth") {
      shown.add(name, table.items()[j]);
      continue;
    }
    std::vector<std::string> limits;
    for (double limit : table.items()[j].numbers()) {
      limits.push_back(std::isinf(limit) ? "none" : significant(limit, 15));
    }
    shown.add(name, Value::texts_of(limits));
  }
  text += tables::text_of(shown, 7, false, static_cast<std::size_t>(std::max(0, num_rows)));
  if (num_all > num_rows) {
    text += concat("... and ", num_all - num_rows, " more in $results\n");
  }
  return text;
}

Results roc(const Arguments& arguments, const Caller& caller) {
  const Reader read(arguments, "YARFROC()");
  read.also(fit_arguments());
  RocOptions options;
  const auto lower = [](std::string text) {
    std::transform(text.begin(), text.end(), text.begin(), [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
    return text;
  };
  const std::string x_axis = lower(read.text("x_axis", "fpr")), y_axis = lower(read.text("y_axis", "tpr"));
  options.use_proportion = read.number("use_prop_data", 1, std::numeric_limits<double>::min(), 1);
  options.min_proportion = read.number("minimum_class_proportion", 0.02, 0, 1);
  options.desired_interval = read.number("desired_interval", 0.05, 0, 1);
  options.tolerance = read.above_0("tolerance", 0.001);
  options.fine_y = read.flag("y_axis_fine_resolution", false);
  const bool verbose = read.flag("verbose", true);
  read.flag("plot", true);  // the language draws what on_step gets
  read.finish();
  if (x_axis == y_axis) {
    refuse("\"x_axis\" and \"y_axis\" must be different.");
  }
  const std::vector<std::string> metrics = {"tpr", "fnr", "fpr", "tnr", "ppv", "fdr", "fomr", "npv"};  // in the order of Metric, where each pair adds up to 1
  const auto place_of = [&](const std::string& metric, const char* axis) {
    const auto found = std::find(metrics.begin(), metrics.end(), metric);
    if (found == metrics.end()) {
      refuse("\"", axis, "\" must be a legal metric.");
    }
    return static_cast<int>(found - metrics.begin());
  };
  const int x = place_of(x_axis, "x_axis"), y = place_of(y_axis, "y_axis");
  if (x / 2 == y / 2) {
    refuse("Trivial plot since y = 1 - x by definition.");
  }
  options.x = static_cast<Metric>(x);
  options.y = static_cast<Metric>(y);
  const Value* response = read.find("y");
  if (response == nullptr || !response->is_factor() || response->levels().size() != 2) {
    refuse("Your response must be a factor with two levels.");
  }
  if (read.given("n_max_per_tree")) {
    refuse("YARFROC() draws the samples of the trees itself: 'use_prop_data' sets their size, not 'n_max_per_tree'.");
  }
  for (const char* name : {"bootstrap_indices", "replace", "sample_fraction", "strata", "sample_sizes", "clusters", "blocks", "circular_blocks", "poisson_bootstrap"}) {
    if (read.given(name) && (std::string(name) != "poisson_bootstrap" || read.flag(name, false))) {
      refuse("YARFROC() draws the samples of the trees itself: '", name, "' cannot be given.");
    }
  }
  if (read.given("max_seconds")) {
    refuse("YARFROC() compares forests with equally many trees, so 'max_seconds' cannot be given.");
  }
  // the engine fits this model for each proportion of the first class
  Arguments base = arguments;
  for (const char* name : {"x_axis", "y_axis", "use_prop_data", "minimum_class_proportion", "desired_interval", "tolerance", "y_axis_fine_resolution", "plot"}) {
    base.remove(name);
  }
  base.set("verbose", false);
  const Model model = Model::prepare(base, caller);
  options.seed = model.core().seed;
  const auto table_of_points = [&](const std::vector<RocPoint>& points) {
    std::vector<double> xs, ys, p_pos;
    for (const RocPoint& point : points) {
      xs.push_back(point.x);
      ys.push_back(point.y);
      p_pos.push_back(point.p_pos);
    }
    return Value::list().add(x_axis, Value::numbers_of(xs)).add(y_axis, Value::numbers_of(ys)).add("p_pos", Value::numbers_of(p_pos));
  };
  return table_of_points(roc_search(*model.core().forest, options, caller.num_threads,
                                    [&](const std::vector<RocPoint>& points) {
                                      const Value table = table_of_points(points);
                                      if (verbose) {
                                        print(caller, tables::text_of(table, 7, true));
                                      }
                                      if (caller.on_step) {
                                        caller.on_step("points", table);
                                      }
                                    },
                                    poll_of(caller)));
}

double area_under_curve(const Arguments& arguments) {
  const Reader read(arguments, "calcAUC()");
  std::vector<double> coordinates[2];
  for (int k : {0, 1}) {
    const char* name = k == 0 ? "x" : "y";
    const Value* given = read.find(name);
    if (given == nullptr || !given->is_numeric()) {
      refuse("'", name, "' must be numbers.");
    }
    coordinates[k] = given->numbers();  // missing ones are left out below
  }
  read.finish();
  if (coordinates[0].size() != coordinates[1].size()) {
    refuse("'x' and 'y' must have equally many numbers.");
  }
  return simpson_auc(coordinates[0], coordinates[1]);
}

}  // namespace api
}  // namespace yarf
