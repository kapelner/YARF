// From the arguments of YARF() to a model: all checks, defaults and rules
#include "yarf_forest.h"

#include "yarf_api_internal.hpp"
#include "yarf_blocks.h"
#include "yarf_javascript.h"
#include "yarf_toolchain.h"

#include <chrono>
#include <cmath>
#include <fstream>
#include <random>
#include <sstream>
#include <tuple>

namespace yarf {
namespace api {

double seconds_since_1970() { return std::chrono::duration<double>(std::chrono::system_clock::now().time_since_epoch()).count(); }

double draw_seed(const Caller& caller) {
  if (caller.draw_seed) {
    return std::floor(caller.draw_seed());
  }
  std::random_device device;
  return static_cast<double>(device() & 0x7fffffffu);
}

// --- tables ---

DataColumn column_of(const Value& values, const std::string& name, bool grouped, bool ordered_as_factor) {
  DataColumn column;
  column.name = name;
  if (values.is_text()) {
    std::set<std::string> levels(values.texts().begin(), values.texts().end());
    column.levels.assign(levels.begin(), levels.end());
    for (const std::string& text : values.texts()) {
      column.values.push_back(1 + static_cast<double>(std::lower_bound(column.levels.begin(), column.levels.end(), text) - column.levels.begin()));
    }
    column.is_factor = true;
  } else if (values.is_factor()) {
    column.levels = values.levels();
    column.is_factor = !values.is_ordered() || ordered_as_factor;
    column.values = values.numbers();
    for (double& code : column.values) {
      code += 1;  // NaN stays
    }
  } else if (values.is_numeric() || values.kind() == Value::Kind::FLAG || (values.is_none() && values.size() == 0)) {
    column.values = values.numbers();
  } else {
    refuse("The column '", name, "' has values that are neither numbers nor texts.");
  }
  column.grouped = grouped && column.is_factor;
  return column;
}

int num_rows(const Value& table) { return table.items().empty() ? 0 : static_cast<int>(table.items()[0].size()); }

std::vector<DataColumn> columns_of(const Value& table, const std::string& name, bool grouped) {
  if (!table.is_list()) {
    refuse("'", name, "' must be a table with a name for each column.");
  }
  std::vector<DataColumn> columns;
  for (std::size_t j = 0; j < table.size(); j++) {
    const std::string& given = table.names()[j];
    columns.push_back(column_of(table.items()[j], given.empty() ? concat("V", j + 1) : given, grouped));
    if (columns.back().values.size() != columns.front().values.size()) {
      refuse("The columns of '", name, "' must have equally many values, but '", columns.front().name, "' has ", columns.front().values.size(), " and '", columns.back().name, "' ", columns.back().values.size(), ".");
    }
  }
  return columns;
}

Value value_of(const DataColumn& column) {
  if (!column.is_factor && column.levels.empty()) {
    return Value::numbers_of(column.values);
  }
  std::vector<double> codes = column.values;
  for (double& code : codes) {
    code -= 1;
  }
  return Value::factor(std::move(codes), column.levels, !column.is_factor);
}

Value table_of(const std::vector<DataColumn>& columns) {
  Value table = Value::list();
  for (const DataColumn& column : columns) {
    table.add(column.name, value_of(column));
  }
  return table;
}

Value only_rows(const Value& values, const std::vector<char>& kept) {
  if (values.is_list()) {
    Value table = Value::list();
    for (std::size_t j = 0; j < values.size(); j++) {
      table.add(values.names()[j], only_rows(values.items()[j], kept));
    }
    return table;
  }
  if (values.size() != kept.size()) {
    return values;  // fit() refuses it
  }
  if (values.is_text()) {
    std::vector<std::string> texts;
    for (std::size_t i = 0; i < kept.size(); i++) {
      if (kept[i] != 0) {
        texts.push_back(values.texts()[i]);
      }
    }
    return Value::texts_of(texts);
  }
  Value some = values;
  some.set_names({}).set_dim({});
  some.numbers().clear();
  for (std::size_t i = 0; i < kept.size(); i++) {
    if (kept[i] != 0) {
      some.numbers().push_back(values.numbers()[i]);
    }
  }
  return some;
}

void drop_unused_levels(DataColumn& column) {
  if (column.levels.empty()) {
    return;
  }
  std::vector<char> used(column.levels.size(), 0);
  for (double code : column.values) {
    if (!is_missing(code)) {
      used.at(static_cast<std::size_t>(code) - 1) = 1;
    }
  }
  std::vector<double> new_code(column.levels.size());
  std::vector<std::string> levels;
  for (std::size_t l = 0; l < used.size(); l++) {
    if (used[l] != 0) {
      levels.push_back(column.levels[l]);
      new_code[l] = static_cast<double>(levels.size());
    }
  }
  for (double& code : column.values) {
    if (!is_missing(code)) {
      code = new_code[static_cast<std::size_t>(code) - 1];
    }
  }
  column.levels = std::move(levels);
}

std::vector<DataColumn> columns_with_values(const Core& core) {
  std::vector<DataColumn> columns = core.columns;
  const TrainingData& data = core.forest->data();
  for (DataColumn& column : columns) {
    column.values.assign(static_cast<std::size_t>(data.n), column.is_factor && !column.levels.empty() ? 0.0 : MISSING);
  }
  for (std::size_t j = 0; j < core.features.size(); j++) {
    const Feature& feature = core.features[j];
    std::vector<double>& values = columns[static_cast<std::size_t>(feature.column)].values;
    const double* x = data.X.data() + j * static_cast<std::size_t>(data.n);
    for (std::size_t i = 0; i < values.size(); i++) {
      if (feature.level <= 0) {
        values[i] = x[i];
      } else if (is_missing(x[i])) {
        values[i] = MISSING;
      } else if (x[i] > 0) {
        values[i] = feature.level;
      }
    }
  }
  return columns;
}

std::vector<std::string> Core::column_names() const {
  std::vector<std::string> names;
  for (const DataColumn& column : columns) {
    names.push_back(column.name);
  }
  return names;
}

std::vector<int> columns_called(const Value& columns, const std::vector<std::string>& names, const std::string& argument, int first_index) {
  std::vector<int> result;
  std::vector<std::string> unknown;
  if (columns.size() == 0 || !(columns.is_text() || columns.is_numeric())) {
    refuse("'", argument, "' must have names or numbers of columns of X.");
  }
  for (std::size_t k = 0; k < columns.size(); k++) {
    double place = -1;
    std::string text;
    if (columns.is_text()) {
      text = columns.texts()[k];
      const auto found = std::find(names.begin(), names.end(), text);
      place = found == names.end() ? -1 : static_cast<double>(found - names.begin());
    } else {
      text = significant(columns.numbers()[k], 15);
      place = columns.numbers()[k] - first_index;
    }
    if (!(place >= 0 && place < static_cast<double>(names.size()) && place == std::floor(place))) {
      unknown.push_back(text);
      continue;
    }
    if (std::find(result.begin(), result.end(), static_cast<int>(place)) != result.end()) {
      refuse("'", argument, "' has the column ", text, " twice.");
    }
    result.push_back(static_cast<int>(place));
  }
  if (!unknown.empty()) {
    refuse("'", argument, "' has what is no column of X: ", joined(unknown));
  }
  return result;
}

std::vector<int> features_of_columns(const Core& core, const std::vector<int>& columns) {
  std::vector<int> features;
  for (std::size_t j = 0; j < core.of_column.size(); j++) {
    if (std::find(columns.begin(), columns.end(), core.of_column[j]) != columns.end()) {
      features.push_back(static_cast<int>(j));
    }
  }
  return features;
}

// --- custom functions ---

namespace {

bool ends_with_one_of(const std::string& text, const std::vector<std::string>& ends) {
  std::string lower = text;
  std::transform(lower.begin(), lower.end(), lower.begin(), [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
  return std::any_of(ends.begin(), ends.end(), [&](const std::string& end) { return lower.size() > end.size() && lower.compare(lower.size() - end.size(), end.size(), end) == 0; });
}

std::string trimmed(const std::string& text) {
  const std::size_t first = text.find_first_not_of(" \t\r\n"), last = text.find_last_not_of(" \t\r\n");
  return first == std::string::npos ? "" : text.substr(first, last - first + 1);
}

bool is_absolute(const std::string& path) { return !path.empty() && (path[0] == '/' || path[0] == '\\' || (path.size() > 1 && path[1] == ':')); }

// Files that are included with quotes are looked for next to this one
std::string with_neighbors(const std::string& line, const std::string& directory) {
  std::size_t at = line.find_first_not_of(" \t");
  if (at == std::string::npos || line[at] != '#') {
    return line;
  }
  at = line.find_first_not_of(" \t", at + 1);
  if (at == std::string::npos || line.compare(at, 7, "include") != 0) {
    return line;
  }
  const std::size_t open = line.find_first_not_of(" \t", at + 7), close = open == std::string::npos ? open : line.find('"', open + 1);
  if (close == std::string::npos || line[open] != '"') {
    return line;
  }
  const std::string name = line.substr(open + 1, close - open - 1), neighbor = directory + name;
  return !is_absolute(name) && std::ifstream(neighbor).good() ? "#include \"" + neighbor + "\"" : line;
}

}  // namespace

std::string read_script(const std::string& script, const std::string& argument, const char* function, bool as_it_is) {
  std::string code = script;
  const bool in_javascript = ends_with_one_of(trimmed(script), {".js", ".mjs"});
  if (script.find_first_of("\r\n{;") == std::string::npos && (in_javascript || ends_with_one_of(trimmed(script), {".cpp", ".cc", ".cxx", ".h", ".hpp"}))) {
    const std::string path = trimmed(script);
    std::ifstream file(path);
    if (!file) {
      refuse("'", argument, "': there is no file \"", path, "\"");
    }
    const std::size_t slash = path.find_last_of("/\\");
    const std::string directory = slash == std::string::npos ? "" : path.substr(0, slash + 1);
    code = in_javascript ? std::string(JAVASCRIPT_MARK) : "";
    bool first = !in_javascript;
    for (std::string line; std::getline(file, line); first = false) {
      code += (first ? "" : "\n") + (in_javascript ? line : with_neighbors(line, directory));
    }
  }
  std::string unix_ends;
  for (std::size_t i = 0; i < code.size(); i++) {
    if (code[i] != '\r') {
      unix_ends += code[i];
    } else if (i + 1 == code.size() || code[i + 1] != '\n') {
      unix_ends += '\n';
    }
  }
  if (as_it_is) {
    return unix_ends;
  }
  try {
    check_script(unix_ends, argument, function);
  } catch (const std::invalid_argument& e) {
    refuse(e.what(), ": see the help on YARF_custom_functions");
  }
  return unix_ends;
}

namespace {

std::vector<CustomScript> fit_in_order(const std::map<std::string, std::string>& scripts) {
  std::vector<CustomScript> in_order;
  for (const CustomFunctionSpec& spec : custom_function_specs()) {
    const auto found = scripts.find(spec.hook);
    if (found != scripts.end()) {
      in_order.push_back(CustomScript{spec.hook, found->second});
    }
  }
  return in_order;
}

Toolchain fit_toolchain(const Caller& caller) {
  Toolchain toolchain;
  if (caller.compiler.empty()) {
    toolchain = default_toolchain(caller.include_dirs);
  } else {
    toolchain.command = [&caller](const std::string& source, const std::string& output) { return caller.compiler + " " + quote_argument(source) + " " + quote_argument(output); };
  }
  toolchain.depends.insert(toolchain.depends.end(), caller.depends.begin(), caller.depends.end());
  return toolchain;
}

}  // namespace

Hooks compile(const std::map<std::string, std::string>& scripts, const std::string& shared_scripts, const Caller& caller) {
  const std::vector<CustomScript> in_order = fit_in_order(scripts);
  if (in_order.empty()) {
    return Hooks();
  }
  CompileOptions options;
  options.header_dir = caller.include_dirs.empty() ? "" : caller.include_dirs[0];
  options.cache_dir = caller.cache_dir;
  options.temp_dir = caller.temp_dir;
  options.animate = caller.animate;
  options.show = [&caller](const std::string& text) {
    if (text.empty()) {
      poll_of(caller)();
    } else if (caller.show) {
      caller.show(text);
    }
  };
  try {
    return yarf::compile_custom_functions(in_order, shared_scripts, fit_toolchain(caller), options);
  } catch (const std::runtime_error& e) {
    if (std::string(e.what()).find("could not be compiled") == std::string::npos) {
      throw;
    }
    throw std::runtime_error(std::string(e.what()) + ".\nIf there is no compiler, see the help on YARF_custom_functions.");
  }
}

void set_scripts(Core& core, const std::map<std::string, std::string>& scripts, const Caller& caller) {
  std::map<std::string, std::string> there;
  for (const auto& script : scripts) {
    if (!script.second.empty()) {
      there.insert(script);
    }
  }
  const Hooks compiled = compile(there, core.shared_scripts, caller);
  core.forest->set_hooks([&](Hooks& hooks) {
    for (const auto& script : scripts) {
      copy_hook(hooks, compiled, script.first);
    }
  });
  for (const auto& script : scripts) {
    if (script.second.empty()) {
      core.scripts.erase(script.first);
    } else {
      core.scripts[script.first] = script.second;
    }
  }
}

// --- the arguments of YARF() ---

const std::vector<std::string>& fit_arguments() {
  static const std::vector<std::string> names = {
      "X", "y", "Xy", "Xother", "allow_missingness_in_y", "num_trees", "max_seconds", "bootstrap_indices", "n_max_per_tree", "replace", "sample_fraction", "strata", "sample_sizes", "clusters", "poisson_bootstrap",
      "blocks", "circular_blocks", "oob_gap", "times", "other_indices", "honest", "mtry", "nodesize", "mtry_script", "split_vals_script", "make_node_to_leaf_script", "cost_single_node_calc_script", "cost_both_children_calc_script", "node_assign_script",
      "after_node_birth_function_script", "leaf_predict_script", "output_names", "split_candidates_script", "split_direction_script", "choose_split_script", "split_priority_script", "max_leaves", "max_depth",
      "min_leaf_size", "factors", "split_rule", "num_random_splits", "monotone", "interaction_constraints", "feature_penalty", "weights", "class_weights", "feature_weights", "always_try", "redraw_constant",
      "draws_by_node", "stream_max_memory_cache",
      "prepare_tree_script", "trees_per_round", "convergence_script", "missing_direction_script", "aggregation_script", "shared_scripts", "use_missing_data", "replace_missing_data_with_x_j_bar",
      "no_missing_data_split_rule", "serialize", "seed", "wait", "calculate_oob_error", "fit_until_convergence", "oob_cost_calculation_script", "tolerance", "verbose", "debug_log"};
  return names;
}

namespace {

const std::vector<std::string>& split_rule_names() {  // in the order of SplitRule
  static const std::vector<std::string> names = {"", "extratrees", "poisson", "absolute", "rank", "entropy"};
  return names;
}

// strata or clusters: a factor without missing values and unused levels
std::vector<DataColumn> groups_called(const Reader& read, const std::string& name, int n) {
  const Value* given = read.find(name);
  if (given == nullptr) {
    return {};
  }
  DataColumn column;
  bool right = !given->is_list() && given->size() == static_cast<std::size_t>(n);
  if (right) {
    column = column_of(*given, name, false, true);
    right = std::none_of(column.values.begin(), column.values.end(), [](double x) { return is_missing(x); });
  }
  if (!right) {
    refuse("'", name, "' must be a vector or factor with a value for each of the ", n, " observations, none of them missing.");
  }
  if (!column.is_factor) {
    const std::set<double> different(column.values.begin(), column.values.end());
    const std::vector<double> sorted(different.begin(), different.end());
    for (double value : sorted) {
      column.levels.push_back(given->kind() == Value::Kind::FLAG ? (value != 0 ? "TRUE" : "FALSE") : significant(value, 15));
    }
    for (double& value : column.values) {
      value = 1 + static_cast<double>(std::lower_bound(sorted.begin(), sorted.end(), value) - sorted.begin());
    }
    column.is_factor = true;
  }
  drop_unused_levels(column);
  return {column};
}

std::vector<int> from_0(const DataColumn& groups) {
  std::vector<int> result;
  for (double code : groups.values) {
    result.push_back(static_cast<int>(code) - 1);
  }
  return result;
}

double fraction_or_default(const Reader& read, bool replace, bool honest) {
  // without replacement as many as there are different ones in a bootstrap sample, on average: 1 - 1 / e. For honest trees half of them, as in grf
  return read.given("sample_fraction") ? read.above_0("sample_fraction", 1) : honest ? 0.5 : replace ? 1 : 0.632;
}

// for each column of X a number: from numbers with names of columns, where the others get `usual`, or one for each
std::vector<double> for_each_column(const Value& given, const std::vector<std::string>& names, const std::string& argument, double usual, bool one_for_all, int first_index) {
  const std::vector<double>& numbers = given.numbers();
  if (!given.names().empty()) {
    std::vector<double> result(names.size(), usual);
    const std::vector<int> places = columns_called(Value::texts_of(given.names()), names, argument, first_index);
    for (std::size_t k = 0; k < places.size(); k++) {
      result[static_cast<std::size_t>(places[k])] = numbers[k];
    }
    return result;
  }
  if (one_for_all && numbers.size() == 1) {
    return std::vector<double>(names.size(), numbers[0]);
  }
  if (numbers.size() != names.size()) {
    refuse("'", argument, "' must ", one_for_all ? "be one number, " : "", "have names, or a number for each of the ", names.size(), " columns of X.");
  }
  return numbers;
}

std::vector<double> for_each_feature(const std::vector<double>& of_columns, const std::vector<int>& of_column) {
  std::vector<double> result;
  for (int column : of_column) {
    result.push_back(of_columns[static_cast<std::size_t>(column)]);
  }
  return result;
}

Value names_and(const Value::Kind kind, const std::vector<double>& numbers, const std::vector<std::string>& names) { return Value::array(kind, numbers).set_names(names); }

Value none_if(bool none, Value value) { return none ? Value() : value; }

struct Sampling {
  std::vector<DataColumn> strata, clusters;
  Value sample_sizes;  // with the names of the strata
};

// checks strata, sample_sizes and clusters, and sets how the samples are drawn
Sampling read_sampling(const Reader& read, const DataColumn& y, bool classification, int n, bool replace, bool honest, Settings& settings) {
  Sampling result;
  result.strata = groups_called(read, "strata", n);
  result.clusters = groups_called(read, "clusters", n);
  const bool sizes_given = read.given("sample_sizes");
  if (!result.clusters.empty()) {
    if (!result.strata.empty() || sizes_given) {
      refuse("'clusters' cannot be used together with 'strata' or 'sample_sizes'.");
    }
    if (result.clusters[0].levels.size() == 1) {
      refuse("There must be at least two 'clusters'.");
    }
    settings.clusters = from_0(result.clusters[0]);
  }
  if (!sizes_given && result.strata.empty()) {
    return result;
  }
  if (result.strata.empty() && !classification) {
    refuse("'sample_sizes' needs 'strata', unless y is a factor, whose classes are the strata then.");
  }
  if (result.strata.empty() && std::any_of(y.values.begin(), y.values.end(), [](double x) { return is_missing(x); })) {
    refuse("The classes cannot be the strata if some responses are missing. Please give 'strata'.");
  }
  // strata that are the classes follow the responses if these are permuted
  bool by_class = classification;
  if (classification && !result.strata.empty()) {
    const DataColumn& strata = result.strata[0];
    for (std::size_t i = 0; i < y.values.size() && by_class; i++) {
      by_class = !is_missing(y.values[i]) && strata.levels[static_cast<std::size_t>(strata.values[i]) - 1] == y.levels[static_cast<std::size_t>(y.values[i]) - 1];
    }
  }
  DataColumn groups = result.strata.empty() ? y : result.strata[0];
  drop_unused_levels(groups);
  std::vector<double> numbers(groups.levels.size(), 0);
  for (double code : groups.values) {
    numbers[static_cast<std::size_t>(code) - 1]++;
  }
  settings.stratify_by_class = by_class;
  if (!by_class) {
    settings.strata = from_0(groups);
  }
  if (!sizes_given) {
    return result;
  }
  const Value& given = *read.find("sample_sizes");
  std::vector<double> sizes;
  if (given.is_text() && given.size() == 1 && given.as_text() == "balanced") {
    const double fraction = fraction_or_default(read, replace, honest);
    if (!replace && fraction > 1) {
      refuse("Without replacement, 'sample_fraction' must be at most 1.");
    }
    sizes.assign(numbers.size(), std::max(1.0, std::nearbyint(fraction * *std::min_element(numbers.begin(), numbers.end()))));
  } else {
    if (read.given("sample_fraction")) {
      refuse("'sample_fraction' and numbers in 'sample_sizes' cannot be used together.");
    }
    sizes = given.numbers();
    double sum = 0;
    bool right = given.is_numeric() && sizes.size() == numbers.size();
    for (double size : sizes) {
      right = right && size == std::floor(size) && size >= 0 && size <= std::numeric_limits<int>::max();
      sum += size;
    }
    if (!right || sum == 0) {
      refuse("'sample_sizes' must be \"balanced\", or a number of observations for each of the ", numbers.size(), " strata: ", joined(groups.levels), ".");
    }
    if (!given.names().empty()) {
      if (std::set<std::string>(given.names().begin(), given.names().end()) != std::set<std::string>(groups.levels.begin(), groups.levels.end())) {
        refuse("The names of 'sample_sizes' must be those of the strata: ", joined(groups.levels), ".");
      }
      for (std::size_t s = 0; s < sizes.size(); s++) {
        sizes[s] = given.numbers()[static_cast<std::size_t>(std::find(given.names().begin(), given.names().end(), groups.levels[s]) - given.names().begin())];
      }
    }
    if (!replace) {
      std::vector<std::string> known;
      bool too_many = false;
      for (std::size_t s = 0; s < sizes.size(); s++) {
        known.push_back(concat(groups.levels[s], " has ", numbers[s]));
        too_many = too_many || sizes[s] > numbers[s];
      }
      if (too_many) {
        refuse("Without replacement, 'sample_sizes' cannot be larger than the strata: ", joined(known), ".");
      }
    }
  }
  result.sample_sizes = names_and(Value::Kind::WHOLE, sizes, groups.levels);
  if (by_class) {  // a level of y without observations has the size 0
    for (const std::string& level : y.levels) {
      const auto found = std::find(groups.levels.begin(), groups.levels.end(), level);
      settings.stratum_sizes.push_back(found == groups.levels.end() ? 0 : static_cast<int>(sizes[static_cast<std::size_t>(found - groups.levels.begin())]));
    }
  } else {
    settings.stratum_sizes.assign(sizes.begin(), sizes.end());
  }
  return result;
}

// About how many observations a tree gets: with strata or clusters, the engine takes this share of each stratum, or of the clusters
int read_sample_size(const Reader& read, int n, bool replace, bool honest, const Settings& settings) {
  double size = 0;
  if (!settings.stratum_sizes.empty()) {
    if (read.given("n_max_per_tree")) {
      refuse("Give either 'n_max_per_tree' or 'sample_sizes', not both.");
    }
    for (int of_stratum : settings.stratum_sizes) {
      size += of_stratum;
    }
  } else if (read.given("n_max_per_tree")) {
    if (read.given("sample_fraction")) {
      refuse("Give either 'n_max_per_tree' or 'sample_fraction', not both.");
    }
    size = read.count("n_max_per_tree", 0);
  } else {
    size = std::max(1.0, std::nearbyint(fraction_or_default(read, replace, honest) * n));
  }
  if (!replace && size > n) {
    refuse("Without replacement, a tree cannot have more than all ", n, " observations: 'sample_fraction' must be at most 1, and 'n_max_per_tree' at most ", n, ".");
  }
  if (size > std::numeric_limits<int>::max()) {
    refuse("The samples are too large.");
  }
  return static_cast<int>(size);
}

void check_split_rule(const Reader& read, const std::string& rule, const DataColumn& y, bool classification, const std::map<std::string, std::string>& scripts) {
  if (read.given("num_random_splits") && rule != "extratrees") {
    refuse("'num_random_splits' has no effect without split_rule = \"extratrees\".");
  }
  if (rule == "extratrees" && scripts.count("split_vals") > 0) {
    refuse("With split_rule = \"extratrees\", the split values are random, so 'split_vals_script' cannot be given.");
  }
  if (rule.empty() || rule == "extratrees") {
    return;
  }
  if (scripts.count("cost_single_node") > 0 || scripts.count("cost_both_children") > 0) {
    refuse("The cost of a node is either that of split_rule = \"", rule, "\" or that of 'cost_single_node_calc_script' and 'cost_both_children_calc_script'.");
  }
  if ((rule == "entropy") != classification) {
    refuse("split_rule = \"", rule, "\" is for a ", rule == "entropy" ? "classification" : "regression", ", and this is a ", classification ? "classification" : "regression", ".");
  }
  for (double value : y.values) {
    if (is_missing(value)) {
      refuse("split_rule = \"", rule, "\" needs all responses, so 'y' cannot have missing values.");
    }
  }
  if (rule == "poisson" && std::any_of(y.values.begin(), y.values.end(), [](double value) { return value < 0; })) {
    refuse("split_rule = \"poisson\" is for counts, so no response may be negative.");
  }
}

// Returns 1, -1 or 0 for each column, or nothing if there is no constraint
std::vector<double> read_monotone(const Reader& read, const std::vector<DataColumn>& columns, const std::vector<std::string>& names, const DataColumn& y, bool classification,
                                  const std::map<std::string, std::string>& scripts) {
  const Value* given = read.find("monotone");
  if (given == nullptr) {
    return {};
  }
  if (!given->is_numeric() || !std::all_of(given->numbers().begin(), given->numbers().end(), [](double x) { return x == 1 || x == -1 || x == 0; })) {
    refuse("'monotone' must have 1 for columns in which the predictions may only rise, -1 for those in which they may only fall, and 0 for others.");
  }
  const std::vector<double> monotone = for_each_column(*given, names, "monotone", 0, false, read.first_index());
  if (std::all_of(monotone.begin(), monotone.end(), [](double x) { return x == 0; })) {
    return {};
  }
  for (std::size_t j = 0; j < columns.size(); j++) {
    if (monotone[j] != 0 && columns[j].is_factor) {
      refuse("The levels of '", names[j], "' have no order, so predictions cannot be 'monotone' in it. Make it an ordered factor or a number, if they have one.");
    }
  }
  if (classification && y.levels.size() != 2) {
    refuse("'monotone' is for regressions and for classifications with two classes, where the probability of the second one rises or falls. Here there are ", y.levels.size(), " classes.");
  }
  if (std::any_of(y.values.begin(), y.values.end(), [](double x) { return is_missing(x); })) {
    refuse("'monotone' needs all responses, so 'y' cannot have missing values.");
  }
  for (const char* hook : {"node_assign", "leaf_predict", "aggregation", "split_candidates"}) {
    if (scripts.count(hook) > 0) {
      refuse("'", custom_function_spec(hook).argument, "' can do anything, so the predictions would not be 'monotone'.");
    }
  }
  return monotone;
}

// Checks and sets the arguments for observations in the order of time
void read_blocks(const Reader& read, int n, bool replace, bool honest, bool poisson, Settings& settings) {
  const bool given = read.given("blocks");
  const int length = settings.block_length = read.count("blocks", 0);
  settings.circular_blocks = read.flag("circular_blocks", false);
  const int gap = settings.oob_gap = read.count("oob_gap", given ? length - 1 : 0, 0);
  if (settings.circular_blocks && !given) {
    refuse("'circular_blocks' has no effect without 'blocks'.");
  }
  if ((given || gap > 0) && static_cast<double>(std::max(1, length)) + gap >= n) {
    refuse("With 'blocks' of ", std::max(1, length), " and an 'oob_gap' of ", gap, ", none of the ", n, " observations could be out of bag. They must be less than ", n, " together.");
  }
  if (const Value* times = read.find("times")) {
    if (!given && gap == 0) {
      refuse("'times' only checks the order of the observations for 'blocks' and 'oob_gap', so it has no effect without them.");
    }
    if (!times->is_numeric() || times->size() != static_cast<std::size_t>(n) || std::any_of(times->numbers().begin(), times->numbers().end(), [](double x) { return is_missing(x); })) {
      refuse("'times' must be numbers, dates or times, one for each of the ", n, " observations, none of them missing.");
    }
    bool same = false;
    for (std::size_t i = 1; i < times->size(); i++) {
      const double step = times->numbers()[i] - times->numbers()[i - 1];
      if (step < 0) {
        refuse("The observations are not in the order of 'times', as 'blocks' and 'oob_gap' need. Sort them: o = order(times); YARF(X[o, ], y[o], times = times[o], ...).");
      }
      same = same || step == 0;
    }
    if (same) {
      refuse("Some 'times' are the same, as if there were several series. 'blocks' and 'oob_gap' are for one. For several, use 'clusters' made of blocks of each: see the section on time series in the help on YARF().");
    }
  }
  if (!given) {
    return;
  }
  const char* const of_strata = "blocks can have observations of several strata. For several series, use 'clusters' made of blocks of each.";
  const std::vector<std::tuple<const char*, bool, const char*>> others = {
      {"bootstrap_indices", read.given("bootstrap_indices"), "'bootstrap_indices' gives the samples. 'oob_gap' alone can be used with them."},
      {"honest = TRUE", honest, "the two halves of the sample of an honest tree would have neighbors in time. Use 'clusters' made of blocks: whole blocks are then in one half."},
      {"replace = FALSE", !replace, "blocks are drawn with replacement, and even different ones can have observations in common. For samples in which none comes twice, use 'clusters' made of blocks."},
      {"poisson_bootstrap", poisson, "a Poisson bootstrap draws each observation independently of the others."},
      {"strata", read.given("strata"), of_strata},
      {"sample_sizes", read.given("sample_sizes"), of_strata},
      {"clusters", read.given("clusters"), "'clusters' says already which observations are drawn together. 'oob_gap' alone can be used with them."}};
  for (const auto& other : others) {
    if (std::get<1>(other)) {
      refuse("'blocks' cannot be used together with '", std::get<0>(other), "': ", std::get<2>(other), " See the section on time series in the help on YARF().");
    }
  }
}

bool all_equal_to(const std::vector<double>& numbers, double x) {
  return std::all_of(numbers.begin(), numbers.end(), [x](double y) { return y == x; });
}

}  // namespace

Model Model::prepare(const Arguments& arguments, const Caller& caller) {
  const Reader read(arguments, "YARF()");
  read.also(fit_arguments());
  read.finish();
  auto core = std::make_shared<Core>();
  Settings settings;
  Value& used = core->used = Value::list();

  // --- arguments that need no data ---
  const bool honest = settings.honest = read.flag("honest", false), replace = settings.replace = read.flag("replace", !honest), poisson = settings.poisson_bootstrap = read.flag("poisson_bootstrap", false);
  const bool samples_given = read.given("bootstrap_indices"), others_given = read.given("other_indices");
  if (honest) {
    if (replace || poisson) {
      refuse("The samples of honest trees are drawn without replacement, so 'honest = TRUE' cannot be used together with '", replace ? "replace = TRUE" : "poisson_bootstrap", "'.");
    }
    if (!samples_given && others_given) {
      refuse("With 'honest = TRUE', the observations in 'other_indices' estimate the leaves, and must not be among those that choose the splits. So give these too, as 'bootstrap_indices', or neither.");
    }
    if (others_given && read.find("other_indices")->is_list()) {
      for (const Value& rows : read.find("other_indices")->items()) {
        if (rows.size() == 0) {
          refuse("With 'honest = TRUE', the observations in 'other_indices' estimate the leaves, so there must be some for each tree.");
        }
      }
    }
    if (read.given("feature_penalty")) {
      refuse("With a 'feature_penalty', the splits of a tree depend on the trees before it, which have seen the observations that estimate its leaves. So its trees cannot be honest.");
    }
  }
  for (const CustomFunctionSpec& spec : custom_function_specs()) {
    const std::vector<std::string>& known = fit_arguments();
    if (std::find(known.begin(), known.end(), spec.argument) != known.end() && read.given(spec.argument)) {
      const Value& script = *read.find(spec.argument);
      if (!script.is_text() || script.size() != 1) {
        refuse("'", spec.argument, "' must be one character string: C++ code, the path to a file with it, or js(...)");
      }
      core->scripts[spec.hook] = read_script(script.as_text(), spec.argument, spec.function);
    }
  }
  const std::map<std::string, std::string>& scripts = core->scripts;
  const auto script = [&](const char* hook) { return scripts.count(hook) > 0; };
  const std::string shared = read.text("shared_scripts", "");
  core->shared_scripts = shared.empty() ? "" : read_script(shared, "shared_scripts", nullptr);
  settings.redraw_constant = read.flag("redraw_constant", false);
  settings.draws_by_node = read.flag("draws_by_node", poisson);
  const double max_memory_cache = read.number("stream_max_memory_cache", DEFAULT_MEMORY_CACHE, 0, std::numeric_limits<double>::infinity(), false);
  settings.max_bytes_for_updates = 1e9 * max_memory_cache;
  if (script("mtry") && (read.given("feature_weights") || read.given("always_try"))) {
    refuse("Your 'mtry_script' chooses all features that are tried, so 'feature_weights' and 'always_try' have no effect.");
  }
  if (script("mtry") && settings.redraw_constant) {
    refuse("Your 'mtry_script' chooses all features that are tried, so 'redraw_constant' has no effect.");
  }
  const std::string factors = read.choice("factors", "dummies", {"dummies", "ordered"});
  const std::vector<std::string>& rules = split_rule_names();
  const std::string rule = read.choice("split_rule", "", std::vector<std::string>(rules.begin() + 1, rules.end()));
  settings.split_rule = static_cast<SplitRule>(std::find(rules.begin(), rules.end(), rule) - rules.begin());
  settings.num_random_splits = read.count("num_random_splits", 1);
  settings.max_leaves = read.count("max_leaves", 0);
  settings.max_depth = read.count("max_depth", 0);
  settings.min_leaf_size = read.count("min_leaf_size", 1);
  settings.max_seconds = read.above_0("max_seconds", 0);
  core->output_names = read.texts("output_names");
  if (read.given("output_names") && (core->output_names.empty() || std::set<std::string>(core->output_names.begin(), core->output_names.end()).size() != core->output_names.size())) {
    refuse("'output_names' must be different names.");
  }
  const bool use_missing_data = read.flag("use_missing_data", true), impute_data = read.flag("replace_missing_data_with_x_j_bar", false);
  const std::string missing_rule = read.choice("no_missing_data_split_rule", "RANDOM", {"RANDOM", "CONDITIONAL_ON_QUANTILE"});
  settings.missing_by_quantile = missing_rule == "CONDITIONAL_ON_QUANTILE";
  const bool until_convergence = settings.stop_at_convergence = read.flag("fit_until_convergence", false), verbose = read.flag("verbose", true), serialize = read.flag("serialize", false);
  const bool wait = read.flag("wait", true) && !until_convergence;
  const bool calculate_oob_error = read.flag("calculate_oob_error", true);
  const double tolerance = read.above_0("tolerance", 0);
  if (until_convergence && !script("converged") && !read.given("tolerance") && script("oob_cost")) {
    refuse("Please give a 'tolerance' in the units of your 'oob_cost_calculation_script': there is no default for a custom cost.");
  }
  if (script("split_candidates") != script("split_direction")) {
    refuse("'split_candidates_script' and 'split_direction_script' are needed together.");
  }
  if (until_convergence && !script("converged") && script("prepare_tree")) {
    warn(caller, "Convergence is judged as if the trees did not depend on each other. If your 'prepare_tree_script' uses the trees before, give a 'convergence_script'.");
  }
  if (!script("prepare_tree") && read.given("trees_per_round")) {
    refuse("'trees_per_round' has no effect without 'prepare_tree_script'.");
  }
  if (script("converged") && !until_convergence) {
    refuse("'convergence_script' has no effect without 'fit_until_convergence = TRUE'.");
  }
  if (serialize && !wait) {
    refuse("'serialize' can only by TRUE if 'wait' is TRUE (you cannot save a model that is not yet fully constructed). If you wish to use asynchronous building with \"wait\" you can always run the \"YARF_serialize\" function even during construction.");
  }
  const int num_trees = read.count("num_trees", until_convergence ? MAX_TREES : DEFAULT_NUM_TREES);
  settings.trees_per_round = std::min(read.count("trees_per_round", 1), num_trees);
  if (read.flag("debug_log", false)) {
    warn(caller, "'debug_log' is ignored since YARF 2.0.");
  }
  const auto tell = [&](const std::string& text) {
    if (verbose) {
      print(caller, text);
    }
  };
  tell(until_convergence ? "YARF initializing with as many trees as it needs to converge (but max 10,000)...\n" : concat("YARF initializing with a fixed ", num_trees, " trees...\n"));
  core->started = seconds_since_1970();

  // --- the data ---
  const Value *X_given = read.find("X"), *y_given = read.find("y"), *Xy = read.find("Xy");
  if (Xy == nullptr && (X_given == nullptr || y_given == nullptr)) {
    refuse("You need to give YARF a training set either by specifying X and y or by specifying a matrix Xy which contains the response named \"y.\"\n");
  }
  if (Xy != nullptr && (X_given != nullptr || y_given != nullptr)) {
    refuse("You cannot specify both [X,y] and Xy simultaneously.");
  }
  const bool grouped = factors == "ordered";
  std::vector<DataColumn> columns = columns_of(Xy != nullptr ? *Xy : *X_given, Xy != nullptr ? "Xy" : "X", grouped);
  if (Xy != nullptr && !columns.empty()) {
    y_given = &Xy->items().back();
    columns.pop_back();
  }
  if (columns.empty()) {
    refuse("Your data matrix must have at least one attribute.");
  }
  const int n = static_cast<int>(columns[0].values.size());
  if (n == 0) {
    refuse("Your data matrix must have at least one observation.");
  }
  if (y_given->is_factor() && y_given->is_ordered()) {
    refuse("'y' is an ordered factor, whose order YARF() cannot use. For a forest that does, see YARF_ordinal(). For a classification without the order, give factor(y, ordered = FALSE); for a regression on the numbers of the levels, as.numeric(y).");
  }
  if (!y_given->is_factor() && !y_given->is_numeric()) {
    refuse("'y' must be numeric for a regression or a factor for a classification, not ", y_given->is_text() ? "texts" : y_given->is_list() ? "a list" : "logical", ".");
  }
  if (y_given->size() != static_cast<std::size_t>(n)) {
    refuse("The number of responses must be equal to the number of observations in the training data.");
  }
  const DataColumn y = column_of(*y_given, "y");
  const bool classification = y.is_factor;
  const bool missing_responses = std::any_of(y.values.begin(), y.values.end(), [](double x) { return is_missing(x); });
  if (!read.flag("allow_missingness_in_y", false) && missing_responses) {
    refuse("You cannot have any missing data in your response vector unless \"allow_missingness_in_y\" is set to TRUE.");
  }
  if (read.given("nodesize") && read.count("nodesize", 1) >= n) {
    refuse("'nodesize' must be smaller than the number of observations, ", n, ".");
  }
  TrainingData data;
  data.weights = read.numbers("weights", 0);
  if (read.given("weights") && data.weights.size() != static_cast<std::size_t>(n)) {
    refuse("'weights' must have a number for each of the ", n, " observations, not ", data.weights.size(), ".");
  }
  if (read.given("weights") && all_equal_to(data.weights, 0)) {
    refuse("The 'weights' must not all be zero.");
  }
  if (read.given("Xother")) {
    core->other_columns = columns_of(*read.find("Xother"), "Xother");
    bool missing = false;
    for (const DataColumn& column : core->other_columns) {
      if (column.values.size() != static_cast<std::size_t>(n)) {
        refuse("The other data, Xother, must have the same number of rows as X.");
      }
      missing = missing || std::any_of(column.values.begin(), column.values.end(), [](double x) { return is_missing(x); });
    }
    if (missing) {
      tell("Warning: There is missing data in 'Xother'.\n");
    }
  }

  // --- samples ---
  // without a seed, the random numbers of the language decide, so that its own seed makes models reproducible
  const double seed = read.given("seed") ? std::trunc(read.number("seed", 0)) : draw_seed(caller);
  core->seed = static_cast<std::int64_t>(seed);
  core->tree_seeds = tree_seeds(core->seed, num_trees);  // every tree has random numbers of its own
  read_blocks(read, n, replace, honest, poisson, settings);
  const auto first_given = [&](const std::vector<std::pair<const char*, bool>>& candidates) {
    for (const auto& candidate : candidates) {
      if (candidate.second) {
        return std::string(candidate.first);
      }
    }
    return std::string();
  };
  if (poisson && !samples_given) {
    const std::string fixed = first_given({{"replace = FALSE", !replace}, {"strata", read.given("strata")}, {"sample_sizes", read.given("sample_sizes")}, {"clusters", read.given("clusters")}});
    if (!fixed.empty()) {
      refuse("'poisson_bootstrap' draws each observation independently of the others, so it cannot be used together with '", fixed, "'.");
    }
  }
  const Sampling sampling = read_sampling(read, y, classification, n, replace, honest, settings);
  core->strata = sampling.strata;
  core->clusters = sampling.clusters;
  if (samples_given) {
    core->bootstrap_indices = read.lists_of_rows("bootstrap_indices", num_trees, n);
    const std::string without_effect = first_given({{"n_max_per_tree", read.given("n_max_per_tree")}, {"replace", !replace && !honest}, {"sample_fraction", read.given("sample_fraction")},
                                                    {"strata", read.given("strata")}, {"sample_sizes", read.given("sample_sizes")}, {"poisson_bootstrap", poisson}});
    if (!without_effect.empty()) {
      refuse("'", without_effect, "' says how samples are drawn, but 'bootstrap_indices' gives them.");
    }
  } else {
    settings.sample_size = read_sample_size(read, n, replace, honest, settings);
  }
  core->other_indices = read.lists_of_rows("other_indices", num_trees, n);

  // --- the response and the features ---
  if (!classification && y_given->kind() == Value::Kind::WHOLE) {
    print(caller, "Warning: The response y is integer, YARF will default to regression.\n");
  }
  if (classification && y.levels.size() > 5) {
    print(caller, "Warning: You are doing classification with more than 5 classes. Cast y to numeric if you wish to do regression.\n");
  }
  core->y_levels = y.levels;
  if (classification && y.levels.empty()) {
    refuse("'y' has no classes.");
  }
  bool any_factor = false;
  for (DataColumn& column : columns) {
    drop_unused_levels(column);
    any_factor = any_factor || !column.levels.empty();
  }
  if (any_factor) {
    tell("YARF factors created...\n");
  }
  if (!use_missing_data && !impute_data) {
    int incomplete = 0;
    for (int i = 0; i < n; i++) {
      incomplete += std::any_of(columns.begin(), columns.end(), [i](const DataColumn& column) { return is_missing(column.values[static_cast<std::size_t>(i)]); }) ? 1 : 0;
    }
    if (incomplete > 0) {
      refuse("You have ", incomplete, " observations with missing data. \nYou must either omit your missing data using \"na.omit()\" or turn on the\n\"use_missing_data\" or \"replace_missing_data_with_x_j_bar\" feature in order to use YARF.\n");
    }
  } else if (impute_data) {
    // the levels of ordered factors too are replaced by the most frequent one, though the trees take their numbers
    std::set<std::string> ordered;
    for (DataColumn& column : columns) {
      if (!column.is_factor && !column.levels.empty()) {
        ordered.insert(column.name);
        column.is_factor = true;
      }
    }
    columns = impute(columns, columns);
    for (DataColumn& column : columns) {
      column.is_factor = column.is_factor && ordered.count(column.name) == 0;
    }
    tell("Imputed missing data using attribute averages.\n");
  }
  const std::vector<std::string> names = [&] {
    std::vector<std::string> result;
    for (const DataColumn& column : columns) {
      result.push_back(column.name);
    }
    return result;
  }();
  if (grouped && std::none_of(columns.begin(), columns.end(), [](const DataColumn& column) { return column.grouped; })) {
    warn(caller, "factors = \"ordered\" has no effect, as there are no factors among the features.");
  } else if (grouped && script("split_vals")) {
    refuse("With factors = \"ordered\", the levels of factors are split in groups, so 'split_vals_script' has no numbers to return for them.");
  }
  ModelMatrix matrix = model_matrix(columns, n);
  const int p = static_cast<int>(matrix.features.size());
  tell(concat("YARF after data preprocessed... ", p, " total features...\n"));
  core->features = matrix.features;
  for (const Feature& feature : matrix.features) {
    core->of_column.push_back(feature.column);
    data.feature_names.push_back(feature.name);
  }

  // --- how the trees are split ---
  settings.tolerance = read.given("tolerance") ? tolerance : classification ? 0.005 : 0.001;
  settings.mtry = default_mtry(p, !classification);
  Value mtry_used;
  if (const Value* mtry = read.find("mtry")) {
    if (mtry->is_text()) {
      if (mtry->size() != 1 || mtry->as_text() != "all") {
        refuse("'mtry' must be a number or \"all\".");
      }
      settings.mtry = p;
    } else {
      settings.mtry = read.count("mtry", 0, 0);
    }
    if (settings.mtry == 0 && !script("split_candidates")) {
      refuse("'mtry = 0' switches off the usual splits, so 'split_candidates_script' and 'split_direction_script' are needed.");
    }
    if (settings.mtry > p) {
      refuse("'mtry' must be at most the number of features, ", p, ", not ", settings.mtry, ".");
    }
    mtry_used = mtry->is_text() ? Value::whole(p) : *mtry;
  }
  settings.nodesize = read.count("nodesize", default_nodesize(!classification));
  check_split_rule(read, rule, y, classification, scripts);
  const std::vector<double> monotone = read_monotone(read, columns, names, y, classification, scripts);
  for (double sign : for_each_feature(monotone.empty() ? std::vector<double>(names.size(), 0) : monotone, core->of_column)) {
    if (!monotone.empty()) {
      settings.monotone.push_back(static_cast<int>(sign));
    }
  }
  std::vector<std::vector<int>> column_groups;
  if (const Value* constraints = read.find("interaction_constraints")) {
    if (!constraints->is_list()) {
      refuse("'interaction_constraints' must be a list with the names or numbers of the columns of X in each group, such as list(c(\"age\", \"income\"), c(\"age\", \"region\")).");
    }
    for (const Value& group : constraints->items()) {
      std::vector<int> places = columns_called(group, names, "interaction_constraints", read.first_index());
      std::sort(places.begin(), places.end());
      // a group of one column says no more than none
      if (places.size() > 1 && std::find(column_groups.begin(), column_groups.end(), places) == column_groups.end()) {
        column_groups.push_back(places);
      }
    }
    std::vector<std::vector<int>> all = column_groups;
    for (int column : core->of_column) {  // the 0/1 columns of a factor that is in no group are one: they may meet each other
      if (std::none_of(all.begin(), all.end(), [column](const std::vector<int>& group) { return std::find(group.begin(), group.end(), column) != group.end(); })) {
        all.push_back({column});
      }
    }
    for (const std::vector<int>& group : all) {
      settings.interaction_groups.push_back(features_of_columns(*core, group));
    }
  }
  Value penalty_used;
  if (const Value* penalty = read.find("feature_penalty")) {
    if (!penalty->is_numeric() || penalty->size() == 0 || !std::all_of(penalty->numbers().begin(), penalty->numbers().end(), [](double x) { return x >= 0 && x < 1; })) {
      refuse("'feature_penalty' must be at least 0 and below 1: by which share the gain of a feature that is not used yet counts less.");
    }
    const std::vector<double> penalties = for_each_column(*penalty, names, "feature_penalty", 0, true, read.first_index());
    if (!all_equal_to(penalties, 0)) {
      if (script("choose_split")) {
        refuse("Your 'choose_split_script' chooses the splits, so 'feature_penalty' has no effect.");
      }
      settings.feature_penalties = for_each_feature(penalties, core->of_column);
      penalty_used = all_equal_to(penalties, penalties[0]) ? Value::number(penalties[0]) : names_and(Value::Kind::NUMBER, penalties, names);
    }
  }
  std::vector<double> feature_weights;
  if (const Value* given = read.find("feature_weights")) {
    read.numbers("feature_weights", 0);
    feature_weights = for_each_column(*given, names, "feature_weights", 1, false, read.first_index());
    if (all_equal_to(feature_weights, 0)) {
      refuse("The 'feature_weights' must not all be zero.");
    }
    settings.feature_weights = for_each_feature(feature_weights, core->of_column);
  }
  std::vector<std::string> always_try;
  if (const Value* given = read.find("always_try")) {
    std::vector<int> places = columns_called(*given, names, "always_try", read.first_index());
    std::sort(places.begin(), places.end());
    for (int place : places) {
      always_try.push_back(names[static_cast<std::size_t>(place)]);
    }
    settings.always_try = features_of_columns(*core, places);
  }
  if (settings.mtry == 1 && always_try.empty() && !script("mtry") && !penalty_used.is_none()) {
    warn(caller, "Only one feature is tried in a node (mtry = 1), so there is no other that 'feature_penalty' could prefer, and it has no effect. Give a larger 'mtry'.");
  }
  if (settings.mtry == p && (!always_try.empty() || (!feature_weights.empty() && std::all_of(feature_weights.begin(), feature_weights.end(), [](double x) { return x > 0; })))) {
    warn(caller, concat("All features are tried in every node (mtry = ", p, "), so 'feature_weights' and 'always_try' have no effect."));
  }
  Value class_weights_used;
  if (const Value* given = read.find("class_weights")) {
    if (!classification) {
      refuse("'class_weights' are for a classification, and this is a regression.");
    }
    if (given->is_text() && given->size() == 1 && given->as_text() == "balanced") {
      class_weights_used = *given;
      data.class_weights = balanced_class_weights(y.values, static_cast<int>(y.levels.size()), data.weights);
    } else {
      const std::vector<double> weights = read.numbers("class_weights", std::numeric_limits<double>::min());
      if (given->names().size() != weights.size() || std::set<std::string>(given->names().begin(), given->names().end()).size() != weights.size()) {
        refuse("'class_weights' must be \"balanced\", or numbers with the names of the classes, each once.");
      }
      data.class_weights.assign(y.levels.size(), 1);
      std::vector<std::string> unknown;
      for (std::size_t k = 0; k < weights.size(); k++) {
        const auto found = std::find(y.levels.begin(), y.levels.end(), given->names()[k]);
        if (found == y.levels.end()) {
          unknown.push_back(given->names()[k]);
        } else {
          data.class_weights[static_cast<std::size_t>(found - y.levels.begin())] = weights[k];
        }
      }
      if (!unknown.empty()) {
        refuse("There are 'class_weights' for what is no level of the response: ", joined(unknown));
      }
      class_weights_used = names_and(Value::Kind::NUMBER, data.class_weights, y.levels);
    }
  }

  // --- the forest ---
  data.n = n;
  data.p = p;
  data.is_a_regression = !classification;
  data.X = Eigen::Map<const MatrixXd>(matrix.x.data(), n, p);
  data.y = Eigen::Map<const VectorXd>(y.values.data(), n);
  data.Xother.resize(n, static_cast<Eigen::Index>(core->other_columns.size()));
  for (std::size_t j = 0; j < core->other_columns.size(); j++) {
    data.Xother.col(static_cast<Eigen::Index>(j)) = Eigen::Map<const VectorXd>(core->other_columns[j].values.data(), n);
    data.other_data_names.push_back(core->other_columns[j].name);
  }
  data.feature_groups = feature_groups(core->of_column, static_cast<int>(names.size()));
  data.feature_group_names = names;
  if (std::any_of(columns.begin(), columns.end(), [](const DataColumn& column) { return column.grouped; })) {
    for (int column : core->of_column) {
      const DataColumn& of = columns[static_cast<std::size_t>(column)];
      data.levels.push_back(of.grouped ? of.levels : std::vector<std::string>());
    }
  }
  if (until_convergence && !replace && !script("converged")) {
    const std::vector<int> sample = samples_given ? core->bootstrap_indices[0] : Sampler(data, settings).draw(core->tree_seeds[0]);
    if (std::set<int>(sample.begin(), sample.end()).size() == static_cast<std::size_t>(n)) {
      refuse("Convergence is judged out of bag, but each tree gets all observations. Take a smaller 'sample_fraction' or smaller 'sample_sizes'.");
    }
  }
  for (DataColumn& column : columns) {
    column.values.clear();
  }
  core->columns = std::move(columns);
  core->forest.reset(new ForestModel(std::move(data), settings, for_trees(core->bootstrap_indices, core->tree_seeds.size()), for_trees(core->other_indices, core->tree_seeds.size()), core->tree_seeds, core->seed));
  if (!scripts.empty()) {
    const Hooks compiled = compile(scripts, core->shared_scripts, caller);
    core->forest->set_hooks([&](Hooks& hooks) { hooks = compiled; });
  }

  // --- the arguments as they are used ---
  const auto as_given = [&](const char* name) {
    const Value* value = read.find(name);
    return value == nullptr ? Value() : *value;
  };
  used.add("allow_missingness_in_y", Value::flag(read.flag("allow_missingness_in_y", false)));
  used.add("num_trees", Value::whole(num_trees));
  used.add("max_seconds", as_given("max_seconds"));
  used.add("replace", Value::flag(replace));
  used.add("sample_fraction", as_given("sample_fraction"));
  used.add("strata", core->strata.empty() ? Value() : value_of(core->strata[0]));
  used.add("sample_sizes", sampling.sample_sizes);
  used.add("n_max_per_tree", as_given("n_max_per_tree"));
  used.add("balanced_sample_sizes", Value::flag(read.given("sample_sizes") && read.find("sample_sizes")->is_text()));  // sample_sizes has the numbers then
  used.add("clusters", core->clusters.empty() ? Value() : value_of(core->clusters[0]));
  used.add("poisson_bootstrap", Value::flag(poisson));
  used.add("blocks", none_if(settings.block_length == 0, Value::whole(settings.block_length)));
  used.add("circular_blocks", Value::flag(settings.circular_blocks));
  used.add("oob_gap", Value::whole(settings.oob_gap));
  used.add("honest", Value::flag(honest));
  used.add("mtry", mtry_used);
  used.add("nodesize", as_given("nodesize"));
  used.add("max_leaves", none_if(settings.max_leaves == 0, Value::whole(settings.max_leaves)));
  used.add("max_depth", none_if(settings.max_depth == 0, Value::whole(settings.max_depth)));
  used.add("min_leaf_size", none_if(!read.given("min_leaf_size"), Value::whole(settings.min_leaf_size)));
  used.add("factors", Value::text(factors));
  used.add("split_rule", none_if(rule.empty(), Value::text(rule)));
  used.add("num_random_splits", none_if(!read.given("num_random_splits"), Value::whole(settings.num_random_splits)));
  Value monotone_used;
  if (!monotone.empty()) {
    std::vector<double> signs;
    std::vector<std::string> of;
    for (std::size_t j = 0; j < monotone.size(); j++) {
      if (monotone[j] != 0) {
        signs.push_back(monotone[j]);
        of.push_back(names[j]);
      }
    }
    monotone_used = names_and(Value::Kind::WHOLE, signs, of);
  }
  used.add("monotone", monotone_used);
  Value groups_used;
  if (read.given("interaction_constraints")) {
    groups_used = Value::list();
    for (const std::vector<int>& group : column_groups) {
      std::vector<std::string> members;
      for (int place : group) {
        members.push_back(names[static_cast<std::size_t>(place)]);
      }
      groups_used.append(Value::texts_of(members));
    }
  }
  used.add("interaction_constraints", groups_used);
  used.add("feature_penalty", penalty_used);
  used.add("weights", none_if(!read.given("weights"), Value::numbers_of(core->forest->data().weights)));
  used.add("class_weights", class_weights_used);
  used.add("feature_weights", none_if(feature_weights.empty(), names_and(Value::Kind::NUMBER, feature_weights, names)));
  used.add("always_try", none_if(always_try.empty(), Value::texts_of(always_try)));
  used.add("redraw_constant", Value::flag(settings.redraw_constant));
  used.add("draws_by_node", Value::flag(settings.draws_by_node));
  used.add("stream_max_memory_cache", Value::number(max_memory_cache));
  used.add("output_names", none_if(core->output_names.empty(), Value::texts_of(core->output_names)));
  used.add("trees_per_round", none_if(!script("prepare_tree"), Value::whole(settings.trees_per_round)));
  used.add("use_missing_data", Value::flag(use_missing_data));
  used.add("replace_missing_data_with_x_j_bar", Value::flag(impute_data));
  used.add("no_missing_data_split_rule", Value::text(missing_rule));
  used.add("serialize", Value::flag(serialize));
  used.add("seed", as_given("seed"));
  used.add("wait", Value::flag(wait));
  used.add("calculate_oob_error", Value::flag(calculate_oob_error));
  used.add("verbose", Value::flag(verbose));
  used.add("debug_log", Value::flag(read.flag("debug_log", false)));
  used.add("fit_until_convergence", Value::flag(until_convergence));
  used.add("tolerance", Value::number(settings.tolerance));
  return ModelAccess::make(core);
}

Core& Model::core() const {
  if (core_ == nullptr) {
    throw std::invalid_argument("this is no model");
  }
  return *core_;
}

void Model::build(const Caller& caller) {
  Core& core = this->core();
  const bool verbose = core.used.at("verbose").as_flag(), wait = core.used.at("wait").as_flag();
  if (verbose) {
    print(caller, concat("Beginning YARF ", core.is_a_regression() ? "regression" : "classification", " model construction..."));
  }
  core.forest->build(caller.num_threads);
  if (wait) {
    core.forest->wait(poll_of(caller));
  }
  if (verbose) {
    print(caller, "done.\n");
  }
  if (wait) {
    check_output_names(core);
    if (verbose && core.forest->out_of_time()) {
      progress(Arguments().set("console_message", true), caller);
    }
  }
}

Model Model::fit(const Arguments& arguments, const Caller& caller) {
  Model model = prepare(arguments, caller);
  model.build(caller);
  Corrections corrections;
  corrections.tell = model.core().used.at("verbose").as_flag();
  return ModelAccess::make(model.core_, corrections);
}

namespace {

// the arguments with these instead of defaults; refuses those that make no sense for the function
Arguments fit_with(const Arguments& arguments, const std::string& function, const std::vector<std::string>& refused, const std::vector<std::pair<const char*, Value>>& defaults) {
  Arguments result = arguments;
  for (const std::string& name : refused) {
    if (arguments.has(name)) {
      refuse(function, " has no argument '", name, "'.");
    }
  }
  for (const auto& usual : defaults) {
    if (!arguments.has(usual.first)) {
      result.set(usual.first, usual.second);
    }
  }
  return result;
}

}  // namespace

Model Model::fit_bag(const Arguments& arguments, const Caller& caller) { return fit(fit_with(arguments, "YARFBAG()", {"mtry"}, {{"mtry", Value::text("all")}}), caller); }

Model Model::fit_tree(const Arguments& arguments, const Caller& caller) {
  const Value* data = arguments.find(arguments.has("Xy") ? "Xy" : "X");
  if (data == nullptr || !data->is_list()) {
    return fit(arguments, caller);  // which says what is wrong
  }
  std::vector<double> all(static_cast<std::size_t>(num_rows(*data)));
  for (std::size_t i = 0; i < all.size(); i++) {
    all[i] = static_cast<double>(i) + arguments.first_index;
  }
  return fit(fit_with(arguments, "YARFCART()",
                      {"num_trees", "max_seconds", "n_max_per_tree", "stream_max_memory_cache", "replace", "sample_fraction", "strata", "sample_sizes", "clusters", "poisson_bootstrap", "blocks", "circular_blocks", "oob_gap", "times", "wait", "fit_until_convergence", "tolerance", "convergence_script",
                       "prepare_tree_script", "trees_per_round"},
                      {{"mtry", Value::text("all")}, {"num_trees", Value::whole(1)}, {"bootstrap_indices", Value::list().append(Value::numbers_of(all))}}),
             caller);
}

void check_output_names(const Core& core) {
  if (core.output_names.empty() || core.forest->progress() == 0) {
    return;
  }
  const int num_outputs = core.forest->num_outputs();
  if (num_outputs == 1 || num_outputs != static_cast<int>(core.output_names.size())) {
    refuse("'output_names' has ", core.output_names.size(), " name(s), but the trees predict ", num_outputs, num_outputs == 1 ? " number, which needs no name." : " numbers.");
  }
}

std::vector<int> groups_that_stay(const Core& core) { return dependent_groups(core.forest->settings(), core.forest->n()); }

std::string time_argument(const Value& arguments) {
  for (const char* name : {"blocks", "circular_blocks", "oob_gap", "times"}) {
    const Value* value = arguments.find(name);
    // false and 0 are as if they were not given
    if (value != nullptr && !value->is_none() && !(value->size() == 1 && !value->numbers().empty() && value->numbers()[0] == 0)) {
      return name;
    }
  }
  return "";
}

void refuse_in_time(const Core& core, const std::string& what) {
  const Settings& settings = core.forest->settings();
  if (settings.block_length > 0 || settings.oob_gap > 0) {
    refuse(what, " need forests on parts of the observations, but 'blocks' and 'oob_gap' are for observations that follow each other. Use a model with 'clusters' made of blocks and without 'oob_gap': see the section on time series in the "
           "help on YARF().");
  }
}

std::vector<int> completed_trees(const Core& core) {
  const ForestModel& forest = *core.forest;
  if (forest.is_building()) {
    refuse("The model is still being built. Wait for it with YARF_wait(), or halt it with YARF_stop().");
  }
  const std::string error = forest.error();
  if (!error.empty() || forest.progress() == 0) {
    refuse("The model has no trees", error.empty() ? "" : ", as its construction failed: " + error, ".");
  }
  std::vector<int> trees;
  for (int t = 0; t < forest.num_trees(); t++) {
    if (forest.completed(t)) {
      trees.push_back(t);
    }
  }
  return trees;
}

Results compile_custom_functions(const Arguments& scripts, const Caller& caller) {
  const Reader read(scripts, "YARF");
  std::map<std::string, std::string> codes;
  for (const CustomFunctionSpec& spec : custom_function_specs()) {
    const std::string code = read.text(spec.argument, "");
    if (!code.empty()) {
      codes[spec.hook] = read_script(code, spec.argument, spec.function);
    }
  }
  const std::string shared = read.text("shared_scripts", "");
  const bool now = read.flag("compile", true);
  read.finish();
  const std::string shared_code = shared.empty() ? "" : read_script(shared, "shared_scripts", nullptr);
  if (now) {
    compile(codes, shared_code, caller);
  }
  const std::vector<CustomScript> in_order = fit_in_order(codes);
  return Value::list()
      .add("key", Value::text(custom_functions_key(in_order, shared_code, fit_toolchain(caller), caller.include_dirs.empty() ? "" : caller.include_dirs[0])))
      .add("source", Value::text(custom_functions_source(in_order, shared_code, "")));
}

void forget_custom_functions() { yarf::forget_custom_functions(); }

std::vector<std::string> argument_names() { return fit_arguments(); }

Results custom_functions() {
  Results result = Value::list();
  for (const CustomFunctionSpec& spec : custom_function_specs()) {
    result.add(spec.hook, Value::list().add("arg", Value::text(spec.argument)).add("fun", Value::text(spec.function)));
  }
  return result;
}

}  // namespace api
}  // namespace yarf
