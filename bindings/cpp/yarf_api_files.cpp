// Models from others: files, more trees, merging and copies
#include "yarf_forest.h"

#include "yarf_api_internal.hpp"
#include "yarf_model_file.h"

#include <cmath>
#include <cstdio>
#include <cstdlib>

namespace yarf {
namespace api {

namespace {

// --- options of the model file, as text: "type:value,value,..." with R's names of types. No text from a file is ever evaluated ---

std::string file_option_text(const Value& value) {
  std::vector<std::string> texts;
  const char* type = "character";
  if (value.is_text()) {
    texts = value.texts();
  } else if (value.kind() == Value::Kind::FLAG) {
    type = "logical";
    for (double x : value.numbers()) {
      texts.push_back(std::isnan(x) ? "NA" : x != 0 ? "TRUE" : "FALSE");
    }
  } else {
    const bool whole = value.kind() != Value::Kind::NUMBER;
    type = whole ? "integer" : "double";
    for (double x : value.numbers()) {
      char text[64];
      std::snprintf(text, sizeof text, whole ? "%.0f" : "%.17g", x);
      std::string plain = std::isnan(x) ? (whole ? "NA" : "NaN") : std::isinf(x) ? (x > 0 ? "Inf" : "-Inf") : text;
      std::replace(plain.begin(), plain.end(), ',', '.');  // the decimal mark of some locales
      texts.push_back(plain);
    }
  }
  return std::string(type) + ":" + joined(texts, ",");
}

[[noreturn]] void file_is_damaged(const std::string& what) { throw std::runtime_error("The model file is damaged: " + what); }

double file_number(const std::string& text) {
  if (text == "NA" || text == "NaN") {
    return MISSING;
  }
  if (text == "Inf" || text == "-Inf") {
    return text == "Inf" ? std::numeric_limits<double>::infinity() : -std::numeric_limits<double>::infinity();
  }
  std::istringstream in(text);
  in.imbue(std::locale::classic());
  double x = 0;
  if (!(in >> x)) {
    file_is_damaged("it has an option that is no number.");
  }
  return x;
}

Value file_option_value(const std::string& text) {
  const std::size_t colon = text.find(':');
  const std::string type = text.substr(0, colon);
  if (colon == std::string::npos || (type != "double" && type != "integer" && type != "logical" && type != "character")) {
    file_is_damaged("it has an option of an unknown type.");
  }
  std::vector<std::string> parts;
  std::string rest = text.substr(colon + 1);
  for (std::size_t at = 0; !rest.empty() && at <= rest.size();) {
    const std::size_t comma = std::min(rest.find(',', at), rest.size());
    if (comma == rest.size() && at == comma) {
      break;  // as strsplit(): nothing after the last comma
    }
    parts.push_back(rest.substr(at, comma - at));
    at = comma + 1;
  }
  if (type == "character") {
    return Value::texts_of(parts);
  }
  std::vector<double> numbers;
  for (const std::string& part : parts) {
    numbers.push_back(type == "logical" ? (part == "TRUE" ? 1.0 : part == "FALSE" ? 0.0 : MISSING) : file_number(part));
  }
  return Value::array(type == "logical" ? Value::Kind::FLAG : type == "integer" ? Value::Kind::WHOLE : Value::Kind::NUMBER, numbers);
}

// the options that the interface writes and reads itself. All others belong to a language
const std::vector<std::string>& file_components() {  // of Core::used
  static const std::vector<std::string> names = {"allow_missingness_in_y", "num_trees", "sample_fraction", "mtry", "nodesize", "use_missing_data", "replace_missing_data_with_x_j_bar",
                                                 "serialize", "seed", "wait", "verbose", "debug_log", "poisson_bootstrap", "factors", "redraw_constant",
                                                 "n_max_per_tree", "balanced_sample_sizes", "draws_by_node", "stream_max_memory_cache", "row_numbers", "part_of"};
  return names;
}
bool file_option_is_ours(const std::string& name) {
  static const std::set<std::string> others = {"t0", "has_oob_results", "has_oob_probabilities", "balanced_classes", "calibration_scores", "threshold", "num_prunings", "validation_test_indices"};
  const std::vector<std::string>& names = file_components();
  return others.count(name) > 0 || std::find(names.begin(), names.end(), name) != names.end();
}

// all numbers of a value, also of the columns of a table
std::vector<double> file_all_numbers(const Value& value) {
  std::vector<double> result = value.numbers();
  for (const Value& item : value.items()) {
    const std::vector<double> more = file_all_numbers(item);
    result.insert(result.end(), more.begin(), more.end());
  }
  return result;
}

const std::vector<std::string>& file_split_rules() {  // in the order of SplitRule
  static const std::vector<std::string> names = {"", "extratrees", "poisson", "absolute", "rank", "entropy"};
  return names;
}

Value file_none_if(bool none, Value value) { return none ? Value() : value; }

std::vector<int> file_groups_from_0(const std::vector<DataColumn>& groups) {
  std::vector<int> result;
  if (!groups.empty()) {
    for (double code : groups[0].values) {
      result.push_back(static_cast<int>(code) - 1);
    }
  }
  return result;
}

// the samples of all trees, whether they were given or are drawn
std::vector<std::vector<int>> file_all_samples(const Core& core) {
  if (!core.forest->draws_samples()) {
    return for_trees(core.bootstrap_indices, core.tree_seeds.size());
  }
  const Sampler sampler(core.forest->data(), core.forest->settings());
  std::vector<std::vector<int>> samples;
  for (std::int64_t seed : core.tree_seeds) {
    samples.push_back(sampler.draw(seed));
  }
  return samples;
}

// the parts of a model but for the forest, for one like it
std::shared_ptr<Core> file_core_like(const Core& from) {
  auto core = std::make_shared<Core>();
  core->columns = from.columns;
  core->features = from.features;
  core->of_column = from.of_column;
  core->other_columns = from.other_columns;
  core->y_levels = from.y_levels;
  core->scripts = from.scripts;
  core->shared_scripts = from.shared_scripts;
  core->strata = from.strata;
  core->clusters = from.clusters;
  core->bootstrap_indices = from.bootstrap_indices;
  core->other_indices = from.other_indices;
  core->tree_seeds = from.tree_seeds;
  core->seed = from.seed;
  core->output_names = from.output_names;
  core->used = from.used;
  core->started = seconds_since_1970();
  core->pruning = from.pruning;
  core->shrinkage = from.shrinkage;
  core->used.set("calculate_oob_error", Value::flag(true));
  return core;
}

struct FileSource {
  const Core* from;
  std::vector<int> which, to;
};

// A model like `first`, whose core has new seeds and samples, with copies of trees of other forests, and those built that are missing then
Model file_assemble(const Model& first, std::shared_ptr<Core> core, const std::vector<FileSource>& sources, const Caller& caller) {
  const ForestModel& old = *first.core().forest;
  Settings settings = old.settings();
  settings.stop_at_convergence = false;
  settings.max_seconds = 0;
  core->scripts.erase("converged");
  core->used.set("num_trees", Value::whole(static_cast<double>(core->tree_seeds.size())));
  core->used.set("max_seconds", Value());
  core->used.set("fit_until_convergence", Value::flag(false));
  core->used.set("wait", Value::flag(true));
  core->forest.reset(new ForestModel(old.data(), settings, for_trees(core->bootstrap_indices, core->tree_seeds.size()), for_trees(core->other_indices, core->tree_seeds.size()), core->tree_seeds, core->seed));
  Hooks hooks = old.current_hooks();  // compiled already
  hooks.converged = nullptr;
  core->forest->set_hooks([&](Hooks& change) { change = hooks; });
  for (const FileSource& source : sources) {
    for (std::size_t k = 0; k < source.which.size(); k++) {
      core->forest->copy_tree(*source.from->forest, source.which[k], source.to[k]);
    }
  }
  core->forest->build(caller.num_threads);
  core->forest->wait(poll_of(caller));
  check_output_names(*core);
  Corrections corrections = ModelAccess::corrections(first);
  if (!corrections.calibration_method.empty()) {
    const std::string method = corrections.calibration_method;
    corrections = fit_corrections(*core, method, corrections, caller);
  }
  return ModelAccess::make(core, corrections);
}

bool file_same_numbers(const double* a, const double* b, std::size_t size) {
  for (std::size_t i = 0; i < size; i++) {
    if (!(a[i] == b[i] || (std::isnan(a[i]) && std::isnan(b[i])))) {
      return false;
    }
  }
  return true;
}

// What must be the same in models that are merged, and how to say that it is not. In the order of the parts
std::vector<std::string> file_differences(const Model& a, const Model& b) {
  const Core &x = a.core(), &y = b.core();
  const TrainingData &d = x.forest->data(), &e = y.forest->data();
  const Settings &s = x.forest->settings(), &t = y.forest->settings();
  const Corrections &c = ModelAccess::corrections(a), &f = ModelAccess::corrections(b);
  std::vector<std::string> result;
  const auto part = [&](const char* name, bool same) {
    if (!same) {
      result.push_back(name);
    }
  };
  const auto levels_of = [](const Core& core) {
    std::vector<std::vector<std::string>> levels;
    for (const DataColumn& column : core.columns) {
      levels.push_back(column.levels);
    }
    return levels;
  };
  const auto scripts_of = [](const Core& core) {
    std::map<std::string, std::string> scripts = core.scripts;
    scripts.erase("converged");
    return scripts;
  };
  part("features", d.n == e.n && d.p == e.p && file_same_numbers(d.X.data(), e.X.data(), static_cast<std::size_t>(d.X.size())));
  part("names of the features", d.feature_names == e.feature_names);
  part("levels of the factors", levels_of(x) == levels_of(y));
  part("responses", d.n == e.n && file_same_numbers(d.y.data(), e.y.data(), static_cast<std::size_t>(d.y.size())));
  part("classes", x.y_levels == y.y_levels);
  part("kind of model", d.is_a_regression == e.is_a_regression);
  part("weights", d.weights == e.weights);
  part("clusters", s.clusters == t.clusters);
  part("Xother", table_of(x.other_columns) == table_of(y.other_columns));
  part("mtry", s.mtry == t.mtry);
  part("nodesize", s.nodesize == t.nodesize);
  part("max_leaves", s.max_leaves == t.max_leaves);
  part("max_depth", s.max_depth == t.max_depth);
  part("min_leaf_size", s.min_leaf_size == t.min_leaf_size);
  part("class_weights", d.class_weights == e.class_weights);
  part("feature_weights", s.feature_weights == t.feature_weights);
  part("always_try", s.always_try == t.always_try);
  part("no_missing_data_split_rule", s.missing_by_quantile == t.missing_by_quantile);
  part("samples", s.replace == t.replace && s.poisson_bootstrap == t.poisson_bootstrap && s.stratify_by_class == t.stratify_by_class && s.strata == t.strata && s.stratum_sizes == t.stratum_sizes &&
                      s.sample_size == t.sample_size && s.row_numbers == t.row_numbers);
  part("blocks", s.block_length == t.block_length);
  part("circular_blocks", s.circular_blocks == t.circular_blocks);
  part("oob_gap", s.oob_gap == t.oob_gap);
  part("other_indices", x.other_indices.empty() == y.other_indices.empty());
  part("custom functions", scripts_of(x) == scripts_of(y));
  part("shared_scripts", x.shared_scripts == y.shared_scripts);
  part("output_names", x.output_names == y.output_names);
  part("factors", d.levels.empty() == e.levels.empty());
  part("split_rule", s.split_rule == t.split_rule);
  part("num_random_splits", s.num_random_splits == t.num_random_splits);
  part("monotone", s.monotone == t.monotone);
  part("interaction_constraints", s.interaction_groups == t.interaction_groups);
  part("feature_penalty", s.feature_penalties == t.feature_penalties);
  part("redraw_constant", s.redraw_constant == t.redraw_constant);
  part("honest", s.honest == t.honest);
  part("draws_by_node", s.draws_by_node == t.draws_by_node);
  part("alpha of prune_YARF_model()", s.trim_alpha == t.trim_alpha);
  part("lambda of YARF_shrink()", s.shrink_lambda == t.shrink_lambda);
  part("method of YARF_calibrate()", c.calibration_method == f.calibration_method);
  part("threshold of YARF_threshold()", c.threshold == f.threshold);
  return result;
}

}  // namespace

// --- files ---

std::vector<unsigned char> Model::export_bytes(const std::map<std::string, std::string>& for_language) const {
  Core& core = this->core();
  const Corrections& corrections = ModelAccess::corrections(*this);
  const TrainingData& data = core.forest->data();
  ModelFile file;
  file.trees = core.forest->serialize();
  file.X = columns_with_values(core);
  file.Xother = core.other_columns;
  file.y.assign(data.y.data(), data.y.data() + data.y.size());
  file.y_levels = core.y_levels;
  file.weights = data.weights;
  file.class_weights = data.class_weights;
  file.settings = core.forest->settings();
  file.settings.stop_at_convergence = core.used.at("fit_until_convergence").as_flag();
  file.settings.strata.clear();  // these two are in the next ones
  file.settings.clusters.clear();
  file.strata = core.strata;
  file.clusters = core.clusters;
  if (!corrections.calibration_method.empty()) {
    file.calibration = calibration_of(core, corrections);
  }
  file.seed = core.seed;
  file.tree_seeds = core.tree_seeds;
  file.bootstrap_indices = file_all_samples(core);
  file.other_indices = for_trees(core.other_indices, core.tree_seeds.size());
  for (const CustomFunctionSpec& spec : custom_function_specs()) {
    const auto found = core.scripts.find(spec.hook);
    if (found != core.scripts.end()) {
      file.scripts.push_back(CustomScript{spec.hook, found->second});
    }
  }
  file.shared_scripts = core.shared_scripts;
  file.output_names = core.output_names;
  file.r_options = for_language;
  const auto option = [&](const std::string& name, const Value& value) {
    if (!value.is_none()) {
      file.r_options[name] = file_option_text(value);
    }
  };
  for (const std::string& name : file_components()) {
    if (const Value* value = core.used.find(name)) {
      option(name, *value);
    }
  }
  option("t0", Value::number(core.started));
  if (for_language.count("has_oob_results") == 0) {
    option("has_oob_results", core.used.at("calculate_oob_error"));
  }
  const Value& class_weights = core.used.at("class_weights");
  option("balanced_classes", Value::flag(class_weights.is_text()));
  if (!corrections.calibration_method.empty()) {
    option("calibration_scores", Value::numbers_of(file_all_numbers(corrections.scores)));
  }
  option("threshold", corrections.threshold);
  if (core.num_prunings > 0) {
    option("num_prunings", Value::whole(core.num_prunings));
  }
  std::vector<int> order = validation_order(data.n, core.seed, groups_that_stay(core));
  for (int& row : order) {
    row++;  // from 1 in the file, as R has written them from the beginning
  }
  option("validation_test_indices", Value::array(Value::Kind::WHOLE, order));
  return write_model(file);
}

Model Model::import_bytes(const unsigned char* bytes, std::size_t size, const Arguments& arguments, const Caller& caller, std::map<std::string, std::string>* for_language) {
  const Reader read(arguments, "YARF_import()");
  const bool custom_functions = read.flag("custom_functions", false);
  read.finish();
  ModelFile file = read_model(bytes, size);
  std::vector<std::string> unknown, their_arguments;
  auto core = std::make_shared<Core>();
  for (const CustomScript& script : file.scripts) {
    const std::vector<CustomFunctionSpec>& specs = custom_function_specs();
    const auto found = std::find_if(specs.begin(), specs.end(), [&](const CustomFunctionSpec& spec) { return script.hook == spec.hook; });
    if (found == specs.end()) {
      unknown.push_back(script.hook);
    } else {
      their_arguments.push_back(found->argument);
      core->scripts[script.hook] = script.code;
    }
  }
  if (!unknown.empty()) {
    refuse("This model has custom functions that this version of YARF does not know: ", joined(unknown));
  }
  if (!their_arguments.empty() && !custom_functions) {
    refuse("This model has custom functions (", joined(their_arguments), "), whose code would be run. If you trust the file, read it with custom_functions = TRUE.");
  }
  Value options = Value::list();
  for (const auto& option : file.r_options) {
    if (file_option_is_ours(option.first)) {
      options.add(option.first, file_option_value(option.second));
    } else if (for_language != nullptr) {
      (*for_language)[option.first] = option.second;
    }
  }
  const auto option = [&](const char* name) { return options.has(name) && options.at(name).size() > 0 ? options.at(name) : Value(); };
  const auto flag = [&](const char* name, bool usual) {
    const Value value = option(name);
    return value.is_none() || value.numbers().empty() || std::isnan(value.numbers()[0]) ? usual : value.as_flag();
  };

  // --- the data ---
  const int n = static_cast<int>(file.y.size());
  ModelMatrix matrix = model_matrix(file.X, n);
  const int p = static_cast<int>(matrix.features.size());
  TrainingData data;
  data.n = n;
  data.p = p;
  data.is_a_regression = file.y_levels.empty();
  data.X = Eigen::Map<const MatrixXd>(matrix.x.data(), n, p);
  data.y = Eigen::Map<const VectorXd>(file.y.data(), n);
  data.weights = file.weights;
  data.class_weights = file.class_weights;
  data.Xother.resize(n, static_cast<Eigen::Index>(file.Xother.size()));
  for (std::size_t j = 0; j < file.Xother.size(); j++) {
    if (file.Xother[j].values.size() != static_cast<std::size_t>(n)) {
      file_is_damaged("Xother has another number of rows.");
    }
    data.Xother.col(static_cast<Eigen::Index>(j)) = Eigen::Map<const VectorXd>(file.Xother[j].values.data(), n);
    data.other_data_names.push_back(file.Xother[j].name);
  }
  core->features = matrix.features;
  for (const Feature& feature : matrix.features) {
    core->of_column.push_back(feature.column);
    data.feature_names.push_back(feature.name);
  }
  bool grouped = false;
  for (const DataColumn& column : file.X) {
    data.feature_group_names.push_back(column.name);
    grouped = grouped || column.grouped;
  }
  const std::vector<std::string> names = data.feature_group_names;
  data.feature_groups = feature_groups(core->of_column, static_cast<int>(names.size()));
  if (grouped) {
    for (int column : core->of_column) {
      const DataColumn& of = file.X[static_cast<std::size_t>(column)];
      data.levels.push_back(of.grouped ? of.levels : std::vector<std::string>());
    }
  }

  // --- the settings ---
  Settings settings = file.settings;
  settings.strata = settings.stratify_by_class ? std::vector<int>() : file_groups_from_0(file.strata);
  settings.clusters = file_groups_from_0(file.clusters);
  settings.poisson_bootstrap = flag("poisson_bootstrap", false);
  settings.redraw_constant = flag("redraw_constant", false);
  settings.draws_by_node = flag("draws_by_node", false);
  const Value cache = option("stream_max_memory_cache"), row_numbers = option("row_numbers");
  const double max_memory_cache = cache.is_numeric() ? cache.as_number() : DEFAULT_MEMORY_CACHE;
  settings.max_bytes_for_updates = 1e9 * max_memory_cache;
  for (double number : row_numbers.numbers()) {
    settings.row_numbers.push_back(static_cast<int>(number) - 1);
  }
  if (settings.mtry > p) {
    file_is_damaged("mtry is larger than the number of features.");
  }
  core->columns = file.X;
  for (DataColumn& column : core->columns) {
    column.values.clear();
  }
  core->other_columns = file.Xother;
  core->y_levels = file.y_levels;
  core->shared_scripts = file.shared_scripts;
  core->strata = file.strata;
  core->clusters = file.clusters;
  core->tree_seeds = file.tree_seeds;
  core->seed = file.seed;
  core->output_names = file.output_names;
  core->other_indices = file.other_indices;
  const Value t0 = option("t0");
  core->started = t0.is_numeric() ? t0.as_number() : seconds_since_1970();
  bool drawn = settings.sample_size > 0;
  if (drawn) {  // do not keep the samples if they can be drawn again
    const Sampler sampler(data, settings);
    for (std::size_t t = 0; t < file.tree_seeds.size() && drawn; t++) {
      drawn = t < file.bootstrap_indices.size() && sampler.draw(file.tree_seeds[t]) == file.bootstrap_indices[t];
    }
  }
  if (!drawn) {
    settings.sample_size = 0;
    core->bootstrap_indices = file.bootstrap_indices;
  }

  // --- the arguments, in the order of prepare() ---
  Value& used = core->used = Value::list();
  std::vector<int> first_feature(names.size(), -1);
  for (std::size_t j = core->of_column.size(); j-- > 0;) {
    first_feature[static_cast<std::size_t>(core->of_column[j])] = static_cast<int>(j);
  }
  const auto of_columns = [&](const std::vector<double>& of_features, double usual) {
    std::vector<double> result;
    for (int j : first_feature) {
      result.push_back(j < 0 ? usual : of_features.at(static_cast<std::size_t>(j)));
    }
    return result;
  };
  used.add("allow_missingness_in_y", Value::flag(flag("allow_missingness_in_y", false)));
  const Value num_trees = option("num_trees");
  used.add("num_trees", Value::whole(num_trees.is_none() ? static_cast<double>(file.tree_seeds.size()) : num_trees.as_number()));
  used.add("max_seconds", file_none_if(!(settings.max_seconds > 0), Value::number(settings.max_seconds)));
  used.add("replace", Value::flag(settings.replace));
  used.add("sample_fraction", option("sample_fraction"));
  used.add("strata", file.strata.empty() ? Value() : value_of(file.strata[0]));
  Value sample_sizes;
  if (!settings.stratum_sizes.empty()) {
    const std::vector<std::string>& levels = settings.stratify_by_class ? file.y_levels : file.strata.empty() ? std::vector<std::string>() : file.strata[0].levels;
    std::vector<double> sizes;
    std::vector<std::string> there;
    for (std::size_t s = 0; s < std::min(settings.stratum_sizes.size(), levels.size()); s++) {  // those of classes without observations were not given
      if (!settings.stratify_by_class || std::find(file.y.begin(), file.y.end(), static_cast<double>(s + 1)) != file.y.end()) {
        sizes.push_back(settings.stratum_sizes[s]);
        there.push_back(levels[s]);
      }
    }
    sample_sizes = Value::array(Value::Kind::WHOLE, sizes).set_names(there);
  }
  used.add("sample_sizes", sample_sizes);
  used.add("n_max_per_tree", option("n_max_per_tree"));
  used.add("balanced_sample_sizes", Value::flag(flag("balanced_sample_sizes", false)));
  used.add("clusters", file.clusters.empty() ? Value() : value_of(file.clusters[0]));
  used.add("poisson_bootstrap", Value::flag(settings.poisson_bootstrap));
  used.add("blocks", file.settings.block_length > 0 ? Value::whole(file.settings.block_length) : Value());
  used.add("circular_blocks", Value::flag(file.settings.circular_blocks));
  used.add("oob_gap", Value::whole(file.settings.oob_gap));
  used.add("honest", Value::flag(settings.honest));
  used.add("mtry", option("mtry"));
  used.add("nodesize", option("nodesize"));
  used.add("max_leaves", file_none_if(settings.max_leaves <= 0, Value::whole(settings.max_leaves)));
  used.add("max_depth", file_none_if(settings.max_depth <= 0, Value::whole(settings.max_depth)));
  used.add("min_leaf_size", file_none_if(settings.min_leaf_size <= 1, Value::whole(settings.min_leaf_size)));
  const Value factors = option("factors");
  used.add("factors", factors.is_text() ? factors : Value::text("dummies"));
  used.add("split_rule", file_none_if(settings.split_rule == SplitRule::USUAL, Value::text(file_split_rules().at(static_cast<std::size_t>(settings.split_rule)))));
  used.add("num_random_splits", file_none_if(settings.num_random_splits <= 1, Value::whole(settings.num_random_splits)));
  Value monotone;
  if (!settings.monotone.empty()) {
    const std::vector<double> signs = of_columns(std::vector<double>(settings.monotone.begin(), settings.monotone.end()), 0);
    std::vector<double> there;
    std::vector<std::string> of;
    for (std::size_t j = 0; j < signs.size(); j++) {
      if (signs[j] == 1 || signs[j] == -1) {
        there.push_back(signs[j]);
        of.push_back(names[j]);
      }
    }
    monotone = file_none_if(there.empty(), Value::array(Value::Kind::WHOLE, there).set_names(of));
  }
  used.add("monotone", monotone);
  Value groups;
  if (!settings.interaction_groups.empty()) {
    groups = Value::list();
    for (const std::vector<int>& group : settings.interaction_groups) {
      std::set<int> columns;
      for (int feature : group) {
        columns.insert(core->of_column.at(static_cast<std::size_t>(feature)));
      }
      if (columns.size() > 1) {
        std::vector<std::string> members;
        for (int column : columns) {
          members.push_back(names[static_cast<std::size_t>(column)]);
        }
        groups.append(Value::texts_of(members));
      }
    }
  }
  used.add("interaction_constraints", groups);
  Value penalty;
  if (!settings.feature_penalties.empty()) {
    const std::vector<double> penalties = of_columns(settings.feature_penalties, 0);
    const bool all_same = std::all_of(penalties.begin(), penalties.end(), [&](double x) { return x == penalties[0]; });
    penalty = !all_same ? Value::numbers_of(penalties).set_names(names) : file_none_if(penalties[0] == 0, Value::number(penalties[0]));
  }
  used.add("feature_penalty", penalty);
  used.add("weights", file_none_if(file.weights.empty(), Value::numbers_of(file.weights)));
  used.add("class_weights", flag("balanced_classes", false) ? Value::text("balanced") : file_none_if(file.class_weights.empty(), Value::numbers_of(file.class_weights).set_names(file.y_levels)));
  used.add("feature_weights", settings.feature_weights.empty() ? Value() : Value::numbers_of(of_columns(settings.feature_weights, MISSING)).set_names(names));
  std::vector<std::string> always_try;
  for (std::size_t j = 0; j < names.size(); j++) {
    if (std::find(settings.always_try.begin(), settings.always_try.end(), first_feature[j]) != settings.always_try.end()) {
      always_try.push_back(names[j]);
    }
  }
  used.add("always_try", file_none_if(always_try.empty(), Value::texts_of(always_try)));
  used.add("redraw_constant", Value::flag(settings.redraw_constant));
  used.add("draws_by_node", Value::flag(settings.draws_by_node));
  used.add("stream_max_memory_cache", Value::number(max_memory_cache));
  used.add("output_names", file_none_if(file.output_names.empty(), Value::texts_of(file.output_names)));
  used.add("trees_per_round", file_none_if(!core->has_script("prepare_tree"), Value::whole(settings.trees_per_round)));
  used.add("use_missing_data", Value::flag(flag("use_missing_data", true)));
  used.add("replace_missing_data_with_x_j_bar", Value::flag(flag("replace_missing_data_with_x_j_bar", false)));
  used.add("no_missing_data_split_rule", Value::text(settings.missing_by_quantile ? "CONDITIONAL_ON_QUANTILE" : "RANDOM"));
  used.add("serialize", Value::flag(flag("serialize", false)));
  used.add("seed", option("seed"));
  used.add("wait", Value::flag(flag("wait", true)));
  used.add("calculate_oob_error", Value::flag(flag("has_oob_results", false)));
  used.add("verbose", Value::flag(flag("verbose", true)));
  used.add("debug_log", Value::flag(flag("debug_log", false)));
  used.add("fit_until_convergence", Value::flag(settings.stop_at_convergence));
  used.add("tolerance", Value::number(settings.tolerance));
  for (const char* name : {"row_numbers", "part_of"}) {  // not all models have these
    if (options.has(name)) {
      used.add(name, options.at(name));
    }
  }

  // --- the forest ---
  core->forest.reset(new ForestModel(std::move(data), settings, core->bootstrap_indices, core->other_indices, core->tree_seeds, core->seed));
  if (!core->scripts.empty()) {
    const Hooks compiled = compile(core->scripts, core->shared_scripts, caller);
    core->forest->set_hooks([&](Hooks& hooks) { hooks = compiled; });
  }
  core->forest->deserialize(file.trees.data(), file.trees.size());
  Corrections corrections;
  if (file.calibration.method != CalibrationMethod::NONE) {
    check_calibration(file.calibration, core->num_classes());
    corrections.calibration_method = file.calibration.method == CalibrationMethod::LINE ? "line" : file.calibration.method == CalibrationMethod::LOGISTIC ? "logistic" : "isotonic";
    corrections.calibration = file.calibration;
    const Value scores = option("calibration_scores");
    corrections.scores = Value::numbers_of(scores.numbers().size() == 4 ? scores.numbers() : std::vector<double>(4, MISSING))
                             .set_dim({2, 2}, {{"before", "after"}, core->is_a_regression() ? std::vector<std::string>{"rmse", "mae"} : std::vector<std::string>{"log_score", "brier_score"}});
    const auto aggregation = core->scripts.find("aggregation");
    corrections.aggregation = has_line(corrections) && aggregation != core->scripts.end() ? aggregation->second : "";
  }
  Value threshold = option("threshold");
  if (threshold.is_numeric()) {
    if (threshold.size() != file.y_levels.size()) {
      file_is_damaged("the threshold does not have a number for each class.");
    }
    threshold.set_names(file.y_levels);
  }
  const Value num_prunings = option("num_prunings");
  core->num_prunings = corrections.num_prunings = num_prunings.is_numeric() ? static_cast<int>(num_prunings.as_number()) : 0;
  corrections.threshold = threshold;
  corrections.probabilities = flag("has_oob_probabilities", false);
  return ModelAccess::make(core, corrections);
}

// --- more trees ---

Model Model::add_trees(const Arguments& arguments, const Caller& caller) const {
  const Core& core = this->core();
  const Reader read(arguments, "YARF_add_trees()");
  const int num_trees = read.count("num_trees", 0);
  read.also({"bootstrap_indices", "other_indices"});
  read.finish();
  if (!read.given("num_trees")) {
    refuse("'num_trees' is needed: how many trees to add.");
  }
  std::vector<int> completed = completed_trees(core);
  if (core.forest->pruned_by_hand()) {
    refuse("The trees were pruned by a function of your own, and the new ones would not be. Add trees first, and prune then.");
  }
  if (num_trees > std::numeric_limits<int>::max() - static_cast<int>(completed.size())) {
    refuse("'num_trees' is too large.");
  }
  const std::size_t total = completed.size() + static_cast<std::size_t>(num_trees);
  // of a model that was halted, the last ones can have higher numbers
  completed.erase(std::remove_if(completed.begin(), completed.end(), [total](int t) { return static_cast<std::size_t>(t) >= total; }), completed.end());
  std::shared_ptr<Core> next = file_core_like(core);
  if (total > next->tree_seeds.size()) {
    const std::vector<std::int64_t> all = tree_seeds(core.seed, static_cast<int>(total));
    next->tree_seeds.insert(next->tree_seeds.end(), all.begin() + static_cast<std::ptrdiff_t>(next->tree_seeds.size()), all.end());
  }
  next->tree_seeds.resize(total);
  // the indices of all trees, from those of the model and the new ones
  const auto all_indices = [&](std::vector<std::vector<int>> old, const std::string& name) {
    const Value* given = read.find(name);
    if (given == nullptr) {
      if (old.size() < total) {
        refuse("You gave '", name, "' for the trees of this model, so those for the new trees are needed too.");
      }
      old.resize(total);
      return old;
    }
    if (given->is_list() && given->size() < static_cast<std::size_t>(num_trees)) {
      refuse("'", name, "' must have an element for each of the ", num_trees, " new trees.");
    }
    const std::vector<std::vector<int>> more = for_trees(read.lists_of_rows(name, num_trees, core.forest->n()), static_cast<std::size_t>(num_trees));
    old.resize(total - static_cast<std::size_t>(num_trees));
    old.insert(old.end(), more.begin(), more.end());
    return old;
  };
  if (!core.forest->draws_samples()) {
    next->bootstrap_indices = all_indices(core.bootstrap_indices, "bootstrap_indices");
  } else if (read.given("bootstrap_indices")) {
    refuse("The samples of this model are drawn, not given, so 'bootstrap_indices' cannot be given for new trees.");
  }
  if (!core.other_indices.empty()) {
    next->other_indices = all_indices(core.other_indices, "other_indices");
  } else if (read.given("other_indices")) {
    refuse("This model has no 'other_indices', so new trees cannot have them.");
  }
  return file_assemble(*this, next, {FileSource{&core, completed, completed}}, caller);
}

Model Model::merge(const std::vector<Model>& models, const Caller& caller) {
  if (models.size() < 2 || !std::all_of(models.begin(), models.end(), [](const Model& model) { return static_cast<bool>(model); })) {
    refuse("Give two or more YARF models.");
  }
  const Core& first = models[0].core();
  if (first.has_script("prepare_tree")) {
    refuse("Models with a 'prepare_tree_script' cannot be merged, as their trees depend on each other.");
  }
  for (std::size_t k = 1; k < models.size(); k++) {
    const std::vector<std::string> differs = file_differences(models[0], models[k]);
    if (!differs.empty()) {
      refuse("Model ", k + 1, " cannot be merged with the first one, as it has another value of: ", joined(differs), ".");
    }
  }
  std::shared_ptr<Core> merged = file_core_like(first);
  merged->tree_seeds.clear();
  merged->bootstrap_indices.clear();
  merged->other_indices.clear();
  const bool given = !first.forest->draws_samples();
  std::vector<FileSource> sources;
  for (const Model& model : models) {
    const Core& core = model.core();
    FileSource source{&core, completed_trees(core), {}};
    for (int t : source.which) {
      const std::size_t place = static_cast<std::size_t>(t);
      source.to.push_back(static_cast<int>(merged->tree_seeds.size()));
      merged->tree_seeds.push_back(core.tree_seeds.at(place));
      if (given) {
        merged->bootstrap_indices.push_back(core.bootstrap_indices.at(place));
      }
      if (!core.other_indices.empty()) {
        merged->other_indices.push_back(core.other_indices.at(place));
      }
    }
    sources.push_back(std::move(source));
  }
  // two trees with the same seed are the same tree, unless their samples were given and differ
  std::map<std::int64_t, std::size_t> first_with;
  for (std::size_t t = 0; t < merged->tree_seeds.size(); t++) {
    const auto found = first_with.insert(std::make_pair(merged->tree_seeds[t], t));
    if (!found.second && (!given || merged->bootstrap_indices[t] == merged->bootstrap_indices[found.first->second])) {
      refuse("These models have trees in common, which would count twice, as they were built with the same seed.");
    }
  }
  merged->used.set("seed", Value());
  return file_assemble(models[0], merged, sources, caller);
}

// --- a copy that is fitted again ---

Model Model::duplicate(const Arguments& changes, const Caller& caller) const {
  const Core& core = this->core();
  const Reader read(changes, "yarf_duplicate()");
  const Value *X = read.find("X"), *y = read.find("y");
  read.finish();
  const TrainingData& data = core.forest->data();
  const Settings& settings = core.forest->settings();
  Arguments all;  // counts from 0, whatever the language does: no number of a row or column in it comes from the user
  all.set("X", X != nullptr ? *X : table_of(columns_with_values(core)));
  Value responses = y != nullptr ? *y : Value::numbers_of(std::vector<double>(data.y.data(), data.y.data() + data.y.size()));
  if (!core.is_a_regression() && !responses.is_factor()) {
    if (!responses.is_numeric()) {
      refuse("'y' must be a factor, or the numbers of the classes.");
    }
    const double first = y != nullptr ? changes.first_index : 1;  // the model holds the numbers of the classes, from 1
    std::vector<double> codes = responses.numbers();
    for (double& code : codes) {
      code -= first;
      if (!(code >= 0 && code < core.num_classes() && code == std::floor(code))) {
        code = MISSING;
      }
    }
    responses = Value::factor(codes, core.y_levels);
  }
  all.set("y", responses);
  if (!core.other_columns.empty()) {
    all.set("Xother", table_of(core.other_columns));
  }
  double num_trees = core.used.at("num_trees").as_number();
  if (core.used.has("max_seconds")) {
    core.forest->wait(poll_of(caller));
    num_trees = core.forest->out_of_time() ? core.forest->progress() : num_trees;
  }
  // with the same seed the same samples are drawn again
  const std::size_t rows = X == nullptr ? static_cast<std::size_t>(data.n) : X->is_list() ? static_cast<std::size_t>(num_rows(*X)) : 0;
  const bool drawn = core.forest->draws_samples(), draw = drawn && core.used.has("seed") && rows == static_cast<std::size_t>(data.n) && settings.row_numbers.empty();
  for (const char* name : {"allow_missingness_in_y", "clusters", "honest", "mtry", "nodesize", "max_leaves", "max_depth", "min_leaf_size", "factors", "split_rule", "num_random_splits", "monotone",
                           "interaction_constraints", "feature_penalty", "weights", "class_weights", "feature_weights", "always_try", "redraw_constant", "draws_by_node", "stream_max_memory_cache", "output_names", "trees_per_round", "use_missing_data",
                           "replace_missing_data_with_x_j_bar", "no_missing_data_split_rule", "fit_until_convergence", "tolerance", "seed"}) {
    all.set(name, core.used.at(name));
  }
  all.set("oob_gap", settings.oob_gap);
  all.set("num_trees", Value::whole(num_trees));  // the copy has as many trees as the model, however long they take
  if (draw) {
    const bool sizes = core.used.has("sample_sizes");
    if (!sizes && !core.used.has("sample_fraction")) {
      all.set("n_max_per_tree", settings.sample_size);
    }
    all.set("replace", settings.replace);
    if (!sizes) {
      all.set("sample_fraction", core.used.at("sample_fraction"));
    }
    all.set("strata", core.used.at("strata"));
    all.set("sample_sizes", core.used.at("sample_sizes"));
    all.set("poisson_bootstrap", settings.poisson_bootstrap);
    all.set("blocks", core.used.at("blocks"));
    all.set("circular_blocks", settings.circular_blocks);
  } else {
    Value samples = Value::list();
    for (const std::vector<int>& sample : file_all_samples(core)) {
      samples.append(Value::array(Value::Kind::INDEX, sample));
    }
    all.set("bootstrap_indices", samples);
    all.set("replace", !settings.honest);
  }
  if (!core.other_indices.empty()) {
    Value others = Value::list();
    for (const std::vector<int>& other : core.other_indices) {
      others.append(Value::array(Value::Kind::INDEX, other));
    }
    all.set("other_indices", others);
  }
  const std::vector<std::string>& known = fit_arguments();
  for (const auto& script : core.scripts) {
    const std::string argument = custom_function_spec(script.first).argument;
    if (std::find(known.begin(), known.end(), argument) != known.end()) {
      all.set(argument, script.second);
    }
  }
  if (!core.shared_scripts.empty()) {
    all.set("shared_scripts", core.shared_scripts);
  }
  all.set("verbose", false);
  Model copy = Model::fit(all, caller);
  Core& of_copy = copy.core();
  of_copy.forest->wait(poll_of(caller));  // a model that is fitted until convergence does not wait
  if (settings.trim_alpha > 0 || settings.shrink_lambda > 0) {
    of_copy.forest->change_all_leaves(settings.trim_alpha, settings.shrink_lambda, caller.num_threads);
    of_copy.pruning = core.pruning;
    of_copy.shrinkage = core.shrinkage;
  }
  if (draw) {  // how the size of the samples was chosen, on which it depends for other observations: see update()
    for (const char* name : {"n_max_per_tree", "balanced_sample_sizes", "sample_fraction"}) {
      of_copy.used.set(name, core.used.at(name));
    }
  }
  if (core.used.has("part_of")) {
    of_copy.used.set("part_of", core.used.at("part_of"));
  }
  const Corrections& ours = ModelAccess::corrections(*this);
  Corrections corrections;
  if (!ours.calibration_method.empty()) {
    corrections = fit_corrections(of_copy, ours.calibration_method, corrections, caller);
  }
  corrections.threshold = ours.threshold;
  if (ours.threshold.is_text() && !draw && drawn && !settings.stratify_by_class) {
    // the copy got the samples as numbers and does not know that they were drawn whatever the class, so it gets the shares in the data as numbers too
    corrections.threshold = Value::numbers_of(shares_of(of_copy, corrections, true)).set_names(of_copy.y_levels);
  }
  corrections.waited = true;
  of_copy.used.set("calculate_oob_error", Value::flag(true));
  return ModelAccess::make(ModelAccess::share(copy), corrections);
}

}  // namespace api
}  // namespace yarf
