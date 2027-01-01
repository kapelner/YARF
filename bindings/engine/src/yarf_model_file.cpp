// The model file: see yarf_model_file.h. write_model() and read_model() must have the parts in the same order.
#include "yarf_forest.h"

#include "yarf_bytes.h"
#include "yarf_model_file.h"

namespace yarf {

namespace {

// The last character is the version of the format. Version 2, which had no settings for the samples, no limits of depth and leaf size and no weights of classes and features, can still be read.
const std::string MODEL_MAGIC = "YARFMOD3", MODEL_MAGIC_2 = "YARFMOD2";

void put_columns(Writer& out, const std::vector<DataColumn>& columns) {
  out.put<std::uint32_t>(static_cast<std::uint32_t>(columns.size()));
  for (const DataColumn& column : columns) {
    out.put_text(column.name);
    out.put<std::uint8_t>(!column.is_factor ? 0 : column.grouped ? 2 : 1);
    out.put<std::uint32_t>(static_cast<std::uint32_t>(column.levels.size()));
    for (const std::string& level : column.levels) {
      out.put_text(level);
    }
    out.put_all(column.values);
  }
}

std::vector<std::string> get_texts(Reader& in) {
  std::vector<std::string> texts;
  for (std::uint32_t k = in.get<std::uint32_t>(); k > 0; k--) {
    texts.push_back(in.get_text());
  }
  return texts;
}

// n: the number of values that each must have
std::vector<DataColumn> get_columns(Reader& in, std::size_t n) {
  std::vector<DataColumn> columns;
  for (std::uint32_t j = in.get<std::uint32_t>(); j > 0; j--) {
    DataColumn column;
    column.name = in.get_text();
    const std::uint8_t kind = in.get<std::uint8_t>();
    column.is_factor = kind != 0;
    column.grouped = kind == 2;
    column.levels = get_texts(in);
    column.values = in.get_all<double>();
    if (column.values.size() != n) {
      in.damaged("a column has not one value for each response");
    }
    if (column.is_factor || !column.levels.empty()) {
      for (double value : column.values) {
        if (!is_missing(value) && !(value >= 1 && value <= static_cast<double>(column.levels.size()) && value == std::floor(value))) {
          in.damaged("a column has a value that is none of its levels");
        }
      }
    }
    columns.push_back(std::move(column));
  }
  return columns;
}

void put_indices(Writer& out, const std::vector<std::vector<int>>& lists) {
  out.put<std::uint32_t>(static_cast<std::uint32_t>(lists.size()));
  for (const std::vector<int>& list : lists) {
    out.put_all(list);
  }
}

// rows of the training data, of which there are n
std::vector<std::vector<int>> get_indices(Reader& in, std::size_t n) {
  std::vector<std::vector<int>> lists;
  for (std::uint32_t t = in.get<std::uint32_t>(); t > 0; t--) {
    lists.push_back(in.get_all<int>());
    for (int row : lists.back()) {
      if (row < 0 || static_cast<std::size_t>(row) >= n) {
        in.damaged("a tree has an observation that the training data do not have");
      }
    }
  }
  return lists;
}

}  // namespace

std::uint64_t fnv1a(const unsigned char* bytes, std::size_t size) {
  std::uint64_t hash = 0xCBF29CE484222325ULL;
  for (std::size_t i = 0; i < size; i++) {
    hash = (hash ^ bytes[i]) * 0x100000001B3ULL;
  }
  return hash;
}

std::vector<unsigned char> write_model(const ModelFile& model) {
  Writer out;
  out.bytes.assign(MODEL_MAGIC.begin(), MODEL_MAGIC.end());
  out.put_all(model.y);
  out.put<std::uint32_t>(static_cast<std::uint32_t>(model.y_levels.size()));
  for (const std::string& level : model.y_levels) {
    out.put_text(level);
  }
  put_columns(out, model.X);
  put_columns(out, model.Xother);
  out.put<std::int32_t>(model.settings.mtry);
  out.put<std::int32_t>(model.settings.nodesize);
  out.put<std::uint8_t>(model.settings.stop_at_convergence ? 1 : 0);
  out.put<double>(model.settings.tolerance);
  out.put<std::uint8_t>(model.settings.missing_by_quantile ? 1 : 0);
  out.put<std::int32_t>(model.settings.max_leaves);
  out.put<std::int32_t>(model.settings.trees_per_round);
  out.put<std::int32_t>(model.settings.sample_size);
  out.put<std::uint8_t>(model.settings.replace ? 1 : 0);
  out.put<std::uint8_t>(model.settings.stratify_by_class ? 1 : 0);
  out.put_all(model.settings.stratum_sizes);
  put_columns(out, model.strata);
  put_columns(out, model.clusters);
  out.put<double>(model.settings.max_seconds);
  out.put<double>(model.settings.trim_alpha);
  out.put<double>(model.settings.shrink_lambda);
  out.put<std::int32_t>(model.settings.max_depth);
  out.put<std::int32_t>(model.settings.min_leaf_size);
  out.put_all(model.settings.feature_weights);
  out.put_all(model.settings.always_try);
  out.put_all(model.class_weights);
  out.put<std::int32_t>(static_cast<std::int32_t>(model.settings.split_rule));
  out.put<std::int32_t>(model.settings.num_random_splits);
  out.put_all(model.settings.monotone);
  put_indices(out, model.settings.interaction_groups);
  out.put_all(model.settings.feature_penalties);
  out.put<std::int32_t>(static_cast<std::int32_t>(model.calibration.method));
  out.put<std::uint32_t>(static_cast<std::uint32_t>(model.calibration.curves.size()));
  for (const CalibrationCurve& curve : model.calibration.curves) {
    out.put_all(curve.numbers);
  }
  out.put_all(model.weights);
  out.put<std::int64_t>(model.seed);
  out.put_all(model.tree_seeds);
  put_indices(out, model.bootstrap_indices);
  put_indices(out, model.other_indices);
  out.put<std::uint32_t>(static_cast<std::uint32_t>(model.scripts.size()));
  for (const CustomScript& script : model.scripts) {
    out.put_text(script.hook);
    out.put_text(script.code);
  }
  out.put_text(model.shared_scripts);
  out.put<std::uint32_t>(static_cast<std::uint32_t>(model.output_names.size()));
  for (const std::string& name : model.output_names) {
    out.put_text(name);
  }
  out.put<std::uint32_t>(static_cast<std::uint32_t>(model.r_options.size()));
  for (const auto& option : model.r_options) {
    out.put_text(option.first);
    out.put_text(option.second);
  }
  out.put<std::uint64_t>(model.trees.size());
  out.bytes.insert(out.bytes.end(), model.trees.begin(), model.trees.end());
  if (model.settings.honest) {  // all other files are as they were before there were honest trees, and versions of YARF that do not know them refuse this one
    out.put<std::uint8_t>(1);
  }
  if (model.settings.block_length > 0 || model.settings.oob_gap > 0) {  // the same for these
    out.put<std::uint8_t>(2);
    out.put<std::int32_t>(model.settings.block_length);
    out.put<std::uint8_t>(model.settings.circular_blocks ? 1 : 0);
    out.put<std::int32_t>(model.settings.oob_gap);
  }
  out.put<std::uint64_t>(fnv1a(out.bytes.data(), out.bytes.size()));
  return std::move(out.bytes);
}

ModelFile read_model(const unsigned char* bytes, std::size_t size) {
  const auto begins_with = [&](const std::string& magic) { return size >= magic.size() && std::equal(magic.begin(), magic.end(), bytes); };
  const bool is_version_2 = begins_with(MODEL_MAGIC_2);
  if (!is_version_2 && !begins_with(MODEL_MAGIC)) {
    throw std::runtime_error("this is not a YARF model file, or one of a newer version of YARF");
  }
  const std::size_t checksum_size = sizeof(std::uint64_t);
  if (size < MODEL_MAGIC.size() + checksum_size) {
    throw std::runtime_error("the model file is damaged: it ends too early");
  }
  const std::size_t content = size - checksum_size;
  if (Reader(bytes + content, checksum_size, "model file").get<std::uint64_t>() != fnv1a(bytes, content)) {
    throw std::runtime_error("the model file is damaged: its checksum is wrong");
  }
  Reader in(bytes + MODEL_MAGIC.size(), content - MODEL_MAGIC.size(), "model file");
  ModelFile model;
  model.y = in.get_all<double>();
  const std::size_t n = model.y.size();
  model.y_levels = get_texts(in);
  if (!model.y_levels.empty()) {
    for (double value : model.y) {
      if (!is_missing(value) && !(value >= 1 && value <= static_cast<double>(model.y_levels.size()) && value == std::floor(value))) {
        in.damaged("a response is none of the classes");
      }
    }
  }
  model.X = get_columns(in, n);
  model.Xother = get_columns(in, n);
  if (n == 0 || model.X.empty()) {
    in.damaged("it has no training data");
  }
  model.settings.mtry = in.get<std::int32_t>();
  model.settings.nodesize = in.get<std::int32_t>();
  model.settings.stop_at_convergence = in.get<std::uint8_t>() != 0;
  model.settings.tolerance = in.get<double>();
  model.settings.missing_by_quantile = in.get<std::uint8_t>() != 0;
  model.settings.max_leaves = in.get<std::int32_t>();
  model.settings.trees_per_round = in.get<std::int32_t>();
  if (model.settings.mtry < 0 || model.settings.nodesize < 1) {
    in.damaged("mtry is negative or nodesize is not positive");
  }
  if (model.settings.max_leaves < 0 || model.settings.trees_per_round < 1) {
    in.damaged("the limit on the leaves is negative or a round has no trees");
  }
  if (!is_version_2) {
    model.settings.sample_size = in.get<std::int32_t>();
    model.settings.replace = in.get<std::uint8_t>() != 0;
    model.settings.stratify_by_class = in.get<std::uint8_t>() != 0;
    model.settings.stratum_sizes = in.get_all<std::int32_t>();
    model.strata = get_columns(in, n);
    model.clusters = get_columns(in, n);
    model.settings.max_seconds = in.get<double>();
    model.settings.trim_alpha = in.get<double>();
    model.settings.shrink_lambda = in.get<double>();
    for (const std::vector<DataColumn>* groups : {&model.strata, &model.clusters}) {
      if (groups->size() > 1 || (groups->size() == 1 && (!(*groups)[0].is_factor || std::any_of((*groups)[0].values.begin(), (*groups)[0].values.end(), is_missing)))) {
        in.damaged("the strata or clusters are not a factor without missing values");
      }
    }
    if (!(model.settings.max_seconds >= 0 && model.settings.trim_alpha >= 0 && model.settings.shrink_lambda >= 0)) {
      in.damaged("the time limit, alpha or lambda is negative");
    }
    if (model.settings.sample_size < 0 || std::any_of(model.settings.stratum_sizes.begin(), model.settings.stratum_sizes.end(), [](int size) { return size < 0; })) {
      in.damaged("the size of the samples is negative");
    }
    model.settings.max_depth = in.get<std::int32_t>();
    model.settings.min_leaf_size = in.get<std::int32_t>();
    model.settings.feature_weights = in.get_all<double>();
    model.settings.always_try = in.get_all<int>();
    model.class_weights = in.get_all<double>();
    const std::int32_t split_rule = in.get<std::int32_t>();
    model.settings.num_random_splits = in.get<std::int32_t>();
    if (split_rule < 0 || split_rule > static_cast<std::int32_t>(LAST_SPLIT_RULE) || model.settings.num_random_splits < 1) {
      in.damaged("there is no such split rule, or the number of random splits is not positive");
    }
    model.settings.split_rule = static_cast<SplitRule>(split_rule);
    model.settings.monotone = in.get_all<std::int32_t>();
    model.settings.interaction_groups = get_indices(in, static_cast<std::size_t>(std::numeric_limits<int>::max()));
    model.settings.feature_penalties = in.get_all<double>();
    if (model.settings.max_depth < 0 || model.settings.min_leaf_size < 1) {
      in.damaged("the limit of the depth is negative or that of the leaf size is not positive");
    }
    if (!model.class_weights.empty() && model.class_weights.size() != model.y_levels.size()) {
      in.damaged("there is not one weight for each class");
    }
    const std::int32_t method = in.get<std::int32_t>();
    if (method < 0 || method > static_cast<std::int32_t>(CalibrationMethod::LINE)) {
      in.damaged("there is no such correction of the predictions or probabilities");
    }
    model.calibration.method = static_cast<CalibrationMethod>(method);
    for (std::uint32_t k = in.get<std::uint32_t>(); k > 0; k--) {
      model.calibration.curves.push_back(CalibrationCurve{in.get_all<double>()});
    }
    try {
      check_calibration(model.calibration, static_cast<int>(model.y_levels.size()));
    } catch (const std::invalid_argument& e) {
      in.damaged(e.what());
    }
    // the weights themselves are checked when the forest is made
  }
  model.weights = in.get_all<double>();
  if (!model.weights.empty()) {
    try {
      check_weights(model.weights, static_cast<int>(n), "the weights");
    } catch (const std::invalid_argument& e) {
      in.damaged(e.what());
    }
  }
  model.seed = in.get<std::int64_t>();
  model.tree_seeds = in.get_all<std::int64_t>();
  model.bootstrap_indices = get_indices(in, n);
  model.other_indices = get_indices(in, n);
  if (model.tree_seeds.empty() || model.bootstrap_indices.size() != model.tree_seeds.size() ||
      (!model.other_indices.empty() && model.other_indices.size() != model.tree_seeds.size())) {
    in.damaged("there are not as many samples as trees");
  }
  for (std::uint32_t k = in.get<std::uint32_t>(); k > 0; k--) {
    CustomScript script;
    script.hook = in.get_text();
    script.code = in.get_text();
    model.scripts.push_back(std::move(script));
  }
  if (model.settings.mtry == 0 && std::none_of(model.scripts.begin(), model.scripts.end(),
                                               [](const CustomScript& script) { return script.hook == "split_candidates"; })) {
    in.damaged("mtry is 0, but there are no custom splits");
  }
  model.shared_scripts = in.get_text();
  model.output_names = get_texts(in);
  for (std::uint32_t k = in.get<std::uint32_t>(); k > 0; k--) {
    const std::string name = in.get_text();
    model.r_options[name] = in.get_text();
  }
  model.trees = in.get_bytes(in.get<std::uint64_t>());
  // parts that begin with their numbers, in ascending order, each at most once
  for (int before = 0; in.left() > 0;) {
    const int part = in.get<std::uint8_t>();
    if (part <= before || part > 2) {
      in.damaged("what is after the trees is not known");
    }
    before = part;
    if (part == 1) {
      model.settings.honest = true;
      continue;
    }
    model.settings.block_length = in.get<std::int32_t>();
    model.settings.circular_blocks = in.get<std::uint8_t>() != 0;
    model.settings.oob_gap = in.get<std::int32_t>();
    if (model.settings.block_length < 0 || model.settings.oob_gap < 0 || static_cast<std::size_t>(model.settings.block_length) > n || static_cast<std::size_t>(model.settings.oob_gap) > n) {
      in.damaged("the blocks or the gap do not fit the data");
    }
  }
  return model;
}

}  // namespace yarf
