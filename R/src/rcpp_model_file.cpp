// The interface to R of yarf_model_file.h: a model file is a list with the members of yarf::ModelFile. Rows are counted from 1 in R and from 0 in the
// file; r_options are texts with names.
#include "yarf_forest.h"

#include "rcpp_convert.h"
#include "yarf_model_file.h"

// [[Rcpp::export(rng = false)]]
Rcpp::RawVector cpp_write_model(Rcpp::List model) {
  yarf::ModelFile file;
  file.X = yarf_r::columns_from(model["X"]);
  file.Xother = yarf_r::columns_from(model["Xother"]);
  file.y = Rcpp::as<std::vector<double>>(model["y"]);
  file.y_levels = Rcpp::as<std::vector<std::string>>(model["y_levels"]);
  file.settings.mtry = Rcpp::as<int>(model["mtry"]);
  file.settings.nodesize = Rcpp::as<int>(model["nodesize"]);
  file.settings.stop_at_convergence = Rcpp::as<bool>(model["stop_at_convergence"]);
  file.settings.tolerance = Rcpp::as<double>(model["tolerance"]);
  file.settings.missing_by_quantile = Rcpp::as<bool>(model["missing_by_quantile"]);
  file.settings.max_leaves = Rcpp::as<int>(model["max_leaves"]);
  file.settings.trees_per_round = Rcpp::as<int>(model["trees_per_round"]);
  file.settings.max_seconds = Rcpp::as<double>(model["max_seconds"]);
  file.settings.trim_alpha = Rcpp::as<double>(model["trim_alpha"]);
  file.settings.shrink_lambda = Rcpp::as<double>(model["shrink_lambda"]);
  file.settings.sample_size = Rcpp::as<int>(model["sample_size"]);
  file.settings.replace = Rcpp::as<bool>(model["replace"]);
  file.settings.stratify_by_class = Rcpp::as<bool>(model["stratify_by_class"]);
  file.settings.stratum_sizes = Rcpp::as<std::vector<int>>(model["stratum_sizes"]);
  file.strata = yarf_r::columns_from(model["strata"]);
  file.clusters = yarf_r::columns_from(model["clusters"]);
  file.settings.max_depth = Rcpp::as<int>(model["max_depth"]);
  yarf_r::set_splitting(file.settings, model["splitting"]);
  yarf_r::set_blocks(file.settings, model["blocks"]);
  file.calibration = yarf_r::calibration_from(model["calibration"]);
  file.settings.min_leaf_size = Rcpp::as<int>(model["min_leaf_size"]);
  file.settings.feature_weights = Rcpp::as<std::vector<double>>(model["feature_weights"]);
  file.settings.always_try = Rcpp::as<std::vector<int>>(model["always_try"]);  // from 0
  file.class_weights = Rcpp::as<std::vector<double>>(model["class_weights"]);
  file.weights = Rcpp::as<std::vector<double>>(model["weights"]);
  file.seed = static_cast<std::int64_t>(Rcpp::as<double>(model["seed"]));
  const std::vector<double> seeds = Rcpp::as<std::vector<double>>(model["tree_seeds"]);
  file.tree_seeds.assign(seeds.begin(), seeds.end());
  file.bootstrap_indices = yarf_r::rows_from(model["bootstrap_indices"]);
  file.other_indices = yarf_r::rows_from(model["other_indices"]);
  const std::vector<std::string> hooks = Rcpp::as<std::vector<std::string>>(model["hooks"]);
  const std::vector<std::string> codes = Rcpp::as<std::vector<std::string>>(model["codes"]);
  for (std::size_t i = 0; i < hooks.size(); i++) {
    file.scripts.push_back(yarf::CustomScript{hooks[i], codes.at(i)});
  }
  file.shared_scripts = Rcpp::as<std::string>(model["shared_scripts"]);
  file.output_names = Rcpp::as<std::vector<std::string>>(model["output_names"]);
  const Rcpp::CharacterVector options = model["r_options"];
  const std::vector<std::string> names = Rcpp::as<std::vector<std::string>>(options.names());
  for (std::size_t i = 0; i < names.size(); i++) {
    file.r_options[names[i]] = Rcpp::as<std::string>(options[i]);
  }
  const Rcpp::RawVector trees = model["trees"];
  file.trees.assign(trees.begin(), trees.end());
  const std::vector<unsigned char> bytes = yarf::write_model(file);
  return Rcpp::RawVector(bytes.begin(), bytes.end());
}

// Does not run the custom functions in the file
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_read_model(Rcpp::RawVector bytes) {
  const yarf::ModelFile file = yarf::read_model(bytes.begin(), static_cast<std::size_t>(bytes.size()));
  std::vector<std::string> hooks, codes, option_names, options;
  for (const yarf::CustomScript& script : file.scripts) {
    hooks.push_back(script.hook);
    codes.push_back(script.code);
  }
  for (const auto& option : file.r_options) {
    option_names.push_back(option.first);
    options.push_back(option.second);
  }
  Rcpp::CharacterVector r_options = yarf_r::utf8(options);
  r_options.names() = yarf_r::utf8(option_names);
  Rcpp::List result;
  result["X"] = yarf_r::list_of(file.X);
  result["Xother"] = yarf_r::list_of(file.Xother);
  result["y"] = file.y;
  result["y_levels"] = yarf_r::utf8(file.y_levels);
  result["mtry"] = file.settings.mtry;
  result["nodesize"] = file.settings.nodesize;
  result["stop_at_convergence"] = file.settings.stop_at_convergence;
  result["tolerance"] = file.settings.tolerance;
  result["missing_by_quantile"] = file.settings.missing_by_quantile;
  result["max_leaves"] = file.settings.max_leaves;
  result["trees_per_round"] = file.settings.trees_per_round;
  result["max_seconds"] = file.settings.max_seconds;
  result["trim_alpha"] = file.settings.trim_alpha;
  result["shrink_lambda"] = file.settings.shrink_lambda;
  result["sample_size"] = file.settings.sample_size;
  result["replace"] = file.settings.replace;
  result["stratify_by_class"] = file.settings.stratify_by_class;
  result["stratum_sizes"] = file.settings.stratum_sizes;
  result["strata"] = yarf_r::list_of(file.strata);
  result["clusters"] = yarf_r::list_of(file.clusters);
  result["max_depth"] = file.settings.max_depth;
  result["splitting"] = yarf_r::splitting_of(file.settings);
  result["blocks"] = Rcpp::List::create(Rcpp::_["length"] = file.settings.block_length, Rcpp::_["circular"] = file.settings.circular_blocks, Rcpp::_["gap"] = file.settings.oob_gap);
  result["calibration"] = yarf_r::list_of(file.calibration);
  result["min_leaf_size"] = file.settings.min_leaf_size;
  result["feature_weights"] = file.settings.feature_weights;
  result["always_try"] = file.settings.always_try;
  result["class_weights"] = file.class_weights;
  result["weights"] = file.weights;
  result["seed"] = static_cast<double>(file.seed);
  result["tree_seeds"] = Rcpp::NumericVector(file.tree_seeds.begin(), file.tree_seeds.end());
  result["bootstrap_indices"] = yarf_r::list_of(file.bootstrap_indices);
  result["other_indices"] = yarf_r::list_of(file.other_indices);
  result["hooks"] = yarf_r::utf8(hooks);
  result["codes"] = yarf_r::utf8(codes);
  result["shared_scripts"] = yarf_r::utf8({file.shared_scripts});
  result["output_names"] = yarf_r::utf8(file.output_names);
  result["r_options"] = r_options;
  result["trees"] = Rcpp::RawVector(file.trees.begin(), file.trees.end());
  return result;
}
