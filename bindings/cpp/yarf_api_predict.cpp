// Predictions, and their corrections by calibrate() and threshold()
#include "yarf_forest.h"

#include "yarf_api_internal.hpp"
#include "yarf_conformal.h"
#include "yarf_extremes.h"
#include "yarf_importance.h"
#include "yarf_line.h"
#include "yarf_oob.h"
#include "yarf_local_errors.h"
#include "yarf_oob_intervals.h"
#include "yarf_shap.h"
#include "yarf_standard_errors.h"

#include <cmath>

namespace yarf {
namespace api {

// what standard errors need to be told of. negative_is_0: what is shown for variances that are estimated to be negative
void warn_of_standard_errors(const Core& core, const StandardErrors& errors, int num_rows, bool negative_is_0, const Caller& caller) {
  const char* const units = core.units();
  if (errors.num_negative > 0) {
    warn(caller, concat("The variances of ", errors.num_negative, " of ", num_rows, " rows are estimated to be negative, so their standard errors are ", negative_is_0 ? "0" : "NA", ". There is too much noise with ",
                        errors.num_trees, " trees for ", errors.num_units, " ", units, ": more trees are needed, see YARF_add_trees()."));
  } else if (errors.num_trees < errors.num_units) {
    warn(caller, concat("There are ", errors.num_trees, " trees for ", errors.num_units, " ", units, ". The standard errors need at least about as many trees as ", units,
                        ", or they are mostly noise: see YARF_add_trees()."));
  }
  if (errors.num_incomplete > 0) {
    warn(caller, concat("There are no standard errors for ", errors.num_incomplete, " of ", num_rows, " rows, as not all trees predict them: some have no known response in the leaf."));
  }
  if (errors.calibration == CalibrationResult::TOO_FEW_ROWS) {
    warn(caller, "The standard errors are not calibrated, as that needs more than 20 rows for which the trees do not all predict the same.");
  } else if (errors.calibration == CalibrationResult::FAILED) {
    warn(caller, "The standard errors are not calibrated, as the distribution of the variances could not be estimated.");
  }
}

// --- corrections ---

namespace {

std::string predict_aggregation_of(const Core& core) {
  const auto found = core.scripts.find("aggregation");
  return found == core.scripts.end() ? "" : found->second;
}

}  // namespace

const Calibration& calibration_of(const Core& core, const Corrections& corrections) {
  if (has_line(corrections) && (corrections.num_prunings != core.num_prunings || corrections.aggregation != predict_aggregation_of(core))) {
    refuse("The trees or their aggregation were changed after the predictions were corrected, and the line is that of the forest before. Use the model that the function that changed them returned, or call YARF_calibrate() again.");
  }
  if (corrections.calibration.method != CalibrationMethod::NONE && corrections.num_prunings != core.num_prunings) {
    refuse("The trees were pruned after their probabilities were corrected. Use the model that prune_YARF_model() returned, or call YARF_calibrate() again.");
  }
  return corrections.calibration;
}

const Calibration& line_of(const Core& core, const Corrections& corrections) {
  static const Calibration none;
  return has_line(corrections) ? calibration_of(core, corrections) : none;
}

std::vector<double> shares_of(Core& core, const Corrections& corrections, bool corrected) {
  if (corrections.threshold.is_none()) {
    return {};
  }
  return threshold_shares(*core.forest, core.num_classes(), corrections.threshold.numbers(), corrected);  // no numbers: the prevalence
}

ClassThreshold threshold_of(Core& core, const Corrections& corrections) {
  ClassThreshold threshold;
  if (!corrections.threshold.is_none()) {
    threshold.shares = shares_of(core, corrections, corrections.calibration.method != CalibrationMethod::NONE);
    threshold.calibration = calibration_of(core, corrections).method;
  }
  return threshold;
}

namespace {

// the line through the out-of-bag predictions of a regression
Corrections predict_fit_line(Core& core, Corrections corrections, const Caller& caller) {
  const TrainingData& data = core.forest->data();
  const auto summary = [&](bool line) { return oob_summary(*core.forest, 0, nullptr, false, caller.num_threads, poll_of(caller), ClassThreshold(), line); };
  const OobSummary before = summary(false);
  if (before.num_outputs > 1) {
    refuse("A line needs one prediction for each observation, but this model predicts ", before.num_outputs, " numbers.");
  }
  const Line line = fit_line(before.y_hat, std::vector<double>(data.y.data(), data.y.data() + data.y.size()), data.weights);
  const OobSummary after = summary(true);
  corrections.calibration = Calibration{CalibrationMethod::LINE, {CalibrationCurve{{line.intercept, line.slope}}}};
  corrections.calibration_method = "line";
  corrections.scores = Value::numbers_of({before.rmse, after.rmse, before.mae, after.mae}).set_dim({2, 2}, {{"before", "after"}, {"rmse", "mae"}});
  corrections.num_prunings = core.num_prunings;
  corrections.aggregation = predict_aggregation_of(core);
  return corrections;
}

// what users should know about the line of their model
void predict_warn_of_line(const Core& core, const Corrections& corrections, const Caller& caller) {
  const double intercept = corrections.calibration.curves[0].numbers[0], slope = corrections.calibration.curves[0].numbers[1];
  const std::vector<double>& scores = corrections.scores.numbers();
  if (slope == 0) {
    warn(caller, concat("The responses do not rise with the out-of-bag predictions, so the slope is 0 and all predictions are now ", significant(intercept, 4),
                        ", the mean of the responses. The forest found nothing that helps to predict them."));
  } else if (scores[1] >= scores[0]) {
    warn(caller, concat("The correction did not make the predictions better out of bag: the RMSE went from ", significant(scores[0], 4), " to ", significant(scores[1], 4), "."));
  }
  std::vector<std::string> aims;
  for (const char* hook : {"node_assign", "leaf_predict", "aggregation"}) {
    if (core.has_script(hook)) {
      aims.push_back(std::string("your ") + custom_function_spec(hook).argument);
    }
  }
  if (core.forest->settings().split_rule == SplitRule::ABSOLUTE) {
    aims.push_back("split_rule = \"absolute\", which predicts medians");
  }
  if (!aims.empty()) {
    warn(caller, "The line has the least squared errors, so the corrected predictions aim at the mean of the responses. That is wrong if something else is to be predicted by " + joined(aims, " and ") + ".");
  }
  const TrainingData& data = core.forest->data();
  if (std::none_of(data.y.data(), data.y.data() + data.y.size(), [](double y) { return y < 0; })) {
    const std::vector<double> y_oob = oob_summary(*core.forest, 0, nullptr, false, caller.num_threads, poll_of(caller), ClassThreshold(), true).y_hat;
    const auto below = std::count_if(y_oob.begin(), y_oob.end(), [](double y_hat) { return y_hat < 0; });
    if (below > 0) {
      warn(caller, concat("No response is negative, but ", below, " of the corrected out-of-bag predictions are, as the line goes beyond the responses. If they cannot be negative, take 0 instead of a negative prediction, or do not correct them."));
    }
  }
}

}  // namespace

Corrections fit_corrections(Core& core, const std::string& method, Corrections corrections, const Caller& caller) {
  if (method == "line") {
    return predict_fit_line(core, std::move(corrections), caller);
  }
  const CalibrationMethod number = method == "isotonic" ? CalibrationMethod::ISOTONIC : CalibrationMethod::LOGISTIC;
  const TrainingData& data = core.forest->data();
  const int K = core.num_classes();
  const ProbabilitySummary before = oob_probabilities(*core.forest, K, nullptr, caller.num_threads, poll_of(caller), CalibrationMethod::NONE, core.seed);
  corrections.calibration = fit_calibration(number, before.probabilities, K, std::vector<double>(data.y.data(), data.y.data() + data.y.size()), data.weights);
  const ProbabilitySummary after = oob_probabilities(*core.forest, K, nullptr, caller.num_threads, poll_of(caller), number, core.seed);
  corrections.calibration_method = method;
  corrections.scores = Value::numbers_of({before.log_score, after.log_score, before.brier_score, after.brier_score}).set_dim({2, 2}, {{"before", "after"}, {"log_score", "brier_score"}});
  corrections.num_prunings = core.num_prunings;
  return corrections;
}

void warn_of_votes(const Corrections& corrections, const std::string& what, const Caller& caller) {
  if (!corrections.threshold.is_none()) {
    warn(caller, what + " that of the votes of the trees, without the threshold of YARF_threshold().");
  }
  if (has_line(corrections)) {
    warn(caller, what + " that of the forest, without the line of YARF_calibrate().");
  }
}

namespace {

// the arguments of the custom functions that play no role for probabilities and quantiles
std::vector<std::string> predict_unused_scripts(const Core& core) {
  std::vector<std::string> unused;
  for (const char* hook : {"node_assign", "leaf_predict", "aggregation"}) {
    if (core.has_script(hook)) {
      unused.push_back(custom_function_spec(hook).argument);
    }
  }
  return unused;
}

}  // namespace

void check_probabilities(const Core& core, const Caller& caller) {
  if (core.is_a_regression()) {
    refuse("Only a classification has class probabilities, and this model is a regression.");
  }
  const std::vector<std::string> unused = predict_unused_scripts(core);
  if (!unused.empty()) {
    warn(caller, "The probabilities are the shares of the classes in the leaves. They do not use your " + joined(unused, " and ") + ".");
  }
}

namespace {

// --- new data ---

struct PredictRows {
  std::vector<double> x;  // column-major
  int n = 0;
};

// a column as texts of its levels: numbers can be the names of levels too
DataColumn predict_as_factor(const Value& values, const std::string& name) {
  DataColumn column = column_of(values, name, false, true);
  if (!column.is_factor) {
    std::vector<std::string> texts(column.values.size());
    std::set<std::string> levels;
    for (std::size_t i = 0; i < texts.size(); i++) {
      if (!is_missing(column.values[i])) {
        texts[i] = values.kind() == Value::Kind::FLAG ? (column.values[i] != 0 ? "TRUE" : "FALSE") : significant(column.values[i], 15);
        levels.insert(texts[i]);
      }
    }
    column.levels.assign(levels.begin(), levels.end());
    for (std::size_t i = 0; i < texts.size(); i++) {
      if (!is_missing(column.values[i])) {
        column.values[i] = 1 + static_cast<double>(std::lower_bound(column.levels.begin(), column.levels.end(), texts[i]) - column.levels.begin());
      }
    }
    column.is_factor = true;
  }
  drop_unused_levels(column);
  return column;
}

Value predict_some_rows(const Value& table, const std::vector<int>& rows) {
  Value result = Value::list();
  for (std::size_t j = 0; j < table.size(); j++) {
    const Value& column = table.items()[j];
    Value part;
    if (column.is_text()) {
      std::vector<std::string> texts;
      for (int i : rows) {
        texts.push_back(column.texts()[static_cast<std::size_t>(i)]);
      }
      part = Value::texts_of(std::move(texts));
    } else {
      std::vector<double> numbers;
      for (int i : rows) {
        numbers.push_back(column.numbers()[static_cast<std::size_t>(i)]);
      }
      part = column.is_factor() ? Value::factor(std::move(numbers), column.levels(), column.is_ordered()) : Value::array(column.kind(), numbers);
    }
    result.add(table.names()[j], std::move(part));
  }
  return result;
}

const Value& predict_table(const Value* new_data) {
  if (new_data == nullptr) {
    refuse("'new_data' is needed: a table with the columns of X.");
  }
  if (!new_data->is_list()) {
    refuse("'new_data' must be a table with the columns of X.");
  }
  for (const Value& column : new_data->items()) {
    if (column.is_list() || column.size() != new_data->items()[0].size()) {
      refuse("The columns of 'new_data' must have equally many values.");
    }
  }
  return *new_data;
}

PredictRows predict_match(const Core& core, const Value& table, const Caller& caller) {
  std::vector<DataColumn> columns;
  for (std::size_t j = 0; j < table.size(); j++) {
    const std::string& name = table.names()[j];
    const auto training = std::find_if(core.columns.begin(), core.columns.end(), [&](const DataColumn& column) { return column.name == name; });
    if (training == core.columns.end() || training->levels.empty()) {
      columns.push_back(column_of(table.items()[j], name));
      drop_unused_levels(columns.back());
      continue;
    }
    DataColumn column = predict_as_factor(table.items()[j], name);
    if (!training->is_factor) {  // the numbers of the ordered levels
      for (double& code : column.values) {
        if (!is_missing(code)) {
          const auto found = std::find(training->levels.begin(), training->levels.end(), column.levels[static_cast<std::size_t>(code) - 1]);
          code = found == training->levels.end() ? MISSING : 1 + static_cast<double>(found - training->levels.begin());
        }
      }
      column.levels.clear();
      column.is_factor = false;
    }
    columns.push_back(std::move(column));
  }
  PredictRows rows;
  rows.n = num_rows(table);
  NewData data = match_new_data(columns, rows.n, core.columns, core.features);
  if (!data.ignored.empty()) {
    warn(caller, "The following features were found in records for prediction which were not found in the original training data:\n    " + joined(data.ignored) + "\n  These features will be ignored during prediction.\n");
  }
  rows.x = std::move(data.x);
  return rows;
}

// without rows with missing values, if the model cannot take them
PredictRows predict_complete_rows(const Core& core, const Value& table, const Caller& caller) {
  const int n = num_rows(table);
  if (!core.use_missing_data()) {
    std::vector<int> complete;
    for (int i = 0; i < n; i++) {
      if (std::none_of(table.items().begin(), table.items().end(), [i](const Value& column) { return !column.is_text() && std::isnan(column.numbers()[static_cast<std::size_t>(i)]); })) {
        complete.push_back(i);
      }
    }
    const int num_left_out = n - static_cast<int>(complete.size());
    if (num_left_out > 0) {
      print(caller, concat(num_left_out, " rows omitted due to missing data. Try using the missing data feature when building YARF to be able to predict on all observations.\n"));
      if (complete.empty()) {
        refuse("No rows to predict.\n");
      }
      return predict_match(core, predict_some_rows(table, complete), caller);
    }
  }
  if (n == 0) {
    refuse("No rows to predict.\n");
  }
  return predict_match(core, table, caller);
}

// new data with the columns of X, in their order
PredictRows predict_prepare(const Core& core, const Value* new_data, const Caller& caller) {
  const Value& table = predict_table(new_data);
  const std::vector<std::string> names = core.column_names();
  if (table.names() == names) {
    return predict_complete_rows(core, table, caller);
  }
  warn(caller, "Prediction set column names did not match training set column names.\nAttempting to subset to training set columns.\n");
  Value subset = Value::list();
  for (const std::string& name : names) {
    const Value* column = table.find(name);
    if (column == nullptr) {
      refuse("one or more features in the training data are not found in the prediction set");
    }
    subset.add(name, *column);
  }
  return predict_complete_rows(core, subset, caller);
}

// --- shapes of results ---

Value predict_matrix(std::vector<double> values, int n, const std::vector<std::string>& columns, Value::Kind kind = Value::Kind::NUMBER) {
  const int m = static_cast<int>(columns.size());
  return Value::array(kind, values).set_dim({n, m}, {{}, columns});
}

Value predict_classes(std::vector<double> classes, const std::vector<std::string>& levels) {
  for (double& k : classes) {
    k = k >= 1 && k <= static_cast<double>(levels.size()) && k == std::floor(k) ? k - 1 : MISSING;  // an aggregation may return what is no class
  }
  return Value::factor(std::move(classes), levels);
}

// numbers with their names in the last dimension; one number for each row is a vector
Value predict_outputs(const Core& core, std::vector<double> y_hats, std::vector<int> first_dims, int num_outputs) {
  check_output_names(core);
  Value result = Value::numbers_of(std::move(y_hats));
  if (num_outputs == 1 && first_dims.size() == 1) {
    return result;
  }
  std::vector<std::vector<std::string>> names;
  first_dims.push_back(num_outputs);
  if (!core.output_names.empty() && num_outputs == static_cast<int>(core.output_names.size())) {
    names.resize(first_dims.size());
    names.back() = core.output_names;
  }
  return result.set_dim(first_dims, names);
}

Value predict_native(const Core& core, std::vector<double> y_hats, int n, int num_outputs) {
  if (num_outputs == 1 && !core.is_a_regression()) {
    check_output_names(core);
    return predict_classes(std::move(y_hats), core.y_levels);
  }
  return predict_outputs(core, std::move(y_hats), {n}, num_outputs);
}

// --- checks ---

void predict_check_standard_errors(const Core& core, const Corrections& corrections, const std::string& type, const std::string& method, bool calibrate) {
  if (has_line(corrections) && type == "response") {
    refuse("The predictions were corrected by YARF_calibrate(), and nothing is known about the standard errors of the line. Those before the correction have some: remove it with YARF_calibrate(model, method = \"none\").");
  }
  const char* const only = " standard errors: 'se = TRUE' is for type = \"response\" and \"prob\".";
  if (type == "shap") {
    refuse("SHAP values have no", only);
  }
  if (type == "mdi_plus") {
    refuse("Local MDI+ has no", only);
  }
  if (type == "local_error") {
    refuse("Biases and squared errors have no standard errors: 'se = TRUE' is for type = \"response\" and \"prob\".");
  }
  if (type == "quantiles" || type == "extreme") {
    refuse("Quantiles have no", only);
  }
  if (!core.is_a_regression()) {
    if (type == "response") {
      refuse("A predicted class has no standard error. Take those of the probabilities, with type = \"prob\".");
    }
    if (method == "jack") {
      refuse("se_method = \"jack\" is for regressions. Take \"infjack\" for probabilities.");
    }
    if (corrections.calibration.method != CalibrationMethod::NONE) {
      refuse("The probabilities were corrected by YARF_calibrate(), and nothing is known about their standard errors. Those before the correction have some: remove it with YARF_calibrate(model, method = \"none\").");
    }
  }
  if (method == "jack" && calibrate) {
    refuse("'se_calibrate' is only for se_method = \"infjack\".");
  }
}

void predict_check_quantiles(const Core& core, const Corrections& corrections, const std::vector<double>& quantiles, const Caller& caller) {
  if (quantiles.empty()) {
    refuse("'quantiles' must have at least one number.");
  }
  if (!core.is_a_regression()) {
    refuse("Only a regression has quantiles, and this model is a classification. See type = \"prob\" for the probabilities of its classes.");
  }
  std::vector<std::string> unused;
  for (const std::string& argument : predict_unused_scripts(core)) {
    unused.push_back("your " + argument);
  }
  if (core.forest->settings().shrink_lambda > 0) {
    unused.push_back("the shrinkage of YARF_shrink()");
  }
  if (!core.forest->settings().monotone.empty()) {
    unused.push_back("the bounds of 'monotone' on the predictions");
  }
  if (has_line(corrections)) {
    unused.push_back("the line of YARF_calibrate()");
  }
  if (!unused.empty()) {
    warn(caller, "The quantiles are those of the training responses in the leaves. They do not use " + joined(unused, " and ") + ".");
  }
}

void predict_check_extremes(const std::vector<double>& quantiles, double from) {
  if (from == 0 || from == 1) {
    refuse("'extreme_from' must be above 0 and below 1.");
  }
  if (std::any_of(quantiles.begin(), quantiles.end(), [from](double q) { return q < from || q == 1; })) {
    refuse("With type = \"extreme\", the 'quantiles' must be from 'extreme_from' = ", from, " to below 1. Take type = \"quantiles\" for the others; for very low ones, fit a forest to -y and change the sign of its extreme quantiles.");
  }
}

// --- kinds of predictions ---

// the names of the columns, as those of quantile() in R
std::vector<std::string> predict_quantile_names(const std::vector<double>& quantiles) {
  std::vector<std::string> names;
  for (double q : quantiles) {
    names.push_back(significant(100 * q, 7) + "%");
  }
  return names;
}

// values: a column for each quantile; tail: the generalized Pareto distribution of each row; of_all: that of all excesses together, and how many there are
Value predict_extreme_quantiles(const Core& core, const PredictRows& rows, const std::vector<double>& quantiles, const ExtremeOptions& options, const Caller& caller) {
  ExtremeQuantiles found = extreme_quantiles(*core.forest, rows.x.data(), rows.n, quantiles, options, caller.num_threads, poll_of(caller));
  if (found.num_missing > 0) {
    warn(caller, concat(found.num_missing, " observations have no out-of-bag quantile, mostly as they are in the samples of all trees. They do not count for the tails. More trees help: see YARF_add_trees()."));
  }
  if (found.num_excesses < 30) {
    warn(caller, concat("Only ", found.num_excesses, " responses are above their quantile for ", options.from, ", which is not enough to tell how heavy the tail is. Extreme quantiles need more data, or a lower 'extreme_from'."));
  }
  const auto num_without = std::count(found.num_effective.begin(), found.num_effective.end(), 0);
  if (num_without > 0) {
    warn(caller, concat("There are no extreme quantiles for ", num_without, " of ", rows.n, " rows, as no response above its quantile for ", options.from, " shares a leaf with them. A larger 'nodesize' or more trees help."));
  }
  std::vector<double> tail = std::move(found.threshold);
  for (const ParetoTail& of_row : found.tails) {
    tail.push_back(of_row.scale);
  }
  for (const ParetoTail& of_row : found.tails) {
    tail.push_back(of_row.shape);
  }
  tail.insert(tail.end(), found.num_effective.begin(), found.num_effective.end());
  return Value::list()
      .add("values", predict_matrix(std::move(found.values), rows.n, predict_quantile_names(quantiles)))
      .add("tail", predict_matrix(std::move(tail), rows.n, {"threshold", "scale", "shape", "excesses"}))
      .add("of_all", Value::numbers_of({found.of_all.scale, found.of_all.shape, static_cast<double>(found.num_excesses)}).set_names({"scale", "shape", "excesses"}));
}

std::vector<double> predict_standard_errors(const Core& core, const PredictRows& rows, int num_classes, const std::string& method, bool calibrate, const Caller& caller) {
  StandardErrorOptions options;
  options.method = method == "jack" ? StandardErrorMethod::JACKKNIFE_AFTER_BOOTSTRAP : StandardErrorMethod::INFINITESIMAL_JACKKNIFE;
  options.calibrate = calibrate;
  StandardErrors errors = standard_errors(*core.forest, rows.x.data(), rows.n, num_classes, options, caller.num_threads, poll_of(caller));
  warn_of_standard_errors(core, errors, rows.n, method == "jack", caller);
  return std::move(errors.values);
}

Value predict_oob_intervals(const Core& core, const Calibration& line, const PredictRows& rows, double level, const Caller& caller) {
  OobIntervals found = oob_intervals(*core.forest, rows.x.data(), rows.n, level, caller.num_threads, poll_of(caller), line);
  const OobErrorQuantiles& errors = found.errors;
  if (errors.num_missing > 0) {
    warn(caller, concat(errors.num_missing, " of ", errors.num_missing + errors.num_errors, " observations have no out-of-bag prediction, mostly as they are in the samples of all trees. Their errors are unknown and do not count in the "
                        "intervals. More trees help: see YARF_add_trees()."));
  }
  // with fewer, a new error is above the largest or below the smallest one with a higher probability than (1 - level) / 2
  if ((errors.num_units + 1) * (1 - level) / 2 < 1 - 1e-9) {
    warn(caller, concat("The intervals are too narrow for level = ", level, ": there are out-of-bag errors of only ", errors.num_units, " ", core.units(), ", and ", std::ceil(2 / (1 - level) - 1 - 1e-6), " are needed."));
  }
  return predict_matrix(std::move(found.values), rows.n, {"fit", "lwr", "upr"});
}

// The out-of-bag errors of similar observations, with warnings for observations without an error and for rows without similar ones. fit: the predictions. line: NONE, or that on which the predictions are, also those out of bag
LocalErrors predict_similar_errors(const Core& core, const Calibration& line, const PredictRows& rows, const std::vector<double>& probabilities, std::vector<double>& fit, const Caller& caller) {
  ForestModel& forest = *core.forest;
  const LocalErrors errors = local_errors(forest, rows.x.data(), rows.n, probabilities, caller.num_threads, poll_of(caller), line.method == CalibrationMethod::LINE);
  if (errors.num_missing > 0) {
    warn(caller, concat(errors.num_missing, " of ", errors.num_missing + errors.num_errors, " observations have no out-of-bag prediction, mostly as they are in the samples of all trees. Their errors are unknown and do not count. More trees help: see YARF_add_trees()."));
  }
  const auto num_without = std::count(errors.num_units.begin(), errors.num_units.end(), 0);
  if (num_without > 0) {
    warn(caller, concat("There is no out-of-bag error of a similar observation for ", num_without, " of ", rows.n, " rows, so what is made from them is NA. More trees help: see YARF_add_trees()."));
  }
  fit = forest.predict(rows.x.data(), rows.n, caller.num_threads, poll_of(caller));
  put_on_line(line, fit);
  return errors;
}

Value predict_local_intervals(const Core& core, const Calibration& line, const PredictRows& rows, double level, const Caller& caller) {
  std::vector<double> values;
  const LocalErrors errors = predict_similar_errors(core, line, rows, {(1 - level) / 2, (1 + level) / 2}, values, caller);
  // with fewer, each end needs an error of its own, as for interval = "oob"
  const double needed = std::ceil(2 / (1 - level) - 1 - 1e-6);
  const auto num_few = std::count_if(errors.num_units.begin(), errors.num_units.end(), [needed](int units) { return units > 0 && units < needed; });
  if (num_few > 0) {
    warn(caller, concat("The intervals of ", num_few, " of ", rows.n, " rows are probably too narrow for level = ", level, ": they come from the out-of-bag errors of fewer than ", needed, " ", core.units(),
                        " that are similar. More trees, larger leaves or a lower level help, and interval = \"oob\" uses the errors of all."));
  }
  const std::size_t n = values.size();
  for (std::size_t i = 0; i < 2 * n; i++) {
    values.push_back(values[i % n] + errors.quantiles[i]);
  }
  return predict_matrix(std::move(values), rows.n, {"fit", "lwr", "upr"});
}

Value predict_local_error_sizes(const Core& core, const Calibration& line, const PredictRows& rows, const Caller& caller) {
  std::vector<double> values;
  const LocalErrors errors = predict_similar_errors(core, line, rows, {}, values, caller);
  values.insert(values.end(), errors.bias.begin(), errors.bias.end());
  values.insert(values.end(), errors.mean_square.begin(), errors.mean_square.end());
  return predict_matrix(std::move(values), rows.n, {"fit", "bias", "mse"});
}

Value predict_conformal(const Core& core, const Corrections& corrections, const PredictRows& rows, double level, const Caller& caller) {
  const bool classification = !core.is_a_regression();
  std::vector<double> values;
  int num_units = 0, num_never_out = 0;
  bool too_few = false, says_nothing = false;
  if (classification) {
    check_probabilities(core, caller);
    if (corrections.calibration.method != CalibrationMethod::NONE) {
      warn(caller, "The sets of classes come from the probabilities before their correction by YARF_calibrate(), which knows the responses of all observations.");
    }
    if (!corrections.threshold.is_none()) {
      warn(caller, "The threshold of YARF_threshold() plays no role for the sets of classes, which come from the probabilities.");
    }
    const ConformalSets sets = conformal_sets(*core.forest, rows.x.data(), rows.n, core.num_classes(), level, caller.num_threads, poll_of(caller));
    values.assign(sets.in_set.begin(), sets.in_set.end());
    says_nothing = std::all_of(values.begin(), values.end(), [](double x) { return x != 0; });
    num_units = sets.num_units;
    num_never_out = sets.num_never_out;
    too_few = sets.too_few;
  } else {
    if (has_line(corrections)) {
      refuse("There are no conformal intervals for predictions that were corrected by YARF_calibrate(): the line of each observation was fitted to predictions of trees that know its response, so nothing would be guaranteed. Take interval = \"oob\", or remove the line with YARF_calibrate(model, method = \"none\").");
    }
    const ConformalIntervals intervals = conformal_intervals(*core.forest, rows.x.data(), rows.n, level, caller.num_threads, poll_of(caller));
    values = intervals.lower;
    values.insert(values.end(), intervals.upper.begin(), intervals.upper.end());
    says_nothing = std::all_of(values.begin(), values.end(), [](double x) { return std::isinf(x); });
    num_units = intervals.num_units;
    num_never_out = intervals.num_never_out;
    too_few = intervals.too_few;
  }
  const char* const units = core.units();
  const char* const unlimited = classification ? "all classes are in all sets" : "all limits are infinite";
  if (too_few) {
    warn(caller, concat("There are ", num_units, " ", units, ", which is not enough for the level ", level, ": ", unlimited, "."));
  } else if (num_never_out > 0) {
    warn(caller, concat(num_never_out, " of ", num_units, " ", units, " have no out-of-bag prediction, so they count as if their errors could have any size: ",
                        says_nothing ? unlimited : classification ? "the sets are larger than they need be" : "the intervals are wider than they need be", ". More trees help, see YARF_add_trees()."));
  }
  if (classification) {
    return predict_matrix(std::move(values), rows.n, core.y_levels, Value::Kind::FLAG);
  }
  std::vector<double> all = core.forest->predict(rows.x.data(), rows.n, caller.num_threads, poll_of(caller));
  all.resize(static_cast<std::size_t>(rows.n));
  all.insert(all.end(), values.begin(), values.end());
  return predict_matrix(std::move(all), rows.n, {"fit", "lwr", "upr"});
}

Value predict_contributions(const Core& core, const Calibration& line, const PredictRows& rows, bool shap, const Caller& caller) {
  std::vector<double> values, baseline;
  if (shap) {
    ShapValues found = shap_values(*core.forest, rows.x.data(), rows.n, core.num_classes(), caller.num_threads, poll_of(caller));
    // they are linear in the predictions
    put_on_line(line, found.values, true);
    put_on_line(line, found.baseline);
    values = std::move(found.values);
    baseline = std::move(found.baseline);
  } else {
    LocalImportance found = local_mdi_plus(*core.forest, rows.x.data(), rows.n, core.num_classes(), caller.num_threads, poll_of(caller));
    values = std::move(found.values);
    baseline = std::move(found.baseline);
  }
  const std::vector<std::string> names = core.column_names();
  const int num_players = static_cast<int>(names.size());
  Value all = Value::numbers_of(std::move(values)), from = Value::numbers_of(std::move(baseline));
  if (core.is_a_regression()) {
    all.set_dim({rows.n, num_players}, {{}, names});
  } else {
    all.set_dim({rows.n, num_players, core.num_classes()}, {{}, names, core.y_levels});
    from.set_names(core.y_levels);
  }
  return Value::list().add("values", std::move(all)).add("baseline", std::move(from));
}

}  // namespace

// --- the functions of a model ---

Value Model::new_features(const Value& new_data, const Caller& caller, bool for_predictions) const {
  const Core& core = this->core();
  PredictRows rows = for_predictions ? predict_prepare(core, &new_data, caller) : predict_match(core, predict_table(&new_data), caller);
  return predict_matrix(std::move(rows.x), rows.n, feature_names());
}

Value Model::predict(const Arguments& arguments, const Caller& caller) const {
  const Core& core = this->core();
  const Corrections& corrections = *corrections_;
  const Reader read(arguments, "predict() for a YARF model");
  const Value* new_data = read.find("new_data");
  const std::string type = read.choice("type", "response", {"response", "prob", "shap", "mdi_plus", "quantiles", "extreme", "local_error"});
  const bool se = read.flag("se", false);
  const std::string se_method = read.choice("se_method", "infjack", {"infjack", "jack"});
  const bool se_calibrate = read.flag("se_calibrate", false);
  const std::string interval = read.choice("interval", "none", {"none", "oob", "conformal", "local"});
  const double level = read.number("level", 0.95, 0, 1);
  std::vector<double> quantiles = type == "extreme" ? std::vector<double>{0.99, 0.995, 0.999} : std::vector<double>{0.1, 0.5, 0.9};
  if (read.given("quantiles")) {
    quantiles = read.numbers("quantiles", 0, 1);
  }
  ExtremeOptions extreme;
  extreme.from = read.number("extreme_from", extreme.from, 0, 1);
  extreme.penalty = read.number("extreme_penalty", extreme.penalty, 0, std::numeric_limits<double>::infinity(), false);
  read.finish();
  if (se) {
    predict_check_standard_errors(core, corrections, type, se_method, se_calibrate);
  } else if (read.given("se_method") || read.given("se_calibrate")) {
    refuse("'se_method' and 'se_calibrate' have no effect without 'se = TRUE'.");
  }
  if (interval != "none") {
    if (level == 0 || level == 1) {
      refuse("'level' must be above 0 and below 1.");
    }
    if (type != "response") {
      refuse("An 'interval' is only for type = \"response\".");
    }
    if (se) {
      refuse("An 'interval' and 'se = TRUE' do not go together, as an interval for a new response is not made from standard errors. Ask for them in two calls.");
    }
    if ((interval == "oob" || interval == "local") && !core.is_a_regression()) {
      refuse("interval = \"", interval, "\" is for regressions only: a class has no error to add to it. interval = \"conformal\" gives sets of classes, and type = \"prob\" their probabilities.");
    }
  } else if (read.given("level")) {
    refuse("'level' has no effect without an 'interval'.");
  }
  if (type == "prob") {
    check_probabilities(core, caller);
  }
  if (type == "local_error" && !core.is_a_regression()) {
    refuse("type = \"local_error\" is for regressions only: a class has no bias or squared error. type = \"prob\" tells how sure the forest is.");
  }
  if (type == "extreme") {
    predict_check_extremes(quantiles, extreme.from);
  } else if (read.given("extreme_from") || read.given("extreme_penalty")) {
    refuse("'extreme_from' and 'extreme_penalty' have no effect without type = \"extreme\".");
  }
  if (type == "quantiles" || type == "extreme") {
    predict_check_quantiles(core, corrections, quantiles, caller);
  } else if (read.given("quantiles")) {
    refuse("'quantiles' has no effect without type = \"quantiles\" or \"extreme\".");
  }
  const PredictRows rows = predict_prepare(core, new_data, caller);
  ForestModel& forest = *core.forest;
  const Poll poll = poll_of(caller);
  if (type == "quantiles") {
    return predict_matrix(forest.quantiles(rows.x.data(), rows.n, quantiles, caller.num_threads, poll), rows.n, predict_quantile_names(quantiles));
  }
  if (type == "extreme") {
    return predict_extreme_quantiles(core, rows, quantiles, extreme, caller);
  }
  if (type == "shap" || type == "mdi_plus") {
    if (corrections.calibration.method != CalibrationMethod::NONE && !(has_line(corrections) && type == "shap")) {
      warn(caller, std::string(type == "shap" ? "The SHAP values explain" : "Local MDI+ explains") + (has_line(corrections) ? " the predictions" : " the probabilities") + " before their correction by YARF_calibrate().");
    }
    return predict_contributions(core, line_of(core, corrections), rows, type == "shap", caller);
  }
  if (type == "local_error") {
    return predict_local_error_sizes(core, line_of(core, corrections), rows, caller);
  }
  if (interval == "local") {
    return predict_local_intervals(core, line_of(core, corrections), rows, level, caller);
  }
  if (interval == "oob") {
    return predict_oob_intervals(core, line_of(core, corrections), rows, level, caller);
  }
  if (interval == "conformal") {
    return predict_conformal(core, corrections, rows, level, caller);
  }
  const std::vector<double> shares = shares_of(*core_, corrections, corrections.calibration.method != CalibrationMethod::NONE);
  if (type == "prob" || !shares.empty()) {
    const Calibration& calibration = calibration_of(core, corrections);
    std::vector<double> probabilities = forest.class_probabilities(rows.x.data(), rows.n, core.num_classes(), caller.num_threads, poll);
    if (calibration.method != CalibrationMethod::NONE) {
      yarf::calibrate(calibration, probabilities, core.num_classes());
    }
    if (type == "response") {
      return predict_native(core, classes_above_shares(probabilities, shares), rows.n, 1);
    }
    Value fit = predict_matrix(std::move(probabilities), rows.n, core.y_levels);
    if (!se) {
      return fit;
    }
    return Value::list().add("fit", std::move(fit)).add("se.fit", predict_matrix(predict_standard_errors(core, rows, core.num_classes(), se_method, se_calibrate, caller), rows.n, core.y_levels));
  }
  int num_outputs = 1;
  std::vector<double> y_hats = forest.predict(rows.x.data(), rows.n, caller.num_threads, poll, &num_outputs);
  put_on_line(line_of(core, corrections), y_hats);
  Value fit = predict_native(core, std::move(y_hats), rows.n, num_outputs);
  if (!se) {
    return fit;
  }
  return Value::list().add("fit", std::move(fit)).add("se.fit", Value::numbers_of(predict_standard_errors(core, rows, 0, se_method, se_calibrate, caller)));
}

Value Model::predict_if(const Arguments& arguments, const Caller& caller) const {
  const Core& core = this->core();
  const Corrections& corrections = *corrections_;
  const Reader read(arguments, "predict_if()");
  const Value* new_data = read.find("new_data");
  const std::string script = read.text("predict_if_script", ""), type = read.choice("type", "response", {"response", "prob"});
  read.finish();
  if (script.empty()) {
    refuse("'predict_if_script' is needed: the code of the function predictIf().");
  }
  const bool calibrated = corrections.calibration.method != CalibrationMethod::NONE;
  if (type == "prob") {
    check_probabilities(core, caller);
    if (calibrated) {
      warn(caller, "The probabilities are not corrected: the correction of YARF_calibrate() is for those of all trees together.");
    }
  }
  if (has_line(corrections)) {
    line_of(core, corrections);  // or an error
    warn(caller, "The predictions are not corrected: the line of YARF_calibrate() is for those of all trees together.");
  }
  const std::vector<double> shares = type == "response" ? shares_of(*core_, corrections, false) : std::vector<double>();
  if (!shares.empty() && calibrated) {
    warn(caller, "The classes come from probabilities that are not corrected: the correction of YARF_calibrate() is for those of all trees together.");
  }
  const PredictRows rows = predict_prepare(core, new_data, caller);
  set_scripts(*core_, {{"predict_if", read_script(script, "predict_if_script", custom_function_spec("predict_if").function)}}, caller);
  struct PredictIfRemover {
    Core& core;
    ~PredictIfRemover() {
      core.scripts.erase("predict_if");
      core.forest->set_hooks([](Hooks& hooks) { hooks.predict_if = nullptr; });
    }
  } remover{*core_};
  const Poll poll = poll_of(caller);
  int num_outputs = 1;
  std::vector<double> y_hats;
  if (type == "prob" || !shares.empty()) {
    num_outputs = core.num_classes();
    y_hats = core.forest->class_probabilities_if(rows.x.data(), rows.n, num_outputs, caller.num_threads, poll);
  } else {
    y_hats = core.forest->predict_if(rows.x.data(), rows.n, caller.num_threads, poll, &num_outputs);
  }
  int num_none = 0;
  for (int i = 0; i < rows.n; i++) {
    bool none = true;
    for (int k = 0; k < num_outputs; k++) {
      none = none && std::isnan(y_hats[static_cast<std::size_t>(i) + static_cast<std::size_t>(k) * static_cast<std::size_t>(rows.n)]);
    }
    num_none += none ? 1 : 0;
  }
  if (num_none > 0) {
    warn(caller, concat("No tree passed the test for ", num_none, " of ", rows.n, " rows: their predictions are NA."));
  }
  if (!shares.empty()) {
    return predict_native(core, classes_above_shares(y_hats, shares), rows.n, 1);
  }
  return type == "prob" ? predict_matrix(std::move(y_hats), rows.n, core.y_levels) : predict_native(core, std::move(y_hats), rows.n, num_outputs);
}

namespace {

// new data, or the training data
PredictRows predict_new_or_training(const Core& core, const Value* new_data, const Caller& caller) {
  if (new_data != nullptr) {
    return predict_complete_rows(core, predict_table(new_data), caller);
  }
  const TrainingData& data = core.forest->data();
  PredictRows rows;
  rows.n = data.n;
  rows.x.assign(data.X.data(), data.X.data() + data.X.size());
  return rows;
}

bool predict_only_oob(const Reader& read, bool new_data) {
  const bool only_oob = read.flag("only_oob", !new_data);
  if (only_oob && new_data) {
    refuse("Out of bag are only the training data: 'only_oob' cannot be true with 'new_data'.");
  }
  return only_oob;
}

}  // namespace

Value Model::predict_all_trees(const Arguments& arguments, const Caller& caller) const {
  const Core& core = this->core();
  const Reader read(arguments, "YARF_predict_all_trees()");
  const Value* new_data = read.find("new_data");
  const bool only_oob = predict_only_oob(read, new_data != nullptr);
  read.finish();
  const PredictRows rows = predict_new_or_training(core, new_data, caller);
  const int num_trees = core.forest->num_trees(), num_outputs = core.forest->num_outputs();
  std::vector<double> y_hats(static_cast<std::size_t>(rows.n) * static_cast<std::size_t>(num_trees) * static_cast<std::size_t>(num_outputs));
  core.forest->predict_all_trees(rows.x.data(), rows.n, only_oob, y_hats.data(), caller.num_threads, poll_of(caller), num_outputs);
  if (num_outputs > 1) {
    return predict_outputs(core, std::move(y_hats), {rows.n, num_trees}, num_outputs);
  }
  Value result = new_data != nullptr && !core.is_a_regression() ? predict_classes(std::move(y_hats), core.y_levels) : Value::numbers_of(std::move(y_hats));
  return result.set_dim({rows.n, num_trees});
}

Value Model::node_ids(const Arguments& arguments, const Caller& caller) const {
  const Core& core = this->core();
  const Reader read(arguments, "node_ids()");
  const Value* new_data = read.find("new_data");
  const bool only_oob = predict_only_oob(read, new_data != nullptr);
  read.finish();
  const PredictRows rows = predict_new_or_training(core, new_data, caller);
  const int num_trees = core.forest->num_trees();
  std::vector<int> ids(static_cast<std::size_t>(rows.n) * static_cast<std::size_t>(num_trees));
  core.forest->predict_node_ids(rows.x.data(), rows.n, only_oob, ids.data(), caller.num_threads, poll_of(caller));
  return Value::array(Value::Kind::WHOLE, ids).set_dim({rows.n, num_trees});
}

Model Model::calibrate(const Arguments& arguments, const Caller& caller) const {
  Core& core = this->core();
  const Reader read(arguments, "YARF_calibrate()");
  const bool regression = core.is_a_regression();
  const std::string method = read.choice("method", regression ? "line" : "logistic", {"logistic", "isotonic", "line", "none"});
  read.finish();
  if (regression && (method == "logistic" || method == "isotonic")) {
    refuse("method = \"", method, "\" corrects the class probabilities of a classification, and this model is a regression. Take \"line\".");
  }
  if (!regression && method == "line") {
    refuse("method = \"line\" corrects the predictions of a regression, and this model is a classification. Take \"logistic\" or \"isotonic\".");
  }
  if (!regression) {
    check_probabilities(core, caller);
  }
  completed_trees(core);  // or an error
  Corrections corrections = *corrections_;
  if (method == "none") {
    corrections = Corrections();
    corrections.threshold = corrections_->threshold;
    corrections.probabilities = !regression;
    return ModelAccess::make(core_, corrections);
  }
  corrections = fit_corrections(core, method, corrections, caller);
  if (regression) {
    predict_warn_of_line(core, corrections, caller);
    return ModelAccess::make(core_, corrections);
  }
  corrections.probabilities = true;
  const std::vector<double>& scores = corrections.scores.numbers();
  if (scores[1] >= scores[0] && scores[3] >= scores[2]) {
    warn(caller, concat("The correction did not make the probabilities better out of bag: the log score went from ", significant(scores[0], 4), " to ", significant(scores[1], 4), " and the Brier score from ",
                        significant(scores[2], 4), " to ", significant(scores[3], 4), "."));
  }
  return ModelAccess::make(core_, corrections);
}

namespace {

// numbers with the names of classes as one for each class, in their order. Of two classes, one is enough
Value predict_shares_of_classes(const Value& given, const std::vector<double>& numbers, const std::vector<std::string>& classes) {
  const std::vector<std::string>& names = given.names();
  const std::set<std::string> different(names.begin(), names.end());
  if (names.empty() || different.size() != names.size() || !std::all_of(names.begin(), names.end(), [&](const std::string& name) { return std::find(classes.begin(), classes.end(), name) != classes.end(); })) {
    refuse("The numbers in 'threshold' must have the names of the classes: ", joined(classes), ".");
  }
  std::vector<double> shares(classes.size(), MISSING);
  for (std::size_t k = 0; k < numbers.size(); k++) {
    if (numbers[k] == 0 || numbers[k] == 1) {
      refuse("The numbers in 'threshold' must be between 0 and 1, but neither 0 nor 1.");
    }
    shares[static_cast<std::size_t>(std::find(classes.begin(), classes.end(), names[k]) - classes.begin())] = numbers[k];
  }
  if (classes.size() == 2 && numbers.size() == 1) {
    shares[is_missing(shares[0]) ? 0 : 1] = 1 - numbers[0];
  } else if (numbers.size() != classes.size()) {
    refuse("With more than two classes, 'threshold' needs a number for each: ", joined(classes), ".");
  }
  return Value::numbers_of(shares).set_names(classes);
}

}  // namespace

Model Model::threshold(const Arguments& arguments, const Caller& caller) const {
  (void)caller;
  Core& core = this->core();
  const Reader read(arguments, "YARF_threshold()");
  const Value* given = read.find("threshold");
  const bool probabilities = read.flag("probabilities", corrections_->probabilities);
  read.finish();
  if (core.is_a_regression()) {
    refuse("Only a classification has classes to predict, and this model is a regression.");
  }
  completed_trees(core);  // or an error
  Corrections corrections = *corrections_;
  corrections.probabilities = probabilities;
  if (given != nullptr && given->is_numeric()) {
    corrections.threshold = predict_shares_of_classes(*given, read.numbers("threshold", 0, 1), core.y_levels);
  } else {
    const std::string name = read.choice("threshold", "prevalence", {"prevalence", "none"});
    corrections.threshold = name == "none" ? Value() : Value::text(name);
  }
  shares_of(core, corrections, corrections.calibration.method != CalibrationMethod::NONE);  // or an error
  return ModelAccess::make(core_, corrections);
}

namespace {

Results predict_corrections_as_value(const Corrections& corrections) {
  Value calibration;
  if (has_line(corrections)) {
    calibration = Value::list()
                      .add("method", Value::text("line"))
                      .add("line", Value::numbers_of(corrections.calibration.curves[0].numbers).set_names({"intercept", "slope"}))
                      .add("scores", corrections.scores)
                      .add("num_prunings", Value::whole(corrections.num_prunings))
                      .add("aggregation", corrections.aggregation.empty() ? Value() : Value::text(corrections.aggregation));
  } else if (corrections.calibration.method != CalibrationMethod::NONE) {
    Value curves = Value::list();
    for (const CalibrationCurve& curve : corrections.calibration.curves) {
      curves.append(Value::numbers_of(curve.numbers));
    }
    calibration = Value::list()
                      .add("method", Value::text(corrections.calibration_method))
                      .add("curves", std::move(curves))
                      .add("scores", corrections.scores)
                      .add("num_prunings", Value::whole(corrections.num_prunings));
  }
  return Value::list().add("calibration", std::move(calibration)).add("threshold", corrections.threshold);
}

}  // namespace

Results Model::corrections() const {
  Core& core = this->core();
  Results result = predict_corrections_as_value(*corrections_);
  // what the probabilities are compared with; NONE: the trees vote
  result.add("shares", corrections_->threshold.is_none() ? Value() : Value::numbers_of(shares_of(core, *corrections_, corrections_->calibration.method != CalibrationMethod::NONE)).set_names(core.y_levels));
  return result;
}

void Model::set_corrections(const Results& corrections) {
  const Core& core = this->core();
  Corrections changed;
  if (corrections.has("calibration")) {
    const Value& from = corrections.at("calibration");
    changed.calibration_method = from.at("method").as_text();
    if (changed.calibration_method == "line") {
      changed.calibration = Calibration{CalibrationMethod::LINE, {CalibrationCurve{from.at("line").numbers()}}};
      changed.aggregation = from.has("aggregation") ? from.at("aggregation").as_text() : "";
    } else if (changed.calibration_method == "logistic" || changed.calibration_method == "isotonic") {
      changed.calibration.method = changed.calibration_method == "logistic" ? CalibrationMethod::LOGISTIC : CalibrationMethod::ISOTONIC;
      for (const Value& curve : from.at("curves").items()) {
        changed.calibration.curves.push_back(CalibrationCurve{curve.numbers()});
      }
    } else {
      refuse("There is no calibration called \"", changed.calibration_method, "\".");
    }
    check_calibration(changed.calibration, core.num_classes());
    changed.scores = from.has("scores") ? from.at("scores") : Value();
    changed.num_prunings = from.has("num_prunings") ? static_cast<int>(from.at("num_prunings").as_number()) : core.num_prunings;
  }
  if (corrections.has("threshold")) {
    const Value& threshold = corrections.at("threshold");
    const bool right = !core.is_a_regression() && (threshold.is_text() ? threshold.size() == 1 && threshold.as_text() == "prevalence" : threshold.is_numeric() && threshold.size() == core.y_levels.size());
    if (!right) {
      refuse("This threshold does not fit the model.");
    }
    changed.threshold = threshold;
  }
  corrections_ = std::make_shared<const Corrections>(std::move(changed));
}

}  // namespace api
}  // namespace yarf
