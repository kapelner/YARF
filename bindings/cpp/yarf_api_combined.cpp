// Models of several forests, or of a forest and something else: see yarf_models.hpp
#include "yarf_forest.h"

#include "yarf_api_internal.hpp"
#include "yarf_errors.h"
#include "yarf_mixed.h"
#include "yarf_models.hpp"
#include "yarf_local_linear.h"
#include "yarf_offset.h"
#include "yarf_oob_intervals.h"

#include <cmath>
#include <cstdio>
#include <cstdlib>

namespace yarf {
namespace api {

namespace {

// --- numbers as R prints them ---

// The numbers with so many significant digits, all with the same number of decimals, or all with an exponent if that is shorter
std::vector<std::string> comb_format(const std::vector<double>& x, int digits) {
  int left = 1, right = 0, most_significant = 0, exponent_width = 2;
  bool negative = false, any = false;
  char text[400];
  for (double value : x) {
    if (!std::isfinite(value)) {
      continue;
    }
    any = true;
    negative = negative || value < 0;
    std::snprintf(text, sizeof text, "%.*e", digits - 1, std::fabs(value));
    const std::string all = text;
    const std::size_t e = all.find('e');
    const int exponent = std::atoi(all.c_str() + e + 1);
    int significant = 0, place = 0;
    for (std::size_t k = 0; k < e; k++) {
      if (all[k] >= '0' && all[k] <= '9') {
        place++;
        significant = all[k] != '0' ? place : significant;
      }
    }
    significant = std::max(significant, 1);
    left = std::max(left, exponent + 1);
    right = std::max(right, significant - exponent - 1);
    most_significant = std::max(most_significant, significant);
    exponent_width = std::abs(exponent) >= 100 ? 3 : exponent_width;
  }
  const int fixed = (negative ? 1 : 0) + left + (right > 0 ? right + 1 : 0);
  const int with_exponent = (negative ? 1 : 0) + most_significant + (most_significant > 1 ? 1 : 0) + 2 + exponent_width;
  std::vector<std::string> result;
  for (double value : x) {
    if (std::isnan(value)) {
      result.push_back("NA");
    } else if (std::isinf(value)) {
      result.push_back(value > 0 ? "Inf" : "-Inf");
    } else {
      if (any && fixed > with_exponent) {
        std::snprintf(text, sizeof text, "%.*e", most_significant - 1, value);
      } else {
        std::snprintf(text, sizeof text, "%.*f", right, value);
      }
      result.push_back(text);
    }
  }
  return result;
}
std::string comb_format_one(double x, int digits) { return comb_format({x}, digits)[0]; }

std::string comb_padded(const std::string& text, std::size_t width, bool to_the_right) {
  std::size_t length = 0;  // of characters, not bytes
  for (char c : text) {
    length += (static_cast<unsigned char>(c) & 0xC0) != 0x80 ? 1 : 0;
  }
  const std::string space(width > length ? width - length : 0, ' ');
  return to_the_right ? space + text : text + space;
}
std::size_t comb_width(const std::vector<std::string>& texts, const std::string& title = "") {
  std::size_t width = 0;
  for (const std::string& text : texts) {
    width = std::max(width, comb_padded(text, 0, false).size() - static_cast<std::size_t>(std::count_if(text.begin(), text.end(), [](char c) { return (static_cast<unsigned char>(c) & 0xC0) == 0x80; })));
  }
  return title.empty() ? width : std::max(width, comb_width({title}));
}

// a table with names of rows on the left. Columns that do not fit into 80 characters go below
std::string comb_table(const std::vector<std::string>& rows, const std::vector<std::string>& titles, const std::vector<std::vector<std::string>>& columns) {
  const std::size_t name_width = comb_width(rows);
  std::string result;
  for (std::size_t from = 0; from < columns.size();) {
    std::size_t to = from, width = name_width;
    while (to < columns.size() && (to == from || width + 1 + comb_width(columns[to], titles[to]) <= 80)) {
      width += 1 + comb_width(columns[to], titles[to]);
      to++;
    }
    for (std::size_t r = 0; r <= rows.size(); r++) {
      std::string line = comb_padded(r == 0 ? "" : rows[r - 1], name_width, false);
      for (std::size_t j = from; j < to; j++) {
        line += " " + comb_padded(r == 0 ? titles[j] : columns[j][r - 1], comb_width(columns[j], titles[j]), true);
      }
      result += line + "\n";
    }
    from = to;
  }
  return result;
}

std::string comb_named_numbers(const std::vector<double>& x, const std::vector<std::string>& names, int digits) {
  const std::vector<std::string> texts = comb_format(x, digits);
  const std::size_t width = std::max(comb_width(texts), comb_width(names)), in_line = std::max<std::size_t>(1, 81 / (width + 1));
  std::string result;
  for (std::size_t from = 0; from < x.size(); from += in_line) {
    std::string above, below;
    for (std::size_t k = from; k < std::min(from + in_line, x.size()); k++) {
      above += (k > from ? " " : "") + comb_padded(names[k], width, true);
      below += (k > from ? " " : "") + comb_padded(texts[k], width, true);
    }
    result += above + " \n" + below + " \n";
  }
  return result;
}

std::string comb_version() {
  const Results info = build_info();
  return info.has("version") ? "YARF v" + info.at("version").as_text() : "YARF";
}

// --- parts that several have in common ---

double comb_mean_of_known(const std::vector<double>& y) {
  long double sum = 0;
  std::size_t number = 0;
  for (double value : y) {
    if (!std::isnan(value)) {
      sum += value;
      number++;
    }
  }
  const long double mean = number == 0 ? MISSING : sum / number;
  long double rest = 0;  // as mean() in R
  for (double value : y) {
    rest += std::isnan(value) ? 0 : value - mean;
  }
  return static_cast<double>(number == 0 ? mean : mean + rest / number);
}

std::vector<double> comb_responses(const Core& core) {
  const VectorXd& y = core.forest->data().y;
  return std::vector<double>(y.data(), y.data() + y.size());
}

Caller comb_silent(const Caller& caller) {
  Caller silent = caller;
  silent.print = nullptr;
  silent.warn = nullptr;
  return silent;
}

Value comb_matrix(std::vector<double> numbers, int num_columns, std::vector<std::string> rows, std::vector<std::string> columns) {
  const int num_rows_here = num_columns == 0 ? 0 : static_cast<int>(numbers.size()) / num_columns;
  return Value::numbers_of(std::move(numbers)).set_dim({num_rows_here, num_columns}, {std::move(rows), std::move(columns)});
}

// The predictions plus the quantiles of the errors, as a matrix with fit, lwr and upr, with warnings if the errors are few or incomplete
Value comb_intervals(const std::vector<double>& fit, const OobErrorQuantiles& errors, double level, bool has_clusters, const Caller& caller) {
  if (errors.num_missing > 0) {
    warn(caller, concat(errors.num_missing, " of ", errors.num_missing + errors.num_errors,
                        " observations have no out-of-bag prediction, mostly as they are in the samples of all trees. Their errors are unknown and do not count in the intervals. More trees help: see YARF_add_trees()."));
  }
  // with fewer, a new error is above the largest or below the smallest one with a higher probability than (1 - level) / 2
  if ((errors.num_units + 1) * (1 - level) / 2 < 1 - 1e-9) {
    warn(caller, concat("The intervals are too narrow for level = ", level, ": there are out-of-bag errors of only ", errors.num_units, has_clusters ? " clusters" : " observations", ", and ",
                        std::ceil(2 / (1 - level) - 1 - 1e-6), " are needed."));
  }
  std::vector<double> values = fit;
  for (double shift : {errors.lower, errors.upper}) {
    for (double y_hat : fit) {
      values.push_back(y_hat + shift);
    }
  }
  return comb_matrix(std::move(values), 3, {}, {"fit", "lwr", "upr"});
}

double comb_level(const Reader& read, bool interval) {
  if (!interval && read.given("level")) {
    refuse("'level' has no effect without an 'interval'.");
  }
  const double level = read.number("level", 0.95, 0, 1);
  if (level == 0 || level == 1) {
    refuse("'level' must be above 0 and below 1.");
  }
  return level;
}

const Value& comb_new_data(const Reader& read) {
  const Value* new_data = read.find("new_data");
  if (new_data == nullptr || !new_data->is_list()) {
    refuse("'new_data' must be a table with the columns of X.");
  }
  return *new_data;
}

std::vector<double> comb_first_column(std::vector<double> numbers, std::size_t rows) {
  numbers.resize(std::min(numbers.size(), rows));
  return numbers;
}

bool comb_is_false(const Arguments& arguments, const char* name) {
  const Value* value = arguments.find(name);
  return value != nullptr && value->kind() == Value::Kind::FLAG && value->size() == 1 && value->numbers()[0] == 0;
}
bool comb_is_text(const Value* value, const char* text) { return value != nullptr && value->is_text() && value->size() == 1 && value->as_text() == text; }
bool comb_is_of_classes(const Value& y) { return y.is_factor() || y.is_text() || y.kind() == Value::Kind::FLAG; }

// a factor from a vector, with the levels that occur: those of a factor in their order, others sorted
DataColumn comb_groups(const Value& values, const std::string& name) {
  DataColumn column = column_of(values, name, false, true);
  if (!column.is_factor) {
    std::set<double> different;
    for (double x : column.values) {
      if (!std::isnan(x)) {
        different.insert(x);
      }
    }
    const std::vector<double> sorted(different.begin(), different.end());
    for (double x : sorted) {
      column.levels.push_back(values.kind() == Value::Kind::FLAG ? (x != 0 ? "TRUE" : "FALSE") : significant(x, 15));
    }
    for (double& x : column.values) {
      x = std::isnan(x) ? MISSING : 1 + static_cast<double>(std::lower_bound(sorted.begin(), sorted.end(), x) - sorted.begin());
    }
    column.is_factor = true;
  }
  drop_unused_levels(column);
  return column;
}

Value comb_rows_of(const Value& values, const std::vector<char>& kept) {
  if (values.is_list()) {
    Value table = Value::list();
    for (std::size_t j = 0; j < values.size(); j++) {
      table.add(values.names()[j], comb_rows_of(values.items()[j], kept));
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
  some.numbers().clear();
  for (std::size_t i = 0; i < kept.size(); i++) {
    if (kept[i] != 0) {
      some.numbers().push_back(values.numbers()[i]);
    }
  }
  return some;
}

// --- boosting ---

// YARF() with these arguments, when all its trees are there
Model boost_fit_stage(const Arguments& arguments, const Caller& caller) {
  Model model = Model::fit(arguments, caller);
  model.core().forest->wait(poll_of(caller));  // convergence is judged by threads in the background
  check_output_names(model.core());
  return model;
}

// the predictions out of bag. Both forests must predict a number for each observation
std::vector<double> boost_out_of_bag(const Model& model, const char* which, const Caller& caller) {
  int num_outputs = 1;
  std::vector<double> y_oob = model.core().forest->predict_out_of_bag(caller.num_threads, poll_of(caller), &num_outputs);
  if (num_outputs > 1) {
    refuse("The predictions of the two forests are added, so each needs one number for an observation, but the ", which, " one predicts ", num_outputs, ". An 'aggregation_script' can make one of them.");
  }
  return y_oob;
}

std::vector<double> boost_residuals(const std::vector<double>& y, const std::vector<double>& y_oob) {
  std::vector<double> residuals;
  for (std::size_t i = 0; i < y.size(); i++) {
    residuals.push_back(std::isnan(y[i]) || std::isnan(y_oob[i]) ? MISSING : y[i] - y_oob[i]);
  }
  return residuals;
}

// The arguments with the samples of this model without these observations, instead of what draws samples
Arguments boost_without(Arguments arguments, const Core& core, const std::vector<char>& left_out, int num_trees) {
  const int first = arguments.first_index;
  const std::size_t keep = static_cast<std::size_t>(std::find(left_out.begin(), left_out.end(), 0) - left_out.begin());
  const auto without = [&](const std::vector<int>& sample, bool at_least_one) {
    std::vector<double> rows;
    for (int row : sample) {
      if (left_out[static_cast<std::size_t>(row)] == 0) {
        rows.push_back(row + first);
      }
    }
    if (rows.empty() && at_least_one) {
      rows.push_back(static_cast<double>(keep) + first);
    }
    return Value::array(Value::Kind::WHOLE, rows);
  };
  for (const char* name : {"n_max_per_tree", "replace", "sample_fraction", "strata", "sample_sizes", "poisson_bootstrap"}) {
    arguments.remove(name);
  }
  std::unique_ptr<Sampler> sampler;
  if (core.forest->draws_samples()) {
    sampler.reset(new Sampler(core.forest->data(), core.forest->settings()));
  }
  Value samples = Value::list(), others = Value::list();
  for (std::size_t t = 0; t < static_cast<std::size_t>(num_trees); t++) {
    samples.append(without(sampler != nullptr ? sampler->draw(core.tree_seeds.at(t)) : core.bootstrap_indices.at(t), true));
    if (!core.other_indices.empty()) {
      others.append(without(core.other_indices.at(t), false));
    }
  }
  arguments.set("bootstrap_indices", samples);
  arguments.set("draws_by_node", core.forest->settings().draws_by_node);  // its default depends on poisson_bootstrap
  if (!core.other_indices.empty()) {
    arguments.set("other_indices", others);
  }
  return arguments;
}

// The arguments of a fit to the responses y in which no tree has the observations whose response is missing. Without functions of one's own, one of them would make the predictions of all its leaves missing
Arguments boost_with_known(Arguments arguments, const std::vector<double>& y, const Caller& caller) {
  std::vector<char> unknown(y.size(), 0);
  std::vector<double> known = y;
  const double mean = comb_mean_of_known(y);
  bool any = false;
  for (std::size_t i = 0; i < y.size(); i++) {
    if (std::isnan(y[i])) {
      unknown[i] = 1;
      known[i] = mean;
      any = true;
    }
  }
  arguments.set("y", Value::numbers_of(known));
  if (!any) {
    return arguments;
  }
  // the samples that would have been drawn, or that were given
  const Model planned = Model::prepare(arguments, comb_silent(caller));
  const Core& core = planned.core();
  arguments = boost_without(arguments, core, unknown, core.forest->num_trees());
  arguments.set("seed", Value::number(static_cast<double>(core.seed)));
  return arguments;
}

// The same forest with the same samples but for these observations, whose responses it does not know. y: the responses
Model boost_refit_without(const Core& core, const Arguments& of_model, const std::vector<double>& y, const std::vector<char>& left_out, const Caller& caller) {
  const int num_trees = core.forest->progress();
  Arguments arguments = boost_without(of_model, core, left_out, num_trees);
  for (const char* name : {"max_seconds", "fit_until_convergence", "convergence_script", "tolerance", "oob_cost_calculation_script", "serialize", "wait"}) {  // what ends the fit early or tells something
    arguments.remove(name);
  }
  // No tree has the observations. A number and not NaN, as custom functions may add up all responses, with weights that are 0 for these, and some split rules take no missing ones
  std::vector<double> others;
  for (std::size_t i = 0; i < y.size(); i++) {
    if (left_out[i] == 0) {
      others.push_back(y[i]);
    }
  }
  const double mean = comb_mean_of_known(others);
  std::vector<double> known = y;
  for (std::size_t i = 0; i < y.size(); i++) {
    known[i] = left_out[i] != 0 ? mean : y[i];
  }
  arguments.set("y", Value::numbers_of(known));
  arguments.set("num_trees", num_trees);
  arguments.set("seed", Value::number(static_cast<double>(core.seed)));
  arguments.set("verbose", false);
  return boost_fit_stage(arguments, caller);
}

std::vector<double> boost_predict_rows(const Model& model, const MatrixXd& X, const Caller& caller) {
  return comb_first_column(model.core().forest->predict(X.data(), static_cast<int>(X.rows()), caller.num_threads, poll_of(caller)), static_cast<std::size_t>(X.rows()));
}

// The errors of both forests together and of the first one, for observations that no stage has seen
void boost_errors(const Core& first, const Core& second, Arguments of_first, Arguments of_second, int num_folds, const Caller& caller, Results& results) {
  const TrainingData& data = first.forest->data();
  const std::size_t n = static_cast<std::size_t>(data.n);
  const std::vector<double> y = comb_responses(first);
  // in the order of the engine, whole clusters
  std::vector<int> units = first.forest->settings().clusters;
  const std::vector<int> order = validation_order(data.n, first.seed, units);
  if (units.empty()) {
    for (int i = 0; i < data.n; i++) {
      units.push_back(i);
    }
  }
  std::map<int, int> fold_of_unit;
  for (int row : order) {
    const int place = static_cast<int>(fold_of_unit.size());
    fold_of_unit.insert(std::make_pair(units[static_cast<std::size_t>(row)], place % num_folds));
  }
  if (fold_of_unit.size() < static_cast<std::size_t>(num_folds)) {
    refuse("There are only ", fold_of_unit.size(), " ", first.units(), " for 'oob_folds' = ", num_folds, " parts.");
  }
  std::vector<int> fold;
  for (int unit : units) {
    fold.push_back(fold_of_unit.at(unit));
  }
  of_first.remove("Xy");
  of_first.set("X", table_of(columns_with_values(first)));
  std::vector<double> y_oob(n, MISSING), y_oob_first(n, MISSING);
  for (int k = 0; k < num_folds; k++) {
    std::vector<char> left_out(n, 0);
    std::vector<int> rows;
    for (std::size_t i = 0; i < n; i++) {
      if (fold[i] == k) {
        left_out[i] = 1;
        rows.push_back(static_cast<int>(i));
      }
    }
    MatrixXd some(static_cast<Eigen::Index>(rows.size()), data.p);
    for (std::size_t r = 0; r < rows.size(); r++) {
      some.row(static_cast<Eigen::Index>(r)) = data.X.row(rows[r]);
    }
    const Model again = boost_refit_without(first, of_first, y, left_out, caller);
    const std::vector<double> of_first_alone = boost_predict_rows(again, some, caller);
    std::vector<double> residuals = boost_residuals(y, boost_out_of_bag(again, "first", caller));
    for (std::size_t i = 0; i < n; i++) {
      left_out[i] = left_out[i] != 0 || std::isnan(residuals[i]) ? 1 : 0;
    }
    if (std::find(left_out.begin(), left_out.end(), 0) == left_out.end()) {
      refuse("Without a part of the data, the first forest has no out-of-bag residuals for the second one. Give more trees, or fewer 'oob_folds'.");
    }
    const std::vector<double> of_both = boost_predict_rows(boost_refit_without(second, of_second, residuals, left_out, caller), some, caller);
    for (std::size_t r = 0; r < rows.size(); r++) {
      const std::size_t i = static_cast<std::size_t>(rows[r]);
      y_oob_first[i] = of_first_alone[r];
      y_oob[i] = of_first_alone[r] + of_both[r];
    }
  }
  const ErrorSummary errors = summarize_errors(y, y_oob, data.weights);
  if (errors.num_errors == 0) {
    refuse("There are no errors: all observations with a response are without a prediction by the forests that did not have them.");
  }
  const ErrorSummary alone = summarize_errors(y, y_oob_first, data.weights);
  results.add("y_oob", Value::numbers_of(y_oob));
  results.add("residuals", Value::numbers_of(errors.residuals));
  results.add("rmse_oob", Value::number(errors.rmse));
  results.add("mae_oob", Value::number(errors.mae));
  results.add("pseudo_rsq_oob", Value::number(errors.pseudo_rsq));
  results.add("num_oob_obs_missing", Value::whole(errors.num_missing));
  results.add("y_oob_first", Value::numbers_of(y_oob_first));
  results.add("rmse_oob_first", Value::number(alone.rmse));
  results.add("mae_oob_first", Value::number(alone.mae));
  results.add("pseudo_rsq_oob_first", Value::number(alone.pseudo_rsq));
  results.add("oob_folds", Value::whole(num_folds));
  results.add("fold", Value::array(Value::Kind::INDEX, fold));
}

void boost_check(const Arguments& for_both, const Value& second) {
  if (!second.is_list() || std::any_of(second.names().begin(), second.names().end(), [](const std::string& name) { return name.empty(); }) ||
      std::set<std::string>(second.names().begin(), second.names().end()).size() != second.names().size()) {
    refuse("'second' must be a list of arguments of YARF() with their names, each once.");
  }
  static const std::set<std::string> for_data = {"X", "y", "Xy", "Xother", "data", "allow_missingness_in_y", "weights", "clusters", "use_missing_data", "replace_missing_data_with_x_j_bar", "calculate_oob_error"};
  const std::vector<std::string>& known = fit_arguments();
  std::vector<std::string> unknown;
  for (const std::string& name : second.names()) {
    if (name != "data" && std::find(known.begin(), known.end(), name) == known.end()) {
      unknown.push_back("'" + name + "'");
    }
  }
  if (!unknown.empty()) {
    refuse("YARF() has no argument ", joined(unknown), ".");
  }
  for (const std::string& name : second.names()) {
    if (for_data.count(name) > 0) {
      refuse("'", name, "' is the same for both forests, so it cannot be in 'second'.");
    }
  }
  const Value* wait = second.find("wait");
  if (comb_is_false(for_both, "wait") || (wait != nullptr && wait->kind() == Value::Kind::FLAG && wait->size() == 1 && !wait->as_flag())) {
    refuse("'wait = FALSE' is not possible, as the second forest needs the first one to be complete.");
  }
  const std::string in_time = time_argument(for_both.all()), in_time_of_second = time_argument(second);
  if (!in_time.empty() || !in_time_of_second.empty()) {
    refuse("The errors of a one-step boosted forest come from fits without a random part of the observations, whose neighbors in time would stay. So '", in_time.empty() ? in_time_of_second : in_time,
           "' cannot be given. 'clusters' made of blocks can: see the section on time series in the help on YARF().");
  }
  const Value* rule = second.find("split_rule");
  if (comb_is_text(rule != nullptr ? rule : for_both.find("split_rule"), "poisson")) {
    refuse("split_rule = \"poisson\" is for responses that are not negative, and those of the second forest are residuals. Give it another one, such as second = list(split_rule = NULL).");
  }
  if (for_both.has("class_weights") || second.has("class_weights")) {
    refuse("'class_weights' are for a classification, and a one-step boosted forest is for regressions only.");
  }
}

}  // namespace

BoostedModel BoostedModel::fit(const Arguments& arguments, const Caller& caller) {
  const Reader read(arguments, "YARF()");
  read.also(fit_arguments());
  const int num_folds = read.count("oob_folds", 5, 2);
  const Value* given = read.find("second");
  read.finish();
  const Value for_second = given == nullptr ? Value::list() : *given;
  boost_check(arguments, for_second);
  const bool calculate = read.flag("calculate_oob_error", true), verbose = read.flag("verbose", true);
  if (!calculate && read.given("oob_folds")) {
    refuse("'oob_folds' has no effect with 'calculate_oob_error = FALSE'.");
  }
  const Value *Xy = read.find("Xy"), *y_given = read.find("y");
  const Value* response = Xy != nullptr && y_given == nullptr && Xy->is_list() && Xy->size() > 0 ? &Xy->items().back() : y_given;
  if (response != nullptr && comb_is_of_classes(*response)) {
    refuse("A one-step boosted forest is for regressions only: a class has no residual that a second forest could predict. For a classification, use YARF().");
  }
  Arguments of_first = arguments;
  for (const char* name : {"second", "oob_folds", "calculate_oob_error"}) {
    of_first.remove(name);
  }
  BoostedModel boosted;
  boosted.first_ = boost_fit_stage(of_first, caller);
  const Core& first = boosted.first_.core();
  const std::vector<double> y = comb_responses(first), residuals = boost_residuals(y, boost_out_of_bag(boosted.first_, "first", caller));
  int num_known = 0, never_out = 0;
  for (std::size_t i = 0; i < y.size(); i++) {
    num_known += std::isnan(y[i]) ? 0 : 1;
    never_out += !std::isnan(y[i]) && std::isnan(residuals[i]) ? 1 : 0;
  }
  if (never_out == num_known) {
    refuse("The first forest has no out-of-bag predictions, so there are no residuals for the second one. ", num_known < static_cast<int>(y.size())
        ? "With missing responses, YARF() needs custom functions that can take them (see 'allow_missingness_in_y'). If you have none, leave these observations out." : "Give more trees, or smaller samples.");
  }
  if (never_out > 0) {
    warn(caller, concat(never_out, " of ", num_known, " observations are in the samples of all trees of the first forest, so they have no out-of-bag residual, and the second forest is fitted without them. More trees help."));
  }
  Arguments of_second = of_first;
  of_second.remove("Xy");
  if (arguments.has("seed")) {  // another seed, or it would have the samples of the first
    const double seed = read.number("seed", 0);
    of_second.set("seed", Value::number(seed >= std::numeric_limits<int>::max() ? seed - 1 : seed + 1));
  }
  for (std::size_t k = 0; k < for_second.size(); k++) {
    of_second.set(for_second.names()[k], for_second.items()[k]);
  }
  of_second.set("X", table_of(columns_with_values(first)));
  of_second.remove("allow_missingness_in_y");  // there are none
  boosted.second_ = boost_fit_stage(boost_with_known(of_second, residuals, caller), caller);
  boost_out_of_bag(boosted.second_, "second", caller);
  boosted.second_.core().used.set("part_of", Value::text("YARF_boost_once"));  // see Model::update()
  Results& results = boosted.results_;
  results.add("y", Value::numbers_of(y));
  results.add("weights", first.used.at("weights"));
  results.add("clusters", first.used.at("clusters"));
  for (const Model* stage : {&boosted.first_, &boosted.second_}) {
    stage->core().used.set("calculate_oob_error", Value::flag(calculate)).set("wait", Value::flag(true));
  }
  if (!calculate) {
    return boosted;
  }
  if (verbose) {
    print(caller, concat("Fitting both forests ", num_folds, " times more, each time without a part of the data, for honest errors..."));
  }
  boost_errors(first, boosted.second_.core(), of_first, of_second, num_folds, caller, results);
  if (verbose) {
    print(caller, "done.\n");
  }
  return boosted;
}

BoostedModel BoostedModel::assemble(Model first, Model second, Results results) {
  BoostedModel boosted;
  boosted.first_ = std::move(first);
  boosted.second_ = std::move(second);
  boosted.results_ = std::move(results);
  return boosted;
}

Value BoostedModel::predict(const Arguments& arguments, const Caller& caller) const {
  const Reader read(arguments, "predict() for a one-step boosted forest");
  const Value& new_data = comb_new_data(read);
  if (read.text("type", "response") != "response") {
    refuse("A one-step boosted forest only has type = \"response\". Its two forests, model$forests, have other types.");
  }
  if (read.flag("se", false)) {
    refuse("A one-step boosted forest has no standard errors: the estimate of its authors was wrong in our simulations, mostly too large, see ?YARF_boost_once. interval = \"oob\" gives prediction intervals.");
  }
  if (comb_is_text(read.find("interval"), "conformal")) {
    refuse("interval = \"conformal\" needs the trees without each observation, and the second forest knows the responses from the residuals of the first. Take interval = \"oob\".");
  }
  const bool interval = read.choice("interval", "none", {"none", "oob"}) == "oob";
  const double level = comb_level(read, interval);
  read.finish();
  if (interval && !results_.has("y_oob")) {
    refuse("This model has no out-of-bag errors to make intervals from, as it was fitted with 'calculate_oob_error = FALSE'.");
  }
  const Arguments only_data = {{"new_data", new_data}};
  std::vector<double> y_hats = first_.predict(only_data, caller).numbers();
  const std::vector<double> of_second = second_.predict(only_data, caller).numbers();
  for (std::size_t i = 0; i < y_hats.size(); i++) {
    y_hats[i] += of_second.at(i);
  }
  if (!interval) {
    return Value::numbers_of(y_hats);
  }
  const Core& first = first_.core();
  const std::vector<int>& clusters = first.forest->settings().clusters;
  return comb_intervals(y_hats, quantiles_of_errors(comb_responses(first), results_.at("y_oob").numbers(), first.forest->data().weights, clusters, level), level, !clusters.empty(), caller);
}

std::string BoostedModel::summary() const {
  const ForestModel &first = *first_.core().forest, &second = *second_.core().forest;
  std::string text = concat(comb_version(), " one-step boosted forest for regression\n", first.progress(), " trees, and ", second.progress(), " trees for their out-of-bag residuals; training data n = ", first.n(),
                            " and p = ", first.p(), "\n");
  if (!results_.has("y_oob")) {
    return text + "No errors were calculated (calculate_oob_error = FALSE).\n";
  }
  text += concat("Errors for observations that neither forest had seen, from fits without each of ", results_.at("oob_folds").as_number(), " parts of the data:\n");
  const auto column = [&](const std::string& end) {
    std::vector<double> numbers;
    for (const char* name : {"pseudo_rsq_oob", "rmse_oob", "mae_oob"}) {
      numbers.push_back(results_.at(name + end).as_number());
    }
    return comb_format([&] {
      std::vector<double> shorter;
      for (double x : numbers) {
        shorter.push_back(std::isfinite(x) ? std::strtod(significant(x, 4).c_str(), nullptr) : x);
      }
      return shorter;
    }(), 7);
  };
  text += comb_table({"  R^2", "  RMSE", "  MAE"}, {"first forest alone", "both forests"}, {column("_first"), column("")});
  const double missing = results_.at("num_oob_obs_missing").as_number();
  if (missing > 0) {
    text += concat(missing, " observations have no such prediction and do not count.\n");
  }
  if (results_.at("rmse_oob").as_number() >= results_.at("rmse_oob_first").as_number()) {
    text += "The second forest does not help here: better use the first one alone, $forests$first.\n";
  }
  return text;
}

// --- a linear part ---

namespace {

[[noreturn]] void offset_refuse_classes() { refuse("YARF_offset() is for regressions only: classes have no residuals that a forest could be fitted to. 'y' must be numeric."); }

struct OffsetOutcome {  // of the sum of the regression and a forest, out of bag
  std::vector<double> y_oob;
  OffsetErrors errors;
  OffsetCosts costs;
};

std::vector<DataColumn> offset_columns(const Core& core) { return core.columns; }

LinearColumns offset_linear_columns(const Core& core) {
  const TrainingData& data = core.forest->data();
  return LinearColumns(offset_columns(core), columns_with_missing_values(core.columns, data.X.data(), data.n));
}

}  // namespace

OffsetModel OffsetModel::fit(const Arguments& arguments, const Caller& caller) {
  const Reader read(arguments, "YARF_offset() passes '...' on to YARF(), which");
  read.also(fit_arguments());
  const Value* penalty_given = read.find("penalty");
  const int penalty_trees = read.count("penalty_trees", 50);
  read.finish();
  const bool verbose = read.flag("verbose", true), calculate = read.flag("calculate_oob_error", true), custom_cost = read.given("oob_cost_calculation_script");
  std::string penalty_for = "sum";
  double penalty = MISSING;
  if (penalty_given != nullptr) {
    if (penalty_given->is_text()) {
      penalty_for = read.choice("penalty", "sum", {"sum", "regression"});
    } else {
      if (!penalty_given->is_numeric() || penalty_given->size() != 1 || !(penalty_given->as_number() > 0)) {
        refuse("'penalty' must be \"sum\", \"regression\" or a number above 0, which may be Inf.");
      }
      penalty_for = "given";
      penalty = penalty_given->as_number();
    }
  }
  if (arguments.has("Xy")) {
    refuse("'Xy' is not supported: give 'X' and 'y', or a formula and 'data'.");
  }
  if (comb_is_false(arguments, "wait")) {
    refuse("'wait = FALSE' is not supported: the forest needs the regression first, and the out-of-bag errors need the forest.");
  }
  if (arguments.has("class_weights")) {
    refuse("'class_weights' are for a classification, and this is a regression.");
  }
  if (arguments.has("monotone")) {
    refuse("'monotone' would hold for the forest only, not for its sum with the linear part.");
  }
  if (comb_is_text(arguments.find("split_rule"), "poisson")) {
    refuse("split_rule = \"poisson\" is for counts, but the forest is fitted to residuals, which can be negative.");
  }
  if (read.flag("fit_until_convergence", false) && custom_cost) {
    refuse("'fit_until_convergence' and 'oob_cost_calculation_script' do not go together: while the forest is built, the cost would be that of the residuals, not of the sum.");
  }
  if (const Value* response = read.find("y")) {
    if (comb_is_of_classes(*response)) {
      offset_refuse_classes();
    }
  }
  Arguments of_forest = arguments;
  for (const char* name : {"penalty", "penalty_trees", "seed"}) {
    of_forest.remove(name);
  }
  of_forest.set("verbose", false);
  of_forest.set("calculate_oob_error", false);
  if (const Value* response = arguments.find("y")) {
    if (response->is_numeric()) {
      of_forest.set("y", Value::numbers_of(response->numbers()));  // no whole numbers, which would be worth a message
    }
  }
  const double seed = arguments.has("seed") ? std::trunc(read.number("seed", 0)) : draw_seed(caller);

  // the checks and the matrix of the features are those of a forest for y, which is not built
  Arguments of_whole = of_forest;
  of_whole.set("seed", Value::number(seed)).set("num_trees", 1);
  const Model whole = Model::prepare(of_whole, comb_silent(caller));
  const Core& core = whole.core();
  if (!core.is_a_regression()) {
    offset_refuse_classes();
  }
  const TrainingData& data = core.forest->data();
  const std::vector<double> y = comb_responses(core);
  const std::vector<int>& clusters = core.forest->settings().clusters;
  const std::vector<int> together = groups_that_stay(core);  // what is left out together, and not divided
  const LinearColumns columns = offset_linear_columns(core);
  const Poll poll = poll_of(caller);
  const OffsetRegression regression(data.X.data(), columns, y, data.weights, together, poll);
  of_forest.set("X", table_of(columns_with_values(core)));

  const auto forest_for = [&](const OffsetRegression::Fit& linear, Arguments with, const Caller& listener) {
    std::vector<double> residuals;
    for (std::size_t i = 0; i < y.size(); i++) {
      residuals.push_back(y[i] - linear.fitted[i]);
    }
    with.set("y", Value::numbers_of(residuals));
    Model forest = Model::fit(with, listener);
    forest.core().forest->wait(poll);
    check_output_names(forest.core());
    return forest;
  };
  const auto outcome_of = [&](const OffsetRegression::Fit& linear, const Model& forest) {
    OffsetOutcome outcome;
    outcome.y_oob = regression.out_of_bag(linear, *forest.core().forest, caller.num_threads, poll);
    outcome.errors = offset_errors(y, outcome.y_oob, data.weights);
    if (custom_cost) {
      outcome.costs = offset_costs(*forest.core().forest, y, outcome.y_oob);
    }
    return outcome;
  };

  Value penalties;
  double optimism = MISSING;
  const std::vector<char> in_first_half = half_of_rows(data.n, static_cast<std::int64_t>(seed), together);
  if (penalty_for == "regression") {
    const std::vector<double> candidates = offset_penalties(false);
    const PenaltyChoice choice = regression.best_penalty(candidates, in_first_half);
    penalty = candidates.at(static_cast<std::size_t>(choice.best));
    optimism = choice.optimism;
  } else if (penalty_for == "sum") {
    Arguments small = of_forest;
    const int num_trees = std::min(penalty_trees, read.count("num_trees", penalty_trees));
    small.set("num_trees", num_trees);
    for (const char* name : {"max_seconds", "fit_until_convergence", "tolerance", "convergence_script", "serialize"}) {
      small.remove(name);
    }
    small.set("seed", Value::number(std::fmod(seed + 1, 2147483648.0)));  // all candidates get the same samples, but not those of the final forest
    const std::vector<double> candidates = offset_penalties(true);
    std::vector<std::vector<double>> rows;  // the errors of all observations
    std::vector<double> errors;
    for (double candidate : candidates) {
      if (verbose) {
        print(caller, concat("Fitting ", num_trees, " trees with the penalty ", comb_format_one(candidate, 3), " ..."));
      }
      const OffsetRegression::Fit linear = regression.fit(candidate);
      const OffsetOutcome outcome = outcome_of(linear, forest_for(linear, small, comb_silent(caller)));
      std::vector<double> of_rows;
      for (std::size_t i = 0; i < y.size(); i++) {
        const double residual = y[i] - outcome.y_oob[i];
        of_rows.push_back(!custom_cost ? residual * residual : std::isnan(outcome.y_oob[i]) ? MISSING : outcome.costs.costs[i]);
      }
      rows.push_back(std::move(of_rows));
      errors.push_back(custom_cost ? outcome.costs.average : outcome.errors.rmse);
      if (verbose) {
        print(caller, " error: " + comb_format_one(errors.back(), 5) + " \n");
      }
    }
    if (std::all_of(errors.begin(), errors.end(), [](double x) { return std::isnan(x); })) {
      refuse("There are no out-of-bag predictions to choose the penalty by. Give a number, or penalty = \"regression\".");
    }
    penalties = Value::list().add("penalty", Value::numbers_of(candidates)).add("error", Value::numbers_of(errors));
    const PenaltyChoice choice = choose_penalty(rows, custom_cost ? std::vector<double>() : data.weights, in_first_half);
    penalty = candidates.at(static_cast<std::size_t>(choice.best));
    optimism = choice.optimism;
  }
  if (verbose) {
    print(caller, "Fitting the forest to the residuals for the penalty " + comb_format_one(penalty, 3) + " ...");
  }
  const OffsetRegression::Fit linear = regression.fit(penalty);
  OffsetModel model;
  of_forest.set("seed", Value::number(seed));
  model.forest_ = forest_for(linear, of_forest, caller);
  model.forest_.core().used.set("calculate_oob_error", Value::flag(calculate)).set("wait", Value::flag(true));
  model.forest_.core().used.set("part_of", Value::text("YARF_offset"));  // see Model::update()
  if (verbose) {
    print(caller, "done.\n");
  }
  Results& results = model.results_;
  std::vector<double> coefficients = {linear.part.intercept()};
  coefficients.insert(coefficients.end(), linear.part.coefficients.begin(), linear.part.coefficients.end());
  std::vector<std::string> names = {"(Intercept)"};
  const std::vector<std::string> of_columns = columns.names();
  names.insert(names.end(), of_columns.begin(), of_columns.end());
  results.add("coefficients", Value::numbers_of(coefficients).set_names(names));
  results.add("penalty", Value::number(penalty));
  results.add("penalty_for", Value::text(penalty_for));
  results.add("penalties", penalties);
  results.add("linear", Value::list().add("constant", Value::number(linear.part.constant)).add("means", Value::numbers_of(linear.part.means)).add("coefficients", Value::numbers_of(linear.part.coefficients))
                            .add("indicators", Value::array(Value::Kind::INDEX, columns.with_indicator())).add("columns", table_of(core.columns)));
  results.add("n", Value::whole(data.n));
  results.add("y", Value::numbers_of(y));
  results.add("weights", Value::numbers_of(data.weights));
  results.add("clusters", Value::array(Value::Kind::INDEX, clusters));
  if (calculate) {
    const OffsetOutcome outcome = outcome_of(linear, model.forest_);
    std::vector<double> residuals;
    for (std::size_t i = 0; i < y.size(); i++) {
      residuals.push_back(y[i] - outcome.y_oob[i]);
    }
    results.add("y_oob", Value::numbers_of(outcome.y_oob));
    results.add("residuals", Value::numbers_of(residuals));
    results.add("num_oob_obs_missing", Value::whole(outcome.errors.num_missing));
    results.add("pseudo_rsq_oob", Value::number(outcome.errors.r_squared));
    results.add("rmse_oob", Value::number(outcome.errors.rmse));
    results.add("mae_oob", Value::number(outcome.errors.mae));
    results.add("y_linear_oob", Value::numbers_of(linear.without));
    results.add("rmse_linear_oob", Value::number(offset_errors(y, linear.without, data.weights).rmse));
    if (custom_cost) {
      results.add("y_oob_costs", Value::numbers_of(outcome.costs.costs));
      results.add("y_oob_total_cost", Value::number(outcome.costs.total));
      results.add("y_oob_average_cost", Value::number(outcome.costs.average));
      results.add("y_oob_median_cost", Value::number(outcome.costs.median));
    }
    if (penalty_for != "given") {  // the same observations chose the penalty and judge it
      if (custom_cost && penalty_for == "sum") {
        results.add("y_oob_average_cost_corrected", Value::number(outcome.costs.average + optimism));
      } else {
        results.add("rmse_oob_corrected", Value::number(std::sqrt(outcome.errors.rmse * outcome.errors.rmse + optimism)));
      }
    }
  }
  return model;
}

OffsetModel OffsetModel::assemble(Model forest, Results results) {
  OffsetModel model;
  model.forest_ = std::move(forest);
  model.results_ = std::move(results);
  return model;
}

Value OffsetModel::predict(const Arguments& arguments, const Caller& caller) const {
  const Reader read(arguments, "predict() for a YARF_offset model");
  const Value& new_data = comb_new_data(read);
  const std::string type = read.choice("type", "response", {"response", "linear", "forest"});
  const bool interval = read.choice("interval", "none", {"none", "oob"}) == "oob";
  const double level = comb_level(read, interval);
  read.finish();
  const Core& core = forest_.core();
  if (interval) {
    if (type != "response") {
      refuse("An 'interval' is only for type = \"response\".");
    }
    if (!results_.has("y_oob")) {
      refuse("Intervals need the out-of-bag predictions, which a model with calculate_oob_error = FALSE does not have.");
    }
    if (core.has_script("prepare_tree")) {
      refuse("There are no intervals from out-of-bag errors with a 'prepare_tree_script', which can make trees depend on each other, so that a tree without an observation still knows its response.");
    }
  }
  const Value X = forest_.new_features(new_data, caller, true);
  const int n = X.dim().empty() ? 0 : X.dim()[0];
  std::vector<double> predictions(static_cast<std::size_t>(n), 0.0);
  const auto add = [&](const std::vector<double>& more) {
    for (std::size_t i = 0; i < predictions.size(); i++) {
      predictions[i] += more[i];
    }
  };
  if (type != "forest") {
    const Value& linear = results_.at("linear");
    LinearPart part;
    part.constant = linear.at("constant").as_number();
    part.means = linear.at("means").numbers();
    part.coefficients = linear.at("coefficients").numbers();
    add(linear_predictions(part, offset_linear_columns(core), X.numbers().data(), n));
  }
  if (type != "linear") {
    add(core.forest->predict(X.numbers().data(), n, caller.num_threads, poll_of(caller)));
  }
  if (!interval) {
    return Value::numbers_of(predictions);
  }
  std::vector<int> clusters;
  for (double cluster : results_.at("clusters").numbers()) {
    clusters.push_back(static_cast<int>(cluster));
  }
  return comb_intervals(predictions, quantiles_of_errors(results_.at("y").numbers(), results_.at("y_oob").numbers(), results_.at("weights").numbers(), clusters, level), level, !clusters.empty(), caller);
}

std::string OffsetModel::summary() const {
  const double penalty = results_.at("penalty").as_number();
  const std::string penalty_for = results_.at("penalty_for").as_text();
  std::string text = concat("Ridge regression with a forest for its residuals\ntraining data n = ", results_.at("n").as_number(), " with ", results_.at("linear").at("means").size(),
                            " columns in the regression, and ", forest_.core().forest->progress(), " trees\npenalty: ", comb_format_one(penalty, 3),
                            std::isinf(penalty) ? " (there is no linear part, so this is a forest)" : "",
                            penalty_for == "sum" ? " chosen for the sum" : penalty_for == "regression" ? " chosen for the regression alone" : " as given", " \n");
  if (!results_.has("y_oob")) {
    return text + "There are no out-of-bag errors, as calculate_oob_error = FALSE.\n";
  }
  const double missing = results_.at("num_oob_obs_missing").as_number();
  text += concat("Out-of-bag errors, from what has not seen the ", results_.at("clusters").size() > 0 ? "cluster of the " : "", "observation", missing > 0 ? concat(" (", missing, " missing)") : "", ":\n");
  const auto corrected = [&](const char* name) {
    return results_.has(name) ? " (or " + significant(results_.at(name).as_number(), 4) + " corrected for the choice of the penalty)" : std::string();
  };
  const auto number = [&](const char* name, int decimals) { return rounded(results_.at(name).as_number(), decimals); };
  if (results_.has("y_oob_costs")) {
    text += "  your cost, average: " + number("y_oob_average_cost", 5) + corrected("y_oob_average_cost_corrected") + " \n";
  }
  text += "  R^2: " + number("pseudo_rsq_oob", 5) + " \n";
  text += "  RMSE: " + number("rmse_oob", 3) + corrected("rmse_oob_corrected") + " \n";
  text += "  MAE: " + number("mae_oob", 3) + " \n";
  return text + "  RMSE of the linear part alone: " + number("rmse_linear_oob", 3) + " \n";
}

// --- random effects ---

namespace {

// the columns of X that have a random slope, one after the other
std::vector<double> mixed_slopes(const Value& X, const std::vector<std::string>& random, const std::vector<char>& rows) {
  std::vector<std::string> unknown;
  for (const std::string& name : random) {
    if (X.find(name) == nullptr) {
      unknown.push_back(name);
    }
  }
  if (!unknown.empty()) {
    refuse("'random' has what is no column of X: ", joined(unknown), ". The intercept is always random.");
  }
  std::vector<double> slopes;
  for (const std::string& name : random) {
    const Value& column = X.at(name);
    if (!column.is_numeric()) {
      refuse("A random slope needs numbers, and '", name, "' has none. For a factor, add a column of X with 0 and 1.");
    }
    for (std::size_t i = 0; i < column.size(); i++) {
      if (rows.at(i) != 0 && !std::isfinite(column.numbers()[i])) {
        refuse("'", name, "' has missing or infinite values, so it cannot have a random slope.");
      }
      slopes.push_back(rows.at(i) != 0 ? column.numbers()[i] : 0.0);
    }
  }
  return slopes;
}

// the average of the custom cost of the known predictions for the responses that the model has; NaN if there are none
double mixed_average_cost(ForestModel& model, const std::vector<double>& y_hat) {
  const std::vector<double> costs = model.oob_costs(y_hat, 1, nullptr);
  double sum = 0;
  int num_known = 0;
  for (std::size_t i = 0; i < y_hat.size(); i++) {
    if (!is_missing(y_hat[i])) {
      sum += costs[i];
      num_known++;
    }
  }
  return num_known == 0 ? MISSING : sum / num_known;
}

double mixed_rmse(const std::vector<double>& y, const std::vector<double>& y_hat) {
  std::vector<double> squares;
  for (std::size_t i = 0; i < y.size(); i++) {
    const double error = y[i] - y_hat[i];
    if (!std::isnan(error)) {
      squares.push_back(error * error);
    }
  }
  return squares.empty() ? MISSING : std::sqrt(comb_mean_of_known(squares));
}

}  // namespace

MixedModel MixedModel::fit(const Arguments& arguments, const Caller& caller) {
  const Reader read(arguments, "Neither YARF_mixed() nor YARF()");
  read.also(fit_arguments());
  read.also({"random", "sample_clusters", "min_iterations", "max_iterations", "em_tolerance", "em_steps", "num_folds"});
  read.finish();
  const std::vector<std::pair<const char*, const char*>> reasons = {
      {"Xy", "give 'X' and 'y'"},
      {"weights", "the likelihood of the random effects is that of observations which all count the same"},
      {"class_weights", "there are no classes, as this is a regression"},
      {"allow_missingness_in_y", "observations without a response are always left out"},
      {"max_seconds", "each iteration needs a forest with the same number of trees"},
      {"wait", "every iteration waits for its forest"}};
  const std::string in_time = time_argument(arguments.all());
  if (!in_time.empty()) {
    refuse("YARF_mixed() does not take '", in_time, "': its errors come from fits without a random part of the observations, whose neighbors in time would stay.");
  }
  for (const auto& reason : reasons) {
    if (arguments.has(reason.first) && (std::string(reason.first) != "wait" || comb_is_false(arguments, "wait"))) {
      refuse("YARF_mixed() does not take '", reason.first, "': ", reason.second, ".");
    }
  }
  if (comb_is_text(arguments.find("split_rule"), "poisson")) {
    refuse("split_rule = \"poisson\" is for responses that are not negative. The forest is fitted to the responses without the random effects, which can be negative.");
  }
  if (arguments.has("output_names")) {
    refuse("'output_names' is for predictions with several numbers, but random effects are added to one.");
  }
  const Value *X = read.find("X"), *y_given = read.find("y"), *clusters_given = read.find("clusters");
  if (X == nullptr || !X->is_list() || X->size() == 0 || num_rows(*X) == 0) {
    refuse("'X' must be a table with at least one row and one column.");
  }
  if (y_given == nullptr || !y_given->is_numeric()) {
    refuse("'y' must be numeric: YARF_mixed() is for regressions only, as its random effects are added to the predictions of the forest.");
  }
  const std::size_t n = static_cast<std::size_t>(num_rows(*X));
  if (y_given->size() != n) {
    refuse("The number of responses must be equal to the number of observations in the training data.");
  }
  const bool sample_clusters = read.flag("sample_clusters", false);
  MixedOptions options;
  options.max_iterations = read.count("max_iterations", 50);
  options.min_iterations = read.count("min_iterations", 6);
  if (read.given("min_iterations") && options.min_iterations > options.max_iterations) {
    refuse("'min_iterations' must be at most 'max_iterations'.");
  }
  options.tolerance = read.above_0("em_tolerance", 0.001);
  options.em_steps = read.count("em_steps", 1000);
  options.num_folds = read.count("num_folds", 5, 0);
  if (options.num_folds == 1 || options.num_folds == 2) {
    refuse("'num_folds' must be 0 or at least 3.");
  }
  DataColumn all_groups;
  bool right = clusters_given != nullptr && !clusters_given->is_list() && clusters_given->size() == n;
  if (right) {
    all_groups = comb_groups(*clusters_given, "clusters");
    right = std::none_of(all_groups.values.begin(), all_groups.values.end(), [](double x) { return is_missing(x); });
  }
  if (!right) {
    refuse("'clusters' must be a vector or factor with a value for each of the ", n, " observations, none of them missing.");
  }
  const std::vector<double>& y = y_given->numbers();
  std::vector<char> kept(n, 1);
  bool all_kept = true;
  for (std::size_t i = 0; i < n; i++) {
    if (std::isinf(y[i])) {
      refuse("The responses must be finite.");
    }
    if (std::isnan(y[i])) {
      kept[i] = 0;
      all_kept = false;
    }
  }
  std::vector<int> kept_rows;
  for (std::size_t i = 0; i < n; i++) {
    if (kept[i] != 0) {
      kept_rows.push_back(static_cast<int>(i));
    }
  }
  if (!all_kept) {
    for (const char* name : {"bootstrap_indices", "other_indices"}) {
      if (arguments.has(name)) {
        refuse("Observations without a response are left out, so '", name, "' would have the numbers of other rows. Please leave them out yourself.");
      }
    }
  }
  Arguments of_forest = arguments;
  for (const char* name : {"random", "sample_clusters", "min_iterations", "max_iterations", "em_tolerance", "em_steps", "num_folds", "clusters"}) {
    of_forest.remove(name);
  }
  for (const char* name : {"X", "y", "strata", "Xother"}) {
    if (!all_kept && arguments.has(name)) {
      of_forest.set(name, comb_rows_of(*arguments.find(name), kept));
    }
  }
  of_forest.set("y", Value::numbers_of(of_forest.find("y")->numbers()));
  DataColumn groups = comb_groups(value_of(all_groups), "clusters");
  std::vector<double> codes;
  for (std::size_t i = 0; i < n; i++) {
    if (kept[i] != 0) {
      codes.push_back(groups.values[i]);
    }
  }
  groups.values = codes;
  drop_unused_levels(groups);
  std::vector<std::string> random = read.texts("random");
  if (std::set<std::string>(random.begin(), random.end()).size() != random.size()) {
    refuse("'random' has a column twice.");
  }
  const Value& known_X = *of_forest.find("X");
  options.slopes = mixed_slopes(known_X, random, std::vector<char>(static_cast<std::size_t>(num_rows(known_X)), 1));
  options.num_slopes = static_cast<int>(random.size());
  if (groups.levels.size() < 2) {
    refuse("There must be at least two 'clusters' with known responses, or nothing is known about how much clusters differ.");
  }
  if (options.num_folds > 0 && (arguments.has("bootstrap_indices") || arguments.has("other_indices"))) {
    refuse("With 'bootstrap_indices' or 'other_indices', no forests can be fitted to a part of the observations, as the errors need. Set num_folds = 0 to do without them.");
  }
  for (double code : groups.values) {
    options.clusters.push_back(static_cast<int>(code) - 1);
  }
  if (sample_clusters) {
    of_forest.set("clusters", value_of(groups));
  }
  const bool verbose = read.flag("verbose", true);
  MixedModel mixed;
  mixed.forest_ = Model::prepare(of_forest, caller);
  Core& core = mixed.forest_.core();
  options.seed = core.seed;
  int fold = -1;
  yarf::MixedModel fit = fit_mixed(*core.forest, options, [&](int of_fold, const MixedIteration& iteration) {
    if (!verbose) {
      return;
    }
    if (of_fold != fold) {
      print(caller, concat("Without fold ", of_fold + 1, " of ", options.num_folds, " ...\n"));
      fold = of_fold;
    }
    print(caller, "  -2 log-likelihood: " + comb_format_one(iteration.deviance, 7) + "  residual variance: " + comb_format_one(iteration.residual_variance, 7) + " \n");
  }, caller.num_threads, poll_of(caller));
  std::vector<double> costs;
  if (options.num_folds > 0 && core.forest->has_oob_cost()) {
    costs = {mixed_average_cost(*core.forest, fit.known_cluster), mixed_average_cost(*core.forest, fit.new_cluster)};
  }
  core.forest = std::move(fit.forest);
  core.used.set("part_of", Value::text("YARF_mixed"));  // see Model::update()

  const int q = fit.effects.num_effects;
  std::vector<std::string> effects = {"(Intercept)"};
  effects.insert(effects.end(), random.begin(), random.end());
  Results& results = mixed.results_;
  results.add("rows", Value::array(Value::Kind::INDEX, kept_rows));  // of the data, which the forest has: those with a response
  results.add("random_effects", comb_matrix(fit.effects.values, q, groups.levels, effects));
  results.add("covariance", comb_matrix(fit.effects.covariance, q, effects, effects));
  results.add("residual_variance", Value::number(fit.effects.residual_variance));
  results.add("random", random.empty() ? Value() : Value::texts_of(random));
  results.add("y", Value::numbers_of(y));
  results.add("clusters", value_of(all_groups));
  results.add("sample_clusters", Value::flag(sample_clusters));
  results.add("num_folds", Value::whole(options.num_folds));
  results.add("converged", Value::flag(fit.converged));
  results.add("num_iterations", Value::whole(static_cast<double>(fit.history.size())));
  std::vector<double> deviances, glls, residual_variances, steps;
  std::vector<std::vector<double>> variances(static_cast<std::size_t>(q));
  for (const MixedIteration& iteration : fit.history) {
    deviances.push_back(iteration.deviance);
    glls.push_back(iteration.gll);
    residual_variances.push_back(iteration.residual_variance);
    steps.push_back(iteration.num_steps);
    for (std::size_t j = 0; j < variances.size(); j++) {
      variances[j].push_back(iteration.variances[j]);
    }
  }
  Value history = Value::list().add("deviance", Value::numbers_of(deviances)).add("gll", Value::numbers_of(glls)).add("residual_variance", Value::numbers_of(residual_variances));
  for (std::size_t j = 0; j < variances.size(); j++) {
    history.add(effects[j], Value::numbers_of(variances[j]));
  }
  history.add("em_steps", Value::array(Value::Kind::WHOLE, steps));
  results.add("history", history);
  if (options.num_folds > 0) {
    const std::vector<std::string> kinds = {"known_cluster", "new_cluster"};
    Value y_oob = Value::list();
    std::vector<double> rmse;
    for (std::size_t k = 0; k < 2; k++) {
      const std::vector<double>& of_kept = k == 0 ? fit.known_cluster : fit.new_cluster;
      std::vector<double> y_hat(n, MISSING);
      for (std::size_t i = 0, r = 0; i < n; i++) {
        if (kept[i] != 0) {
          y_hat[i] = of_kept.at(r++);
        }
      }
      rmse.push_back(mixed_rmse(y, y_hat));
      y_oob.add(kinds[k], Value::numbers_of(y_hat));
    }
    results.add("y_oob", y_oob);
    results.add("rmse_oob", Value::numbers_of(rmse).set_names(kinds));
    if (!costs.empty()) {
      results.add("cost_oob", Value::numbers_of(costs).set_names(kinds));
    }
  }
  if (!fit.converged) {
    warn(caller, concat("The algorithm did not converge within ", options.max_iterations,
                        " iterations: the log-likelihood or a variance still changed by more than allowed, and by more than by chance. See the component 'history', and give a larger 'max_iterations' or 'em_tolerance', or more trees."));
  } else if (fit.num_folds_converged < options.num_folds) {
    warn(caller, concat("The algorithm did not converge for ", options.num_folds - fit.num_folds_converged, " of the ", options.num_folds,
                        " folds, whose predictions the errors come from. A larger 'max_iterations' can help."));
  }
  if (fit.num_without_prediction > 0) {
    warn(caller, concat(fit.num_without_prediction, " observations are in the samples of all trees, so they have no out-of-bag prediction and do not count for the random effects. More trees help."));
  }
  return mixed;
}

MixedModel MixedModel::assemble(Model forest, Results results) {
  MixedModel model;
  model.forest_ = std::move(forest);
  model.results_ = std::move(results);
  return model;
}

Value MixedModel::predict(const Arguments& arguments, const Caller& caller) const {
  const Reader read(arguments, "predict() for a YARF_mixed model");
  const Value& new_data = comb_new_data(read);
  const bool random_effects = read.flag("random_effects", true);
  const Value* clusters = read.find("clusters");
  read.finish();
  const std::size_t n = static_cast<std::size_t>(num_rows(new_data));
  if (clusters == nullptr) {
    if (random_effects) {
      refuse("Please give the 'clusters' of the new observations, NA for new clusters. For predictions without random effects, set random_effects = FALSE.");
    }
  } else {
    if (!random_effects) {
      refuse("'clusters' have no effect with random_effects = FALSE.");
    }
    if (clusters->is_list() || (clusters->size() != 1 && clusters->size() != n)) {
      refuse("'clusters' must have one value, or one for each of the ", n, " rows of 'new_data'.");
    }
  }
  Value fixed = forest_.predict({{"new_data", new_data}}, caller);
  if (fixed.size() != n) {
    refuse("Rows with missing values have no prediction, as the forest was built with use_missing_data = FALSE. Please leave them out.");
  }
  if (!random_effects) {
    return fixed;
  }
  const Value& effects = results_.at("random_effects");
  const std::vector<std::string>& known_names = effects.names_along(0);
  const DataColumn groups = comb_groups(*clusters, "clusters");
  std::vector<int> numbers;
  std::vector<char> known;
  bool any_given = false;
  for (std::size_t i = 0; i < n; i++) {
    const double code = groups.values[groups.values.size() == 1 ? 0 : i];
    int number = -1;
    if (!is_missing(code)) {
      any_given = true;
      const auto found = std::find(known_names.begin(), known_names.end(), groups.levels[static_cast<std::size_t>(code) - 1]);
      number = found == known_names.end() ? -1 : static_cast<int>(found - known_names.begin());
    }
    numbers.push_back(number);
    known.push_back(number >= 0 ? 1 : 0);
  }
  const bool any_known = std::find(known.begin(), known.end(), 1) != known.end();
  if (!any_known && any_given) {
    warn(caller, "None of the 'clusters' is in the training data, so the predictions have no random effects.");
  }
  const std::vector<std::string> random = results_.has("random") ? results_.at("random").texts() : std::vector<std::string>();
  RandomEffects of_clusters;
  of_clusters.num_effects = effects.dim().at(1);
  of_clusters.values = effects.numbers();
  const std::vector<double> part = random_part(of_clusters, numbers, any_known ? mixed_slopes(new_data, random, known) : std::vector<double>(n * random.size(), 0.0));
  for (std::size_t i = 0; i < n; i++) {
    fixed.numbers()[i] += part[i];
  }
  return fixed;
}

std::string MixedModel::summary() const {
  const Core& core = forest_.core();
  const Value &effects = results_.at("random_effects"), &covariance = results_.at("covariance");
  const std::size_t n = static_cast<std::size_t>(core.forest->n()), all = results_.at("y").size();
  std::string text = concat(comb_version(), ", mixed-effects forest for regression\n", core.used.at("num_trees").as_number(), " trees, training data n = ", n, " and p = ", core.forest->p(), " in ", effects.dim().at(0),
                            " clusters", n < all ? concat(" (", all - n, " observations without a response left out)") : "", "\n",
                            results_.at("converged").as_flag() ? "Converged after " : "Did NOT converge in ", results_.at("num_iterations").as_number(), " iterations.\nVariances:\n");
  const std::size_t q = static_cast<std::size_t>(covariance.dim().at(0));
  const std::vector<std::string>& names = covariance.names_along(0);
  std::vector<double> variances, deviations;
  for (std::size_t j = 0; j < q; j++) {
    variances.push_back(covariance.numbers()[j * q + j]);
    deviations.push_back(variances[j] > 0 ? std::sqrt(variances[j]) : MISSING);
  }
  variances.push_back(results_.at("residual_variance").as_number());
  std::vector<std::string> of_variances = names;
  of_variances.push_back("residual");
  text += comb_named_numbers(variances, of_variances, 4);
  if (q > 1) {
    std::vector<std::vector<std::string>> columns;  // a matrix has its decimals by columns
    for (std::size_t j = 0; j < q; j++) {
      std::vector<double> correlations;
      for (std::size_t i = 0; i < q; i++) {
        correlations.push_back(covariance.numbers()[j * q + i] / deviations[i] / deviations[j]);
      }
      columns.push_back(comb_format(correlations, 3));
    }
    text += "Correlations of the random effects:\n" + comb_table(names, names, columns);
  }
  if (!results_.has("rmse_oob")) {
    return text + "The errors for new data are unknown, as 'num_folds' is 0.\n";
  }
  const std::vector<double>& rmse = results_.at("rmse_oob").numbers();
  text += concat("RMSE for observations that the model did not see (", results_.at("num_folds").as_number(), " folds):\n  of known clusters: ", comb_format_one(rmse.at(0), 4), " \n  of new clusters:   ",
                 comb_format_one(rmse.at(1), 4), " \n");
  if (results_.has("cost_oob")) {
    const std::vector<double>& costs = results_.at("cost_oob").numbers();
    text += "Average of your custom cost: " + comb_format_one(costs.at(0), 4) + " and " + comb_format_one(costs.at(1), 4) + "\n";
  }
  return text;
}

// --- local linear forests ---

namespace {

// The numeric columns of the data (from 0, ascending) that may have slopes, by their names; nullptr: all
std::vector<int> local_columns(const Core& core, const Value* features) {
  const std::vector<std::string> names = core.column_names();
  std::vector<int> columns;
  if (features == nullptr) {
    for (std::size_t j = 0; j < names.size(); j++) {
      if (!core.columns[j].is_factor) {
        columns.push_back(static_cast<int>(j));
      }
    }
    if (columns.empty()) {
      refuse("No column is numeric, so there is nothing that a slope could be for.");
    }
    return columns;
  }
  if (!features->is_text() || features->size() == 0 || std::set<std::string>(features->texts().begin(), features->texts().end()).size() != features->size()) {
    refuse("'features' must be names of columns, each once.");
  }
  std::vector<std::string> unknown, factors;
  for (const std::string& name : features->texts()) {
    const auto found = std::find(names.begin(), names.end(), name);
    if (found == names.end()) {
      unknown.push_back("'" + name + "'");
    } else if (core.columns[static_cast<std::size_t>(found - names.begin())].is_factor) {
      factors.push_back("'" + name + "'");
    } else {
      columns.push_back(static_cast<int>(found - names.begin()));
    }
  }
  if (!unknown.empty()) {
    refuse("The model has no column ", joined(unknown), " for the local regressions.");
  }
  if (!factors.empty()) {
    refuse("The local regressions are for numeric columns only, and not for the factor(s) ", joined(factors), ".");
  }
  std::sort(columns.begin(), columns.end());
  return columns;
}

double local_num_nodes(const Core& core) {
  double sum = 0;
  for (int t = 0; t < core.forest->num_trees(); t++) {
    sum += core.forest->completed(t) ? core.forest->shape_of(t).num_nodes : 0;
  }
  return sum;
}

// a warning if the forest predicts by something that plays no role for its weights
void local_warn_of_unused(const Core& core, const Caller& caller) {
  std::vector<std::string> unused;
  for (const char* hook : {"node_assign", "leaf_predict", "aggregation"}) {
    if (core.has_script(hook)) {
      unused.push_back(std::string("what your ") + custom_function_spec(hook).argument + " predicts");
    }
  }
  if (core.has_script("prepare_tree")) {
    unused.push_back("the responses that your prepare_tree_script may give to trees");
  }
  if (core.forest->settings().shrink_lambda > 0) {
    unused.push_back("the shrinkage of YARF_shrink()");
  }
  if (core.forest->settings().split_rule == SplitRule::ABSOLUTE) {
    unused.push_back("the medians of split_rule = \"absolute\"");
  }
  if (!unused.empty()) {
    warn(caller, "The local regressions use the responses themselves, with the weights that the trees give to them. They do not use " + joined(unused, " and ") + ".");
  }
}

}  // namespace

LocalLinearModel LocalLinearModel::assemble(Model forest, Results results) {
  LocalLinearModel model;
  model.forest_ = std::move(forest);
  model.results_ = std::move(results);
  return model;
}

LocalLinearModel LocalLinearModel::fit(const Model& forest, const Arguments& arguments, const Caller& caller) {
  Core& core = forest.core();
  const Reader read(arguments, "YARF_local_linear()");
  LocalLinearOptions options;
  options.stepwise = read.flag("stepwise", false);
  const Value *penalty = read.find("penalty"), *features = read.find("features");
  read.finish();
  if (!core.is_a_regression()) {
    refuse("YARF_local_linear() is for regressions only, and this model is a classification: classes have no slopes.");
  }
  const bool chosen = penalty == nullptr || comb_is_text(penalty, "oob");
  if (!chosen) {
    if (!penalty->is_numeric() || penalty->size() != 1 || !(penalty->as_number() >= 1e-8)) {
      refuse("'penalty' must be \"oob\" or a number of at least 1e-8, which may be Inf.");
    }
    options.penalty = penalty->as_number();
  }
  completed_trees(core);  // or an error
  if (!core.forest->settings().monotone.empty()) {
    refuse("The slopes of the local regressions do not keep to 'monotone', so a model with it cannot have them.");
  }
  local_warn_of_unused(core, caller);
  options.features = features_of_columns(core, local_columns(core, features));
  const bool custom_cost = core.has_script("oob_cost");
  const LocalLinearFit found = fit_local_linear(*core.forest, options, custom_cost, caller.num_threads, poll_of(caller));
  const TrainingData& data = core.forest->data();
  const std::vector<double> y(data.y.data(), data.y.data() + data.y.size());
  const OffsetErrors errors = offset_errors(y, found.y_hat, data.weights);
  std::vector<std::string> names;
  for (int feature : found.features) {
    names.push_back(core.columns[static_cast<std::size_t>(core.of_column[static_cast<std::size_t>(feature)])].name);
  }
  std::vector<double> residuals = y;
  for (std::size_t i = 0; i < y.size(); i++) {
    residuals[i] -= found.y_hat[i];
  }
  Results results = Value::list();
  results.add("features", Value::texts_of(names))
      .add("penalty", Value::number(found.penalty))
      .add("penalties", chosen ? Value::list().add("penalty", Value::numbers_of(found.penalties)).add("error", Value::numbers_of(found.errors)) : Value())
      .add("stepwise", Value::flag(options.stepwise))
      .add("n", Value::whole(data.n))
      .add("y", Value::numbers_of(y))
      .add("weights", Value::numbers_of(data.weights))
      .add("clusters", Value::array(Value::Kind::INDEX, core.forest->settings().clusters))
      .add("num_nodes", Value::number(local_num_nodes(core)))
      .add("y_oob", Value::numbers_of(found.y_hat))
      .add("residuals", Value::numbers_of(residuals))
      .add("num_oob_obs_missing", Value::whole(errors.num_missing))
      .add("pseudo_rsq_oob", Value::number(errors.r_squared))
      .add("rmse_oob", Value::number(errors.rmse))
      .add("mae_oob", Value::number(errors.mae))
      .add("rmse_forest_oob", Value::number(offset_errors(y, found.y_hat_mean, data.weights).rmse));
  double average = MISSING;
  if (custom_cost) {
    const OffsetCosts costs = offset_costs(*core.forest, y, found.y_hat);
    average = costs.average;
    results.add("y_oob_costs", Value::numbers_of(costs.costs)).add("y_oob_total_cost", Value::number(costs.total)).add("y_oob_average_cost", Value::number(costs.average)).add("y_oob_median_cost", Value::number(costs.median));
  }
  if (chosen && custom_cost) {  // the same observations chose the penalty and judge it
    results.add("y_oob_average_cost_corrected", Value::number(average + found.optimism));
  } else if (chosen) {
    results.add("rmse_oob_corrected", Value::number(std::sqrt(errors.rmse * errors.rmse + found.optimism)));
  }
  return assemble(forest, results);
}

Value LocalLinearModel::predict(const Arguments& arguments, const Caller& caller) const {
  const Reader read(arguments, "predict() for a YARF_local_linear model");
  const Value& new_data = comb_new_data(read);
  const std::string type = read.choice("type", "response", {"response", "forest", "slopes"});
  const bool interval = read.choice("interval", "none", {"none", "oob"}) == "oob";
  const double level = comb_level(read, interval);
  read.finish();
  const Core& core = forest_.core();
  if (interval && type != "response") {
    refuse("An 'interval' is only for type = \"response\".");
  }
  if (interval && core.has_script("prepare_tree")) {
    refuse("There are no intervals from out-of-bag errors with a 'prepare_tree_script', which can make trees depend on each other, so that a tree without an observation still knows its response.");
  }
  if (type == "forest") {
    return forest_.predict(Arguments().set("new_data", new_data), caller);
  }
  if (local_num_nodes(core) != results_.at("num_nodes").as_number()) {
    refuse("The trees of the forest were changed after YARF_local_linear(), so the penalty and the out-of-bag errors are not theirs. Call it again.");
  }
  const Value X = forest_.new_features(new_data, caller, true);
  const int n = X.dim()[0];
  const std::vector<std::string>& names = results_.at("features").texts();
  const std::vector<int> features = names.empty() ? std::vector<int>() : features_of_columns(core, local_columns(core, &results_.at("features")));
  LocalLinearPredictions found = local_linear_predictions(*core.forest, X.numbers().data(), n, features, results_.at("penalty").as_number(), caller.num_threads, poll_of(caller));
  if (type == "slopes") {
    return Value::numbers_of(std::move(found.slopes)).set_dim({n, static_cast<int>(names.size())}, {{}, names});
  }
  if (!interval) {
    return Value::numbers_of(std::move(found.y_hat));
  }
  const std::vector<int>& clusters = core.forest->settings().clusters;
  return comb_intervals(found.y_hat, quantiles_of_errors(results_.at("y").numbers(), results_.at("y_oob").numbers(), results_.at("weights").numbers(), clusters, level), level, !clusters.empty(), caller);
}

std::string LocalLinearModel::summary() const {
  const double penalty = results_.at("penalty").as_number(), missing = results_.at("num_oob_obs_missing").as_number();
  const auto corrected = [&](const char* name) { return results_.has(name) ? " (or " + significant(results_.at(name).as_number(), 4) + " corrected for the choice of the penalty)" : std::string(); };
  const auto number = [&](const char* name, int decimals) { return rounded(results_.at(name).as_number(), decimals); };
  return concat("Local linear forest: a ridge regression for each prediction, with the weights of a forest\ntraining data n = ", results_.at("n").as_number(), " with ", results_.at("features").size(), " features in the regressions ",
                results_.at("stepwise").as_flag() ? "(chosen by forward selection) " : "", "and ", forest_.core().forest->progress(), " trees\npenalty: ", comb_format_one(penalty, 3),
                std::isinf(penalty) ? " (there are no slopes, so this is a forest)" : "", results_.has("penalties") ? " chosen by the out-of-bag error" : " as given", " \nOut-of-bag errors", missing > 0 ? concat(" (", missing, " missing)") : "",
                ":\n", results_.has("y_oob_costs") ? "  your cost, average: " + number("y_oob_average_cost", 5) + corrected("y_oob_average_cost_corrected") + " \n" : "", "  R^2: ", number("pseudo_rsq_oob", 5), " \n  RMSE: ",
                number("rmse_oob", 3), corrected("rmse_oob_corrected"), " \n  MAE: ", number("mae_oob", 3), " \n  RMSE without slopes, as in a forest: ", number("rmse_forest_oob", 3), " \n");
}

}  // namespace api
}  // namespace yarf
