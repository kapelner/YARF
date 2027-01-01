// YARF_counts(): see yarf_models.hpp, and yarf_counts.h for the numbers
#include "yarf_forest.h"

#include "yarf_api_internal.hpp"
#include "yarf_counts.h"
#include "yarf_errors.h"
#include "yarf_models.hpp"
#include "yarf_oob.h"

#include <cmath>

namespace yarf {
namespace api {

namespace {

// is this argument one flag with this value?
bool counts_is(const Arguments& arguments, const char* name, bool value) {
  const Value* found = arguments.find(name);
  return found != nullptr && found->kind() == Value::Kind::FLAG && found->size() == 1 && found->numbers()[0] == (value ? 1 : 0);
}

// the arguments for both forests with those for one of them in their place
Arguments counts_with(Arguments arguments, const Value& changes) {
  for (std::size_t k = 0; k < changes.size(); k++) {
    arguments.set(changes.names()[k], changes.items()[k]);
  }
  return arguments;
}

// zero or counts: a list of arguments of YARF()
void counts_check_list(const Value& list, const std::string& where) {
  if (!list.is_list()) {
    refuse("'", where, "' must be a list of arguments of YARF().");
  }
  const std::vector<std::string>& names = list.names();
  if (std::any_of(names.begin(), names.end(), [](const std::string& name) { return name.empty(); }) || std::set<std::string>(names.begin(), names.end()).size() != list.size()) {
    refuse("All arguments in '", where, "' need their names, each once.");
  }
  std::vector<std::string> unknown;
  for (const std::string& name : names) {
    if (name != "data" && std::find(fit_arguments().begin(), fit_arguments().end(), name) == fit_arguments().end()) {
      unknown.push_back("'" + name + "'");
    }
  }
  if (!unknown.empty()) {
    refuse("YARF_counts() passes '", where, "' on to YARF(), which has no argument ", joined(unknown), ".");
  }
  static const std::set<std::string> for_data = {"X", "y", "Xy", "data", "weights", "clusters", "allow_missingness_in_y", "calculate_oob_error", "seed", "verbose"};
  for (const std::string& name : names) {
    if (for_data.count(name) > 0) {
      refuse("'", name, "' is for the whole model, so it cannot be in 'zero' or 'counts'.");
    }
  }
}

// what makes no sense for these forests, or would have no effect
void counts_check(const Arguments& of_zero, const Arguments& of_counts, bool zero_forest, bool has_exposure) {
  const auto refuse_if_given = [](const Arguments& arguments, std::initializer_list<const char*> names, const char* why) {
    for (const char* name : names) {
      if (arguments.has(name)) {
        refuse("'", name, "' ", why);
      }
    }
  };
  refuse_if_given(of_zero, {"Xy"}, "is not supported: give 'X' and 'y', or a formula and 'data'.");
  for (const Arguments* arguments : {&of_zero, &of_counts}) {
    if (counts_is(*arguments, "wait", false)) {
      refuse("'wait = FALSE' is not supported.");
    }
    if (counts_is(*arguments, "allow_missingness_in_y", true)) {
      refuse("Counts cannot be missing here, so 'allow_missingness_in_y' has no effect.");
    }
    if (counts_is(*arguments, "use_missing_data", false)) {
      refuse("'use_missing_data = FALSE' is not supported, as it leaves out rows. Do this before you give the data.");
    }
  }
  refuse_if_given(of_counts, {"class_weights"}, zero_forest ? "are for the classes of the forest for the zeros: give them in 'zero'." : "are for a classification, and this is a regression.");
  if (!zero_forest) {
    return;
  }
  refuse_if_given(of_counts, {"bootstrap_indices", "other_indices"}, "is not supported for two forests, as the second one only has the counts above zero. You can give it in 'zero'.");
  for (const Arguments* arguments : {&of_zero, &of_counts}) {
    const std::string in_time = time_argument(arguments->all());
    if (!in_time.empty()) {
      refuse("'", in_time, "' is not supported for two forests, as the observations of the second one, those with a count above zero, do not follow each other in time. It works for a single forest, and 'clusters' made of blocks for both: see the "
             "section on time series in the help on YARF().");
    }
  }
  refuse_if_given(of_zero, {"node_assign_script", "leaf_predict_script", "aggregation_script"},
                  "would have no effect on the probability of zero, which is the share of zeros in the leaves. Give it in 'counts', if it is for the counts above zero.");
  if (has_exposure) {
    refuse_if_given(of_counts, {"node_assign_script", "leaf_predict_script", "aggregation_script", "prepare_tree_script"},
                    "would have no effect on the counts above zero with an 'exposure': their rate is estimated from the observations in the leaves. It works without exposures, and for a single forest.");
    refuse_if_given(of_counts, {"monotone"},
                    "is not supported for the counts above zero with an 'exposure', as nothing keeps the estimates of their rate monotone. It works in 'zero', without exposures, and for a single forest.");
  }
}

std::vector<double> counts_exposure(const Value& exposure, int n) {
  if (!exposure.is_numeric() || exposure.size() != static_cast<std::size_t>(n) || !std::all_of(exposure.numbers().begin(), exposure.numbers().end(), [](double x) { return x > 0 && std::isfinite(x); })) {
    refuse("'exposure' must have a positive number for each of the ", n, " rows.");
  }
  return exposure.numbers();
}

// the splits with the lowest Poisson deviance, unless other ones are asked for
void counts_by_deviance(Arguments& arguments) {
  if (!arguments.has("split_rule") && !arguments.has("cost_single_node_calc_script") && !arguments.has("cost_both_children_calc_script")) {
    arguments.set("split_rule", "poisson");
  }
}

// these columns, in this order
Value counts_columns(const Value& table, const std::vector<std::string>& names) {
  Value some = Value::list();
  for (const std::string& name : names) {
    some.add(name, table.at(name));
  }
  return some;
}

std::vector<double> counts_numbers(const Results& results, const char* name) { return results.has(name) ? results.at(name).numbers() : std::vector<double>(); }

// What the forests say about new data, or out of bag about the training data: new_data is nullptr then. zero: no model if there is a single forest. exposure: of these rows, or empty
CountPredictions counts_predictions(const Model& zero, const Model& counts, const Results& results, const Value* new_data, const std::vector<double>& exposure, const Caller& caller) {
  const Poll poll = poll_of(caller);
  ForestModel& forest = *counts.core().forest;
  if (!zero) {
    int num_outputs = 1;
    std::vector<double> rates;
    if (new_data == nullptr) {
      rates = forest.predict_out_of_bag(caller.num_threads, poll, &num_outputs);
    } else {
      const Value X = counts.new_features(*new_data, caller, true);
      rates = forest.predict(X.numbers().data(), X.dim()[0], caller.num_threads, poll, &num_outputs);
    }
    if (num_outputs != 1) {
      refuse("The forest must predict one number for each observation, not ", num_outputs, ".");
    }
    return poisson_predictions(rates, exposure);
  }
  const std::vector<double>& y = results.at("y").numbers();
  std::vector<int> positive;
  for (std::size_t i = 0; i < y.size(); i++) {
    if (y[i] > 0) {
      positive.push_back(static_cast<int>(i));
    }
  }
  ForestModel& of_zero = *zero.core().forest;
  std::vector<double> probabilities;  // of both classes, zero first
  Value X;                            // for the second forest
  std::vector<int> without;
  if (new_data == nullptr) {
    probabilities = oob_probabilities(of_zero, 2, nullptr, caller.num_threads, poll).probabilities;
    X = counts.new_features(counts_columns(zero.data(), results.at("features").texts()), caller, true);
    without = positives_to_leave_out(static_cast<int>(y.size()), positive, of_zero.settings().clusters);
  } else {
    Value with_exposure = *new_data;
    if (!exposure.empty()) {
      with_exposure.add("exposure", Value::numbers_of(exposure));
    }
    const Value X_of_zero = zero.new_features(with_exposure, caller, true);
    probabilities = of_zero.class_probabilities(X_of_zero.numbers().data(), X_of_zero.dim()[0], 2, caller.num_threads, poll);
    X = counts.new_features(*new_data, caller, true);
  }
  const int n = X.dim()[0];
  probabilities.resize(static_cast<std::size_t>(n));
  PositiveCounts data;
  if (results.has("exposure")) {
    const std::vector<double> exposures = counts_numbers(results, "exposure"), weights = counts_numbers(results, "weights");
    for (int row : positive) {
      const std::size_t i = static_cast<std::size_t>(row);
      data.counts.push_back(y[i]);
      data.exposures.push_back(exposures.at(i));
      if (!weights.empty()) {
        data.weights.push_back(weights.at(i));
      }
    }
  }
  std::vector<double> means;
  const std::vector<double> rates = rates_above_zero(forest, data, X.numbers().data(), n, without, exposure, &means, caller.num_threads, poll);
  return zero_altered_predictions(probabilities, rates, means, exposure);
}

// adds the out-of-bag predictions and their errors
void counts_add_errors(const Model& zero, const Model& counts, Results& results, const Caller& caller) {
  const std::vector<double> y = results.at("y").numbers(), exposure = counts_numbers(results, "exposure"), weights = counts_numbers(results, "weights");
  CountPredictions found = counts_predictions(zero, counts, results, nullptr, exposure, caller);
  const CountErrors errors = count_errors(y, exposure, found, static_cast<bool>(zero), weights);
  if (errors.num_missing > 0) {
    warn(caller, concat(errors.num_missing, " of ", y.size(), " observations have no out-of-bag prediction, mostly as they are in the samples of all trees. They do not count in the errors. More trees help."));
  }
  const ErrorSummary usual = summarize_errors(y, found.means, weights);
  results.add("y_oob", Value::numbers_of(std::move(found.means)))
      .add("residuals", Value::numbers_of(usual.residuals))
      .add("zero_oob", Value::numbers_of(std::move(found.zero)))
      .add("rate_oob", Value::numbers_of(std::move(found.rates)))
      .add("deviance_oob", Value::number(errors.deviance))
      .add("deviance_explained_oob", Value::number(1 - errors.deviance / errors.null_deviance))
      .add("log_score_oob", Value::number(errors.log_score))
      .add("num_impossible_oob", Value::whole(errors.num_impossible))
      .add("rmse_oob", Value::number(usual.rmse))
      .add("mae_oob", Value::number(usual.mae))
      .add("pseudo_rsq_oob", Value::number(usual.pseudo_rsq))
      .add("num_oob_obs_missing", Value::whole(errors.num_missing));
}

}  // namespace

CountsModel CountsModel::fit(const Arguments& arguments, const Caller& caller) {
  const Reader read(arguments, "YARF_counts() passes '...' on to YARF(), which");
  read.also(fit_arguments());
  const bool zero_forest = read.flag("zero_forest", true);
  const Value *for_zero = read.find("zero"), *for_counts = read.find("counts"), *exposure_given = read.find("exposure");
  read.finish();
  const Value zero_changes = for_zero == nullptr ? Value::list() : *for_zero, counts_changes = for_counts == nullptr ? Value::list() : *for_counts;
  if (!zero_forest && zero_changes.size() + counts_changes.size() > 0) {
    refuse("'zero' and 'counts' are for the two forests. With 'zero_forest = FALSE', give the arguments for the single one directly.");
  }
  counts_check_list(zero_changes, "zero");
  counts_check_list(counts_changes, "counts");
  Arguments for_both = arguments;
  for (const char* name : {"exposure", "zero_forest", "zero", "counts"}) {
    for_both.remove(name);
  }
  Arguments of_zero = counts_with(for_both, zero_changes), of_counts = counts_with(for_both, counts_changes);
  counts_check(of_zero, of_counts, zero_forest, exposure_given != nullptr);
  const bool verbose = read.flag("verbose", true), calculate = read.flag("calculate_oob_error", true);

  const Value *X = read.find("X"), *y_given = read.find("y");
  if (X == nullptr || !X->is_list() || X->size() == 0 || num_rows(*X) == 0) {
    refuse("'X' must be a table with at least one row and one column.");
  }
  const int n = num_rows(*X);
  if (y_given == nullptr || !y_given->is_numeric() || y_given->size() != static_cast<std::size_t>(n) ||
      !std::all_of(y_given->numbers().begin(), y_given->numbers().end(), [](double count) { return count >= 0 && std::isfinite(count) && count == std::floor(count); })) {
    refuse("'y' must have a count for each of the ", n, " rows: whole numbers, not negative and not missing. For other numbers there is YARF().");
  }
  const std::vector<double>& y = y_given->numbers();
  const std::vector<double> exposure = exposure_given == nullptr ? std::vector<double>() : counts_exposure(*exposure_given, n), weights = read.numbers("weights", 0);
  if (read.given("weights") && weights.size() != static_cast<std::size_t>(n)) {
    refuse("'weights' must have a number for each of the ", n, " observations, not ", weights.size(), ".");
  }

  // a forest for the rates, or the counts, of these rows, with the exposures times the weights as weights
  const auto fit_forest = [&](Arguments with) {
    with.set("verbose", false);
    const Model model = Model::fit(with, caller);
    model.core().forest->wait(poll_of(caller));  // convergence is judged by threads in the background
    model.core().used.set("wait", Value::flag(true));
    return model;
  };
  const auto fit_rates = [&](Arguments with, const std::vector<char>& rows) {
    std::vector<double> rates, weights_of_rates;
    for (std::size_t i = 0; i < y.size(); i++) {
      if (rows[i] == 0) {
        continue;
      }
      rates.push_back(exposure.empty() ? y[i] : y[i] / exposure[i]);
      if (!exposure.empty() || !weights.empty()) {
        weights_of_rates.push_back(exposure.empty() ? weights[i] : weights.empty() ? exposure[i] : weights[i] * exposure[i]);
      }
    }
    with.set("y", Value::numbers_of(std::move(rates)));
    if (!weights_of_rates.empty()) {
      with.set("weights", Value::numbers_of(std::move(weights_of_rates)));
    }
    counts_by_deviance(with);
    return fit_forest(with);
  };
  const auto tell = [&](const std::string& text) {
    if (verbose) {
      print(caller, text);
    }
  };

  CountsModel model;
  Results& results = model.results_;
  results.add("y", Value::numbers_of(y));
  results.add("exposure", exposure.empty() ? Value() : Value::numbers_of(exposure));
  results.add("weights", weights.empty() ? Value() : Value::numbers_of(weights));
  results.add("clusters", arguments.has("clusters") ? *arguments.find("clusters") : Value());
  results.add("zero_forest", Value::flag(zero_forest));
  results.add("features", Value::texts_of(X->names()));
  if (!zero_forest) {
    tell(concat("Fitting a forest to the ", exposure.empty() ? "counts" : "rates", "..."));
    model.counts_ = fit_rates(for_both, std::vector<char>(y.size(), 1));
  } else {
    std::vector<char> positive;
    std::vector<double> classes;
    for (double count : y) {
      positive.push_back(count > 0 ? 1 : 0);
      classes.push_back(count > 0 ? 1 : 0);
    }
    const int num_positive = static_cast<int>(std::count(positive.begin(), positive.end(), 1));
    if (num_positive < 2 || num_positive == n) {
      refuse(num_positive == n ? "No count is 0" : "Fewer than two counts are above 0", ", so there cannot be two forests. zero_forest = FALSE fits a single one.");
    }
    if (!exposure.empty()) {
      if (X->find("exposure") != nullptr) {
        refuse("The exposure becomes a feature of the forest for the zeros, named 'exposure', but X has a column with this name. Remove it, or give it another name.");
      }
      for (const char* name : {"feature_weights", "monotone"}) {  // which can be without names
        const Value* numbers = of_zero.find(name);
        if (numbers != nullptr && numbers->names().empty() && numbers->size() == X->size()) {
          Value named = *numbers;
          of_zero.set(name, named.set_names(X->names()));
        }
      }
      Value with_exposure = *X;
      of_zero.set("X", with_exposure.add("exposure", Value::numbers_of(exposure)));
    }
    for (const char* name : {"X", "clusters", "strata", "Xother"}) {  // what has a value for each observation
      if (of_counts.has(name)) {
        of_counts.set(name, only_rows(*of_counts.find(name), positive));
      }
    }
    tell(concat("Fitting a forest to zero or not (", n - num_positive, " zeros)..."));
    of_zero.set("y", Value::factor(classes, {"zero", "positive"}));
    model.zero_ = fit_forest(of_zero);
    tell(concat("done.\nFitting a forest to the ", num_positive, " counts above zero..."));
    if (arguments.has("seed")) {  // another seed, as the samples of the two have nothing in common
      const double seed = read.number("seed", 0);
      of_counts.set("seed", Value::number(seed >= std::numeric_limits<int>::max() ? seed - 1 : seed + 1));
    }
    model.counts_ = fit_rates(of_counts, positive);
  }
  tell("done.\n");
  if (calculate) {
    counts_add_errors(model.zero_, model.counts_, results, caller);
  }
  return model;
}

CountsModel CountsModel::assemble(Model zero, Model counts, Results results) {
  CountsModel model;
  model.zero_ = std::move(zero);
  model.counts_ = std::move(counts);
  model.results_ = std::move(results);
  return model;
}

Value CountsModel::predict(const Arguments& arguments, const Caller& caller) const {
  const Reader read(arguments, "predict() for a YARF_counts model");
  const Value *new_data = read.find("new_data"), *exposure_given = read.find("exposure");
  if (new_data == nullptr || !new_data->is_list()) {
    refuse("'new_data' must be a table with the columns of X.");
  }
  const std::string type = read.choice("type", "response", {"response", "zero", "rate", "excess"});
  if (read.given("se") || read.given("interval")) {
    refuse("There are no standard errors and intervals for these models.");
  }
  read.finish();
  if (type == "excess" && !zero_) {
    refuse("A single forest has no zeros but those of the Poisson distribution, so there is no type = \"excess\".");
  }
  const std::vector<std::string>& features = results_.at("features").texts();
  std::vector<std::string> missing;
  for (const std::string& name : features) {
    if (new_data->find(name) == nullptr) {
      missing.push_back(name);
    }
  }
  if (!missing.empty()) {
    refuse("'new_data' lacks features of the training data: ", joined(missing), ".");
  }
  const Value table = counts_columns(*new_data, features);
  const int n = num_rows(table);
  std::vector<double> exposure;
  if (!results_.has("exposure")) {
    if (exposure_given != nullptr) {
      refuse("The model was fitted without an 'exposure', so it has no effect.");
    }
  } else if (exposure_given == nullptr) {
    if (type != "rate") {
      refuse("The model was fitted with exposures, so the new observations need an 'exposure' too, or one number for all. For the rate for an exposure of 1 there is type = \"rate\".");
    }
    exposure.assign(static_cast<std::size_t>(n), 1);  // the rate does not depend on it
  } else {
    exposure = counts_exposure(*exposure_given, exposure_given->size() == 1 ? 1 : n);
    exposure.resize(static_cast<std::size_t>(n), exposure[0]);
  }
  CountPredictions found = counts_predictions(zero_, counts_, results_, &table, exposure, caller);
  return Value::numbers_of(std::move(type == "response" ? found.means : type == "zero" ? found.zero : type == "rate" ? found.rates : found.excess));
}

std::string CountsModel::summary() const {
  const std::vector<double>& y = results_.at("y").numbers();
  const auto num_zeros = std::count(y.begin(), y.end(), 0.0);
  const auto number = [&](const char* name) { return significant(results_.at(name).as_number(), 4); };
  std::string text = concat("YARF v", YARF_VERSION, zero_ ? " two forests for counts with many zeros\n" : " Poisson forest for counts\n", "training data n = ", y.size(), " and p = ", results_.at("features").size(), ", with ", num_zeros,
                            " zeros (", rounded(100.0 * static_cast<double>(num_zeros) / static_cast<double>(y.size()), 1), "%)", results_.has("exposure") ? " and exposures" : "", "\n");
  text += zero_ ? concat(zero_.core().forest->progress(), " trees for zero or not, and ", counts_.core().forest->progress(), " trees for the ", static_cast<std::ptrdiff_t>(y.size()) - num_zeros, " counts above zero\n")
                : concat(counts_.core().forest->progress(), " trees\n");
  if (!results_.has("y_oob")) {
    return text + "There are no out-of-bag errors, as calculate_oob_error = FALSE.\n";
  }
  const double missing = results_.at("num_oob_obs_missing").as_number(), impossible = results_.at("num_impossible_oob").as_number();
  text += concat("Out-of-bag errors", missing > 0 ? concat(" (", missing, " observations without a prediction)") : "", ":\n");
  text += "  Poisson deviance: " + number("deviance_oob") + " (" + rounded(100 * results_.at("deviance_explained_oob").as_number(), 1) + "% explained) \n";
  text += "  log score: " + number("log_score_oob") + " \n";
  text += "  RMSE: " + number("rmse_oob") + " \n";
  text += "  MAE: " + number("mae_oob") + " \n";
  if (impossible > 0) {
    text += concat("The model gave the probability 0 to ", impossible, " counts that occurred. A larger 'nodesize' helps.\n");
  }
  return text;
}

}  // namespace api
}  // namespace yarf
