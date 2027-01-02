// A forest for ordered classes: OrdinalModel, see yarf_models.hpp
#include "yarf_forest.h"

#include "yarf_api_internal.hpp"
#include "yarf_errors.h"
#include "yarf_models.hpp"
#include "yarf_offset.h"
#include "yarf_ordinal.h"

#include <cmath>

namespace yarf {
namespace api {

namespace {

const std::vector<std::string> ORDINAL_RULES = {"cuts", "middle", "median"};                                                       // in the order of ClassRule
const std::vector<std::string> ORDINAL_MEASURES = {"kappa_quadratic", "kappa_linear", "mae", "accuracy", "youden", "rps"};  // and of OrdinalMeasure

int ordinal_place(const std::vector<std::string>& names, const std::string& name) { return static_cast<int>(std::find(names.begin(), names.end(), name) - names.begin()); }

bool ordinal_is_text(const Value* value, const char* text) { return value != nullptr && value->is_text() && value->size() == 1 && value->as_text() == text; }

// the numbers of the classes, from 1, and back
std::vector<double> ordinal_numbers(const Value& y) {
  std::vector<double> numbers;
  for (double code : y.numbers()) {
    numbers.push_back(code + 1);
  }
  return numbers;
}
Value ordinal_factor(std::vector<double> classes, const std::vector<std::string>& levels) {
  for (double& x : classes) {
    x -= 1;
  }
  return Value::factor(std::move(classes), levels, true);
}

Value ordinal_by_class(std::vector<double> numbers, const std::vector<std::string>& levels) {
  const int K = static_cast<int>(levels.size()), n = static_cast<int>(numbers.size()) / K;
  return Value::numbers_of(std::move(numbers)).set_dim({n, K}, {{}, levels});
}

// all measures, with their names
Value ordinal_measures_of(const std::vector<double>& y, const std::vector<double>& classes, const std::vector<double>& probabilities, const std::vector<double>& weights, int num_classes) {
  std::vector<double> values;
  for (std::size_t m = 0; m < ORDINAL_MEASURES.size(); m++) {
    const OrdinalMeasure measure = static_cast<OrdinalMeasure>(m);
    values.push_back(measure == OrdinalMeasure::RPS ? mean_over(ranked_probability_scores(y, probabilities, num_classes), weights) : measure_classes(measure, y, classes, weights, num_classes));
  }
  return Value::numbers_of(values).set_names(ORDINAL_MEASURES);
}

void ordinal_check_forest_arguments(const Reader& read, const std::string& classes) {
  if (read.given("Xy")) {
    refuse("'Xy' is not supported: give 'X' and 'y', or a formula and 'data'.");
  }
  if (!read.flag("wait", true)) {
    refuse("'wait = FALSE' is not supported: the cuts and the out-of-bag errors need the whole forest.");
  }
  if (read.given("class_weights")) {
    refuse("'class_weights' are for a classification without an order, and here a regression forest is fitted to scores. measure = \"youden\" counts all classes the same, and 'weights' are for observations.");
  }
  if (ordinal_is_text(read.find("split_rule"), "poisson")) {
    refuse("split_rule = \"poisson\" is for counts, and the scores of classes are none.");
  }
  if (read.given("output_names")) {
    refuse("'output_names' is for predictions with several numbers, but only one can be cut into classes.");
  }
  if (classes != "median") {
    return;
  }
  if (read.given("monotone")) {
    refuse("'monotone' holds for the predicted scores, so for the classes that they are cut into, but not with classes = \"median\".");
  }
  for (const char* script : {"aggregation_script", "node_assign_script", "leaf_predict_script"}) {
    if (read.given(script)) {
      refuse("classes = \"median\" comes from the shares of the classes in the leaves, so custom predictions ('node_assign_script', 'leaf_predict_script', 'aggregation_script') would have no effect.");
    }
  }
}

}  // namespace

OrdinalModel OrdinalModel::fit(const Arguments& arguments, const Caller& caller) {
  const Reader read(arguments, "YARF_ordinal() passes '...' on to YARF(), which");
  read.also(fit_arguments());
  const Value* scores_given = read.find("scores");
  const std::string classes = read.choice("classes", ORDINAL_RULES[0], ORDINAL_RULES), measure = read.choice("measure", ORDINAL_MEASURES[0], ORDINAL_MEASURES);
  const int num_folds = read.count("folds", 5, 2);
  read.finish();
  const bool own_scores = scores_given != nullptr && !scores_given->is_text();
  if (!own_scores) {
    read.choice("scores", "ranks", {"ranks"});
  }
  std::vector<double> scores = own_scores ? read.numbers("scores") : std::vector<double>();
  const bool chooses = classes == "cuts", verbose = read.flag("verbose", true), calculate = read.flag("calculate_oob_error", true);
  if (!chooses && read.given("measure")) {
    refuse("'measure' chooses the cuts, but with classes = \"", classes, "\" there is nothing to choose. All measures are in the result anyway.");
  }
  ordinal_check_forest_arguments(read, classes);
  if (read.given("folds") && !(chooses && calculate)) {
    refuse("'folds' are for honest out-of-bag errors of what was chosen, and here ", chooses ? "calculate_oob_error = FALSE." : "nothing is chosen.");
  }
  const Value *y = read.find("y"), *X = read.find("X");
  if (y == nullptr || !y->is_factor() || !y->is_ordered()) {
    refuse("'y' must be an ordered factor, so that the order of the classes is known, as from factor(y, levels = c(\"low\", \"middle\", \"high\"), ordered = TRUE). For classes without an order and for numbers, use YARF().");
  }
  if (X != nullptr && X->is_list() && static_cast<std::size_t>(num_rows(*X)) != y->size()) {
    refuse("The number of responses must be equal to the number of observations in the training data.");
  }
  const std::vector<std::string>& levels = y->levels();
  const int K = static_cast<int>(levels.size());
  if (!own_scores) {
    for (int k = 1; k <= K; k++) {
      scores.push_back(k);
    }
  }
  if (scores.size() != levels.size()) {
    refuse("'scores' must have a number for each of the ", K, " classes.");
  }
  if (std::adjacent_find(scores.begin(), scores.end(), [](double a, double b) { return !(b > a); }) != scores.end()) {
    refuse("'scores' must rise from class to class, in the order of the levels of 'y'.");
  }
  const std::vector<double> numbers = ordinal_numbers(*y);
  std::vector<double> of_rows;  // the weights, if YARF() will take them. It says what is wrong with others
  if (const Value* weights = read.find("weights")) {
    if (weights->is_numeric() && weights->size() == y->size() && std::none_of(weights->numbers().begin(), weights->numbers().end(), [](double w) { return w < 0; })) {
      of_rows = weights->numbers();
    }
  }
  const std::vector<char> there = classes_that_are_there(numbers, of_rows, K);
  if (std::count(there.begin(), there.end(), 1) < 2) {
    refuse("There must be observations of at least two classes.");
  }
  const OrdinalScores scored = given_scores(scores, there);

  Arguments of_forest = arguments;
  for (const char* name : {"scores", "classes", "measure", "folds"}) {
    of_forest.remove(name);
  }
  const double seed = arguments.has("seed") ? std::trunc(read.number("seed", 0)) : draw_seed(caller);
  of_forest.set("y", Value::numbers_of(scores_of_classes(numbers, scored.scores))).set("seed", Value::number(seed)).set("verbose", false).set("calculate_oob_error", false);
  if (verbose) {
    print(caller, "Fitting the forest to the scores...");
  }
  const Poll poll = poll_of(caller);
  OrdinalModel model;
  model.forest_ = Model::fit(of_forest, caller);
  Core& core = model.forest_.core();
  core.forest->wait(poll);
  check_output_names(core);
  core.used.set("calculate_oob_error", Value::flag(calculate)).set("wait", Value::flag(true));
  if (verbose) {
    print(caller, "done.\n");
  }

  const TrainingData& data = core.forest->data();
  OrdinalOptions options;
  options.num_classes = K;
  options.measure = static_cast<OrdinalMeasure>(ordinal_place(ORDINAL_MEASURES, measure));
  options.rule = static_cast<ClassRule>(ordinal_place(ORDINAL_RULES, classes));
  const std::vector<int> fold = calculate && chooses ? folds_of(data.n, static_cast<std::int64_t>(seed), groups_that_stay(core), num_folds) : std::vector<int>();
  OrdinalPredictions oob;
  if (calculate || chooses) {
    oob = ordinal_out_of_bag(*core.forest, numbers, scored, options, fold, caller.num_threads, poll);
  }
  Results& results = model.results_;
  results.add("scores", Value::numbers_of(scored.scores).set_names(levels));
  std::vector<std::string> pairs;
  for (std::size_t k = 1; k < levels.size(); k++) {
    pairs.push_back(levels[k - 1] + "|" + levels[k]);
  }
  results.add("cuts", classes == "median" ? Value() : Value::numbers_of(chooses ? oob.cuts : scored.cuts).set_names(pairs));
  results.add("classes", Value::text(classes));
  results.add("measure", chooses ? Value::text(measure) : Value());
  results.add("scores_for", Value::text(own_scores ? "given" : "ranks"));
  results.add("y", *y);
  results.add("n", Value::whole(data.n));
  results.add("weights", Value::numbers_of(data.weights));
  results.add("clusters", Value::array(Value::Kind::INDEX, core.forest->settings().clusters));
  if (!calculate) {
    return model;
  }
  const std::vector<double>& honest = chooses ? oob.honest_classes : oob.classes;
  int num_missing = 0;
  for (std::size_t i = 0; i < numbers.size(); i++) {
    num_missing += !is_missing(numbers[i]) && is_missing(honest[i]) && (data.weights.empty() || data.weights[i] > 0) ? 1 : 0;
  }
  results.add("y_oob", ordinal_factor(honest, levels));
  results.add("probabilities_oob", ordinal_by_class(oob.probabilities, levels));
  results.add("num_oob_obs_missing", Value::whole(num_missing));
  results.add("measures_oob", ordinal_measures_of(numbers, honest, oob.probabilities, data.weights, K));
  if (chooses) {
    results.add("measures_oob_uncorrected", ordinal_measures_of(numbers, oob.classes, oob.probabilities, data.weights, K));
  }
  if (read.given("oob_cost_calculation_script")) {
    const OffsetCosts costs = offset_costs(*core.forest, numbers, honest);
    results.add("y_oob_costs", Value::numbers_of(costs.costs));
    results.add("y_oob_average_cost", Value::number(costs.average));
  }
  return model;
}

OrdinalModel OrdinalModel::assemble(Model forest, Results results) {
  OrdinalModel model;
  model.forest_ = std::move(forest);
  model.results_ = std::move(results);
  return model;
}

Value OrdinalModel::predict(const Arguments& arguments, const Caller& caller) const {
  const Reader read(arguments, "predict() for a YARF_ordinal model");
  const Value* new_data = read.find("new_data");
  const std::string type = read.choice("type", "response", {"response", "prob", "cumulative", "score"});
  read.finish();
  if (new_data == nullptr || !new_data->is_list()) {
    refuse("'new_data' must be a table with the columns of X.");
  }
  const Core& core = forest_.core();
  const Value& y = results_.at("y");
  const std::vector<std::string>& levels = y.levels();
  const int K = static_cast<int>(levels.size());
  const bool shares = type == "prob" || type == "cumulative";
  if (shares) {
    std::vector<std::string> unused;
    for (const char* hook : {"node_assign", "leaf_predict", "aggregation"}) {
      if (core.has_script(hook)) {
        unused.push_back(std::string(hook) + "_script");
      }
    }
    if (!unused.empty()) {
      warn(caller, "The probabilities are the shares of the classes in the leaves. They do not use your " + joined(unused, " and ") + ".");
    }
  }
  const Value features = forest_.new_features(*new_data, caller, true);
  const int n = features.dim().empty() ? 0 : features.dim()[0];
  const Poll poll = poll_of(caller);
  if (shares || (type == "response" && results_.at("classes").as_text() == "median")) {
    std::vector<double> probabilities = probabilities_of_classes(*core.forest, ordinal_numbers(y), K, features.numbers().data(), n, caller.num_threads, poll);
    if (!shares) {
      return ordinal_factor(median_classes(probabilities, K), levels);
    }
    if (type == "cumulative") {
      const std::size_t rows = static_cast<std::size_t>(n);
      for (std::size_t i = rows; i < probabilities.size(); i++) {  // the last one is 1 but for rounding
        const double sum = probabilities[i - rows] + probabilities[i];
        probabilities[i] = is_missing(sum) ? MISSING : i >= probabilities.size() - rows ? 1 : std::min(sum, 1.0);
      }
    }
    return ordinal_by_class(std::move(probabilities), levels);
  }
  std::vector<double> predictions = core.forest->predict(features.numbers().data(), n, caller.num_threads, poll);
  return type == "score" ? Value::numbers_of(std::move(predictions)) : ordinal_factor(classes_of(predictions, results_.at("cuts").numbers()), levels);
}

std::string OrdinalModel::summary() const {
  const auto pairs = [](const Value& numbers, const std::string& between) {
    std::vector<std::string> parts = format_numbers(numbers.numbers(), 3);
    for (std::size_t k = 0; k < parts.size(); k++) {
      parts[k] = numbers.names().at(k) + between + parts[k];
    }
    return joined(parts);
  };
  const auto one = [&](const Value& number, int digits) { return format_numbers({number.as_number()}, digits)[0]; };
  const std::string classes = results_.at("classes").as_text();
  std::string text = concat("Regression forest for the scores of ", results_.at("scores").size(), " ordered classes\ntraining data n = ", results_.at("n").as_number(), " and ", forest_.core().forest->progress(), " trees\n");
  text += std::string("scores (") + (results_.at("scores_for").as_text() == "ranks" ? "the numbers of the classes" : "as given") + "): " + pairs(results_.at("scores"), " = ") + "\n";
  text += "classes: " + (classes == "cuts" ? "the prediction, cut where '" + results_.at("measure").as_text() + "' is best out of bag"
                         : classes == "middle" ? std::string("the prediction, cut in the middle between the scores") : std::string("the medians of the probabilities")) + "\n";
  if (results_.has("cuts")) {
    text += "cuts: " + pairs(results_.at("cuts"), " at ") + "\n";
  }
  if (!results_.has("y_oob")) {
    return text + "There are no out-of-bag errors, as calculate_oob_error = FALSE.\n";
  }
  const double missing = results_.at("num_oob_obs_missing").as_number();
  text += concat("Out of bag", results_.at("clusters").size() > 0 ? " (whole clusters)" : "", missing > 0 ? concat(" (", missing, " missing)") : "",
                 results_.has("measures_oob_uncorrected") ? ", with cuts that were chosen without the observation" : "", ":\n");
  const std::vector<std::string> labels = {"weighted kappa, quadratic", "weighted kappa, linear", "mean distance in classes", "share of right classes", "mean of Youden's indices", "ranked probability score"};
  for (std::size_t m = 0; m < labels.size(); m++) {
    text += "  " + labels[m] + ": " + format_numbers({results_.at("measures_oob").numbers().at(m)}, 3)[0] + "\n";
  }
  if (results_.has("y_oob_average_cost")) {
    text += "  your cost, average: " + one(results_.at("y_oob_average_cost"), 4) + " \n";
  }
  return text;
}

}  // namespace api
}  // namespace yarf
