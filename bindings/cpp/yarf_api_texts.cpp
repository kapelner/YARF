// What print() shows of results, and the other functions that need no forest of their own
#include "yarf_forest.h"

#include "yarf_api_internal.hpp"
#include "yarf_api_tables.hpp"
#include "yarf_javascript.h"
#include "yarf_models.hpp"

#include <Eigen/QR>

#include <cmath>

namespace yarf {
namespace api {

namespace {

struct TextsSize {
  std::size_t num_rows;
  int digits;
};
TextsSize texts_size(const Arguments& arguments) {
  const Reader read(arguments, "print()");
  const int num_rows = read.count("num_rows", 20, 0), digits = read.count("digits", 3, 1, 15);
  read.finish();
  return {static_cast<std::size_t>(num_rows), digits};
}

std::size_t texts_num_rows(const Value& table) { return table.size() == 0 ? 0 : table.items()[0].size(); }

std::string texts_more(const Value& table, std::size_t shown) { return texts_num_rows(table) > shown ? concat("... and ", texts_num_rows(table) - shown, " more in the table\n") : ""; }

// each number for itself, with so many digits
Value texts_of_numbers(const Value& numbers, int digits, double factor = 1) {
  std::vector<std::string> texts;
  for (double x : numbers.numbers()) {
    texts.push_back(tables::aligned_numbers({factor * x}, digits)[0]);
  }
  return Value::texts_of(texts);
}

}  // namespace

std::string summary_of_importance(const Results& results, const Arguments& arguments) {
  const TextsSize size = texts_size(arguments);
  const Value& table = results.at("table");
  Value shown = Value::list().add("", table.at("name")).add("importance", texts_of_numbers(table.at("importance"), size.digits));
  const std::vector<double>& errors = table.at("standard_error").numbers();
  if (!std::all_of(errors.begin(), errors.end(), [](double x) { return std::isnan(x); })) {
    shown.add("standard_error", texts_of_numbers(table.at("standard_error"), size.digits));
  }
  return concat("Importance (", results.at("type").as_text(), "), in units of the ", results.at("unit").as_text(), ", which is ", significant(results.at("loss").as_number(), size.digits), " out of bag\n",
                tables::text_of(shown, size.digits, false, size.num_rows), texts_more(table, size.num_rows));
}

std::string summary_of_interactions(const Results& results, const Arguments& arguments) {
  const TextsSize size = texts_size(arguments);
  const Value& table = results.at("table");
  const std::size_t num = texts_num_rows(table);
  Value shown = Value::list();
  for (const char* name : {"name", "stability", "prevalence", "by_chance"}) {
    shown.add(name, table.at(name));
  }
  return concat(num, num == 1 ? " set" : " sets", " of variables that share paths\n", num == 0 ? "" : tables::text_of(shown, size.digits, false, size.num_rows), texts_more(table, size.num_rows));
}

std::string summary_of_selection(const Results& results, const Arguments& arguments) {
  const TextsSize size = texts_size(arguments);
  const Value& table = results.at("table");
  const std::vector<std::string>& decisions = table.at("decision").texts();
  const auto count = [&](const char* decision) { return std::count(decisions.begin(), decisions.end(), decision); };
  return concat("Selection after ", results.at("highest_shadow").size(), " rounds: ", count("confirmed"), " confirmed, ", count("tentative"), " tentative, ", count("rejected"), " rejected\n",
                tables::text_of(table, size.digits, false, size.num_rows), texts_more(table, size.num_rows));
}

std::string summary_of_node(const Results& node) {
  const auto number = [&](const char* name) { return significant(node.at(name).as_number(), 7); };
  const bool leaf = node.at("is_leaf").as_flag();
  return concat("YARF node ", node.at("location").as_text(), " of tree ", number("tree"), ": ", leaf ? "leaf" : "split node", ", depth ", number("depth"), ", ", number("size"), " observations, cost ", number("cost"),
                leaf ? ", prediction " + number("y_pred") : "", "\n");
}

std::string summary_of_rules(const Results& results, const Arguments& arguments) {
  const TextsSize size = texts_size(arguments);
  const Value& rules = results.at("rules");
  const std::size_t num = texts_num_rows(rules);
  std::string text = concat(num, num == 1 ? " rule" : " rules", ": ", results.at("explains").as_text(), " is ", significant(results.at("constant").as_number(), size.digits), " plus the sum of weight * value\n");
  if (num > 0) {
    std::vector<std::string> conditions;
    for (const std::string& rule : rules.at("rule").texts()) {
      conditions.push_back("if " + rule);
    }
    text += tables::text_of(Value::list()
                                .add("weight", texts_of_numbers(rules.at("weight"), size.digits))
                                .add("rule", Value::texts_of(conditions))
                                .add("then", texts_of_numbers(rules.at("if_true"), size.digits))
                                .add("else", texts_of_numbers(rules.at("if_false"), size.digits))
                                .add("frequency", texts_of_numbers(rules.at("frequency"), size.digits)),
                            size.digits, false, size.num_rows) +
            texts_more(rules, size.num_rows);
  }
  if (results.has("tried")) {
    const Value& tried = results.at("tried");
    const std::vector<double>& frequencies = tried.at("min_frequency").numbers();
    const auto chosen = std::find(frequencies.begin(), frequencies.end(), results.at("min_frequency").as_number());
    if (chosen != frequencies.end()) {
      const std::size_t k = static_cast<std::size_t>(chosen - frequencies.begin());
      text += concat("cross-validation: ", significant(100 * tried.at("unexplained").numbers()[k], size.digits), "% of the variance unexplained, stability ", significant(tried.at("stability").numbers()[k], size.digits), "\n");
    }
  }
  return text;
}

std::string javascript(const std::string& code) {
  if (is_javascript_code(code)) {
    return code;
  }
  // a path is read, and gets the mark there
  const std::string read = read_script(code, "code", nullptr, true);
  return is_javascript_code(read) ? read : std::string(JAVASCRIPT_MARK) + "\n" + read;
}

std::string shared_beginning(const std::string& first, const std::string& second) {
  std::size_t length = 0;
  while (length < first.size() && length < second.size() && first[length] == second[length]) {
    length++;
  }
  return first.substr(0, length);
}

Results model_fit_test(const Arguments& arguments, const Caller& caller) {
  Arguments of_forest = arguments, of_test;
  of_test.first_index = arguments.first_index;
  for (const char* name : {"num_permutation_samples", "plot"}) {
    if (const Value* value = arguments.find(name)) {
      of_test.set(name, *value);
    }
    of_forest.remove(name);
  }
  const Value *X = arguments.find("X"), *y = arguments.find("y"), *fitted = arguments.find("fitted");
  of_forest.remove("fitted");
  if (X == nullptr || y == nullptr || !y->is_numeric()) {
    refuse("model_fit_test() needs 'X', and 'y' with numbers.");
  }
  std::vector<double> residuals = y->numbers();
  const Eigen::Index n = static_cast<Eigen::Index>(residuals.size());
  if (fitted != nullptr) {
    if (!fitted->is_numeric() || fitted->size() != residuals.size()) {
      refuse("The model must predict a number for each of the ", residuals.size(), " observations.");
    }
    for (std::size_t i = 0; i < residuals.size(); i++) {
      residuals[i] -= fitted->numbers()[i];
    }
  } else {  // a linear regression on all features and an intercept, by least squares
    const ModelMatrix matrix = model_matrix(columns_of(*X, "X"), static_cast<int>(n));
    if (std::any_of(matrix.x.begin(), matrix.x.end(), [](double x) { return !std::isfinite(x); }) || std::any_of(residuals.begin(), residuals.end(), [](double x) { return !std::isfinite(x); })) {
      refuse("A linear regression needs data without missing or infinite values. Leave these observations out, or give a model of your own.");
    }
    MatrixXd columns(n, static_cast<Eigen::Index>(matrix.features.size()) + 1);
    columns.col(0).setOnes();
    columns.rightCols(columns.cols() - 1) = Eigen::Map<const MatrixXd>(matrix.x.data(), n, columns.cols() - 1);
    const Eigen::Map<const VectorXd> response(y->numbers().data(), n);
    const VectorXd coefficients = columns.colPivHouseholderQr().solve(response);
    Eigen::Map<VectorXd>(residuals.data(), n) = response - columns * coefficients;
  }
  of_forest.set("y", Value::numbers_of(residuals));
  const Model model = Model::fit(of_forest, caller);
  model.wait(caller);
  return model.importance_test(of_test, caller);
}

}  // namespace api
}  // namespace yarf
