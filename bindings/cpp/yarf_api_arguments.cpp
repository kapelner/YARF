// Values and arguments: see yarf_value.hpp
#include "yarf_forest.h"

#include "yarf_api_internal.hpp"

#include <cmath>
#include <cstring>

namespace yarf {
namespace api {

void Value::remove(const std::string& name) {
  for (std::size_t i = 0; i < items_.size(); i++) {
    if (names_[i] == name) {
      items_.erase(items_.begin() + static_cast<std::ptrdiff_t>(i));
      names_.erase(names_.begin() + static_cast<std::ptrdiff_t>(i));
      return;
    }
  }
}

const Value& Value::at(const std::string& name) const {
  const Value* found = find(name);
  if (found == nullptr) {
    throw std::out_of_range("there is no value called " + name);
  }
  return *found;
}

const std::vector<std::string>& Value::names_along(std::size_t d) const {
  if (d >= dim_.size() || d >= dim_names_.size() || dim_names_[d].size() != static_cast<std::size_t>(dim_[d])) {
    throw std::invalid_argument("a matrix lacks the names of its " + std::string(d == 0 ? "rows" : "columns"));
  }
  return dim_names_[d];
}

double Value::as_number() const {
  if (numbers_.empty()) {
    throw std::logic_error("this value has no number");
  }
  return numbers_[0];
}

const std::string& Value::as_text() const {
  if (!is_text() || texts_.empty()) {
    throw std::logic_error("this value has no text");
  }
  return texts_[0];
}

bool Value::operator==(const Value& other) const {
  if (kind_ != other.kind_ || numbers_.size() != other.numbers_.size() || texts_ != other.texts_ || names_ != other.names_ || dim_ != other.dim_ || dim_names_ != other.dim_names_ ||
      ordered_ != other.ordered_ || items_.size() != other.items_.size()) {
    return false;
  }
  for (std::size_t i = 0; i < numbers_.size(); i++) {
    if (!(numbers_[i] == other.numbers_[i] || (std::isnan(numbers_[i]) && std::isnan(other.numbers_[i])))) {
      return false;
    }
  }
  for (std::size_t i = 0; i < items_.size(); i++) {
    if (items_[i] != other.items_[i]) {
      return false;
    }
  }
  return true;
}

std::string joined(const std::vector<std::string>& texts, const std::string& between) {
  std::string result;
  for (std::size_t i = 0; i < texts.size(); i++) {
    result += (i == 0 ? "" : between) + texts[i];
  }
  return result;
}

double round_half_even(double x, int decimals) {
  if (!std::isfinite(x)) {
    return x;
  }
  // The shorter of the two neighbors with so many decimals that is closer to x, as R does since 4.0: by the decimals of x itself, not of a product
  char text[400];
  std::snprintf(text, sizeof text, "%.*f", decimals, x);
  return std::strtod(text, nullptr) + 0.0;  // no -0
}

std::string rounded(double x, int decimals) { return std::isnan(x) ? "NA" : std::isinf(x) ? (x > 0 ? "Inf" : "-Inf") : concat(round_half_even(x, decimals)); }

std::string significant(double x, int digits) {
  if (std::isnan(x)) {
    return "NA";
  }
  if (std::isinf(x)) {
    return x > 0 ? "Inf" : "-Inf";
  }
  char text[64];
  std::snprintf(text, sizeof text, "%.*g", digits, x);
  return concat(std::strtod(text, nullptr));
}

// --- Reader ---

bool Reader::flag(const std::string& name, bool usual) const {
  const Value* v = find(name);
  if (v == nullptr) {
    return usual;
  }
  if (v->kind() != Value::Kind::FLAG || v->size() != 1 || std::isnan(v->numbers()[0])) {
    refuse("'", name, "' must be true or false.");
  }
  return v->as_flag();
}

double Reader::number(const std::string& name, double usual, double lowest, double highest, bool finite) const {
  const Value* v = find(name);
  if (v == nullptr) {
    return usual;
  }
  if (!v->is_numeric() || v->size() != 1 || std::isnan(v->numbers()[0])) {
    refuse("'", name, "' must be one number.");
  }
  const double x = v->as_number();
  if (x < lowest || x > highest || (finite && std::isinf(x))) {
    std::vector<std::string> limits;
    if (std::isfinite(lowest)) {
      limits.push_back(concat("at least ", lowest));
    }
    if (std::isfinite(highest)) {
      limits.push_back(concat("at most ", highest));
    }
    refuse("'", name, "' must be ", limits.empty() ? "finite" : joined(limits, " and "), ", not ", x, ".");
  }
  return x;
}

double Reader::above_0(const std::string& name, double usual) const {
  const double x = number(name, usual);
  if (given(name) && !(x > 0)) {
    refuse("'", name, "' must be above 0, not ", x, ".");
  }
  return x;
}

int Reader::count(const std::string& name, int usual, int lowest, int highest) const {
  if (!given(name)) {
    return usual;
  }
  const double x = number(name, usual, -std::numeric_limits<double>::infinity(), std::numeric_limits<double>::infinity(), false);
  if (x != std::floor(x) || std::isinf(x) || x < lowest || (highest < std::numeric_limits<int>::max() && x > highest)) {
    refuse("'", name, "' must be a whole number, at least ", lowest, highest < std::numeric_limits<int>::max() ? concat(" and at most ", highest) : "", ", not ", x, ".");
  }
  return static_cast<int>(std::min(x, static_cast<double>(std::numeric_limits<int>::max())));
}

std::string Reader::text(const std::string& name, const std::string& usual) const {
  const Value* v = find(name);
  if (v == nullptr) {
    return usual;
  }
  if (!v->is_text() || v->size() != 1) {
    refuse("'", name, "' must be one text.");
  }
  return v->as_text();
}

std::string Reader::choice(const std::string& name, const std::string& usual, const std::vector<std::string>& choices) const {
  if (!given(name)) {
    return usual;
  }
  const std::string x = text(name, usual);
  if (std::find(choices.begin(), choices.end(), x) == choices.end()) {
    refuse("'", name, "' must be one of \"", joined(choices, "\", \""), "\", not \"", x, "\".");
  }
  return x;
}

std::vector<std::string> Reader::texts(const std::string& name) const {
  const Value* v = find(name);
  if (v == nullptr) {
    return {};
  }
  if (!v->is_text()) {
    refuse("'", name, "' must be texts.");
  }
  return v->texts();
}

std::vector<double> Reader::numbers(const std::string& name, double lowest, double highest, bool finite) const {
  const Value* v = find(name);
  if (v == nullptr) {
    return {};
  }
  if (!v->is_numeric()) {
    refuse("'", name, "' must be numbers.");
  }
  for (double x : v->numbers()) {
    if (std::isnan(x)) {
      refuse("'", name, "' must not have missing values.");
    }
    if (x < lowest || x > highest || (finite && std::isinf(x))) {
      refuse("The numbers in '", name, "' must be ", std::isfinite(lowest) ? concat("at least ", lowest) : "finite", std::isfinite(highest) ? concat(" and at most ", highest) : "", ", and one is ", x, ".");
    }
  }
  return v->numbers();
}

std::vector<int> Reader::indices(const std::string& name, int num, const std::string& of_what) const {
  std::vector<int> result;
  for (double x : numbers(name, -std::numeric_limits<double>::infinity(), std::numeric_limits<double>::infinity(), false)) {
    const double i = x - first_index();
    if (x != std::floor(x) || i < 0 || i >= num) {
      refuse("'", name, "' must be numbers of ", of_what, ", from ", first_index(), " to ", num - 1 + first_index(), ", and one is ", x, ".");
    }
    result.push_back(static_cast<int>(i));
  }
  return result;
}

std::vector<std::vector<int>> Reader::lists_of_rows(const std::string& name, int num_lists, int n) const {
  const Value* v = find(name);
  if (v == nullptr) {
    return {};
  }
  if (!v->is_list()) {
    refuse("'", name, "' must be a list with the numbers of the observations for each tree.");
  }
  if (v->size() < static_cast<std::size_t>(num_lists)) {
    refuse("'", name, "' must have an element for each of the ", num_lists, " trees, not ", v->size(), ".");
  }
  std::vector<std::vector<int>> result(v->size());  // there may be more, for trees that are added later
  for (std::size_t t = 0; t < result.size(); t++) {
    const Value& rows = v->items()[t];
    bool right = rows.is_numeric() || rows.size() == 0;
    result[t].reserve(rows.size());
    for (double x : rows.numbers()) {
      const double i = x - first_index();
      right = right && x == std::floor(x) && i >= 0 && i < n;
      result[t].push_back(right ? static_cast<int>(i) : 0);
    }
    if (!right) {
      refuse("The elements of '", name, "' must be numbers of observations, from ", first_index(), " to ", n - 1 + first_index(), ".");
    }
  }
  return result;
}

std::int64_t Reader::seed(const std::string& name, std::int64_t usual) const {
  const double x = number(name, 0);
  if (std::abs(x) > 9007199254740992.0) {
    refuse("'", name, "' is too large.");
  }
  return given(name) ? static_cast<std::int64_t>(std::floor(x)) : usual;
}

void Reader::finish() const {
  std::vector<std::string> unknown;
  for (const std::string& name : arguments_.all().names()) {
    if (known_.count(name) == 0) {
      unknown.push_back("'" + name + "'");
    }
  }
  if (!unknown.empty()) {
    refuse(function_, " has no argument ", joined(unknown), ".");
  }
}

}  // namespace api
}  // namespace yarf
