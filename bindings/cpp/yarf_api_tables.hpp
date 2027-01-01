// Tables of results, and columns of X as the studies and plots take them. Not for languages
#ifndef YARF_API_TABLES_HPP
#define YARF_API_TABLES_HPP

#include "yarf_forest.h"

#include "yarf_api_internal.hpp"
#include "yarf_plots.h"

#include <cmath>
#include <cstdio>

namespace yarf {
namespace api {
namespace tables {

template <class Numbers>
Value whole(const Numbers& x) { return Value::array(Value::Kind::WHOLE, x); }
template <class Numbers>
Value index(const Numbers& x) { return Value::array(Value::Kind::INDEX, x); }  // from 0
template <class Numbers>
Value flags(const Numbers& x) { return Value::array(Value::Kind::FLAG, x); }
inline Value factor(const std::vector<int>& places, const std::vector<std::string>& levels) { return Value::factor(std::vector<double>(places.begin(), places.end()), levels); }
inline Value matrix(std::vector<double> x, int rows, int columns, std::vector<std::string> names = {}) {
  Value result = Value::numbers_of(std::move(x));
  return names.empty() ? result.set_dim({rows, columns}) : result.set_dim({rows, columns}, {{}, std::move(names)});
}
inline Value text_or_none(const std::string& text) { return text.empty() ? Value() : Value::text(text); }
inline Value range_of(const Limits& limits) { return Value::numbers_of({limits.low, limits.high}); }
inline Value labels_of(const Labels& labels) {
  return Value::list().add("title", text_or_none(labels.title)).add("subtitle", text_or_none(labels.subtitle)).add("x", text_or_none(labels.x)).add("y", text_or_none(labels.y));
}

// these elements of a vector or list, in this order
inline Value elements(const Value& from, const std::vector<int>& order) {
  std::vector<std::string> names;
  if (!from.names().empty()) {
    for (int i : order) {
      names.push_back(from.names()[static_cast<std::size_t>(i)]);
    }
  }
  if (from.is_list()) {
    Value result = Value::list();
    for (int i : order) {
      result.append(from.items()[static_cast<std::size_t>(i)]);
    }
    return result.set_names(names);
  }
  if (from.is_text()) {
    std::vector<std::string> texts;
    for (int i : order) {
      texts.push_back(from.texts()[static_cast<std::size_t>(i)]);
    }
    return Value::texts_of(texts).set_names(names);
  }
  std::vector<double> numbers;
  for (int i : order) {
    numbers.push_back(from.numbers()[static_cast<std::size_t>(i)]);
  }
  return (from.is_factor() ? Value::factor(numbers, from.levels(), from.is_ordered()) : Value::array(from.kind(), numbers)).set_names(names);
}
inline Value rows_of(const Value& table, const std::vector<int>& order) {
  Value result = Value::list();
  for (std::size_t j = 0; j < table.size(); j++) {
    result.add(table.names()[j], elements(table.items()[j], order));
  }
  return result;
}

// Numbers with the same number of decimals, as many as the one needs that has the most, for `digits` digits
inline std::vector<std::string> aligned_numbers(const std::vector<double>& x, int digits) {
  int decimals = 0;
  bool scientific = false;
  for (double value : x) {
    if (!std::isfinite(value) || value == 0) {
      continue;
    }
    char text[64];
    std::snprintf(text, sizeof text, "%.*e", digits - 1, value);
    const std::string number(text);
    const std::size_t e = number.find('e');
    const int exponent = std::atoi(number.c_str() + e + 1);
    std::string mantissa = number.substr(0, e);
    while (mantissa.size() > 1 && mantissa.back() == '0' && mantissa.find_first_of(".,") != std::string::npos) {
      mantissa.pop_back();
    }
    const std::size_t mark = mantissa.find_first_of(".,");
    decimals = std::max(decimals, (mark == std::string::npos ? 0 : static_cast<int>(mantissa.size() - mark) - 1) - exponent);
    scientific = scientific || exponent > 14;
  }
  scientific = scientific || decimals > 9;
  std::vector<std::string> result;
  for (double value : x) {
    char text[400];
    std::snprintf(text, sizeof text, scientific ? "%.*e" : "%.*f", scientific ? digits - 1 : decimals, value);
    result.push_back(std::isnan(value) ? "NA" : std::isinf(value) ? (value > 0 ? "Inf" : "-Inf") : std::string(text));
  }
  return result;
}

// A table as text, with the columns aligned on the right and at most `most` rows. row_numbers: in front of each row, from first_index
inline std::string text_of(const Value& table, int digits = 7, bool row_numbers = false, std::size_t most = std::numeric_limits<std::size_t>::max(), int first_index = 1) {
  const std::size_t num_rows = table.size() == 0 ? 0 : std::min(most, table.items()[0].size());
  std::vector<std::vector<std::string>> columns;
  const auto length = [](const std::string& text) { return static_cast<std::size_t>(std::count_if(text.begin(), text.end(), [](char c) { return (static_cast<unsigned char>(c) & 0xC0) != 0x80; })); };
  if (row_numbers) {
    columns.push_back({""});
    for (std::size_t i = 0; i < num_rows; i++) {
      columns[0].push_back(concat(i + static_cast<std::size_t>(first_index)));
    }
  }
  for (std::size_t j = 0; j < table.size(); j++) {
    const Value& column = table.items()[j];
    std::vector<std::string> cells(1, table.names()[j]);
    if (column.is_text()) {
      cells.insert(cells.end(), column.texts().begin(), column.texts().begin() + static_cast<std::ptrdiff_t>(num_rows));
    } else if (column.kind() == Value::Kind::FLAG) {
      for (std::size_t i = 0; i < num_rows; i++) {
        cells.push_back(std::isnan(column.numbers()[i]) ? "NA" : column.numbers()[i] != 0 ? "TRUE" : "FALSE");
      }
    } else if (column.is_numeric()) {
      const std::vector<std::string> numbers = aligned_numbers(std::vector<double>(column.numbers().begin(), column.numbers().begin() + static_cast<std::ptrdiff_t>(num_rows)), column.kind() == Value::Kind::WHOLE ? 15 : digits);
      cells.insert(cells.end(), numbers.begin(), numbers.end());
    } else {
      continue;  // lists have no place in a line
    }
    columns.push_back(std::move(cells));
  }
  std::string result;
  for (std::size_t i = 0; i <= num_rows; i++) {
    for (std::size_t j = 0; j < columns.size(); j++) {
      std::size_t width = 0;
      for (const std::string& cell : columns[j]) {
        width = std::max(width, length(cell));
      }
      const std::string space(width - length(columns[j][i]), ' ');
      const bool left = row_numbers && j == 0;
      result += (row_numbers && j == 0 ? "" : " ") + (left ? columns[j][i] + space : space + columns[j][i]);
    }
    result += "\n";
  }
  return result;
}

// The columns of X that these names or numbers are for; they may be there twice
inline std::vector<int> places_of(const Core& core, const Value& covariates, int first_index) {
  const std::vector<std::string> names = core.column_names();
  if (!(covariates.is_text() || covariates.is_numeric()) || covariates.size() == 0) {
    refuse("'covariates' must be names or numbers of columns of X.");
  }
  std::vector<int> places;
  std::vector<std::string> unknown;
  for (std::size_t k = 0; k < covariates.size(); k++) {
    if (covariates.is_text()) {
      const auto found = std::find(names.begin(), names.end(), covariates.texts()[k]);
      if (found == names.end()) {
        unknown.push_back(covariates.texts()[k]);
      } else {
        places.push_back(static_cast<int>(found - names.begin()));
      }
      continue;
    }
    const double place = covariates.numbers()[k] - first_index;
    if (place >= 0 && place < static_cast<double>(names.size()) && place == std::floor(place)) {
      places.push_back(static_cast<int>(place));
    } else {
      unknown.push_back(significant(covariates.numbers()[k], 15));
    }
  }
  if (!unknown.empty()) {
    refuse("These covariates are not among the columns of X: ", joined(unknown));
  }
  return places;
}

inline std::vector<std::string> names_at(const Core& core, const std::vector<int>& places) {
  std::vector<std::string> names;
  for (int place : places) {
    names.push_back(core.columns[static_cast<std::size_t>(place)].name);
  }
  return names;
}

// Numbers that a language counts from first_index, unless they are marked as indices, which count from 0
inline std::vector<int> from_0(const Value& numbers, int first_index) {
  std::vector<int> result;
  for (double x : numbers.numbers()) {
    result.push_back(std::isnan(x) ? -1 : static_cast<int>(x) - (numbers.kind() == Value::Kind::INDEX ? 0 : first_index));
  }
  return result;
}

inline ErrorKind error_kind(bool custom_cost, bool regression) { return custom_cost ? ErrorKind::CUSTOM : regression ? ErrorKind::REGRESSION : ErrorKind::CLASSIFICATION; }

}  // namespace tables
}  // namespace api
}  // namespace yarf

#endif
