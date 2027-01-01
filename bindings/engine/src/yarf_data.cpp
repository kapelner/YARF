// The model matrix, new data and imputation: see yarf_data.h
#include "yarf_forest.h"

#include "yarf_data.h"
#include "yarf_math.h"

#include <algorithm>
#include <iterator>
#include <unordered_map>

namespace yarf {

namespace {

// throws unless the column has n values and those of a factor are levels
void check_column(const DataColumn& column, int n) {
  if (column.values.size() != static_cast<std::size_t>(n)) {
    throw std::invalid_argument("the column \"" + column.name + "\" has " + std::to_string(column.values.size()) +
                                " values instead of " + std::to_string(n));
  }
  if (column.is_factor) {
    for (double value : column.values) {
      if (!is_missing(value) && !(value >= 1 && value <= static_cast<double>(column.levels.size()))) {
        throw std::invalid_argument("the column \"" + column.name + "\" has a value that is none of its levels");
      }
    }
  }
}

// level: from 0 here
std::string dummy_name(const DataColumn& column, std::size_t level) { return column.name + "_" + column.levels[level]; }

// The mean; with both -Inf and Inf, which have none, that of the finite numbers, or 0 if there are none. MISSING only if there are no values
double mean_for_missing(const std::vector<double>& values) {
  const double mean = mean_of(values);
  if (!is_missing(mean) || std::all_of(values.begin(), values.end(), is_missing)) {
    return mean;
  }
  std::vector<double> finite;
  std::copy_if(values.begin(), values.end(), std::back_inserter(finite), [](double value) { return std::isfinite(value); });
  return finite.empty() ? 0 : mean_of(finite);
}

// 1, 2, ...; the first one of several. MISSING if there are no values. Only for a factor
double most_frequent_level(const DataColumn& column) {
  std::vector<int> counts(column.levels.size(), 0);
  for (double value : column.values) {
    if (!is_missing(value)) {
      counts[static_cast<std::size_t>(value) - 1]++;
    }
  }
  const auto most = std::max_element(counts.begin(), counts.end());
  return most == counts.end() || *most == 0 ? MISSING : 1.0 + static_cast<double>(most - counts.begin());
}

}  // namespace

std::vector<DataColumn> impute(const std::vector<DataColumn>& data, const std::vector<DataColumn>& reference) {
  if (data.size() != reference.size()) {
    throw std::invalid_argument("impute: both data sets must have the same columns");
  }
  std::vector<DataColumn> result;
  for (std::size_t j = 0; j < data.size(); j++) {
    check_column(data[j], static_cast<int>(data[j].values.size()));
    check_column(reference[j], static_cast<int>(reference[j].values.size()));
    if (data[j].is_factor != reference[j].is_factor || (data[j].is_factor && data[j].levels != reference[j].levels)) {
      throw std::invalid_argument("impute: the column \"" + data[j].name + "\" must have the same type and levels in both data sets");
    }
    DataColumn column = data[j];
    if (std::any_of(column.values.begin(), column.values.end(), is_missing)) {
      const double value = column.is_factor ? most_frequent_level(reference[j]) : mean_for_missing(reference[j].values);
      if (is_missing(value)) {
        continue;
      }
      std::replace_if(column.values.begin(), column.values.end(), is_missing, value);
    }
    result.push_back(std::move(column));
  }
  return result;
}

std::vector<std::vector<int>> feature_groups(const std::vector<int>& columns, int num_columns) {
  std::vector<std::vector<int>> groups(num_columns);
  for (std::size_t j = 0; j < columns.size(); j++) {
    groups.at(columns[j]).push_back(static_cast<int>(j));
  }
  return groups;
}

ModelMatrix model_matrix(const std::vector<DataColumn>& data, int n) {
  ModelMatrix m;
  m.n = n;
  for (std::size_t j = 0; j < data.size(); j++) {
    check_column(data[j], n);
    if (!data[j].is_factor || data[j].grouped) {
      m.features.push_back(Feature{static_cast<int>(j), data[j].is_factor ? GROUPED : 0, data[j].name});
    }
  }
  for (std::size_t j = 0; j < data.size(); j++) {
    for (std::size_t k = 0; data[j].is_factor && !data[j].grouped && k < data[j].levels.size(); k++) {
      m.features.push_back(Feature{static_cast<int>(j), static_cast<int>(k) + 1, dummy_name(data[j], k)});
    }
  }
  m.x.reserve(static_cast<std::size_t>(n) * m.features.size());
  for (const Feature& feature : m.features) {
    for (double value : data[feature.column].values) {
      m.x.push_back(feature.level <= 0 || is_missing(value) ? value : (value == feature.level ? 1 : 0));
    }
  }
  return m;
}

NewData match_new_data(const std::vector<DataColumn>& data, int n, const std::vector<DataColumn>& training,
                       const std::vector<Feature>& features) {
  std::unordered_map<std::string, std::size_t> column_of;
  for (std::size_t j = 0; j < data.size(); j++) {
    check_column(data[j], n);
    column_of.emplace(data[j].name, j);
  }
  // for each column of the training data the one of the new data, and for each level of the new one that of the training data
  std::vector<const DataColumn*> matched(training.size());
  std::vector<std::vector<int>> level_of(training.size());
  std::vector<std::vector<std::string>> unseen(data.size());  // the levels that occur only in the new data
  std::vector<char> known(data.size(), 0);
  for (std::size_t j = 0; j < training.size(); j++) {
    const auto found = column_of.find(training[j].name);
    if (found == column_of.end()) {
      throw std::invalid_argument("the new data do not have the column \"" + training[j].name + "\" of the training data");
    }
    const DataColumn& column = data[found->second];
    if (column.is_factor != training[j].is_factor) {
      throw std::invalid_argument("the column \"" + column.name + "\" is " + (column.is_factor ? "categorical" : "numeric") +
                                  " in the new data but not in the training data");
    }
    matched[j] = &column;
    known[found->second] = 1;
    if (!column.is_factor) {
      continue;
    }
    std::unordered_map<std::string, int> training_level;
    for (std::size_t k = 0; k < training[j].levels.size(); k++) {
      training_level.emplace(training[j].levels[k], static_cast<int>(k) + 1);
    }
    std::vector<char> occurs(column.levels.size(), 0);
    for (double value : column.values) {
      if (!is_missing(value)) {
        occurs[static_cast<std::size_t>(value) - 1] = 1;
      }
    }
    for (std::size_t k = 0; k < column.levels.size(); k++) {
      const auto level = training_level.find(column.levels[k]);
      level_of[j].push_back(level == training_level.end() ? 0 : level->second);
      if (level == training_level.end() && occurs[k]) {
        unseen[found->second].push_back(dummy_name(column, k));
      }
    }
  }
  NewData result;
  for (std::size_t j = 0; j < data.size(); j++) {
    if (!known[j]) {
      result.ignored.push_back(data[j].name);
    }
    result.ignored.insert(result.ignored.end(), unseen[j].begin(), unseen[j].end());
  }
  result.x.reserve(static_cast<std::size_t>(n) * features.size());
  for (const Feature& feature : features) {
    const std::vector<int>& levels = level_of.at(feature.column);
    for (double value : matched[feature.column]->values) {
      if (feature.level == 0 || is_missing(value)) {
        result.x.push_back(value);
        continue;
      }
      const int level = levels[static_cast<std::size_t>(value) - 1];
      result.x.push_back(feature.level == GROUPED ? level : level == feature.level ? 1 : 0);
    }
  }
  return result;
}

}  // namespace yarf
