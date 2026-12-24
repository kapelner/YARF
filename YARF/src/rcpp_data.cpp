// The interface to R of yarf_data.h. A column is a list with name, values and, for a factor, levels (NULL for numbers).
#include "yarf_forest.h"

#include "yarf_data.h"

#include <Rcpp.h>

namespace {

std::vector<yarf::DataColumn> columns_from(const Rcpp::List& list) {
  std::vector<yarf::DataColumn> columns;
  for (R_xlen_t j = 0; j < list.size(); j++) {
    const Rcpp::List from = list[j];
    yarf::DataColumn column;
    column.name = Rcpp::as<std::string>(from["name"]);
    column.values = Rcpp::as<std::vector<double>>(from["values"]);
    column.is_factor = !Rf_isNull(from["levels"]);
    if (column.is_factor) {
      column.levels = Rcpp::as<std::vector<std::string>>(from["levels"]);
    }
    columns.push_back(std::move(column));
  }
  return columns;
}

// the engine works with bytes, and R sends UTF-8
Rcpp::CharacterVector utf8(const std::vector<std::string>& texts) {
  Rcpp::CharacterVector result(texts.size());
  for (std::size_t i = 0; i < texts.size(); i++) {
    result[i] = Rf_mkCharLenCE(texts[i].data(), static_cast<int>(texts[i].size()), CE_UTF8);
  }
  return result;
}

Rcpp::NumericMatrix matrix_from(const std::vector<double>& x, int n, const std::vector<yarf::Feature>& features) {
  Rcpp::NumericMatrix M(n, static_cast<int>(features.size()));
  std::copy(x.begin(), x.end(), M.begin());
  std::vector<std::string> names;
  for (const yarf::Feature& feature : features) {
    names.push_back(feature.name);
  }
  Rcpp::colnames(M) = utf8(names);
  return M;
}

}  // namespace

// [[Rcpp::export(rng = false)]]
Rcpp::NumericMatrix cpp_model_matrix(Rcpp::List columns, int n) {
  const yarf::ModelMatrix m = yarf::model_matrix(columns_from(columns), n);
  return matrix_from(m.x, n, m.features);
}

// for each feature of the matrix the column of the data it comes from (from 1); the values of `columns` are not used
// [[Rcpp::export(rng = false)]]
std::vector<int> cpp_feature_columns(Rcpp::List columns) {
  std::vector<yarf::DataColumn> without_values = columns_from(columns);
  for (yarf::DataColumn& column : without_values) {
    column.values.clear();
  }
  std::vector<int> result;
  for (const yarf::Feature& feature : yarf::model_matrix(without_values, 0).features) {
    result.push_back(feature.column + 1);
  }
  return result;
}

// `training`: the columns of the training data; their values are not used
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_match_new_data(Rcpp::List columns, int n, Rcpp::List training) {
  std::vector<yarf::DataColumn> of_training = columns_from(training);
  for (yarf::DataColumn& column : of_training) {
    column.values.clear();
  }
  const std::vector<yarf::Feature> features = yarf::model_matrix(of_training, 0).features;
  const yarf::NewData data = yarf::match_new_data(columns_from(columns), n, of_training, features);
  return Rcpp::List::create(Rcpp::_["data"] = matrix_from(data.x, n, features), Rcpp::_["ignored"] = utf8(data.ignored));
}

// a list with the values of each column, by its name
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_impute(Rcpp::List columns, Rcpp::List reference) {
  const std::vector<yarf::DataColumn> imputed = yarf::impute(columns_from(columns), columns_from(reference));
  Rcpp::List result(imputed.size());
  std::vector<std::string> names;
  for (std::size_t j = 0; j < imputed.size(); j++) {
    result[j] = Rcpp::NumericVector(imputed[j].values.begin(), imputed[j].values.end());
    names.push_back(imputed[j].name);
  }
  result.names() = utf8(names);
  return result;
}
