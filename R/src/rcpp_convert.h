// Conversions that several of the files rcpp_*.cpp need. They run on R's main thread only.
#ifndef YARF_RCPP_CONVERT_H
#define YARF_RCPP_CONVERT_H

#include "yarf_calibration.h"
#include "yarf_data.h"
#include "yarf_forest.h"

#include <Rcpp.h>

// Between R's objects and those of the engine. A column of data is a list with name, values, levels (NULL for numbers) and
// ordered (are the levels those of an ordered factor, which the trees take as numbers?).
namespace yarf_r {

// The forest behind a pointer of R, which R owns and deletes. An error of R if it is gone, as after loading a model from a file
inline yarf::ForestModel& forest_of(SEXP forest) {
  if (TYPEOF(forest) != EXTPTRSXP || R_ExternalPtrAddr(forest) == nullptr) {
    Rcpp::stop("this forest is not in memory");
  }
  return *static_cast<yarf::ForestModel*>(R_ExternalPtrAddr(forest));
}

// R deletes the forest when it collects the pointer, or at the end of the session, which also stops its threads
typedef Rcpp::XPtr<yarf::ForestModel, Rcpp::PreserveStorage, Rcpp::standard_delete_finalizer<yarf::ForestModel>, true> ForestPtr;
inline SEXP pointer_to(std::unique_ptr<yarf::ForestModel> forest) { return ForestPtr(forest.release()); }

// The engine works with bytes, and R sends UTF-8: here the texts go back marked as such
inline Rcpp::CharacterVector utf8(const std::vector<std::string>& texts) {
  Rcpp::CharacterVector result(texts.size());
  for (std::size_t i = 0; i < texts.size(); i++) {
    result[i] = Rf_mkCharLenCE(texts[i].data(), static_cast<int>(texts[i].size()), CE_UTF8);
  }
  return result;
}

inline std::vector<yarf::DataColumn> columns_from(const Rcpp::List& list) {
  std::vector<yarf::DataColumn> columns;
  for (R_xlen_t j = 0; j < list.size(); j++) {
    const Rcpp::List from = list[j];
    yarf::DataColumn column;
    column.name = Rcpp::as<std::string>(from["name"]);
    column.values = Rcpp::as<std::vector<double>>(from["values"]);
    if (!Rf_isNull(from["levels"])) {
      column.levels = Rcpp::as<std::vector<std::string>>(from["levels"]);
      column.is_factor = !Rcpp::as<bool>(from["ordered"]);
      column.grouped = column.is_factor && from.containsElementNamed("grouped") && Rcpp::as<bool>(from["grouped"]);
    }
    columns.push_back(std::move(column));
  }
  return columns;
}

inline Rcpp::List list_of(const std::vector<yarf::DataColumn>& columns) {
  Rcpp::List result(columns.size());
  for (std::size_t j = 0; j < columns.size(); j++) {
    const yarf::DataColumn& column = columns[j];
    const bool has_levels = column.is_factor || !column.levels.empty();
    result[j] = Rcpp::List::create(Rcpp::_["name"] = utf8({column.name}), Rcpp::_["values"] = column.values,
                                   Rcpp::_["levels"] = has_levels ? Rcpp::RObject(utf8(column.levels)) : Rcpp::RObject(R_NilValue),
                                   Rcpp::_["ordered"] = has_levels && !column.is_factor, Rcpp::_["grouped"] = column.grouped);
  }
  return result;
}

// lists of rows: from 1 in R, from 0 in the engine
inline std::vector<std::vector<int>> rows_from(const Rcpp::List& lists) {
  std::vector<std::vector<int>> result(lists.size());
  for (R_xlen_t t = 0; t < lists.size(); t++) {
    result[t] = Rcpp::as<std::vector<int>>(lists[t]);
    for (int& row : result[t]) {
      row--;
    }
  }
  return result;
}

inline Rcpp::List list_of(const std::vector<std::vector<int>>& rows) {
  Rcpp::List result(rows.size());
  for (std::size_t t = 0; t < rows.size(); t++) {
    const Rcpp::IntegerVector from_0(rows[t].begin(), rows[t].end());
    result[t] = Rcpp::IntegerVector(from_0 + 1);
  }
  return result;
}

// the names of these levels of a feature
inline Rcpp::CharacterVector names_of_levels(const yarf::TrainingData& data, int feature, const yarf::LevelSet& levels) {
  std::vector<std::string> names;
  for (int level : levels.levels()) {
    names.push_back(data.levels.at(static_cast<std::size_t>(feature)).at(static_cast<std::size_t>(level) - 1));
  }
  return utf8(names);
}

// How nodes are split, from what splitting_of() in R returns, and back
inline void set_splitting(yarf::Settings& settings, const Rcpp::List& splitting) {
  settings.split_rule = static_cast<yarf::SplitRule>(Rcpp::as<int>(splitting["split_rule"]));
  settings.num_random_splits = Rcpp::as<int>(splitting["num_random_splits"]);
  settings.monotone = Rcpp::as<std::vector<int>>(splitting["monotone"]);
  settings.feature_penalties = Rcpp::as<std::vector<double>>(splitting["feature_penalties"]);
  settings.redraw_constant = Rcpp::as<bool>(splitting["redraw_constant"]);
  settings.honest = Rcpp::as<bool>(splitting["honest"]);
  settings.interaction_groups.clear();
  const Rcpp::List groups = splitting["interaction_groups"];
  for (R_xlen_t g = 0; g < groups.size(); g++) {
    settings.interaction_groups.push_back(Rcpp::as<std::vector<int>>(groups[g]));
  }
}

// The length of the blocks, whether they are circular, and the gap around what is used: a list
inline void set_blocks(yarf::Settings& settings, const Rcpp::List& blocks) {
  settings.block_length = Rcpp::as<int>(blocks["length"]);
  settings.circular_blocks = Rcpp::as<bool>(blocks["circular"]);
  settings.oob_gap = Rcpp::as<int>(blocks["gap"]);
}

inline Rcpp::List splitting_of(const yarf::Settings& settings) {
  return Rcpp::List::create(Rcpp::_["split_rule"] = static_cast<int>(settings.split_rule), Rcpp::_["num_random_splits"] = settings.num_random_splits, Rcpp::_["monotone"] = settings.monotone,
                            Rcpp::_["interaction_groups"] = Rcpp::wrap(settings.interaction_groups),
                            Rcpp::_["feature_penalties"] = settings.feature_penalties, Rcpp::_["redraw_constant"] = settings.redraw_constant, Rcpp::_["honest"] = settings.honest);
}

// The correction of the probabilities: a list with the number of the `method` and the `curves`, or NULL for none
inline yarf::Calibration calibration_from(const Rcpp::RObject& from) {
  yarf::Calibration calibration;
  if (!from.isNULL()) {
    const Rcpp::List list(from);
    calibration.method = static_cast<yarf::CalibrationMethod>(Rcpp::as<int>(list["method"]));
    const Rcpp::List curves = list["curves"];
    for (R_xlen_t k = 0; k < curves.size(); k++) {
      calibration.curves.push_back(yarf::CalibrationCurve{Rcpp::as<std::vector<double>>(curves[k])});
    }
  }
  return calibration;
}

inline Rcpp::RObject list_of(const yarf::Calibration& calibration) {
  if (calibration.method == yarf::CalibrationMethod::NONE) {
    return R_NilValue;
  }
  Rcpp::List curves(calibration.curves.size());
  for (std::size_t k = 0; k < calibration.curves.size(); k++) {
    curves[k] = calibration.curves[k].numbers;
  }
  return Rcpp::List::create(Rcpp::_["method"] = static_cast<int>(calibration.method), Rcpp::_["curves"] = curves);
}

}  // namespace yarf_r

#endif
