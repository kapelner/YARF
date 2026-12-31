// The interface to R of yarf_forest_plots.h: as in rcpp_plots.cpp
#include "yarf_forest.h"

#include "rcpp_convert.h"
#include "rcpp_plots.h"
#include "yarf_forest_plots.h"

// features: from 1. levels: empty for a number. num_bins: 0 for the usual ones
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_split_values(SEXP forest, std::vector<int> features, std::vector<std::string> levels, int num_bins, std::string name) {
  const yarf::SplitValues s = yarf::split_values(yarf_r::forest_of(forest), yarf_r::from_0(features), levels, num_bins, name);
  Rcpp::RObject x_marks = R_NilValue, x_names = R_NilValue;
  if (!s.x_names.empty()) {
    x_marks = Rcpp::wrap(s.x_marks);
    x_names = yarf_r::utf8(s.x_names);
  }
  return Rcpp::List::create(Rcpp::_["bins"] = Rcpp::DataFrame::create(Rcpp::_["left"] = s.left, Rcpp::_["right"] = s.right, Rcpp::_["count"] = s.count),
                            Rcpp::_["num_splits"] = s.num_splits, Rcpp::_["num_missing"] = s.num_missing, Rcpp::_["num_custom"] = s.num_custom, Rcpp::_["num_infinite"] = s.num_infinite,
                            Rcpp::_["x_marks"] = x_marks, Rcpp::_["x_names"] = x_names, Rcpp::_["turn_names"] = s.turn_names, Rcpp::_["x_limits"] = yarf_r::range_of(s.x_limits),
                            Rcpp::_["y_limits"] = yarf_r::range_of(s.y_limits), Rcpp::_["labels"] = yarf_r::list_of(s.labels));
}

// groups: lists of features from 1
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_first_depths(SEXP forest, Rcpp::List groups, std::vector<std::string> names, int most) {
  const yarf::FirstDepths f = yarf::first_depths(yarf_r::forest_of(forest), yarf_r::rows_from(groups), names, most);
  return Rcpp::List::create(
      Rcpp::_["bars"] = Rcpp::DataFrame::create(Rcpp::_["name"] = yarf_r::utf8(f.names), Rcpp::_["mean"] = f.mean, Rcpp::_["text"] = yarf_r::utf8(f.mean_text), Rcpp::_["stringsAsFactors"] = false),
      Rcpp::_["text_x"] = f.text_x,
      Rcpp::_["parts"] = Rcpp::DataFrame::create(Rcpp::_["row"] = yarf_r::from_1(f.row), Rcpp::_["depth"] = yarf_r::factor_of(f.depth, f.depth_names), Rcpp::_["count"] = f.count, Rcpp::_["low"] = f.low, Rcpp::_["high"] = f.high),
      Rcpp::_["shades"] = f.depth_shades, Rcpp::_["x_limits"] = yarf_r::range_of(f.x_limits), Rcpp::_["labels"] = yarf_r::list_of(f.labels));
}

// rows: from 1, or NULL for all. num_cores is the number of threads
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_oob_diagnostics(SEXP forest, Rcpp::Nullable<Rcpp::IntegerVector> rows, int most_points, int num_cores) {
  const std::vector<int> some = rows.isNotNull() ? yarf_r::from_0(Rcpp::as<std::vector<int>>(rows)) : std::vector<int>();
  const yarf::Diagnostics d = yarf::oob_diagnostics(yarf_r::forest_of(forest), rows.isNotNull() ? &some : nullptr, most_points, num_cores, Rcpp::checkUserInterrupt);
  Rcpp::DataFrame points = Rcpp::DataFrame::create(Rcpp::_["panel"] = yarf_r::factor_of(d.panel, d.panels), Rcpp::_["x"] = d.x, Rcpp::_["y"] = d.y);
  if (!d.size.empty()) {
    points = Rcpp::DataFrame::create(Rcpp::_["panel"] = yarf_r::factor_of(d.panel, d.panels), Rcpp::_["x"] = d.x, Rcpp::_["y"] = d.y, Rcpp::_["size"] = d.size);
  }
  // the corners of each panel, which has limits of its own
  std::vector<int> panel;
  std::vector<double> x, y;
  for (int k : {0, 1}) {
    for (bool low : {true, false}) {
      panel.push_back(k);
      x.push_back(low ? d.x_limits.low : d.x_limits.high);
      y.push_back(low ? d.y_limits[static_cast<std::size_t>(k)].low : d.y_limits[static_cast<std::size_t>(k)].high);
    }
  }
  std::vector<int> line_panel(d.from_x.size());
  for (std::size_t k = 0; k < line_panel.size(); k++) {
    line_panel[k] = static_cast<int>(k);
  }
  return Rcpp::List::create(
      Rcpp::_["points"] = points,
      Rcpp::_["squares"] = Rcpp::DataFrame::create(Rcpp::_["panel"] = yarf_r::factor_of(d.bin_panel, d.panels), Rcpp::_["left"] = d.left, Rcpp::_["right"] = d.right, Rcpp::_["bottom"] = d.bottom,
                                                   Rcpp::_["top"] = d.top, Rcpp::_["count"] = d.count, Rcpp::_["shade"] = d.shade),
      Rcpp::_["lines"] = Rcpp::DataFrame::create(Rcpp::_["panel"] = yarf_r::factor_of(line_panel, d.panels), Rcpp::_["from_x"] = d.from_x, Rcpp::_["from_y"] = d.from_y,
                                                 Rcpp::_["to_x"] = d.to_x, Rcpp::_["to_y"] = d.to_y),
      Rcpp::_["corners"] = Rcpp::DataFrame::create(Rcpp::_["panel"] = yarf_r::factor_of(panel, d.panels), Rcpp::_["x"] = x, Rcpp::_["y"] = y), Rcpp::_["labels"] = yarf_r::list_of(d.labels));
}

// shares and calibration_method: see yarf::ClassThreshold
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_confusion_picture(SEXP forest, std::vector<std::string> classes, Rcpp::Nullable<Rcpp::IntegerVector> rows, std::vector<double> shares, int calibration_method, int num_cores) {
  const std::vector<int> some = rows.isNotNull() ? yarf_r::from_0(Rcpp::as<std::vector<int>>(rows)) : std::vector<int>();
  const yarf::ConfusionPicture c = yarf::confusion_picture(yarf_r::forest_of(forest), classes, rows.isNotNull() ? &some : nullptr, num_cores, Rcpp::checkUserInterrupt,
                                                             yarf::ClassThreshold{shares, static_cast<yarf::CalibrationMethod>(calibration_method)});
  return Rcpp::List::create(Rcpp::_["cells"] = Rcpp::DataFrame::create(Rcpp::_["actual"] = yarf_r::from_1(c.actual), Rcpp::_["predicted"] = yarf_r::from_1(c.predicted), Rcpp::_["count"] = c.count,
                                                                       Rcpp::_["share"] = c.share, Rcpp::_["text"] = yarf_r::utf8(c.text), Rcpp::_["stringsAsFactors"] = false),
                            Rcpp::_["names"] = yarf_r::utf8(c.names), Rcpp::_["text_points"] = c.text_points, Rcpp::_["name_points"] = c.name_points, Rcpp::_["turn_names"] = c.turn_names,
                            Rcpp::_["labels"] = yarf_r::list_of(c.labels));
}

// training: the columns of the data with their values. first and second: from 1. at, is_set: for each column, or empty
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_boundaries(SEXP forest, Rcpp::List training, int first, int second, int num_cells, std::vector<double> at, std::vector<int> is_set, std::vector<std::string> class_names, Rcpp::RObject calibration,
                          std::vector<double> shares, int most_points, int num_cores) {
  yarf::BoundaryOptions options;
  options.first = first - 1;
  options.second = second - 1;
  options.num_cells = num_cells;
  options.at = at;
  options.is_set.assign(is_set.begin(), is_set.end());
  options.class_names = class_names;
  options.calibration = yarf_r::calibration_from(calibration);
  options.shares = shares;
  options.most_points = most_points;
  const yarf::Boundaries b = yarf::boundaries(yarf_r::forest_of(forest), yarf_r::columns_from(training), options, num_cores, Rcpp::checkUserInterrupt);
  const auto texts_or_null = [](const std::vector<std::string>& texts) { return texts.empty() ? Rcpp::RObject(R_NilValue) : Rcpp::RObject(yarf_r::utf8(texts)); };
  const auto numbers_or_null = [](const std::vector<double>& numbers) { return numbers.empty() ? Rcpp::RObject(R_NilValue) : Rcpp::RObject(Rcpp::wrap(numbers)); };
  return Rcpp::List::create(
      Rcpp::_["cells"] = Rcpp::DataFrame::create(Rcpp::_["x"] = b.x, Rcpp::_["y"] = b.y, Rcpp::_["left"] = b.left, Rcpp::_["right"] = b.right, Rcpp::_["bottom"] = b.bottom, Rcpp::_["top"] = b.top,
                                                 Rcpp::_["value"] = b.value, Rcpp::_["class"] = b.color_class, Rcpp::_["shade"] = b.shade),
      Rcpp::_["points"] = Rcpp::DataFrame::create(Rcpp::_["x"] = b.point_x, Rcpp::_["y"] = b.point_y, Rcpp::_["class"] = b.point_class, Rcpp::_["shade"] = b.point_shade),
      Rcpp::_["legend"] = Rcpp::DataFrame::create(Rcpp::_["shade"] = b.legend_shade, Rcpp::_["class"] = b.legend_class, Rcpp::_["label"] = yarf_r::utf8(b.legend_label),
                                                  Rcpp::_["stringsAsFactors"] = false),
      Rcpp::_["x_marks"] = numbers_or_null(b.x_marks), Rcpp::_["x_names"] = texts_or_null(b.x_names), Rcpp::_["y_marks"] = numbers_or_null(b.y_marks),
      Rcpp::_["y_names"] = texts_or_null(b.y_names), Rcpp::_["turn_names"] = b.turn_names, Rcpp::_["x_limits"] = yarf_r::range_of(b.x_limits), Rcpp::_["y_limits"] = yarf_r::range_of(b.y_limits),
      Rcpp::_["labels"] = yarf_r::list_of(b.labels));
}

// groups: lists of features from 1, from the most important one
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_importance_matrix(SEXP forest, Rcpp::List groups, std::vector<std::string> names, std::vector<double> importance, std::string type, std::string unit, int most) {
  const yarf::ImportanceMatrix m = yarf::importance_matrix(yarf_r::forest_of(forest), yarf_r::rows_from(groups), names, importance, type, unit, most);
  return Rcpp::List::create(Rcpp::_["cells"] = Rcpp::DataFrame::create(Rcpp::_["row"] = yarf_r::from_1(m.row), Rcpp::_["column"] = yarf_r::from_1(m.column),
                                                                       Rcpp::_["is_importance"] = Rcpp::LogicalVector(m.is_importance.begin(), m.is_importance.end()), Rcpp::_["value"] = m.value,
                                                                       Rcpp::_["shade"] = m.shade, Rcpp::_["text"] = yarf_r::utf8(m.text), Rcpp::_["stringsAsFactors"] = false),
                            Rcpp::_["names"] = yarf_r::utf8(m.names), Rcpp::_["text_points"] = m.text_points, Rcpp::_["name_points"] = m.name_points, Rcpp::_["turn_names"] = m.turn_names,
                            Rcpp::_["labels"] = yarf_r::list_of(m.labels));
}
