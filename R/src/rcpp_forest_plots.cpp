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

// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_confusion_picture(SEXP forest, std::vector<std::string> classes, Rcpp::Nullable<Rcpp::IntegerVector> rows, int num_cores) {
  const std::vector<int> some = rows.isNotNull() ? yarf_r::from_0(Rcpp::as<std::vector<int>>(rows)) : std::vector<int>();
  const yarf::ConfusionPicture c = yarf::confusion_picture(yarf_r::forest_of(forest), classes, rows.isNotNull() ? &some : nullptr, num_cores, Rcpp::checkUserInterrupt);
  return Rcpp::List::create(Rcpp::_["cells"] = Rcpp::DataFrame::create(Rcpp::_["actual"] = yarf_r::from_1(c.actual), Rcpp::_["predicted"] = yarf_r::from_1(c.predicted), Rcpp::_["count"] = c.count,
                                                                       Rcpp::_["share"] = c.share, Rcpp::_["text"] = yarf_r::utf8(c.text), Rcpp::_["stringsAsFactors"] = false),
                            Rcpp::_["names"] = yarf_r::utf8(c.names), Rcpp::_["text_points"] = c.text_points, Rcpp::_["name_points"] = c.name_points, Rcpp::_["turn_names"] = c.turn_names,
                            Rcpp::_["labels"] = yarf_r::list_of(c.labels));
}
