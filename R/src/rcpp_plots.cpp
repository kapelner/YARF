// The interface to R of yarf_plots.h: the tables of the plots as lists. Labels that a plot does not have are NULL, and limits have two numbers.
#include "yarf_forest.h"

#include "rcpp_convert.h"
#include "yarf_plots.h"

namespace {

Rcpp::NumericVector range_of(const yarf::Limits& limits) { return Rcpp::NumericVector::create(limits.low, limits.high); }

SEXP text_or_null(const std::string& text) { return text.empty() ? R_NilValue : Rcpp::wrap(yarf_r::utf8({text})); }

Rcpp::List list_of(const yarf::Labels& labels) {
  return Rcpp::List::create(Rcpp::_["title"] = text_or_null(labels.title), Rcpp::_["subtitle"] = text_or_null(labels.subtitle), Rcpp::_["x"] = text_or_null(labels.x),
                            Rcpp::_["y"] = text_or_null(labels.y));
}

// the columns x and y
Rcpp::List list_of(const yarf::Curve& curve, const yarf::Labels& labels) {
  return Rcpp::List::create(Rcpp::_["points"] = Rcpp::DataFrame::create(Rcpp::_["x"] = curve.x, Rcpp::_["y"] = curve.y), Rcpp::_["x_limits"] = range_of(curve.x_limits),
                            Rcpp::_["y_limits"] = range_of(curve.y_limits), Rcpp::_["labels"] = list_of(labels));
}

Rcpp::List list_of(const yarf::Bars& bars) {
  Rcpp::DataFrame table = bars.low.empty()
                              ? Rcpp::DataFrame::create(Rcpp::_["name"] = yarf_r::utf8(bars.names), Rcpp::_["value"] = bars.value)
                              : Rcpp::DataFrame::create(Rcpp::_["name"] = yarf_r::utf8(bars.names), Rcpp::_["value"] = bars.value, Rcpp::_["low"] = bars.low, Rcpp::_["high"] = bars.high);
  return Rcpp::List::create(Rcpp::_["bars"] = table, Rcpp::_["value_limits"] = range_of(bars.value_limits), Rcpp::_["labels"] = list_of(bars.labels));
}

yarf::ErrorKind kind_of(bool custom_cost, bool regression) {
  return custom_cost ? yarf::ErrorKind::CUSTOM : regression ? yarf::ErrorKind::REGRESSION : yarf::ErrorKind::CLASSIFICATION;
}

std::vector<int> from_0(std::vector<int> numbers) {
  for (int& number : numbers) {
    number--;
  }
  return numbers;
}

}  // namespace

// num_recent: 0 for no plot of the last steps alone. `recent` is NULL if there is none
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_error_curve(std::vector<double> costs, int num_trees_of_last, int num_recent, bool custom_cost, bool regression) {
  const yarf::ErrorCurve curve = yarf::error_curve(costs, num_trees_of_last, num_recent, kind_of(custom_cost, regression));
  return Rcpp::List::create(Rcpp::_["all"] = list_of(curve.all, curve.labels),
                            Rcpp::_["recent"] = curve.recent.x.empty() ? R_NilValue : Rcpp::wrap(list_of(curve.recent, curve.labels)));
}

// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_rate_curve(std::vector<double> x, std::vector<double> y, std::string x_name, std::string y_name) {
  const yarf::RateCurve curve = yarf::rate_curve(x, y, x_name, y_name);
  return list_of(curve.curve, curve.labels);
}

// [[Rcpp::export(rng = false)]]
Rcpp::CharacterVector cpp_permutation_title(std::vector<std::string> covariates) { return yarf_r::utf8({yarf::permutation_title(covariates)}); }

// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_permutation_histogram(std::vector<double> permuted, double observed, double p_value, std::vector<std::string> covariates, bool custom_cost, bool regression) {
  const yarf::Histogram h = yarf::permutation_histogram(permuted, observed, p_value, covariates, kind_of(custom_cost, regression));
  return Rcpp::List::create(Rcpp::_["bins"] = Rcpp::DataFrame::create(Rcpp::_["left"] = h.left, Rcpp::_["right"] = h.right, Rcpp::_["count"] = h.count), Rcpp::_["line"] = h.line,
                            Rcpp::_["x_limits"] = range_of(h.x_limits), Rcpp::_["y_limits"] = range_of(h.y_limits), Rcpp::_["labels"] = list_of(h.labels));
}

// `first` and `second`: features from 1
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_interaction_bars(std::vector<int> first, std::vector<int> second, std::vector<int> count, std::vector<std::string> feature_names, int most) {
  return list_of(yarf::interaction_bars(from_0(first), from_0(second), count, feature_names, most));
}

// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_importance_bars(std::vector<std::string> names, std::vector<double> values, std::vector<double> standard_errors, std::string type, std::string unit, int most) {
  return list_of(yarf::importance_bars(names, values, standard_errors, type, unit, most));
}

namespace {

// places from 0 as a factor
Rcpp::IntegerVector factor_of(const std::vector<int>& places, const std::vector<std::string>& levels) {
  Rcpp::IntegerVector codes(places.begin(), places.end());
  codes = codes + 1;
  codes.attr("levels") = yarf_r::utf8(levels);
  codes.attr("class") = "factor";
  return codes;
}

Rcpp::DataFrame table_of(const yarf::TuningPanels& panels, const yarf::TuningPanels::Points& points) {
  return Rcpp::DataFrame::create(Rcpp::_["setting"] = factor_of(points.setting, panels.settings), Rcpp::_["x"] = factor_of(points.step, panels.steps),
                                 Rcpp::_["y"] = points.y);
}

}  // namespace

// values: for each setting its values in the combinations, Inf for no limit. best: from 1. num_trees: 0 if they differ. With `medians` if there is a panel for each setting
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_tuning_plot(std::vector<std::string> names, Rcpp::List values, std::vector<double> error, int best, std::string error_name, int num_trees) {
  std::vector<yarf::TunedSetting> settings;
  for (std::size_t s = 0; s < names.size(); s++) {
    settings.push_back({names[s], Rcpp::as<std::vector<double>>(values[static_cast<R_xlen_t>(s)])});
  }
  if (yarf::settings_that_differ(settings).size() > 2) {
    const yarf::TuningPanels p = yarf::tuning_panels(settings, error, best - 1, error_name, num_trees);
    return Rcpp::List::create(Rcpp::_["points"] = table_of(p, p.all), Rcpp::_["medians"] = table_of(p, p.medians), Rcpp::_["best"] = table_of(p, p.best),
                              Rcpp::_["y_limits"] = range_of(p.y_limits), Rcpp::_["labels"] = list_of(p.labels));
  }
  const yarf::TuningCurves c = yarf::tuning_curves(settings, error, best - 1, error_name, num_trees);
  Rcpp::RObject lines = R_NilValue, x_names = R_NilValue;
  if (!c.line_names.empty()) {
    lines = factor_of(c.line, c.line_names);
  }
  if (!c.x_names.empty()) {
    x_names = yarf_r::utf8(c.x_names);
  }
  return Rcpp::List::create(Rcpp::_["points"] = Rcpp::DataFrame::create(Rcpp::_["x"] = c.x, Rcpp::_["y"] = c.y), Rcpp::_["line"] = lines, Rcpp::_["legend"] = text_or_null(c.legend),
                            Rcpp::_["best"] = Rcpp::DataFrame::create(Rcpp::_["x"] = c.best_x, Rcpp::_["y"] = c.best_y), Rcpp::_["x_marks"] = c.x_marks,
                            Rcpp::_["x_names"] = x_names, Rcpp::_["x_limits"] = range_of(c.x_limits), Rcpp::_["y_limits"] = range_of(c.y_limits), Rcpp::_["labels"] = list_of(c.labels));
}

// Tree t (from 0), in pixels from the upper left corner: the nodes and the lines
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_tree_drawing(SEXP forest, int t, int max_depth, bool real_names, double margin, double leaf_distance, double depth_distance, double character_width, double font_size) {
  yarf::TreeOptions options;
  options.max_depth = max_depth;
  options.real_names = real_names;
  options.margin = margin;
  options.leaf_distance = leaf_distance;
  options.depth_distance = depth_distance;
  options.character_width = character_width;
  options.font_size = font_size;
  const yarf::TreeDrawing d = yarf::tree_drawing(yarf_r::forest_of(forest), t, options);
  return Rcpp::List::create(
      Rcpp::_["width"] = d.width, Rcpp::_["height"] = d.height,
      Rcpp::_["nodes"] = Rcpp::DataFrame::create(Rcpp::_["id"] = d.id, Rcpp::_["x"] = d.x, Rcpp::_["y"] = d.y, Rcpp::_["label"] = yarf_r::utf8(d.label), Rcpp::_["label_x"] = d.label_x,
                                                 Rcpp::_["label_y"] = d.label_y, Rcpp::_["text"] = yarf_r::utf8(d.text), Rcpp::_["text_x"] = d.text_x, Rcpp::_["text_y"] = d.text_y,
                                                 Rcpp::_["stringsAsFactors"] = false),
      Rcpp::_["lines"] = Rcpp::DataFrame::create(Rcpp::_["from_x"] = d.from_x, Rcpp::_["from_y"] = d.from_y, Rcpp::_["to_x"] = d.to_x, Rcpp::_["to_y"] = d.to_y));
}
