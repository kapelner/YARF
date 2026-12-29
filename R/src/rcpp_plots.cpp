// The interface to R of yarf_plots.h: the tables of the plots as lists. Labels that a plot does not have are NULL, and limits have two numbers.
#include "yarf_forest.h"

#include "rcpp_convert.h"
#include "rcpp_plots.h"
#include "yarf_plots.h"
#include "yarf_tree_html.h"
#include "yarf_tree_picture.h"

namespace {

// the columns x and y
Rcpp::List list_of(const yarf::Curve& curve, const yarf::Labels& labels) {
  return Rcpp::List::create(Rcpp::_["points"] = Rcpp::DataFrame::create(Rcpp::_["x"] = curve.x, Rcpp::_["y"] = curve.y), Rcpp::_["x_limits"] = yarf_r::range_of(curve.x_limits),
                            Rcpp::_["y_limits"] = yarf_r::range_of(curve.y_limits), Rcpp::_["labels"] = yarf_r::list_of(labels));
}

Rcpp::List list_of(const yarf::Bars& bars) {
  Rcpp::DataFrame table = bars.low.empty()
                              ? Rcpp::DataFrame::create(Rcpp::_["name"] = yarf_r::utf8(bars.names), Rcpp::_["value"] = bars.value)
                              : Rcpp::DataFrame::create(Rcpp::_["name"] = yarf_r::utf8(bars.names), Rcpp::_["value"] = bars.value, Rcpp::_["low"] = bars.low, Rcpp::_["high"] = bars.high);
  return Rcpp::List::create(Rcpp::_["bars"] = table, Rcpp::_["value_limits"] = yarf_r::range_of(bars.value_limits), Rcpp::_["labels"] = yarf_r::list_of(bars.labels));
}

yarf::ErrorKind kind_of(bool custom_cost, bool regression) {
  return custom_cost ? yarf::ErrorKind::CUSTOM : regression ? yarf::ErrorKind::REGRESSION : yarf::ErrorKind::CLASSIFICATION;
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
                            Rcpp::_["x_limits"] = yarf_r::range_of(h.x_limits), Rcpp::_["y_limits"] = yarf_r::range_of(h.y_limits), Rcpp::_["labels"] = yarf_r::list_of(h.labels));
}

// `first` and `second`: features from 1
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_interaction_bars(std::vector<int> first, std::vector<int> second, std::vector<int> count, std::vector<std::string> feature_names, int most) {
  return list_of(yarf::interaction_bars(yarf_r::from_0(first), yarf_r::from_0(second), count, feature_names, most));
}

// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_importance_bars(std::vector<std::string> names, std::vector<double> values, std::vector<double> standard_errors, std::string type, std::string unit, int most) {
  return list_of(yarf::importance_bars(names, values, standard_errors, type, unit, most));
}

namespace {

Rcpp::DataFrame table_of(const yarf::TuningPanels& panels, const yarf::TuningPanels::Points& points) {
  return Rcpp::DataFrame::create(Rcpp::_["setting"] = yarf_r::factor_of(points.setting, panels.settings), Rcpp::_["x"] = yarf_r::factor_of(points.step, panels.steps),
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
                              Rcpp::_["y_limits"] = yarf_r::range_of(p.y_limits), Rcpp::_["labels"] = yarf_r::list_of(p.labels));
  }
  const yarf::TuningCurves c = yarf::tuning_curves(settings, error, best - 1, error_name, num_trees);
  Rcpp::RObject lines = R_NilValue, x_names = R_NilValue;
  if (!c.line_names.empty()) {
    lines = yarf_r::factor_of(c.line, c.line_names);
  }
  if (!c.x_names.empty()) {
    x_names = yarf_r::utf8(c.x_names);
  }
  return Rcpp::List::create(Rcpp::_["points"] = Rcpp::DataFrame::create(Rcpp::_["x"] = c.x, Rcpp::_["y"] = c.y), Rcpp::_["line"] = lines, Rcpp::_["legend"] = yarf_r::text_or_null(c.legend),
                            Rcpp::_["best"] = Rcpp::DataFrame::create(Rcpp::_["x"] = c.best_x, Rcpp::_["y"] = c.best_y), Rcpp::_["x_marks"] = c.x_marks,
                            Rcpp::_["x_names"] = x_names, Rcpp::_["x_limits"] = yarf_r::range_of(c.x_limits), Rcpp::_["y_limits"] = yarf_r::range_of(c.y_limits), Rcpp::_["labels"] = yarf_r::list_of(c.labels));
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

namespace {

double number_in(const Rcpp::List& list, const char* name) { return Rcpp::as<double>(list[name]); }

yarf::TreePictureOptions tree_picture_options(const Rcpp::List& list) {
  yarf::TreePictureOptions options;
  options.max_depth = Rcpp::as<int>(list["max_depth"]);
  options.real_names = Rcpp::as<bool>(list["real_names"]);
  options.margin = number_in(list, "margin");
  options.leaf_distance = number_in(list, "leaf_distance");
  options.depth_distance = number_in(list, "depth_distance");
  options.character_width = number_in(list, "character_width");
  options.font_size = number_in(list, "font_size");
  options.color = Rcpp::as<bool>(list["color"]);
  options.show_data = Rcpp::as<bool>(list["show_data"]);
  options.branch_width = number_in(list, "branch_width");
  options.observation = Rcpp::as<std::vector<double>>(list["observation"]);
  options.class_names = Rcpp::as<std::vector<std::string>>(list["class_names"]);
  return options;
}

}  // namespace

// The same with colors, widths, small plots of the `data` and the path of an observation. options: those of TreePictureOptions, where nothing is an empty vector. `row` of the lines: of the node below, from 1
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_tree_picture(SEXP forest, int t, Rcpp::List options) {
  const yarf::TreePicture p = yarf::tree_picture(yarf_r::forest_of(forest), t, tree_picture_options(options));
  const Rcpp::DataFrame nodes = Rcpp::DataFrame::create(
      Rcpp::_["id"] = p.id, Rcpp::_["x"] = p.x, Rcpp::_["y"] = p.y, Rcpp::_["left"] = p.left, Rcpp::_["right"] = p.right, Rcpp::_["top"] = p.top, Rcpp::_["bottom"] = p.bottom,
      Rcpp::_["class"] = p.color_class, Rcpp::_["shade"] = p.shade, Rcpp::_["on_path"] = Rcpp::LogicalVector(p.on_path.begin(), p.on_path.end()), Rcpp::_["label"] = yarf_r::utf8(p.label),
      Rcpp::_["label_y"] = p.label_y, Rcpp::_["own_value"] = yarf_r::utf8(p.own_value), Rcpp::_["own_value_y"] = p.own_value_y, Rcpp::_["text"] = yarf_r::utf8(p.text),
      Rcpp::_["text_x"] = p.text_x, Rcpp::_["text_y"] = p.text_y, Rcpp::_["stringsAsFactors"] = false);
  Rcpp::IntegerVector rows(p.line_to.begin(), p.line_to.end());
  rows = rows + 1;
  const Rcpp::DataFrame lines =
      Rcpp::DataFrame::create(Rcpp::_["row"] = rows, Rcpp::_["from_x"] = p.from_x, Rcpp::_["from_y"] = p.from_y, Rcpp::_["to_x"] = p.to_x, Rcpp::_["to_y"] = p.to_y,
                              Rcpp::_["width"] = p.line_width, Rcpp::_["on_path"] = Rcpp::LogicalVector(p.line_on_path.begin(), p.line_on_path.end()));
  const yarf::TreePicture::Legend& l = p.legend;
  const Rcpp::List data = Rcpp::List::create(
      Rcpp::_["panels"] = Rcpp::DataFrame::create(Rcpp::_["left"] = p.panel_left, Rcpp::_["right"] = p.panel_right, Rcpp::_["top"] = p.panel_top, Rcpp::_["bottom"] = p.panel_bottom),
      Rcpp::_["points"] = Rcpp::DataFrame::create(Rcpp::_["row"] = yarf_r::from_1(p.point_node), Rcpp::_["x"] = p.point_x, Rcpp::_["y"] = p.point_y),
      Rcpp::_["bars"] = Rcpp::DataFrame::create(Rcpp::_["row"] = yarf_r::from_1(p.bar_node), Rcpp::_["class"] = p.bar_class, Rcpp::_["left"] = p.bar_left, Rcpp::_["right"] = p.bar_right,
                                                Rcpp::_["top"] = p.bar_top, Rcpp::_["bottom"] = p.bar_bottom),
      Rcpp::_["marks"] = Rcpp::DataFrame::create(Rcpp::_["row"] = yarf_r::from_1(p.mark_node), Rcpp::_["kind"] = p.mark_kind, Rcpp::_["from_x"] = p.mark_from_x, Rcpp::_["from_y"] = p.mark_from_y,
                                                 Rcpp::_["to_x"] = p.mark_to_x, Rcpp::_["to_y"] = p.mark_to_y),
      Rcpp::_["note"] = yarf_r::text_or_null(p.note), Rcpp::_["note_x"] = p.note_x, Rcpp::_["note_y"] = p.note_y);
  return Rcpp::List::create(Rcpp::_["width"] = p.width, Rcpp::_["height"] = p.height, Rcpp::_["nodes"] = nodes, Rcpp::_["lines"] = lines, Rcpp::_["data"] = data,
                            Rcpp::_["legend"] = Rcpp::List::create(Rcpp::_["title"] = yarf_r::text_or_null(l.title), Rcpp::_["title_x"] = l.title_x, Rcpp::_["title_y"] = l.title_y, Rcpp::_["size"] = l.size,
                                                                   Rcpp::_["items"] = Rcpp::DataFrame::create(Rcpp::_["x"] = l.x, Rcpp::_["y"] = l.y, Rcpp::_["label_x"] = l.label_x,
                                                                                                              Rcpp::_["class"] = l.color_class, Rcpp::_["shade"] = l.shade,
                                                                                                              Rcpp::_["label"] = yarf_r::utf8(l.label), Rcpp::_["stringsAsFactors"] = false)));
}

// The same as one HTML file, in UTF-8. Colors: red, green and blue in 0, ..., 255
// [[Rcpp::export(rng = false)]]
Rcpp::CharacterVector cpp_tree_html(SEXP forest, int t, Rcpp::List options, std::string title, std::string font_family, std::vector<int> background, std::vector<int> lines, std::vector<int> text) {
  yarf::HtmlStyle style;
  style.title = title;
  style.font_family = font_family;
  for (std::size_t part = 0; part < 3; part++) {
    style.background[part] = background.at(part);
    style.lines[part] = lines.at(part);
    style.text[part] = text.at(part);
  }
  return yarf_r::utf8({yarf::tree_html(yarf_r::forest_of(forest), t, tree_picture_options(options), style)});
}
