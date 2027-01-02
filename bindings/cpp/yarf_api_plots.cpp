// What plots show, as named tables: see yarf_plots.hpp
#include "yarf_forest.h"

#include "yarf_plots.hpp"

#include "yarf_api_internal.hpp"
#include "yarf_api_tables.hpp"
#include "yarf_forest_plots.h"
#include "yarf_oob.h"
#include "yarf_studies.h"
#include "yarf_tree_html.h"
#include "yarf_tree_picture.h"

#include <cmath>

namespace yarf {
namespace api {

namespace {

using tables::factor;
using tables::flags;
using tables::index;
using tables::labels_of;
using tables::range_of;
using tables::text_or_none;
using tables::whole;

Value plots_numbers(const std::vector<double>& x) { return Value::numbers_of(x); }
Value plots_numbers_or_none(const std::vector<double>& x) { return x.empty() ? Value() : Value::numbers_of(x); }
Value plots_texts_or_none(const std::vector<std::string>& x) { return x.empty() ? Value() : Value::texts_of(x); }

Value plots_curve(const Curve& curve, const Labels& labels) {
  return Value::list()
      .add("points", Value::list().add("x", plots_numbers(curve.x)).add("y", plots_numbers(curve.y)))
      .add("x_limits", range_of(curve.x_limits))
      .add("y_limits", range_of(curve.y_limits))
      .add("labels", labels_of(labels));
}

Value plots_bars(const Bars& bars) {
  Value table = Value::list().add("name", Value::texts_of(bars.names)).add("value", plots_numbers(bars.value));
  if (!bars.low.empty()) {
    table.add("low", plots_numbers(bars.low)).add("high", plots_numbers(bars.high));
  }
  return Value::list().add("bars", table).add("value_limits", range_of(bars.value_limits)).add("labels", labels_of(bars.labels));
}

Value plots_panels(const TuningPanels& panels, const TuningPanels::Points& points) {
  return Value::list().add("setting", factor(points.setting, panels.settings)).add("x", factor(points.step, panels.steps)).add("y", plots_numbers(points.y));
}

// one name or number of a column of X
int plots_column(const Core& core, const Reader& read, const char* argument) {
  const Value* given = read.find(argument);
  if (given == nullptr || given->size() != 1) {
    refuse("'", argument, "' must be the name or number of one column of X.");
  }
  return tables::places_of(core, *given, read.first_index())[0];
}

void plots_color(const Reader& read, const char* argument, int* color) {
  const std::vector<double> given = read.numbers(argument, 0, 255);
  if (!read.given(argument)) {
    return;
  }
  if (given.size() != 3) {
    refuse("'", argument, "' must be three numbers from 0 to 255: red, green and blue.");
  }
  for (std::size_t part = 0; part < 3; part++) {
    color[part] = static_cast<int>(given[part]);
  }
}

// What both kinds of drawings of a tree take
struct PlotsTree {
  int tree = 0;
  bool boxes = false;  // more than lines and texts
  TreePictureOptions options;
  HtmlStyle style;
  double max_pixels = 0;  // that the file can have along a side; 0: any number
  void check_size(double width, double height) const {
    if (max_pixels > 0 && std::max(width, height) > max_pixels) {
      refuse("The illustration would be ", width, " x ", height, " pixels, but ", max_pixels, " is the limit. Please set 'max_depth' or a smaller 'length_in_px_per_half_split'.");
    }
  }
};

PlotsTree plots_tree_of(const Model& model, const Arguments& arguments, const Caller& caller) {
  Core& core = model.core();
  const Reader read(arguments, "illustrate_trees()");
  PlotsTree result;
  TreePictureOptions& options = result.options;
  const std::vector<int> tree = read.indices("tree", core.forest->num_trees(), "trees");
  if (tree.size() != 1) {
    refuse("'tree' must be the number of one tree.");
  }
  result.tree = tree[0];
  options.max_depth = read.count("max_depth", -1, std::numeric_limits<int>::min());
  options.real_names = read.flag("use_real_names", true);
  options.margin = read.number("margin_in_px", 70);
  options.leaf_distance = 4 * read.number("length_in_px_per_half_split", 20);
  options.depth_distance = read.number("depth_in_px_per_split", 100);
  options.character_width = read.number("character_width_in_px", 4.2);
  options.font_size = read.number("font_size", 12);
  options.color = !read.choice("color_by", "", {"prediction"}).empty();
  options.branch_width = read.number("branch_width", 0, 1);
  options.show_data = read.flag("show_data", false);
  options.class_names = core.y_levels;
  result.style.title = read.text("page_title", concat("Tree ", result.tree + read.first_index(), " of ", core.forest->num_trees()));
  result.max_pixels = read.number("max_pixels", 0, 0);
  result.style.font_family = read.text("font_family", "Arial");
  plots_color(read, "background_rgb_color", result.style.background);
  plots_color(read, "line_rgb_color", result.style.lines);
  plots_color(read, "text_rgb_color", result.style.text);
  const Value* observation = read.find("observation");
  Arguments scripts;
  scripts.first_index = arguments.first_index;
  for (const char* name : {"print_at_split_node_script", "print_at_leaf_script"}) {
    const Value* script = read.find(name);
    scripts.set(name, script == nullptr ? Value() : *script);
  }
  read.finish();
  if (observation != nullptr && observation->is_list()) {
    if (num_rows(*observation) != 1) {
      refuse("'observation' must be a data frame with one row, or the number of a row of the training data.");
    }
    options.observation = model.new_features(*observation, caller).numbers();
  } else if (observation != nullptr) {
    const std::vector<int> row = read.indices("observation", core.forest->n(), "observations");
    if (row.size() != 1) {
      refuse("'observation' must be a data frame with one row, or the number of a row of the training data.");
    }
    for (int j = 0; j < core.forest->p(); j++) {
      options.observation.push_back(core.forest->data().X(row[0], j));
    }
  }
  result.boxes = options.color || read.given("branch_width") || observation != nullptr || options.show_data;
  model.set_custom_functions(scripts, caller);
  return result;
}

std::vector<double> plots_probabilities(Core& core, CalibrationMethod method, const Caller& caller) {
  return oob_probabilities(*core.forest, core.num_classes(), nullptr, caller.num_threads, poll_of(caller), method, core.seed).probabilities;
}

}  // namespace

Results plot_diagnostics(const Model& model, const Arguments& arguments, const Caller& caller) {
  Core& core = model.core();
  const Reader read(arguments, "plot()");
  const std::vector<int> rows = read.indices("indices", core.forest->n(), "observations");
  const int most_points = read.count("most_points", 5000);
  read.finish();
  if (read.given("indices") && rows.empty()) {
    refuse("'indices' must have at least one observation.");
  }
  const std::vector<int>* some = read.given("indices") ? &rows : nullptr;
  if (!core.is_a_regression()) {
    const ConfusionPicture c = confusion_picture(*core.forest, core.y_levels, some, caller.num_threads, poll_of(caller), threshold_of(core, ModelAccess::corrections(model)));
    return Value::list()
        .add("cells", Value::list()
                          .add("actual", index(c.actual))
                          .add("predicted", index(c.predicted))
                          .add("count", whole(c.count))
                          .add("share", plots_numbers(c.share))
                          .add("text", Value::texts_of(c.text)))
        .add("names", Value::texts_of(c.names))
        .add("text_points", Value::number(c.text_points))
        .add("name_points", Value::number(c.name_points))
        .add("turn_names", Value::flag(c.turn_names))
        .add("labels", labels_of(c.labels));
  }
  const Diagnostics d = oob_diagnostics(*core.forest, some, most_points, caller.num_threads, poll_of(caller), line_of(core, ModelAccess::corrections(model)).method == CalibrationMethod::LINE);
  Value points = Value::list().add("panel", factor(d.panel, d.panels)).add("x", plots_numbers(d.x)).add("y", plots_numbers(d.y));
  if (!d.size.empty()) {
    points.add("size", plots_numbers(d.size));
  }
  // the corners of each panel, which has limits of its own
  std::vector<int> panel, line_panel;
  std::vector<double> x, y;
  for (int k : {0, 1}) {
    for (bool low : {true, false}) {
      const Limits& limits = d.y_limits[static_cast<std::size_t>(k)];
      panel.push_back(k);
      x.push_back(low ? d.x_limits.low : d.x_limits.high);
      y.push_back(low ? limits.low : limits.high);
    }
  }
  for (std::size_t k = 0; k < d.from_x.size(); k++) {
    line_panel.push_back(static_cast<int>(k));
  }
  return Value::list()
      .add("points", points)
      .add("squares", Value::list()
                          .add("panel", factor(d.bin_panel, d.panels))
                          .add("left", plots_numbers(d.left))
                          .add("right", plots_numbers(d.right))
                          .add("bottom", plots_numbers(d.bottom))
                          .add("top", plots_numbers(d.top))
                          .add("count", whole(d.count))
                          .add("shade", plots_numbers(d.shade)))
      .add("lines", Value::list()
                        .add("panel", factor(line_panel, d.panels))
                        .add("from_x", plots_numbers(d.from_x))
                        .add("from_y", plots_numbers(d.from_y))
                        .add("to_x", plots_numbers(d.to_x))
                        .add("to_y", plots_numbers(d.to_y)))
      .add("corners", Value::list().add("panel", factor(panel, d.panels)).add("x", plots_numbers(x)).add("y", plots_numbers(y)))
      .add("labels", labels_of(d.labels));
}

Results plot_calibration(const Model& model, const Arguments& arguments, const Caller& caller) {
  Core& core = model.core();
  const Reader read(arguments, "plot_calibration()");
  const int num_points = read.count("num_points", 10);
  read.finish();
  if (core.is_a_regression()) {
    refuse("Only a classification has class probabilities. For a regression, plot() draws the out-of-bag predictions against the responses, before or after YARF_calibrate().");
  }
  check_probabilities(core, caller);
  const Calibration& calibration = calibration_of(core, ModelAccess::corrections(model));
  const std::vector<double> before = plots_probabilities(core, CalibrationMethod::NONE, caller);
  const std::vector<double> after = calibration.method == CalibrationMethod::NONE ? std::vector<double>() : plots_probabilities(core, calibration.method, caller);
  const TrainingData& data = core.forest->data();
  const CalibrationPlot p = calibration_plot(before, after, core.y_levels, std::vector<double>(data.y.data(), data.y.data() + data.n), data.weights, num_points);
  return Value::list()
      .add("points", Value::list()
                         .add("panel", factor(p.panel, p.classes))
                         .add("when", factor(p.after, {"forest", "corrected"}))
                         .add("x", plots_numbers(p.x))
                         .add("y", plots_numbers(p.y))
                         .add("count", whole(p.count)))
      .add("x_limits", plots_numbers({0, 1}))
      .add("y_limits", plots_numbers({0, 1}))
      .add("labels", labels_of(p.labels));
}

Results plot_split_values(const Model& model, const Arguments& arguments, const Caller&) {
  Core& core = model.core();
  const Reader read(arguments, "plot_split_values()");
  const int num_bins = read.count("num_bins", 0), place = plots_column(core, read, "covariate");
  read.finish();
  const DataColumn& column = core.columns[static_cast<std::size_t>(place)];
  const std::vector<int> features = features_of_columns(core, {place});
  if (features.empty()) {
    refuse("The column ", column.name, " has no values, so no tree can split it.");
  }
  if (num_bins > 0 && !column.levels.empty()) {
    refuse("'num_bins' is for numbers, and ", column.name, " is a factor: each of its levels has a bar.");
  }
  const SplitValues s = split_values(*core.forest, features, column.levels, num_bins, column.name);
  return Value::list()
      .add("bins", Value::list().add("left", plots_numbers(s.left)).add("right", plots_numbers(s.right)).add("count", whole(s.count)))
      .add("num_splits", Value::whole(s.num_splits))
      .add("num_missing", Value::whole(s.num_missing))
      .add("num_custom", Value::whole(s.num_custom))
      .add("num_infinite", Value::whole(s.num_infinite))
      .add("x_marks", s.x_names.empty() ? Value() : plots_numbers(s.x_marks))
      .add("x_names", plots_texts_or_none(s.x_names))
      .add("turn_names", Value::flag(s.turn_names))
      .add("x_limits", range_of(s.x_limits))
      .add("y_limits", range_of(s.y_limits))
      .add("labels", labels_of(s.labels));
}

Results plot_first_depths(const Model& model, const Arguments& arguments, const Caller&) {
  Core& core = model.core();
  const Reader read(arguments, "plot_first_depths()");
  const int num_bars = read.count("num_bars", 20);
  const Value* covariates = read.find("covariates");
  read.finish();
  std::vector<int> places;
  if (covariates != nullptr) {
    places = tables::places_of(core, *covariates, read.first_index());
    if (std::set<int>(places.begin(), places.end()).size() != places.size()) {
      refuse("'covariates' has the same column twice.");
    }
  } else {
    for (std::size_t j = 0; j < core.columns.size(); j++) {
      places.push_back(static_cast<int>(j));
    }
  }
  std::vector<std::vector<int>> groups;
  for (int place : places) {
    groups.push_back(features_of_columns(core, {place}));
  }
  const FirstDepths f = first_depths(*core.forest, groups, tables::names_at(core, places), num_bars);
  return Value::list()
      .add("bars", Value::list().add("name", Value::texts_of(f.names)).add("mean", plots_numbers(f.mean)).add("text", Value::texts_of(f.mean_text)))
      .add("text_x", Value::number(f.text_x))
      .add("parts", Value::list()
                        .add("row", index(f.row))
                        .add("depth", factor(f.depth, f.depth_names))
                        .add("count", whole(f.count))
                        .add("low", plots_numbers(f.low))
                        .add("high", plots_numbers(f.high)))
      .add("shades", plots_numbers(f.depth_shades))
      .add("x_limits", range_of(f.x_limits))
      .add("labels", labels_of(f.labels));
}

Results plot_boundaries(const Model& model, const Arguments& arguments, const Caller& caller) {
  Core& core = model.core();
  const Corrections& corrections = ModelAccess::corrections(model);
  const Reader read(arguments, "plot_boundaries()");
  BoundaryOptions options;
  options.num_cells = read.count("num_cells", 100, 2, 2000);
  options.most_points = read.count("num_points", 1000, 0);
  const Value *covariates = read.find("covariates"), *at = read.find("at");
  read.finish();
  const std::vector<std::string> names = core.column_names();
  if (covariates == nullptr || covariates->size() != 2) {
    refuse("'covariates' must be two of the columns of X.");
  }
  const std::vector<int> two = columns_called(*covariates, names, "covariates", read.first_index());
  options.first = two[0];
  options.second = two[1];
  const std::vector<DataColumn> training = columns_with_values(core);
  if (at != nullptr) {
    if (!at->is_list() || num_rows(*at) != 1) {
      refuse("'at' must be a data frame with one row.");
    }
    std::vector<std::string> unknown;
    options.at.assign(names.size(), MISSING);
    options.is_set.assign(names.size(), 0);
    for (std::size_t k = 0; k < at->size(); k++) {
      const std::string& name = at->names()[k];
      const std::size_t j = static_cast<std::size_t>(std::find(names.begin(), names.end(), name) - names.begin());
      if (j == names.size() || static_cast<int>(j) == two[0] || static_cast<int>(j) == two[1]) {
        unknown.push_back(name);
        continue;
      }
      const Value& given = at->items()[k];
      const std::vector<std::string>& levels = training[j].levels;
      options.is_set[j] = 1;
      std::string level;
      bool missing = !given.is_text() && std::isnan(given.as_number());
      if (given.is_text()) {
        level = given.as_text();
      } else if (!missing) {
        level = given.is_factor() ? given.levels().at(static_cast<std::size_t>(given.as_number())) : given.kind() == Value::Kind::FLAG ? (given.as_flag() ? "TRUE" : "FALSE") : significant(given.as_number(), 15);
      }
      if (!missing && levels.empty()) {
        if (given.is_text()) {
          refuse("'at' must have a number for ", name, ".");
        }
        options.at[j] = given.as_number() + (given.is_factor() ? 1 : 0);
      } else if (!missing) {
        const auto found = std::find(levels.begin(), levels.end(), level);
        if (found == levels.end()) {
          refuse("'at' has a level of ", name, " that is not in the training data: ", level);
        }
        options.at[j] = static_cast<double>(found - levels.begin()) + 1;
      }
      if (missing && !core.use_missing_data()) {
        refuse("'at' has a missing value, which this model cannot use: see 'use_missing_data' in ?YARF.");
      }
    }
    if (!unknown.empty()) {
      refuse("'at' can only have the other columns of X, not ", joined(unknown), ".");
    }
  }
  options.class_names = core.y_levels;
  options.calibration = calibration_of(core, corrections);
  options.shares = shares_of(core, corrections, !corrections.calibration_method.empty());
  const Boundaries b = boundaries(*core.forest, training, options, caller.num_threads, poll_of(caller));
  return Value::list()
      .add("cells", Value::list()
                        .add("x", plots_numbers(b.x))
                        .add("y", plots_numbers(b.y))
                        .add("left", plots_numbers(b.left))
                        .add("right", plots_numbers(b.right))
                        .add("bottom", plots_numbers(b.bottom))
                        .add("top", plots_numbers(b.top))
                        .add("value", plots_numbers(b.value))
                        .add("class", whole(b.color_class))
                        .add("shade", plots_numbers(b.shade)))
      .add("points", Value::list().add("x", plots_numbers(b.point_x)).add("y", plots_numbers(b.point_y)).add("class", whole(b.point_class)).add("shade", plots_numbers(b.point_shade)))
      .add("legend", Value::list().add("shade", plots_numbers(b.legend_shade)).add("class", whole(b.legend_class)).add("label", Value::texts_of(b.legend_label)))
      .add("x_marks", plots_numbers_or_none(b.x_marks))
      .add("x_names", plots_texts_or_none(b.x_names))
      .add("y_marks", plots_numbers_or_none(b.y_marks))
      .add("y_names", plots_texts_or_none(b.y_names))
      .add("turn_names", Value::flag(b.turn_names))
      .add("x_limits", range_of(b.x_limits))
      .add("y_limits", range_of(b.y_limits))
      .add("labels", labels_of(b.labels));
}

Results plot_importance_matrix(const Model& model, const Arguments& arguments, const Caller& caller) {
  Core& core = model.core();
  const Reader read(arguments, "plot_importance_matrix()");
  const int most = read.count("num_features", 20);
  const Value* given = read.find("importance");
  read.finish();
  if (given != nullptr && !(given->is_list() && given->has("table") && given->has("type") && given->has("unit"))) {
    refuse("'importance' must be the result of YARF_importance().");
  }
  const Value importance = given == nullptr ? model.importance(Arguments(), caller) : *given;
  const Value& table = importance.at("table");
  std::vector<std::vector<int>> groups;
  for (const Value& columns : table.at("features").items()) {
    groups.push_back(features_of_columns(core, tables::places_of(core, columns, read.first_index())));
  }
  const ImportanceMatrix m =
      importance_matrix(*core.forest, groups, table.at("name").texts(), table.at("importance").numbers(), importance.at("type").as_text(), importance.at("unit").as_text(), most);
  return Value::list()
      .add("cells", Value::list()
                        .add("row", index(m.row))
                        .add("column", index(m.column))
                        .add("is_importance", flags(m.is_importance))
                        .add("value", plots_numbers(m.value))
                        .add("shade", plots_numbers(m.shade))
                        .add("text", Value::texts_of(m.text)))
      .add("names", Value::texts_of(m.names))
      .add("text_points", Value::number(m.text_points))
      .add("name_points", Value::number(m.name_points))
      .add("turn_names", Value::flag(m.turn_names))
      .add("labels", labels_of(m.labels));
}

Results plot_interactions(const Model& model, const Arguments& arguments, const Caller&) {
  Core& core = model.core();
  const Reader read(arguments, "first_order_interaction_investigator()");
  const double most = read.number("num_bars", 50, 1, std::numeric_limits<double>::infinity(), false);
  const bool without_self = read.flag("only_non_self_interactions", false);
  read.finish();
  std::vector<int> first, second, count;
  for (const Interaction& interaction : rank_interactions(core.forest->interaction_counts(), core.forest->p(), without_self)) {
    first.push_back(interaction.first);
    second.push_back(interaction.second);
    count.push_back(interaction.count);
  }
  return plots_bars(interaction_bars(first, second, count, core.forest->data().feature_names, static_cast<int>(std::min(most, static_cast<double>(count.size())))));
}

Results tree_picture(const Model& model, const Arguments& arguments, const Caller& caller) {
  const PlotsTree tree = plots_tree_of(model, arguments, caller);
  if (!tree.boxes) {
    const TreeDrawing d = tree_drawing(*model.core().forest, tree.tree, tree.options);
    tree.check_size(d.width, d.height);
    return Value::list()
        .add("width", Value::number(d.width))
        .add("height", Value::number(d.height))
        .add("nodes", Value::list()
                          .add("id", whole(d.id))
                          .add("x", plots_numbers(d.x))
                          .add("y", plots_numbers(d.y))
                          .add("label", Value::texts_of(d.label))
                          .add("label_x", plots_numbers(d.label_x))
                          .add("label_y", plots_numbers(d.label_y))
                          .add("text", Value::texts_of(d.text))
                          .add("text_x", plots_numbers(d.text_x))
                          .add("text_y", plots_numbers(d.text_y)))
        .add("lines", Value::list().add("from_x", plots_numbers(d.from_x)).add("from_y", plots_numbers(d.from_y)).add("to_x", plots_numbers(d.to_x)).add("to_y", plots_numbers(d.to_y)));
  }
  const TreePicture p = yarf::tree_picture(*model.core().forest, tree.tree, tree.options);
  tree.check_size(p.width, p.height);
  const TreePicture::Legend& l = p.legend;
  return Value::list()
      .add("width", Value::number(p.width))
      .add("height", Value::number(p.height))
      .add("nodes", Value::list()
                        .add("id", whole(p.id))
                        .add("x", plots_numbers(p.x))
                        .add("y", plots_numbers(p.y))
                        .add("left", plots_numbers(p.left))
                        .add("right", plots_numbers(p.right))
                        .add("top", plots_numbers(p.top))
                        .add("bottom", plots_numbers(p.bottom))
                        .add("class", whole(p.color_class))
                        .add("shade", plots_numbers(p.shade))
                        .add("on_path", flags(p.on_path))
                        .add("label", Value::texts_of(p.label))
                        .add("label_y", plots_numbers(p.label_y))
                        .add("own_value", Value::texts_of(p.own_value))
                        .add("own_value_y", plots_numbers(p.own_value_y))
                        .add("text", Value::texts_of(p.text))
                        .add("text_x", plots_numbers(p.text_x))
                        .add("text_y", plots_numbers(p.text_y)))
      .add("lines", Value::list()
                        .add("row", index(p.line_to))
                        .add("from_x", plots_numbers(p.from_x))
                        .add("from_y", plots_numbers(p.from_y))
                        .add("to_x", plots_numbers(p.to_x))
                        .add("to_y", plots_numbers(p.to_y))
                        .add("width", plots_numbers(p.line_width))
                        .add("on_path", flags(p.line_on_path)))
      .add("data", Value::list()
                       .add("panels", Value::list()
                                          .add("left", plots_numbers(p.panel_left))
                                          .add("right", plots_numbers(p.panel_right))
                                          .add("top", plots_numbers(p.panel_top))
                                          .add("bottom", plots_numbers(p.panel_bottom)))
                       .add("points", Value::list().add("row", index(p.point_node)).add("x", plots_numbers(p.point_x)).add("y", plots_numbers(p.point_y)))
                       .add("bars", Value::list()
                                        .add("row", index(p.bar_node))
                                        .add("class", whole(p.bar_class))
                                        .add("left", plots_numbers(p.bar_left))
                                        .add("right", plots_numbers(p.bar_right))
                                        .add("top", plots_numbers(p.bar_top))
                                        .add("bottom", plots_numbers(p.bar_bottom)))
                       .add("marks", Value::list()
                                         .add("row", index(p.mark_node))
                                         .add("kind", whole(p.mark_kind))
                                         .add("from_x", plots_numbers(p.mark_from_x))
                                         .add("from_y", plots_numbers(p.mark_from_y))
                                         .add("to_x", plots_numbers(p.mark_to_x))
                                         .add("to_y", plots_numbers(p.mark_to_y)))
                       .add("note", text_or_none(p.note))
                       .add("note_x", Value::number(p.note_x))
                       .add("note_y", Value::number(p.note_y)))
      .add("legend", Value::list()
                         .add("title", text_or_none(l.title))
                         .add("title_x", Value::number(l.title_x))
                         .add("title_y", Value::number(l.title_y))
                         .add("size", Value::number(l.size))
                         .add("items", Value::list()
                                           .add("x", plots_numbers(l.x))
                                           .add("y", plots_numbers(l.y))
                                           .add("label_x", plots_numbers(l.label_x))
                                           .add("class", whole(l.color_class))
                                           .add("shade", plots_numbers(l.shade))
                                           .add("label", Value::texts_of(l.label))));
}

std::string tree_html(const Model& model, const Arguments& arguments, const Caller& caller) {
  const PlotsTree tree = plots_tree_of(model, arguments, caller);
  return yarf::tree_html(*model.core().forest, tree.tree, tree.options, tree.style);
}

Results plot_importance(const Results& importance, const Arguments& arguments) {
  const Reader read(arguments, "plot()");
  const int num_bars = read.count("num_bars", 20);
  read.finish();
  const Value& table = importance.at("table");
  return plots_bars(importance_bars(table.at("name").texts(), table.at("importance").numbers(), table.at("standard_error").numbers(), importance.at("type").as_text(), importance.at("unit").as_text(), num_bars));
}

Results plot_importance_test(const Results& test, const Arguments& arguments) {
  Reader(arguments, "plot()").finish();
  const std::string kind = test.at("error_kind").as_text();
  const Histogram h = permutation_histogram(test.at("permutation_samples_of_error").numbers(), test.at("observed_error_estimate").as_number(), test.at("pval").as_number(), test.at("covariates").texts(),
                                            tables::error_kind(kind == "custom", kind == "regression"));
  return Value::list()
      .add("bins", Value::list().add("left", plots_numbers(h.left)).add("right", plots_numbers(h.right)).add("count", whole(h.count)))
      .add("line", Value::number(h.line))
      .add("x_limits", range_of(h.x_limits))
      .add("y_limits", range_of(h.y_limits))
      .add("labels", labels_of(h.labels));
}

Results plot_tuning(const Results& results, const Arguments& arguments) {
  const Reader read(arguments, "plot()");
  const Value* of_first_round = results.find("first_trees");
  const int num_trees = read.count("num_trees", of_first_round == nullptr || of_first_round->is_none() ? 0 : static_cast<int>(of_first_round->as_number()), 0);
  read.finish();
  const Value& table = results.at("results");
  const std::vector<double>& errors = table.at("first_error").numbers();
  if (errors.size() == 1) {
    refuse("There is nothing to plot, as only one combination was tried. YARF_convergence() plots the error against the number of trees.");
  }
  std::vector<TunedSetting> settings;
  for (const char* name : {"mtry", "nodesize", "sample_fraction", "max_leaves", "max_depth", "min_leaf_size", "redraw_constant"}) {
    if (table.has(name)) {
      settings.push_back({name, table.at(name).numbers()});
    }
  }
  const std::string error_type = results.at("error_type").as_text();
  // the results have the winner first
  if (settings_that_differ(settings).size() > 2) {
    const TuningPanels p = tuning_panels(settings, errors, 0, error_type, num_trees);
    return Value::list()
        .add("points", plots_panels(p, p.all))
        .add("medians", plots_panels(p, p.medians))
        .add("best", plots_panels(p, p.best))
        .add("y_limits", range_of(p.y_limits))
        .add("labels", labels_of(p.labels));
  }
  const TuningCurves c = tuning_curves(settings, errors, 0, error_type, num_trees);
  return Value::list()
      .add("points", Value::list().add("x", plots_numbers(c.x)).add("y", plots_numbers(c.y)))
      .add("line", c.line_names.empty() ? Value() : factor(c.line, c.line_names))
      .add("legend", text_or_none(c.legend))
      .add("best", Value::list().add("x", Value::number(c.best_x)).add("y", Value::number(c.best_y)))
      .add("x_marks", plots_numbers(c.x_marks))
      .add("x_names", plots_texts_or_none(c.x_names))
      .add("x_limits", range_of(c.x_limits))
      .add("y_limits", range_of(c.y_limits))
      .add("labels", labels_of(c.labels));
}

Results plot_rates(const Arguments& arguments) {
  const Reader read(arguments, "plot_rates()");
  std::vector<double> coordinates[2];
  for (int k : {0, 1}) {
    const Value* given = read.find(k == 0 ? "x" : "y");
    if (given == nullptr || !given->is_numeric()) {
      refuse("'", k == 0 ? "x" : "y", "' must be numbers.");
    }
    coordinates[k] = given->numbers();
  }
  const std::string x_name = read.text("x_name", "fpr"), y_name = read.text("y_name", "tpr");
  read.finish();
  if (coordinates[0].size() != coordinates[1].size()) {
    refuse("'x' and 'y' must have equally many numbers.");
  }
  const RateCurve curve = rate_curve(coordinates[0], coordinates[1], x_name, y_name);
  return plots_curve(curve.curve, curve.labels);
}

}  // namespace api
}  // namespace yarf
