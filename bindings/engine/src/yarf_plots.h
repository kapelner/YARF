// What plots show, as plain tables: places, labels, bins and limits. A language only passes them to its library for graphics, and computes nothing. So a plot shows the same in every
// language, and can be tested without looking at it. The marks on the axes are left to that library, unless a function gives them.
#ifndef YARF_PLOTS_H
#define YARF_PLOTS_H

#include "yarf_forest.h"
#include "yarf_importance.h"

namespace yarf {

// The smallest and the largest number that is drawn along an axis. MISSING if there is nothing to draw. Libraries usually add some space.
struct Limits {
  double low = MISSING, high = MISSING;
  void include(double value) {
    if (std::isfinite(value)) {
      low = is_missing(low) || value < low ? value : low;
      high = is_missing(high) || value > high ? value : high;
    }
  }
};

struct Labels {
  std::string title, subtitle, x, y;  // "": none
};

// A number as text. format: for one double. The decimal mark is a point, whatever the locale of the process
std::string number_text(const char* format, double value);
// The next number to `value` if it is exactly in the middle of two that the format ("%.2f", "%.5g") can print, so that all systems print the same one: that with an even last digit, as most
// do. Windows on ARM rounds such halves away from 0. The value itself, if the next one is too far away, as it can be above 1e13.
double off_the_half(const char* format, double value);
// Five digits, and all of those before the point: 0.12346, 1998.5, 123457. Without a sign for 0
std::string short_number(double value);
// at most so many characters, of which the last three are points if some are left out. For UTF-8
std::string shortened(const std::string& text, int most);

// what an error is of
enum class ErrorKind { REGRESSION, CLASSIFICATION, CUSTOM };

// Points that are joined by lines in their order, unless there is only one
struct Curve {
  std::vector<double> x, y;
  Limits x_limits, y_limits;
};

// --- The out-of-bag error after each tree ---

struct ErrorCurve {
  Curve all;
  Curve recent;  // the last `num_recent` steps, larger; empty if there are not more points than that, or num_recent is 0
  Labels labels;
};
// costs: of ForestModel::oob_costs_by_iteration(); num_trees_of_last: of num_trees_of_last_cost()
ErrorCurve error_curve(const std::vector<double>& costs, int num_trees_of_last, int num_recent, ErrorKind kind);

// --- Rates of a classification against each other, as a ROC curve ---

// From left to right, without the points that have a missing rate; points with the same x stay in their order. Both axes go from 0 to 1. The points are joined by straight lines, as a smooth curve
// would suggest more detail than there is. If the area is shaded, it is that between the lines and 0.
struct RateCurve {
  Curve curve;
  Labels labels;
};
RateCurve rate_curve(const std::vector<double>& x, const std::vector<double>& y, const std::string& x_name, const std::string& y_name);

// --- The histogram of a permutation test ---

struct Histogram {
  std::vector<double> left, right;  // of the bins. A value on a border belongs to the bin on its left, but the lowest border to the first one
  std::vector<int> count;
  double line = MISSING;  // the error of the original model, a vertical line
  Limits x_limits, y_limits;
  Labels labels;
};
// Infinite and missing errors are in no bin. The bins have round borders, about one for ten values. covariates: the names of what was permuted; empty: everything
Histogram permutation_histogram(const std::vector<double>& permuted, double observed, double p_value, const std::vector<std::string>& covariates, ErrorKind kind);
std::string permutation_title(const std::vector<std::string>& covariates);
// Round numbers at equal distances that cover low, ..., high with about `num` intervals: those of pretty() in R (Becker, Chambers and Wilks 1988, The new S language)
std::vector<double> round_borders(double low, double high, int num);
// How many of the finite values are in each bin between two of the ascending borders. A value on a border belongs to the bin on its left, but the lowest border to the first one; one that rounding puts slightly
// beyond a border still belongs to it.
std::vector<int> counts_in_bins(const std::vector<double>& values, const std::vector<double>& borders);

// --- Bars ---

struct Bars {
  std::vector<std::string> names;  // one bar for each, from the first
  std::vector<double> value;
  std::vector<double> low, high;  // of the error bars; empty: none. MISSING where the error is not known
  Limits value_limits;            // with 0, where all bars begin
  Labels labels;                  // x: of the names, y: of the values
};
// The pairs of features that are most often split below one another; those that never are left out. ranked: of rank_interactions() in yarf_studies.h
Bars interaction_bars(const std::vector<int>& first, const std::vector<int>& second, const std::vector<int>& count, const std::vector<std::string>& feature_names, int most);
// The importance of the first `most` groups, in their order, with error bars of two standard errors. names: of the groups in the result
Bars importance_bars(const std::vector<std::string>& names, const std::vector<double>& values, const std::vector<double>& standard_errors, const std::string& type, const std::string& unit, int most);

// --- The race of YARF_tune() ---

// a setting and its value in each combination. Infinite: no limit
struct TunedSetting {
  std::string name;
  std::vector<double> values;
};

// for one or two settings that were tuned
struct TuningCurves {
  std::string along;  // the first setting: what is on the x axis
  // One line for each value of the second setting, if there is one, otherwise one. line: which one the point is on, from 0. The points of a line go from left to right.
  std::vector<double> x, y;
  std::vector<int> line;
  std::vector<std::string> line_names;  // empty if there is only one
  std::string legend;                   // the title of these names
  double best_x = MISSING, best_y = MISSING;  // the winner, which gets a circle
  std::vector<double> x_marks;                // the values that were tried, for the axis
  std::vector<std::string> x_names;           // if one of them is infinite: x and the marks are the places 1, 2, ... of the values, and these their names. Otherwise empty
  Limits x_limits, y_limits;
  Labels labels;
};

// For more settings: a panel for each, where every combination is a point. A step is a value, a place in `steps`, which is in the order of the numbers.
struct TuningPanels {
  struct Points {
    std::vector<int> setting, step;  // from 0
    std::vector<double> y;
  };
  std::vector<std::string> settings, steps;
  Points all, medians, best;  // medians: of all combinations with the value, to be joined by a line in each panel
  Limits y_limits;
  Labels labels;
};

// the settings that have more than one value
std::vector<TunedSetting> settings_that_differ(const std::vector<TunedSetting>& settings);

// error: of each combination in the first round, where all have num_trees trees; 0: their numbers differ. best: the number of the winner. error_name: that of the unit. Both throw
// std::invalid_argument if a setting has not as many values as there are errors, and tuning_curves() unless one or two settings differ.
TuningCurves tuning_curves(const std::vector<TunedSetting>& settings, const std::vector<double>& error, int best, const std::string& error_name, int num_trees);
TuningPanels tuning_panels(const std::vector<TunedSetting>& settings, const std::vector<double>& error, int best, const std::string& error_name, int num_trees);

// --- The drawing of a tree ---

struct TreeOptions {
  int max_depth = 0;  // down to this depth, where the root has 1; 0: all
  bool real_names = true;  // of the features; otherwise X_1, X_2, ...
  // in pixels: around the drawing, from leaf to leaf, from depth to depth, the average width of a character, and the size of the font
  double margin = 70, leaf_distance = 80, depth_distance = 100, character_width = 4.2, font_size = 12;
};
// Pixels from the left and from the top. Leaves are at equal distances, and a split node is midway between its daughters.
struct TreeDrawing {
  double width = 0, height = 0;
  std::vector<int> id;        // of the nodes, parents first and left before right
  std::vector<double> x, y;   // where the lines of a node meet
  std::vector<std::string> label;           // the rule or prediction, with the number of observations
  std::vector<double> label_x, label_y;     // the left end of the label, at half its height
  std::vector<std::string> text;            // of the custom functions for printing; "" if there is none
  std::vector<double> text_x, text_y;       // its upper left corner
  // the lines: to each daughter a horizontal and a vertical one
  std::vector<double> from_x, from_y, to_x, to_y;
};
// of tree t (from 0), which must be completed
TreeDrawing tree_drawing(ForestModel& model, int t, const TreeOptions& options);

}  // namespace yarf

#endif
