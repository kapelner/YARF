// The tables behind the plots: see yarf_plots.h
#include "yarf_forest.h"

#include "yarf_plots.h"
#include "yarf_studies.h"

#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <numeric>

namespace yarf {

namespace {

std::string two_digits(double value) { return is_missing(value) ? "" : number_text("%.2f", value); }

// of UTF-8: all bytes but those that continue a character
int num_characters(const std::string& text) {
  return static_cast<int>(std::count_if(text.begin(), text.end(), [](char c) { return (static_cast<unsigned char>(c) & 0xC0) != 0x80; }));
}

Curve curve_of(std::vector<double> x, std::vector<double> y) {
  Curve curve;
  for (std::size_t i = 0; i < x.size(); i++) {
    curve.x_limits.include(x[i]);
    curve.y_limits.include(y[i]);
  }
  curve.x = std::move(x);
  curve.y = std::move(y);
  return curve;
}

std::string joined(const std::vector<std::string>& texts) {
  std::string all;
  for (std::size_t i = 0; i < texts.size(); i++) {
    all += (i == 0 ? "" : ", ") + texts[i];
  }
  return all;
}

// 10^k. Powers up to 10^22 are exact, and so 1 / 10^k is rounded only once
double power_of_10(int k) {
  double result = 1;
  for (int i = 0; i < std::abs(k); i++) {
    result *= 10;
  }
  return k < 0 ? 1 / result : result;
}

// the largest k with 10^k <= x
int magnitude_of(double x) {
  int k = 0;
  while (k < 300 && power_of_10(k + 1) <= x) {
    k++;
  }
  while (k > -300 && power_of_10(k) > x) {
    k--;
  }
  return k;
}

// the largest power of 10 that is at most x > 0. No logarithm, whose last digit depends on the system
double power_of_10_below(double x) { return power_of_10(magnitude_of(x)); }

}  // namespace

double off_the_half(const char* format, double value) {
  const char kind = format[std::strlen(format) - 1];
  const int digits = std::atoi(std::strchr(format, '.') + 1);
  if (value == 0 || !std::isfinite(value)) {
    return value;
  }
  // The last digit that is printed stands for 10^-places
  int places = digits;
  if (kind == 'g') {
    places = std::max(1, digits) - 1 - magnitude_of(std::abs(value));
  }
  // value = m 2^e with an odd m is a half of the last digit, (k + 1/2) 10^-places, only if 2 m 5^places 2^(places + e) is an odd number: if e = -places - 1, and for negative places m is a
  // multiple of 5^-places. As 5 = 1 modulo 4, k is even if m = 1 modulo 4, and then the half is rounded down.
  int e = 0;
  std::int64_t m = static_cast<std::int64_t>(std::ldexp(std::frexp(std::abs(value), &e), 53));
  for (e -= 53; m % 2 == 0; e++) {
    m /= 2;
  }
  if (e != -places - 1) {
    return value;
  }
  std::int64_t multiple = m;
  for (int i = places; i < 0; i++) {
    if (multiple % 5 != 0) {
      return value;
    }
    multiple /= 5;
  }
  const double moved = std::nextafter(value, m % 4 == 1 ? 0 : (value > 0 ? HUGE_VAL : -HUGE_VAL));
  // Among huge numbers, above 1e13 with a digit after the point, the next one can be so far away that yet another digit is printed. These are left to the C library
  return std::abs(moved - value) * power_of_10(places) < 1 ? moved : value;
}

std::string number_text(const char* format, double value) {
  if (is_missing(value) || std::isinf(value)) {
    return is_missing(value) ? "unknown" : value > 0 ? "Inf" : "-Inf";
  }
  char text[400];  // enough for the largest double with two digits after the point
  std::snprintf(text, sizeof(text), format, off_the_half(format, value));
  std::string result = text;
  std::replace(result.begin(), result.end(), ',', '.');
  return result;
}

std::string short_number(double value) {
  if (value == 0) {
    return "0";
  }
  return number_text(std::abs(value) >= 1e5 && std::abs(value) < 1e15 ? "%.0f" : "%.5g", value);
}

std::string shortened(const std::string& text, int most) {
  if (num_characters(text) <= most) {
    return text;
  }
  std::string result;
  int num = 0;
  for (char c : text) {
    num += (static_cast<unsigned char>(c) & 0xC0) != 0x80 ? 1 : 0;
    if (num > most - 3) {
      break;
    }
    result += c;
  }
  return result + "...";
}

ErrorCurve error_curve(const std::vector<double>& costs, int num_trees_of_last, int num_recent, ErrorKind kind) {
  ErrorCurve result;
  std::vector<double> num_trees;
  for (std::size_t i = 0; i < costs.size(); i++) {  // with a custom aggregation, the first cost may be that of more than one tree
    num_trees.push_back(num_trees_of_last - static_cast<double>(costs.size()) + 1 + static_cast<double>(i));
  }
  result.all = curve_of(num_trees, costs);
  if (num_recent > 0 && costs.size() > static_cast<std::size_t>(num_recent)) {
    const auto of_last = static_cast<std::ptrdiff_t>(num_recent) + 1;
    result.recent = curve_of(std::vector<double>(num_trees.end() - of_last, num_trees.end()), std::vector<double>(costs.end() - of_last, costs.end()));
  }
  result.labels.x = "# trees";
  result.labels.y = kind == ErrorKind::CUSTOM ? "OOB total cost (custom)" : kind == ErrorKind::REGRESSION ? "OOB 1-R^2" : "OOB misclassification rate";
  return result;
}

RateCurve rate_curve(const std::vector<double>& x, const std::vector<double>& y, const std::string& x_name, const std::string& y_name) {
  if (x.size() != y.size()) {
    throw std::invalid_argument("a curve needs as many values of y as of x");
  }
  std::vector<std::pair<double, double>> points;
  for (std::size_t i = 0; i < x.size(); i++) {
    if (!is_missing(x[i]) && !is_missing(y[i])) {
      points.emplace_back(x[i], y[i]);
    }
  }
  std::stable_sort(points.begin(), points.end(), [](const std::pair<double, double>& a, const std::pair<double, double>& b) { return a.first < b.first; });
  RateCurve result;
  for (const std::pair<double, double>& point : points) {
    result.curve.x.push_back(point.first);
    result.curve.y.push_back(point.second);
  }
  result.curve.x_limits.low = result.curve.y_limits.low = 0;
  result.curve.x_limits.high = result.curve.y_limits.high = 1;
  result.labels.x = x_name;
  result.labels.y = y_name;
  return result;
}

// The algorithm is that of R_pretty() in R 4.2 and later, with its default settings
std::vector<double> round_borders(double low, double high, int num) {
  const double LARGER = 1.5, LARGER_5 = 0.5 + 1.5 * LARGER, ROUNDING = 1e-10;
  const int at_least = num / 3;
  const double range = high - low;
  double cell = std::max(std::abs(low), std::abs(high));
  bool small = true;
  if (range == 0 && high == 0) {
    cell = 1;
  } else {
    const double allowed = (1 + 1 / (1 + LARGER)) * std::max(1, num) * std::numeric_limits<double>::epsilon();
    small = range < cell * allowed * 3;
  }
  if (small) {
    cell = (cell > 10 ? 9 + cell / 10 : cell) * 0.75 / (at_least > 1 ? at_least : 1);
  } else {
    cell = num > 1 ? range / num : range;
  }
  cell = std::max(cell, 1e-300);
  const double base = power_of_10_below(cell);
  double unit = base;
  if (2 * base - cell < LARGER * (cell - unit)) {
    unit = 2 * base;
    if (5 * base - cell < LARGER_5 * (cell - unit)) {
      unit = 5 * base;
      if (10 * base - cell < LARGER * (cell - unit)) {
        unit = 10 * base;
      }
    }
  }
  double first = std::floor(low / unit + ROUNDING), last = std::ceil(high / unit - ROUNDING);
  while (first * unit > low + ROUNDING * unit) {
    first--;
  }
  while (last * unit < high - ROUNDING * unit) {
    last++;
  }
  const int missing = at_least - static_cast<int>(0.5 + last - first);
  if (missing > 0) {
    if (low == 0 && first == 0 && high != 0) {
      last += missing;
    } else if (high == 0 && last == 0 && low != 0) {
      first -= missing;
    } else if (first >= 0) {
      last += missing / 2;
      first -= missing / 2 + missing % 2;
    } else {
      first -= missing / 2;
      last += missing / 2 + missing % 2;
    }
  }
  const int num_cells = static_cast<int>(last - first);
  const double begin = std::min(low, first * unit), end = std::max(high, last * unit);
  std::vector<double> borders;
  const double by = num_cells > 0 ? (end - begin) / num_cells : 0;
  for (int k = 0; k <= num_cells; k++) {
    const double border = k == num_cells ? end : begin + k * by;
    borders.push_back(std::abs(border) < 1e-14 * by ? 0 : border);
  }
  return borders;
}

std::string permutation_title(const std::vector<std::string>& covariates) {
  if (covariates.empty()) {
    return "YARF omnibus test for covariate importance";
  }
  if (covariates.size() <= 3) {
    return "YARF test for importance of covariate(s): " + joined(covariates);
  }
  return "YARF test for importance of " + std::to_string(covariates.size()) + " covariates";
}

std::vector<int> counts_in_bins(const std::vector<double>& values, const std::vector<double>& borders) {
  const double tolerance = 1e-8 * (borders[1] - borders[0]);
  std::vector<int> count(borders.size() - 1, 0);
  for (double value : values) {
    std::size_t bin = 0;
    while (bin + 2 < borders.size() && value > borders[bin + 1] + tolerance) {
      bin++;
    }
    count[bin]++;
  }
  return count;
}

Histogram permutation_histogram(const std::vector<double>& permuted, double observed, double p_value, const std::vector<std::string>& covariates, ErrorKind kind) {
  Histogram result;
  std::vector<double> known;
  std::copy_if(permuted.begin(), permuted.end(), std::back_inserter(known), [](double error) { return std::isfinite(error); });
  if (!known.empty()) {
    const auto range = std::minmax_element(known.begin(), known.end());
    std::vector<double> borders = round_borders(*range.first, *range.second, std::max(1, static_cast<int>(permuted.size() / 10)));
    if (borders.size() < 2) {
      borders = {known[0] - 0.005, known[0] + 0.005};
    }
    result.count = counts_in_bins(known, borders);
    for (std::size_t bin = 0; bin < result.count.size(); bin++) {
      result.left.push_back(borders[bin]);
      result.right.push_back(borders[bin + 1]);
      result.y_limits.include(result.count[bin]);
    }
    result.y_limits.include(0);
    result.x_limits.include(borders.front());
    result.x_limits.include(borders.back());
  }
  if (std::isfinite(observed)) {
    result.line = observed;
    result.x_limits.include(observed);
  }
  const std::string error_name = kind == ErrorKind::CUSTOM ? "out-of-bag cost" : kind == ErrorKind::REGRESSION ? "out-of-bag pseudo-R^2" : "out-of-bag misclassification error";
  result.labels.title = permutation_title(covariates);
  result.labels.subtitle = "Blue: the original model. p-value: " + number_text("%.3g", p_value);
  result.labels.x = error_name + " of the permuted models";
  result.labels.y = "number of models";
  return result;
}

Bars interaction_bars(const std::vector<int>& first, const std::vector<int>& second, const std::vector<int>& count, const std::vector<std::string>& feature_names, int most) {
  Bars result;
  result.value_limits.include(0);
  for (std::size_t k = 0; k < count.size() && static_cast<int>(k) < most && count[k] > 0; k++) {
    result.names.push_back(feature_names.at(first.at(k)) + " x " + feature_names.at(second.at(k)));
    result.value.push_back(count[k]);
    result.value_limits.include(count[k]);
  }
  result.labels.x = "interaction";
  result.labels.y = "relative_importance";
  return result;
}

Bars importance_bars(const std::vector<std::string>& names, const std::vector<double>& values, const std::vector<double>& standard_errors, const std::string& type, const std::string& unit, int most) {
  if (values.size() != names.size() || standard_errors.size() != names.size()) {
    throw std::invalid_argument("importance_bars: there must be a name, a value and a standard error for each bar");
  }
  Bars result;
  const std::size_t num = std::min(names.size(), static_cast<std::size_t>(std::max(0, most)));
  const bool any_error = std::any_of(standard_errors.begin(), standard_errors.end(), [](double error) { return !is_missing(error); });
  result.value_limits.include(0);
  for (std::size_t k = 0; k < num; k++) {
    result.names.push_back(names[k]);
    result.value.push_back(values[k]);
    result.value_limits.include(values[k]);
    if (any_error) {
      result.low.push_back(values[k] - 2 * standard_errors[k]);
      result.high.push_back(values[k] + 2 * standard_errors[k]);
      result.value_limits.include(result.low.back());
      result.value_limits.include(result.high.back());
    }
  }
  result.labels.title = "Importance of the variables (" + type + ")";
  result.labels.subtitle = any_error ? "Lines: two standard errors on each side" : "";
  if (num < names.size()) {
    result.labels.subtitle += (result.labels.subtitle.empty() ? "The " : ". The ") + std::to_string(num) + " highest of " + std::to_string(names.size());
  }
  result.labels.y = "in units of the " + unit;
  return result;
}

namespace {

std::vector<double> distinct_values(std::vector<double> values) {
  std::sort(values.begin(), values.end());
  values.erase(std::unique(values.begin(), values.end()), values.end());
  return values;
}

int place_of(const std::vector<double>& sorted, double value) { return static_cast<int>(std::lower_bound(sorted.begin(), sorted.end(), value) - sorted.begin()); }

// a value of a setting: no limit, a whole number, or up to 6 digits
std::string setting_text(double value) { return std::isinf(value) ? "none" : number_text(value == std::floor(value) ? "%.0f" : "%.6g", value); }

std::vector<std::string> setting_texts(const std::vector<double>& values) {
  std::vector<std::string> texts;
  for (double value : values) {
    texts.push_back(setting_text(value));
  }
  return texts;
}

void check_tuning(const std::vector<TunedSetting>& settings, const std::vector<double>& error, int best) {
  if (best < 0 || static_cast<std::size_t>(best) >= error.size() ||
      std::any_of(settings.begin(), settings.end(), [&](const TunedSetting& setting) { return setting.values.size() != error.size(); })) {
    throw std::invalid_argument("the plot of the tuning: each combination needs its settings and an error, and the best must be one of them");
  }
}

Labels tuning_labels(const std::string& error_name, int num_trees) {
  Labels labels;
  labels.y = "out-of-bag " + error_name + (num_trees > 0 ? " with " + std::to_string(num_trees) + " trees" : " in the first round");
  labels.subtitle = "Circled: the combination that won the race";
  return labels;
}

}  // namespace

std::vector<TunedSetting> settings_that_differ(const std::vector<TunedSetting>& settings) {
  std::vector<TunedSetting> result;
  for (const TunedSetting& setting : settings) {
    if (distinct_values(setting.values).size() > 1) {
      result.push_back(setting);
    }
  }
  return result;
}

TuningCurves tuning_curves(const std::vector<TunedSetting>& all_settings, const std::vector<double>& error, int best, const std::string& error_name, int num_trees) {
  check_tuning(all_settings, error, best);
  const std::vector<TunedSetting> settings = settings_that_differ(all_settings);
  if (settings.empty() || settings.size() > 2) {
    throw std::invalid_argument("tuning_curves: one or two settings must differ between the combinations");
  }
  const bool both = settings.size() == 2;
  const std::vector<double> marks = distinct_values(settings[0].values), lines = both ? distinct_values(settings[1].values) : std::vector<double>();
  const bool by_place = std::isinf(marks.back());
  TuningCurves result;
  result.along = settings[0].name;
  std::vector<double> x = settings[0].values;
  result.x_marks = marks;
  if (by_place) {
    for (double& value : x) {
      value = 1 + place_of(marks, value);
    }
    result.x_names = setting_texts(marks);
    std::iota(result.x_marks.begin(), result.x_marks.end(), 1.0);
  }
  std::vector<int> line(error.size(), 0), order(error.size());
  for (std::size_t c = 0; both && c < error.size(); c++) {
    line[c] = place_of(lines, settings[1].values[c]);
  }
  std::iota(order.begin(), order.end(), 0);
  std::stable_sort(order.begin(), order.end(), [&](int a, int b) { return line[a] != line[b] ? line[a] < line[b] : x[a] < x[b]; });
  for (int c : order) {
    result.x.push_back(x[c]);
    result.y.push_back(error[c]);
    result.line.push_back(line[c]);
    result.x_limits.include(x[c]);
    result.y_limits.include(error[c]);
  }
  if (both) {
    result.line_names = setting_texts(lines);
    result.legend = settings[1].name;
  }
  result.best_x = x[best];
  result.best_y = error[best];
  result.labels = tuning_labels(error_name, num_trees);
  result.labels.x = result.along;
  return result;
}

TuningPanels tuning_panels(const std::vector<TunedSetting>& all_settings, const std::vector<double>& error, int best, const std::string& error_name, int num_trees) {
  check_tuning(all_settings, error, best);
  const std::vector<TunedSetting> settings = settings_that_differ(all_settings);
  std::vector<double> steps;
  for (const TunedSetting& setting : settings) {
    steps.insert(steps.end(), setting.values.begin(), setting.values.end());
  }
  steps = distinct_values(steps);
  TuningPanels result;
  result.steps = setting_texts(steps);
  const auto add = [&](TuningPanels::Points& points, std::size_t s, double value, double y) {
    points.setting.push_back(static_cast<int>(s));
    points.step.push_back(place_of(steps, value));
    points.y.push_back(y);
  };
  for (std::size_t s = 0; s < settings.size(); s++) {
    result.settings.push_back(settings[s].name);
    for (std::size_t c = 0; c < error.size(); c++) {
      add(result.all, s, settings[s].values[c], error[c]);
      result.y_limits.include(error[c]);
    }
    for (const MedianAt& at : medians_by_value(settings[s].values, error)) {
      add(result.medians, s, at.value, at.median);
    }
    add(result.best, s, settings[s].values[static_cast<std::size_t>(best)], error[static_cast<std::size_t>(best)]);
  }
  result.labels = tuning_labels(error_name, num_trees);
  result.labels.subtitle += ". Lines: the medians";
  return result;
}

namespace {

// the rule or prediction of a node, with its size
std::string label_of(const Node& node, const TrainingData& data, bool real_names) {
  const auto name = [&](int j) { return real_names ? data.feature_names.at(j) : "X_" + std::to_string(j + 1); };
  const std::string size = " (" + std::to_string(node.nodeSize()) + ")";
  if (node.is_leaf) {
    return "Leaf: " + two_digits(node.y_pred) + size;
  }
  if (node.custom_split != nullptr) {
    std::vector<std::string> names, values;
    for (int j : node.custom_split->features) {
      names.push_back(name(j));
    }
    for (double value : node.custom_split->values) {
      values.push_back(two_digits(value));
    }
    return joined(names) + ": custom (" + joined(values) + ")" + size;
  }
  if (node.split_on_missing) {
    return name(node.split_attribute) + " missing ->" + size;
  }
  if (!node.left_levels.empty()) {
    const std::vector<std::string>& levels = data.levels[static_cast<std::size_t>(node.split_attribute)];
    const std::vector<int> left = node.left_levels.levels();
    const std::size_t MOST = 4;  // more would not fit
    std::vector<std::string> names;
    for (std::size_t k = 0; k < std::min(left.size(), MOST); k++) {
      names.push_back(real_names ? levels[static_cast<std::size_t>(left[k]) - 1] : std::to_string(left[k]));
    }
    if (left.size() > MOST) {
      names.push_back("... (" + std::to_string(left.size()) + " of " + std::to_string(levels.size()) + ")");
    }
    return name(node.split_attribute) + " in {" + joined(names) + "}" + (node.send_missing_data_right ? " M->" : " <-M") + size + " " + two_digits(node.y_pred);
  }
  return name(node.split_attribute) + " <= " + two_digits(node.split_value) + (node.send_missing_data_right ? " M->" : " <-M") + size + " " + two_digits(node.y_pred);
}

}  // namespace

TreeDrawing tree_drawing(ForestModel& model, int t, const TreeOptions& options) {
  struct Place {
    const Node* node;
    int left = -1, right = -1;  // rows of the daughters, if they are drawn
    double x = 0;               // in leaves
  };
  std::vector<Place> places;
  // parents first, left before right
  std::vector<std::pair<const Node*, int>> todo(1, std::make_pair(model.tree(t).root, -1));
  while (!todo.empty()) {
    const Node* node = todo.back().first;
    const int parent = todo.back().second, row = static_cast<int>(places.size());
    todo.pop_back();
    if (parent >= 0) {
      (places[parent].node->left == node ? places[parent].left : places[parent].right) = row;
    }
    places.push_back(Place{node});
    if (!node->is_leaf && (options.max_depth <= 0 || node->depth < options.max_depth)) {
      todo.push_back(std::make_pair(node->right, row));
      todo.push_back(std::make_pair(node->left, row));
    }
  }
  int num_ends = 0, deepest = 1;
  for (Place& place : places) {
    place.x = place.left < 0 ? ++num_ends : 0;
    deepest = std::max(deepest, place.node->depth);
  }
  for (std::size_t k = places.size(); k-- > 0;) {  // daughters come after their parents
    if (places[k].left >= 0) {
      places[k].x = (places[places[k].left].x + places[places[k].right].x) / 2;
    }
  }
  TreeDrawing result;
  result.width = 2 * options.margin + options.leaf_distance * num_ends;
  result.height = 2 * options.margin + options.depth_distance * (deepest - 1);
  for (const Place& place : places) {
    const double x = options.margin + options.leaf_distance * (place.x - 0.5), y = options.margin + options.depth_distance * (place.node->depth - 1);
    const std::string label = label_of(*place.node, model.data(), options.real_names);
    const double left_end = x - num_characters(label) / 2.0 * options.character_width;
    result.id.push_back(place.node->id);
    result.x.push_back(x);
    result.y.push_back(y);
    result.label.push_back(label);
    result.label_x.push_back(left_end);
    result.label_y.push_back(y - options.font_size);
    result.text.push_back(model.print_at(*place.node));
    result.text_x.push_back(left_end);
    result.text_y.push_back(y + options.font_size / 2);
  }
  for (std::size_t k = 0; k < places.size(); k++) {
    for (int daughter : {places[k].left, places[k].right}) {
      if (daughter >= 0) {
        for (bool horizontal : {true, false}) {
          result.from_x.push_back(horizontal ? result.x[k] : result.x[daughter]);
          result.from_y.push_back(result.y[k]);
          result.to_x.push_back(result.x[daughter]);
          result.to_y.push_back(horizontal ? result.y[k] : result.y[daughter]);
        }
      }
    }
  }
  return result;
}

}  // namespace yarf
