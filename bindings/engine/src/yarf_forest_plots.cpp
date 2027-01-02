// The tables behind the plots of a whole forest: see yarf_forest_plots.h
#include "yarf_forest.h"

#include "yarf_forest_plots.h"
#include "yarf_line.h"
#include "yarf_math.h"

#include <numeric>

namespace yarf {

namespace {

// f(node) for all nodes that are in the tree, the root first
void for_each_node(const Node& root, const std::function<void(const Node&)>& f) {
  std::vector<const Node*> todo(1, &root);
  while (!todo.empty()) {
    const Node* node = todo.back();
    todo.pop_back();
    f(*node);
    if (!node->is_leaf) {
      todo.push_back(node->right);
      todo.push_back(node->left);
    }
  }
}

void check_features(const ForestModel& model, const std::vector<int>& features) {
  for (int j : features) {
    if (j < 0 || j >= model.p()) {
      throw std::invalid_argument("there is no feature " + std::to_string(j + 1));
    }
  }
}

// "1 split", "2 splits"
std::string number_of(int num, const std::string& what) { return std::to_string(num) + " " + what + (num == 1 ? "" : "s"); }

// a sentence more below a title, on a new line if there is no space for it
void append(std::string& text, const std::string& more) {
  const std::size_t MOST = 75, begin = text.rfind('\n') == std::string::npos ? 0 : text.rfind('\n') + 1;
  text += (text.empty() ? "" : text.size() - begin + more.size() > MOST ? "\n" : ". ") + more;
}

// a picture of the usual size has space for about 70 characters along its x axis
bool are_too_long(const std::vector<std::string>& names) {
  std::size_t longest = 0;
  for (const std::string& name : names) {
    longest = std::max(longest, name.size());
  }
  return (longest + 2) * names.size() > 70;
}

constexpr int LONGEST_LABEL = 40;  // characters of a name on an axis or in a title

}  // namespace

SplitValues split_values(ForestModel& model, const std::vector<int>& features, const std::vector<std::string>& levels, int num_bins, const std::string& name) {
  check_features(model, features);
  if (features.empty()) {
    throw std::invalid_argument("split_values: which feature?");
  }
  const bool grouped = features.size() == 1 && model.data().is_grouped(features[0]);
  const bool dummies = !grouped && !levels.empty() && features.size() == levels.size();
  SplitValues result;
  std::vector<double> values;                    // the cutoffs
  std::vector<int> of_level(levels.size(), 0);
  for (int t = 0; t < model.num_trees(); t++) {
    if (!model.completed(t)) {
      continue;
    }
    model.with_nodes(t, [&](Node& root) {
      for_each_node(root, [&](const Node& node) {
        if (node.is_leaf) {
          return;
        }
        const std::vector<int> used = features_of(node);
        const auto at = std::find_first_of(features.begin(), features.end(), used.begin(), used.end());
        if (at == features.end()) {
          return;
        }
        if (node.custom_split != nullptr) {
          result.num_custom++;
        } else if (node.split_on_missing) {
          result.num_missing++;
        } else if (grouped) {
          result.num_splits++;
          for (int level : node.left_levels.levels()) {
            of_level.at(static_cast<std::size_t>(level) - 1)++;
          }
        } else if (dummies) {
          result.num_splits++;
          of_level[static_cast<std::size_t>(at - features.begin())]++;
        } else if (!std::isfinite(node.split_value)) {
          result.num_infinite++;
        } else {
          result.num_splits++;
          values.push_back(node.split_value);
        }
      });
    });
  }
  if (grouped || dummies) {
    for (std::size_t k = 0; k < levels.size(); k++) {
      result.left.push_back(static_cast<double>(k) + 0.6);
      result.right.push_back(static_cast<double>(k) + 1.4);
    }
    result.count = of_level;
  } else if (!values.empty() || !levels.empty()) {
    std::vector<double> borders;
    if (!levels.empty()) {  // the numbers 1, 2, ..., with the cutoffs between them
      for (std::size_t k = 1; k <= std::max<std::size_t>(levels.size(), 2); k++) {
        borders.push_back(static_cast<double>(k));
      }
    } else {
      const auto range = std::minmax_element(values.begin(), values.end());
      borders = round_borders(*range.first, *range.second, num_bins > 0 ? num_bins : std::min(30, std::max(1, static_cast<int>(values.size() / 5))));
      if (borders.size() < 2) {  // one cutoff
        const double half = std::max(0.5, std::abs(values[0]) * 0x1p-20);
        borders = {values[0] - half, values[0] + half};
      }
    }
    result.count = counts_in_bins(values, borders);
    result.left.assign(borders.begin(), borders.end() - 1);
    result.right.assign(borders.begin() + 1, borders.end());
  }
  for (std::size_t k = 0; k < levels.size(); k++) {
    result.x_marks.push_back(static_cast<double>(k) + 1);
    result.x_names.push_back(shortened(levels[k], LONGEST_LABEL));
    result.x_limits.include(static_cast<double>(k) + (grouped || dummies ? 0.5 : 1));
    result.x_limits.include(static_cast<double>(k) + (grouped || dummies ? 1.5 : 1));
  }
  result.turn_names = are_too_long(result.x_names);
  result.y_limits.include(0);
  for (std::size_t bar = 0; bar < result.count.size(); bar++) {
    result.x_limits.include(result.left[bar]);
    result.x_limits.include(result.right[bar]);
    result.y_limits.include(result.count[bar]);
  }
  const std::string shown = shortened(name.empty() ? model.data().feature_names.at(static_cast<std::size_t>(features[0])) : name, LONGEST_LABEL);
  result.labels.title = "Where the trees split " + shown;
  result.labels.subtitle = number_of(result.num_splits, "split");
  if (grouped) {
    result.labels.subtitle += " into two groups of levels";
  }
  if (result.num_missing > 0) {
    append(result.labels.subtitle, "Not shown: " + number_of(result.num_missing, "split") + " on whether it is missing");
  }
  if (result.num_infinite > 0) {
    append(result.labels.subtitle, "Not shown: " + number_of(result.num_infinite, "infinite cutoff"));
  }
  if (result.num_custom > 0) {
    append(result.labels.subtitle, "Not shown: " + number_of(result.num_custom, "custom split"));
  }
  result.labels.x = shown;
  result.labels.y = grouped ? "splits that send the level left" : "number of splits";
  return result;
}

FirstDepths first_depths(ForestModel& model, const std::vector<std::vector<int>>& groups, const std::vector<std::string>& names, int most) {
  if (names.size() != groups.size()) {
    throw std::invalid_argument("first_depths: there must be a name for each group of features");
  }
  const std::size_t num = groups.size();
  std::vector<std::vector<std::size_t>> groups_of(static_cast<std::size_t>(model.p()));
  for (std::size_t g = 0; g < num; g++) {
    check_features(model, groups[g]);
    for (int j : groups[g]) {
      groups_of[static_cast<std::size_t>(j)].push_back(g);
    }
  }
  std::vector<std::vector<int>> first(num);  // for each tree; 0: never
  std::vector<double> sums(num, 0);
  int num_trees = 0, deepest_first = 1;
  for (int t = 0; t < model.num_trees(); t++) {
    if (!model.completed(t)) {
      continue;
    }
    num_trees++;
    std::vector<int> of_tree(num, 0);
    int deepest = 1;
    model.with_nodes(t, [&](Node& root) {
      for_each_node(root, [&](const Node& node) {
        deepest = std::max(deepest, node.depth);
        if (!node.is_leaf) {
          for (int j : features_of(node)) {
            for (std::size_t g : groups_of[static_cast<std::size_t>(j)]) {
              of_tree[g] = of_tree[g] == 0 ? node.depth : std::min(of_tree[g], node.depth);
            }
          }
        }
      });
    });
    for (std::size_t g = 0; g < num; g++) {
      first[g].push_back(of_tree[g]);
      sums[g] += of_tree[g] == 0 ? deepest : of_tree[g];
      deepest_first = std::max(deepest_first, of_tree[g]);
    }
  }
  FirstDepths result;
  const int MOST_DEPTHS = 8, num_depths = std::min(deepest_first, MOST_DEPTHS);
  for (int d = 1; d <= num_depths; d++) {
    result.depth_names.push_back(std::to_string(d) + (d == num_depths && deepest_first > MOST_DEPTHS ? " or deeper" : ""));
    result.depth_shades.push_back(num_depths == 1 ? 1 : 1 - 0.9 * (d - 1) / (num_depths - 1));
  }
  result.depth_names.push_back("never");
  result.depth_shades.push_back(MISSING);

  std::vector<std::size_t> order(num);
  std::iota(order.begin(), order.end(), std::size_t(0));
  std::stable_sort(order.begin(), order.end(), [&](std::size_t a, std::size_t b) { return sums[a] < sums[b]; });
  order.resize(std::min(num, static_cast<std::size_t>(std::max(0, most))));
  for (std::size_t row = 0; row < order.size(); row++) {
    const std::size_t g = order[row];
    result.names.push_back(shortened(names[g], LONGEST_LABEL));
    result.mean.push_back(num_trees > 0 ? sums[g] / num_trees : MISSING);
    result.mean_text.push_back(short_number(std::round(result.mean.back() * 100) / 100));
    std::vector<int> counts(result.depth_names.size(), 0);
    for (int depth : first[g]) {
      counts[static_cast<std::size_t>(depth == 0 ? num_depths : std::min(depth, num_depths) - 1)]++;
    }
    int before = 0;
    for (std::size_t d = 0; d < counts.size(); d++) {
      if (counts[d] > 0) {
        result.row.push_back(static_cast<int>(row));
        result.depth.push_back(static_cast<int>(d));
        result.count.push_back(counts[d]);
        result.low.push_back(before);
        before += counts[d];
        result.high.push_back(before);
      }
    }
  }
  result.x_limits.include(0);
  result.x_limits.include(1.1 * num_trees);  // with space for the means
  result.text_x = 1.01 * num_trees;
  result.labels.title = "How early features are split";
  result.labels.subtitle = "Numbers: the mean depth of the first split in a tree, where the root has 1";
  if (order.size() < num) {
    append(result.labels.subtitle, "The " + std::to_string(order.size()) + " earliest of " + std::to_string(num));
  }
  result.labels.x = "number of trees";
  return result;
}

namespace {

// how many squares there are along each axis if there are too many points
constexpr int NUM_SQUARES = 40;

// Counts the points of one panel in squares and adds those that are not empty
void add_squares(Diagnostics& result, int panel, const std::vector<double>& x, const std::vector<double>& y, const Limits& x_limits, const Limits& y_limits) {
  const auto place = [](double value, const Limits& limits) {
    return limits.high > limits.low ? std::min(NUM_SQUARES - 1, static_cast<int>((value - limits.low) / (limits.high - limits.low) * NUM_SQUARES)) : 0;
  };
  const auto border = [](int k, const Limits& limits) { return limits.high > limits.low ? limits.low + (limits.high - limits.low) * k / NUM_SQUARES : limits.low + (k == 0 ? -0.5 : 0.5); };
  std::vector<int> counts(NUM_SQUARES * NUM_SQUARES, 0);
  for (std::size_t i = 0; i < x.size(); i++) {
    counts[static_cast<std::size_t>(place(x[i], x_limits) * NUM_SQUARES + place(y[i], y_limits))]++;
  }
  const double most = log_of(1.0 + *std::max_element(counts.begin(), counts.end()));
  for (int a = 0; a < NUM_SQUARES; a++) {
    for (int b = 0; b < NUM_SQUARES; b++) {
      const int count = counts[static_cast<std::size_t>(a * NUM_SQUARES + b)];
      if (count > 0) {
        result.bin_panel.push_back(panel);
        result.count.push_back(count);
        result.left.push_back(border(a, x_limits));
        result.right.push_back(border(a + 1, x_limits));
        result.bottom.push_back(border(b, y_limits));
        result.top.push_back(border(b + 1, y_limits));
        result.shade.push_back(0.1 + 0.9 * log_of(1.0 + count) / most);
      }
    }
  }
}

}  // namespace

Diagnostics oob_diagnostics(ForestModel& model, const std::vector<int>* rows, int most_points, int num_threads, const Poll& poll, bool line) {
  const TrainingData& data = model.data();
  if (!data.is_a_regression) {
    throw std::invalid_argument("the residuals are those of a regression, and this is a classification");
  }
  const OobSummary oob = oob_summary(model, 0, rows, false, num_threads, poll, ClassThreshold(), line);
  if (oob.num_outputs > 1) {
    throw std::invalid_argument("there is no plot of the predictions against the responses, as each prediction has " + std::to_string(oob.num_outputs) + " numbers");
  }
  std::vector<double> predicted, actual, residuals, weights;
  for (std::size_t k = 0; k < oob.y_hat.size(); k++) {
    const std::size_t row = rows == nullptr ? k : static_cast<std::size_t>((*rows)[k]);
    const double y = data.y[static_cast<Eigen::Index>(row)];
    if (std::isfinite(oob.y_hat[k]) && std::isfinite(y)) {
      predicted.push_back(oob.y_hat[k]);
      actual.push_back(y);
      residuals.push_back(y - oob.y_hat[k]);
      if (!data.weights.empty()) {
        weights.push_back(data.weights[row]);
      }
    }
  }
  Diagnostics result;
  result.panels = {"actual response", "residual (actual - predicted)"};
  result.y_limits.resize(2);
  for (std::size_t k = 0; k < predicted.size(); k++) {
    result.x_limits.include(predicted[k]);
    result.x_limits.include(actual[k]);
    result.y_limits[1].include(residuals[k]);
  }
  result.y_limits[1].include(0);
  result.y_limits[0] = result.x_limits;
  const bool squares = static_cast<int>(predicted.size()) > most_points;
  const double heaviest = weights.empty() ? 0 : *std::max_element(weights.begin(), weights.end());
  for (int panel : {0, 1}) {
    const std::vector<double>& y = panel == 0 ? actual : residuals;
    if (squares) {
      add_squares(result, panel, predicted, y, result.x_limits, result.y_limits[static_cast<std::size_t>(panel)]);
    } else {
      result.panel.insert(result.panel.end(), y.size(), panel);
      result.x.insert(result.x.end(), predicted.begin(), predicted.end());
      result.y.insert(result.y.end(), y.begin(), y.end());
      for (double weight : weights) {
        result.size.push_back(heaviest > 0 ? weight / heaviest : 1);
      }
    }
    if (!predicted.empty()) {
      result.from_x.push_back(result.x_limits.low);
      result.to_x.push_back(result.x_limits.high);
      result.from_y.push_back(panel == 0 ? result.x_limits.low : 0);
      result.to_y.push_back(panel == 0 ? result.x_limits.high : 0);
    }
  }
  result.labels.title = "Out-of-bag predictions of " + number_of(static_cast<int>(predicted.size()), "observation");
  if (!is_missing(oob.rmse)) {
    result.labels.subtitle = "R^2 " + number_text("%.3f", oob.pseudo_rsq) + ", RMSE " + short_number(oob.rmse) + ", MAE " + short_number(oob.mae);
  }
  if (oob.num_missing > 0) {
    append(result.labels.subtitle, std::to_string(oob.num_missing) + " without a prediction");
  }
  if (squares) {
    append(result.labels.subtitle, "The darker a square, the more observations (logarithmic)");
  } else if (!weights.empty()) {
    append(result.labels.subtitle, "The larger a point, the larger its weight");
  }
  result.labels.x = "out-of-bag prediction";
  return result;
}

ConfusionPicture confusion_picture(ForestModel& model, const std::vector<std::string>& classes, const std::vector<int>* rows, int num_threads, const Poll& poll,
                                   const ClassThreshold& threshold) {
  const int num = static_cast<int>(classes.size());
  if (model.data().is_a_regression || num == 0) {
    throw std::invalid_argument("a confusion matrix is that of a classification, and this is a regression");
  }
  const OobSummary oob = oob_summary(model, num, rows, false, num_threads, poll, threshold);
  if (oob.num_outputs > 1) {
    throw std::invalid_argument("there is no confusion matrix, as each prediction has " + std::to_string(oob.num_outputs) + " numbers");
  }
  ConfusionPicture result;
  int in_matrix = 0;
  for (int a = 0; a < num; a++) {
    int total = 0;
    for (int b = 0; b < num; b++) {
      total += oob.confusion[static_cast<std::size_t>(b * num + a)];
    }
    in_matrix += total;
    for (int b = 0; b < num; b++) {
      const int count = oob.confusion[static_cast<std::size_t>(b * num + a)];
      result.actual.push_back(a);
      result.predicted.push_back(b);
      result.count.push_back(count);
      result.share.push_back(total > 0 ? static_cast<double>(count) / total : MISSING);
      std::string text;
      if (num <= 12) {
        text = std::to_string(count) + (total > 0 ? "\n" + number_text("%.0f", 100.0 * count / total) + "%" : "");
      } else if (num <= 25 && count > 0) {
        text = std::to_string(count);
      }
      result.text.push_back(text);
    }
  }
  const int step = (num + 39) / 40;  // no more than 40 names
  for (int k = 0; k < num; k++) {
    result.names.push_back(k % step == 0 ? shortened(classes[static_cast<std::size_t>(k)], 30) : "");
  }
  result.text_points = num <= 5 ? 11 : num <= 12 ? 8 : 6;
  result.name_points = num <= 12 ? 9 : 6;
  result.turn_names = are_too_long(result.names);
  result.labels.title = "Out-of-bag predictions of " + number_of(static_cast<int>(oob.y_hat.size()) - oob.num_missing, "observation");
  if (!is_missing(oob.misclassification)) {
    result.labels.subtitle = number_text("%.1f", 100 * (1 - oob.misclassification)) + "% are right" + (model.data().weights.empty() ? "" : ", by their weights");
  }
  if (oob.num_missing > 0) {
    append(result.labels.subtitle, std::to_string(oob.num_missing) + " without a prediction");
  }
  const int others = static_cast<int>(oob.y_hat.size()) - oob.num_missing - in_matrix;
  if (others > 0) {
    append(result.labels.subtitle, "Not shown: " + number_of(others, "prediction") + " that are no class");
  }
  append(result.labels.subtitle, "The darker, the larger the share of the actual class");
  result.labels.x = "predicted class";
  result.labels.y = "actual class";
  return result;
}

namespace {

// The cells along one axis: the levels, or equal parts of a range that is a little larger than that of the data
struct GridAxis {
  std::vector<double> centers, borders;  // one border more
  std::vector<std::string> names;
};

GridAxis grid_axis(const DataColumn& column, int num_cells) {
  GridAxis axis;
  if (!column.levels.empty()) {
    for (std::size_t k = 0; k < column.levels.size(); k++) {
      axis.centers.push_back(static_cast<double>(k) + 1);
      axis.borders.push_back(static_cast<double>(k) + 0.5);
      axis.names.push_back(shortened(column.levels[k], LONGEST_LABEL));
    }
    axis.borders.push_back(static_cast<double>(column.levels.size()) + 0.5);
    return axis;
  }
  Limits limits;
  for (double value : column.values) {
    limits.include(value);
  }
  if (is_missing(limits.low)) {
    throw std::invalid_argument("the column \"" + column.name + "\" has no values");
  }
  const double space = limits.high > limits.low ? 0.05 * (limits.high - limits.low) : 0.5, low = limits.low - space, high = limits.high + space;
  for (int k = 0; k <= num_cells; k++) {
    axis.borders.push_back(k == num_cells ? high : low + (high - low) * k / num_cells);
    if (k > 0) {
      axis.centers.push_back((axis.borders[static_cast<std::size_t>(k) - 1] + axis.borders.back()) / 2);
    }
  }
  return axis;
}

// the median, or the most frequent level, the first one of several
double middle_of(const DataColumn& column, const std::vector<double>& weights) {
  std::vector<double> known, their_weights;
  for (std::size_t i = 0; i < column.values.size(); i++) {
    if (!is_missing(column.values[i])) {
      known.push_back(column.values[i]);
      if (!weights.empty()) {
        their_weights.push_back(weights[i]);
      }
    }
  }
  if (known.empty()) {
    return MISSING;
  }
  if (!their_weights.empty() && !(sum_of(their_weights) > 0)) {
    their_weights.clear();
  }
  if (!column.levels.empty()) {
    return (their_weights.empty() ? modes_of(known) : weighted_modes_of(known, their_weights)).front();
  }
  return weighted_median(known, their_weights);
}

}  // namespace

Boundaries boundaries(ForestModel& model, const std::vector<DataColumn>& training, const BoundaryOptions& options, int num_threads, const Poll& poll) {
  const TrainingData& data = model.data();
  const int num_columns = static_cast<int>(training.size());
  for (int column : {options.first, options.second}) {
    if (column < 0 || column >= num_columns) {
      throw std::invalid_argument("there is no column " + std::to_string(column + 1));
    }
  }
  if (options.first == options.second || options.num_cells < 1) {
    throw std::invalid_argument("boundaries: two different columns and at least one cell are needed");
  }
  if (!options.at.empty() && (options.at.size() != training.size() || options.is_set.size() != training.size())) {
    throw std::invalid_argument("boundaries: there must be a value for each column");
  }
  const std::size_t first = static_cast<std::size_t>(options.first), second = static_cast<std::size_t>(options.second);
  const GridAxis along_x = grid_axis(training[first], options.num_cells), along_y = grid_axis(training[second], options.num_cells);
  Boundaries result;
  for (std::size_t a = 0; a < along_x.centers.size(); a++) {
    for (std::size_t b = 0; b < along_y.centers.size(); b++) {
      result.x.push_back(along_x.centers[a]);
      result.left.push_back(along_x.borders[a]);
      result.right.push_back(along_x.borders[a + 1]);
      result.y.push_back(along_y.centers[b]);
      result.bottom.push_back(along_y.borders[b]);
      result.top.push_back(along_y.borders[b + 1]);
    }
  }

  // the predictions of the centers
  const int num = static_cast<int>(result.x.size());
  std::vector<DataColumn> grid = training, no_values = training;
  std::string fixed;
  int num_fixed = 0;
  for (std::size_t j = 0; j < training.size(); j++) {
    no_values[j].values.clear();
    if (j == first || j == second) {
      grid[j].values = j == first ? result.x : result.y;
      continue;
    }
    const double value = !options.at.empty() && options.is_set[j] != 0 ? options.at[j] : middle_of(training[j], data.weights);
    grid[j].values.assign(static_cast<std::size_t>(num), value);
    const int MOST_FIXED = 4;
    if (++num_fixed <= MOST_FIXED) {
      const std::string shown = is_missing(value) ? "missing" : training[j].levels.empty() ? short_number(value) : shortened(training[j].levels.at(static_cast<std::size_t>(value) - 1), 20);
      fixed += (num_fixed > 1 ? num_fixed == 3 ? ",\n" : ", " : "") + shortened(training[j].name, 20) + " = " + shown;
    }
  }
  if (num_fixed > 4) {
    fixed += ", ... (" + std::to_string(num_fixed) + " columns)";
  }
  const std::vector<double> x = match_new_data(grid, num, no_values, model_matrix(no_values, 0).features).x;
  int num_outputs = 1;
  result.value = model.predict(x.data(), num, num_threads, poll, &num_outputs);
  if (num_outputs > 1) {
    throw std::invalid_argument("there is no plot of the boundaries, as each prediction has " + std::to_string(num_outputs) + " numbers");
  }

  if (data.is_a_regression) {
    put_on_line(options.calibration, result.value);
  }

  // their colors
  const int num_classes = static_cast<int>(options.class_names.size());
  Limits limits;
  if (data.is_a_regression) {
    for (double value : result.value) {
      limits.include(value);
    }
  }
  const auto shade_of_number = [&](double value) {
    return !std::isfinite(value) ? MISSING : limits.high > limits.low ? std::min(1.0, std::max(0.0, (value - limits.low) / (limits.high - limits.low))) : 0.5;
  };
  const auto class_of = [&](double value) { return !data.is_a_regression && value >= 1 && value <= num_classes && value == std::floor(value) ? static_cast<int>(value) : 0; };
  std::vector<double> probabilities;
  if (!data.is_a_regression) {
    probabilities = model.class_probabilities(x.data(), num, num_classes, num_threads, poll);
    calibrate(options.calibration, probabilities, num_classes);
    if (!options.shares.empty()) {
      result.value = classes_above_shares(probabilities, options.shares);
    }
  }
  for (std::size_t k = 0; k < result.value.size(); k++) {
    const int predicted = class_of(result.value[k]);
    result.color_class.push_back(predicted);
    if (data.is_a_regression) {
      result.shade.push_back(shade_of_number(result.value[k]));
    } else if (predicted == 0) {
      result.shade.push_back(MISSING);
    } else {
      const double p = probabilities[static_cast<std::size_t>(predicted - 1) * static_cast<std::size_t>(num) + k];
      const double equal = options.shares.empty() ? 1.0 / std::max(2, num_classes) : options.shares[static_cast<std::size_t>(predicted - 1)];
      result.shade.push_back(is_missing(p) ? 0 : equal < 1 ? std::max(0.0, (p - equal) / (1 - equal)) : 1);
    }
  }

  // the observations
  Random rng(1);
  std::vector<int> rows;
  int num_missing = 0;
  for (int i = 0; i < data.n; i++) {
    const std::size_t row = static_cast<std::size_t>(i);
    if (std::isfinite(training[first].values[row]) && std::isfinite(training[second].values[row])) {
      rows.push_back(i);
    } else {
      num_missing++;
    }
  }
  const std::size_t num_known = rows.size(), most = static_cast<std::size_t>(std::max(0, options.most_points));
  if (num_known > most) {
    rng.shuffle(rows);
    rows.resize(most);
    std::sort(rows.begin(), rows.end());
  }
  for (int i : rows) {
    const std::size_t row = static_cast<std::size_t>(i);
    const double spread_x = along_x.names.empty() ? 0 : 0.6 * (rng.rand() - 0.5), spread_y = along_y.names.empty() ? 0 : 0.6 * (rng.rand() - 0.5);
    result.point_x.push_back(training[first].values[row] + spread_x);
    result.point_y.push_back(training[second].values[row] + spread_y);
    const double y = data.y[i];
    result.point_class.push_back(class_of(y));
    result.point_shade.push_back(data.is_a_regression ? shade_of_number(y) : 1);
  }

  if (data.is_a_regression) {
    const int num_steps = limits.high > limits.low ? 5 : is_missing(limits.low) ? 0 : 1;
    for (int step = 0; step < num_steps; step++) {
      result.legend_shade.push_back(num_steps == 1 ? 0.5 : step / 4.0);
      result.legend_class.push_back(0);
      result.legend_label.push_back(short_number(step == 4 ? limits.high : limits.low + (limits.high - limits.low) * step / 4));
    }
  } else {
    for (int k = 1; k <= num_classes; k++) {
      result.legend_shade.push_back(1);
      result.legend_class.push_back(k);
      result.legend_label.push_back(shortened(options.class_names[static_cast<std::size_t>(k) - 1], 30));
    }
  }
  if (!along_x.names.empty()) {
    result.x_marks = along_x.centers;
    result.x_names = along_x.names;
    result.turn_names = are_too_long(along_x.names);
  }
  if (!along_y.names.empty()) {
    result.y_marks = along_y.centers;
    result.y_names = along_y.names;
  }
  for (double border : {along_x.borders.front(), along_x.borders.back()}) {
    result.x_limits.include(border);
  }
  for (double border : {along_y.borders.front(), along_y.borders.back()}) {
    result.y_limits.include(border);
  }
  result.labels.title = "What the forest predicts";
  result.labels.subtitle = num_fixed == 0 ? "" : "Fixed: " + fixed;
  if (!data.is_a_regression) {
    append(result.labels.subtitle, "The paler, the less likely");
  }
  if (most > 0) {
    append(result.labels.subtitle, "Points: " + (num_known > most ? std::to_string(most) + " of " : "") + number_of(static_cast<int>(num_known), "observation") + (data.is_a_regression ? ", with their responses" : ", with their classes"));
    if (num_missing > 0) {
      append(result.labels.subtitle, std::to_string(num_missing) + " with a missing value are left out");
    }
  }
  result.labels.x = shortened(training[first].name, LONGEST_LABEL);
  result.labels.y = shortened(training[second].name, 28);  // plots are lower than wide
  return result;
}

ImportanceMatrix importance_matrix(ForestModel& model, const std::vector<std::vector<int>>& groups, const std::vector<std::string>& names, const std::vector<double>& importance,
                                   const std::string& type, const std::string& unit, int most) {
  if (names.size() != groups.size() || importance.size() != groups.size()) {
    throw std::invalid_argument("importance_matrix: there must be a name and an importance for each group of features");
  }
  for (const std::vector<int>& group : groups) {
    check_features(model, group);
  }
  const std::size_t num = std::min(groups.size(), static_cast<std::size_t>(std::max(0, most)));
  std::vector<std::vector<std::size_t>> groups_of(static_cast<std::size_t>(model.p()));
  for (std::size_t g = 0; g < num; g++) {
    for (int j : groups[g]) {
      groups_of[static_cast<std::size_t>(j)].push_back(g);
    }
  }
  std::vector<double> pairs(num * num, 0);
  std::vector<std::size_t> of_split;  // the pairs that a split and the one above it belong to
  for (int t = 0; t < model.num_trees(); t++) {
    if (!model.completed(t)) {
      continue;
    }
    model.with_nodes(t, [&](Node& root) {
      for_each_node(root, [&](const Node& node) {
        if (node.is_leaf || node.parent == nullptr) {
          return;
        }
        of_split.clear();
        for (int above : features_of(*node.parent)) {
          for (int below : features_of(node)) {
            for (std::size_t g : groups_of[static_cast<std::size_t>(above)]) {
              for (std::size_t h : groups_of[static_cast<std::size_t>(below)]) {
                if (g != h && above != below) {
                  of_split.push_back(std::min(g, h) * num + std::max(g, h));
                }
              }
            }
          }
        }
        std::sort(of_split.begin(), of_split.end());
        of_split.erase(std::unique(of_split.begin(), of_split.end()), of_split.end());
        for (std::size_t pair : of_split) {
          pairs[pair]++;
          pairs[pair % num * num + pair / num]++;
        }
      });
    });
  }
  double highest = 0;
  for (std::size_t a = 0; a < num; a++) {
    highest = std::max(highest, std::isfinite(importance[a]) ? importance[a] : 0);
  }
  const double most_frequent = pairs.empty() ? 0 : *std::max_element(pairs.begin(), pairs.end());
  ImportanceMatrix result;
  for (std::size_t a = 0; a < num; a++) {
    result.names.push_back(shortened(names[a], 30));
    for (std::size_t b = 0; b < num; b++) {
      const bool diagonal = a == b;
      const double value = diagonal ? importance[a] : pairs[a * num + b], largest = diagonal ? highest : most_frequent;
      result.row.push_back(static_cast<int>(a));
      result.column.push_back(static_cast<int>(b));
      result.is_importance.push_back(diagonal ? 1 : 0);
      result.value.push_back(value);
      result.shade.push_back(largest > 0 && value > 0 ? value / largest : 0);
      result.text.push_back(num > 15 || is_missing(value) ? "" : diagonal ? number_text("%.3g", value) : number_text("%.0f", value));
    }
  }
  result.text_points = num <= 6 ? 10 : num <= 10 ? 8 : 6;
  result.name_points = num <= 12 ? 9 : 6;
  result.turn_names = are_too_long(result.names);
  result.labels.title = "Importance and interactions";
  result.labels.subtitle = "Blue: importance (" + type + ")" + (highest > 0 ? ", up to " + number_text("%.3g", highest) : "") + (unit.empty() ? "" : "\nin units of the " + unit) +
                           "\nGreen: splits of one right below the other" + (most_frequent > 0 ? ", up to " + number_text("%.0f", most_frequent) : "");
  if (num < groups.size()) {
    result.labels.subtitle += "\nThe " + std::to_string(num) + " highest of " + std::to_string(groups.size());
  }
  return result;
}

}  // namespace yarf
