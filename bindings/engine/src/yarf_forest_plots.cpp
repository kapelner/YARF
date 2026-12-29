// The tables behind the plots of a whole forest: see yarf_forest_plots.h
#include "yarf_forest.h"

#include "yarf_forest_plots.h"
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

void append(std::string& text, const std::string& more) { text += (text.empty() ? "" : ". ") + more; }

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

}  // namespace yarf
