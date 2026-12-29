// The tables of the plots that look at a whole forest, against direct calculations
#include "example.h"

#include "yarf_forest_plots.h"

#include "catch_amalgamated.hpp"

#include <functional>
#include <numeric>

using Catch::Approx;
using namespace yarf;

namespace {

void visit(const Node& node, const std::function<void(const Node&)>& f) {
  f(node);
  if (!node.is_leaf) {
    visit(*node.left, f);
    visit(*node.right, f);
  }
}

}  // namespace

TEST_CASE("the histogram of the split values has every split of the feature once") {
  TrainingData data = example_data(200, 3);
  for (int i = 0; i < 40; i++) {
    data.X(i, 1) = MISSING;
  }
  const auto model = example_forest(data, 10, 2);
  for (int j : {0, 1}) {
    std::vector<double> values;
    int num_missing = 0;
    for (int t = 0; t < 10; t++) {
      visit(*model->tree(t).root, [&](const Node& node) {
        if (!node.is_leaf && node.split_attribute == j) {
          if (node.split_on_missing) {
            num_missing++;
          } else {
            values.push_back(node.split_value);
          }
        }
      });
    }
    const SplitValues s = split_values(*model, {j}, {}, 12);
    CHECK(s.num_splits == static_cast<int>(values.size()));
    CHECK(s.num_missing == num_missing);
    CHECK((j == 0 || num_missing > 0));
    REQUIRE(s.count.size() == s.left.size());
    for (std::size_t b = 0; b < s.count.size(); b++) {
      CHECK(s.count[b] == std::count_if(values.begin(), values.end(), [&](double v) { return (v > s.left[b] || b == 0) && v <= s.right[b]; }));
      CHECK((b == 0 || s.left[b] == s.right[b - 1]));
    }
    CHECK(std::accumulate(s.count.begin(), s.count.end(), 0.0) == s.num_splits);
    CHECK(s.labels.x == "x" + std::to_string(j));
    CHECK((s.labels.subtitle.find("missing") != std::string::npos) == (num_missing > 0));
  }
  CHECK_THROWS_AS(split_values(*model, {3}, {}, 12), std::invalid_argument);
}

TEST_CASE("the splits of a factor are counted for its levels") {
  TrainingData data = example_data(200, 3);
  for (int i = 0; i < data.n; i++) {
    data.X(i, 1) = 1 + i % 4;
    data.y[i] += i % 4;
  }
  const std::vector<std::string> levels = {"a", "b", "c", "d"};
  data.levels = {{}, levels, {}};
  const auto model = example_forest(data, 5, 1);
  std::vector<int> left(4, 0);
  int num = 0;
  for (int t = 0; t < 5; t++) {
    visit(*model->tree(t).root, [&](const Node& node) {
      if (!node.is_leaf && node.split_attribute == 1) {
        num++;
        for (int l : node.left_levels.levels()) {
          left[static_cast<std::size_t>(l) - 1]++;
        }
      }
    });
  }
  const SplitValues grouped = split_values(*model, {1}, levels, 0);
  CHECK(grouped.count == left);
  CHECK(grouped.num_splits == num);
  CHECK(grouped.x_names == levels);
  CHECK(grouped.x_marks == std::vector<double>{1, 2, 3, 4});

  // as numbers with names: the cutoffs are between them. As 0/1 columns: one bar for each
  data.levels.clear();
  const auto ordered = example_forest(data, 5, 1);
  const SplitValues between_levels = split_values(*ordered, {1}, levels, 0);
  CHECK(between_levels.left == std::vector<double>{1, 2, 3});
  CHECK(between_levels.x_names == levels);
  CHECK(std::accumulate(between_levels.count.begin(), between_levels.count.end(), 0) == between_levels.num_splits);
  for (int i = 0; i < data.n; i++) {
    data.X(i, 1) = i % 3 == 0;
    data.X(i, 2) = i % 3 == 1;
  }
  const auto dummies = example_forest(data, 5, 1);
  const std::vector<int> counts = dummies->attribute_counts(false);
  CHECK(split_values(*dummies, {1, 2}, {"a", "b"}, 0).count == std::vector<int>{counts[1], counts[2]});
}

TEST_CASE("the first depths of features are those of the first split of each tree") {
  TrainingData data = example_data(300, 4);
  const auto model = example_forest(data, 30, 2);
  // the features 1 and 2 as one, as the levels of a factor are
  const std::vector<std::vector<int>> groups = {{0}, {1, 2}, {3}, {}};
  const FirstDepths f = first_depths(*model, groups, {"zero", "both", "three", "none"}, 10);
  REQUIRE(f.names.size() == 4);
  CHECK(f.names.back() == "none");
  CHECK(std::is_sorted(f.mean.begin(), f.mean.end()));
  for (std::size_t row = 0; row < 4; row++) {
    const std::size_t g = f.names[row] == "zero" ? 0 : f.names[row] == "both" ? 1 : f.names[row] == "three" ? 2 : 3;
    std::vector<int> counts(f.depth_names.size(), 0);
    double sum = 0;
    for (int t = 0; t < 30; t++) {
      int first = 0, deepest = 0;
      visit(*model->tree(t).root, [&](const Node& node) {
        deepest = std::max(deepest, node.depth);
        if (!node.is_leaf && std::count(groups[g].begin(), groups[g].end(), node.split_attribute) > 0 && (first == 0 || node.depth < first)) {
          first = node.depth;
        }
      });
      sum += first == 0 ? deepest : first;
      const std::size_t last = counts.size() - 2;
      counts[first == 0 ? last + 1 : std::min(static_cast<std::size_t>(first) - 1, last)]++;
    }
    CHECK(f.mean[row] == Approx(sum / 30));
    double from = 0;
    for (std::size_t k = 0; k < f.row.size(); k++) {
      if (f.row[k] == static_cast<int>(row)) {
        CHECK(f.low[k] == from);
        CHECK(f.high[k] - f.low[k] == f.count[k]);
        CHECK(f.count[k] == counts[static_cast<std::size_t>(f.depth[k])]);
        from = f.high[k];
        counts[static_cast<std::size_t>(f.depth[k])] = 0;
      }
    }
    CHECK(from == 30);
    CHECK(std::accumulate(counts.begin(), counts.end(), 0) == 0);
  }
  CHECK(f.depth_names.back() == "never");
  CHECK(first_depths(*model, groups, {"zero", "both", "three", "none"}, 2).names.size() == 2);
}

TEST_CASE("the diagnostics of a regression show the out-of-bag predictions and residuals") {
  TrainingData data = example_data(300, 2);
  for (int i = 0; i < data.n; i++) {
    data.weights.push_back(i % 4);
  }
  const auto model = example_forest(data, 3, 1);  // some rows are in all three samples
  const std::vector<double> y_hat = model->predict_out_of_bag(1, no_poll);
  const Diagnostics d = oob_diagnostics(*model, nullptr, 5000, 1, no_poll);
  REQUIRE(d.panel.size() == d.x.size());
  std::size_t k = 0;
  int num_missing = 0;
  for (int panel : {0, 1}) {
    for (int i = 0; i < data.n; i++) {
      if (is_missing(y_hat[static_cast<std::size_t>(i)])) {
        num_missing += panel;
        continue;
      }
      REQUIRE(k < d.x.size());
      CHECK(d.panel[k] == panel);
      CHECK(d.x[k] == y_hat[static_cast<std::size_t>(i)]);
      CHECK(d.y[k] == Approx(panel == 0 ? data.y[i] : data.y[i] - y_hat[static_cast<std::size_t>(i)]).margin(1e-12));
      CHECK(d.size[k] == (i % 4) / 3.0);
      k++;
    }
  }
  CHECK(k == d.x.size());
  CHECK(num_missing > 0);
  CHECK(d.labels.subtitle.find(std::to_string(num_missing) + " without") != std::string::npos);
  CHECK(d.left.empty());

  // many points: squares with all of them
  const Diagnostics many = oob_diagnostics(*model, nullptr, 50, 1, no_poll);
  CHECK(many.x.empty());
  for (int panel : {0, 1}) {
    int sum = 0;
    for (std::size_t b = 0; b < many.left.size(); b++) {
      if (many.bin_panel[b] == panel) {
        sum += many.count[b];
        int count = 0;
        for (std::size_t p = 0; p < d.x.size(); p++) {
          count += d.panel[p] == panel && d.x[p] >= many.left[b] - 1e-12 && d.x[p] < many.right[b] - 1e-12 && d.y[p] >= many.bottom[b] - 1e-12 && d.y[p] < many.top[b] - 1e-12 ? 1 : 0;
        }
        CHECK(std::abs(count - many.count[b]) <= 1);  // the largest value is in the last square
        CHECK(many.shade[b] > 0);
        CHECK(many.shade[b] <= 1);
      }
    }
    CHECK(sum == static_cast<int>(d.x.size() / 2));
  }
  const std::vector<int> rows = {5, 6, 7, 8, 9, 10, 11, 12};
  CHECK(oob_diagnostics(*model, &rows, 50, 1, no_poll).x.size() <= 16);
  CHECK_THROWS_AS(oob_diagnostics(*example_forest(example_data(50, 2, 3), 3, 1), nullptr, 50, 1, no_poll), std::invalid_argument);
}

TEST_CASE("the picture of a confusion matrix has its counts and shares") {
  const auto model = example_forest(example_data(200, 2, 4), 20, 1);
  const OobSummary oob = oob_summary(*model, 4, nullptr, false, 1, no_poll);
  const ConfusionPicture c = confusion_picture(*model, {"a", "b", "c", "a class with a very long name that has to be cut somewhere"}, nullptr, 1, no_poll);
  REQUIRE(c.count.size() == 16);
  for (std::size_t cell = 0; cell < 16; cell++) {
    const std::size_t actual = static_cast<std::size_t>(c.actual[cell]), predicted = static_cast<std::size_t>(c.predicted[cell]);
    CHECK(c.count[cell] == oob.confusion[actual + 4 * predicted]);
    int total = 0;
    for (std::size_t k = 0; k < 4; k++) {
      total += oob.confusion[actual + 4 * k];
    }
    CHECK(c.share[cell] == Approx(static_cast<double>(c.count[cell]) / total));
    CHECK(c.text[cell].compare(0, std::to_string(c.count[cell]).size(), std::to_string(c.count[cell])) == 0);
  }
  CHECK(c.names[3].size() == 30);
  // so many classes that no text fits
  const auto many = example_forest(example_data(400, 2, 100), 5, 1);
  std::vector<std::string> names(100, "x");
  const ConfusionPicture m = confusion_picture(*many, names, nullptr, 1, no_poll);
  CHECK(m.count.size() == 10000);
  CHECK(std::all_of(m.text.begin(), m.text.end(), [](const std::string& text) { return text.empty(); }));
  CHECK(std::count(m.names.begin(), m.names.end(), "x") == 34);
}

TEST_CASE("the boundaries are the predictions on a grid of two features") {
  std::vector<DataColumn> columns(4);
  const int n = 200;
  TrainingData data = example_data(n, 6, 3);
  for (int j = 0; j < 4; j++) {
    columns[static_cast<std::size_t>(j)].name = "c" + std::to_string(j);
    for (int i = 0; i < n; i++) {
      columns[static_cast<std::size_t>(j)].values.push_back(j < 2 ? data.X(i, j) : 1 + (i * (j + 1)) % 3);
    }
  }
  columns[1].values[3] = MISSING;
  columns[2].levels = {"u", "v", "w"};  // a factor
  columns[2].is_factor = true;
  columns[3].levels = {"low", "mid", "high"};  // an ordered one
  const ModelMatrix matrix = model_matrix(columns, n);
  data.p = static_cast<int>(matrix.features.size());
  REQUIRE(data.p == 6);
  std::copy(matrix.x.begin(), matrix.x.end(), data.X.data());
  const auto model = example_forest(data, 20, 1);
  BoundaryOptions options;
  options.num_cells = 7;
  options.class_names = {"a", "b", "c"};
  for (const auto& pair : std::vector<std::pair<int, int>>{{0, 1}, {0, 2}, {3, 2}}) {
    options.first = pair.first;
    options.second = pair.second;
    options.at = {MISSING, 0.25, 2, 1};
    options.is_set = {0, 1, 1, 0};
    options.is_set[static_cast<std::size_t>(pair.first)] = options.is_set[static_cast<std::size_t>(pair.second)] = 0;
    const Boundaries b = boundaries(*model, columns, options, 1, no_poll);
    const std::size_t num = (pair.first == 0 ? 7 : 3) * (pair.second == 1 ? 7 : 3);
    REQUIRE(b.x.size() == num);
    // a cell and the prediction in its center, all else as given or in the middle
    std::vector<double> rows(num * 6);
    std::vector<double> c0 = columns[0].values;
    std::sort(c0.begin(), c0.end());
    for (std::size_t k = 0; k < num; k++) {
      const double values[] = {pair.first == 0 ? b.x[k] : (c0[99] + c0[100]) / 2, pair.second == 1 ? b.y[k] : 0.25, pair.second == 2 ? b.y[k] : 2, pair.first == 3 ? b.x[k] : 1};
      const double features[] = {values[0], values[1], values[3], values[2] == 1.0 ? 1.0 : 0.0, values[2] == 2.0 ? 1.0 : 0.0, values[2] == 3.0 ? 1.0 : 0.0};
      for (std::size_t j = 0; j < 6; j++) {
        rows[j * num + k] = features[j];
      }
      CHECK((b.left[k] < b.x[k] && b.x[k] < b.right[k] && b.bottom[k] < b.y[k] && b.y[k] < b.top[k]));
    }
    const std::vector<double> y_hat = model->predict(rows.data(), static_cast<int>(num), 1, no_poll);
    const std::vector<double> p = model->class_probabilities(rows.data(), static_cast<int>(num), 3, 1, no_poll);
    for (std::size_t k = 0; k < num; k++) {
      CHECK(b.value[k] == y_hat[k]);
      CHECK(b.color_class[k] == static_cast<int>(y_hat[k]));
      CHECK(b.shade[k] == Approx(std::max(0.0, (p[(static_cast<std::size_t>(y_hat[k]) - 1) * num + k] - 1 / 3.0) * 1.5)).margin(1e-12));
    }
    CHECK(b.point_x.size() == (pair.second == 1 ? n - 1 : n));
  }
  options.first = 1;
  options.second = 1;
  CHECK_THROWS_AS(boundaries(*model, columns, options, 1, no_poll), std::invalid_argument);
  options.first = 0;
  options.most_points = 50;
  options.at.clear();
  options.is_set.clear();
  CHECK(boundaries(*model, columns, options, 1, no_poll).point_x.size() == 50);
}

TEST_CASE("the matrix of importance has the interactions of the columns beside it") {
  const auto model = example_forest(example_data(300, 4), 20, 1);
  std::vector<int> counts(16, 0), trees(16, 0);
  for (int t = 0; t < 20; t++) {
    std::vector<int> of_tree(16, 0);
    visit(*model->tree(t).root, [&](const Node& node) {
      if (!node.is_leaf && node.parent != nullptr) {
        const std::size_t pair = static_cast<std::size_t>(std::max(node.split_attribute, node.parent->split_attribute) * 4 + std::min(node.split_attribute, node.parent->split_attribute));
        counts[pair]++;
        of_tree[pair] = 1;
      }
    });
    std::transform(trees.begin(), trees.end(), of_tree.begin(), trees.begin(), std::plus<int>());
  }
  CHECK(trees == model->interaction_counts());
  const auto count = [&](int a, int b) { return counts[static_cast<std::size_t>(std::max(a, b) * 4 + std::min(a, b))]; };
  // the features 1 and 3 are one column
  const ImportanceMatrix m = importance_matrix(*model, {{0}, {1, 3}, {2}}, {"a", "a name that is much too long for a matrix", "c"}, {0.5, 0.1, -0.2}, "permutation", "pseudo R^2", 3);
  REQUIRE(m.value.size() == 9);
  const int with_group = count(0, 1) + count(0, 3), most = std::max({with_group, count(0, 2), count(1, 2) + count(3, 2)});
  for (std::size_t k = 0; k < 9; k++) {
    const int row = m.row[k], column = m.column[k];
    if (row == column) {
      CHECK(m.is_importance[k] == 1);
      CHECK(m.value[k] == (row == 0 ? 0.5 : row == 1 ? 0.1 : -0.2));
      CHECK(m.shade[k] == Approx(row == 0 ? 1 : row == 1 ? 0.2 : 0).margin(1e-12));
    } else {
      CHECK(m.is_importance[k] == 0);
      CHECK(m.value[k] == (row + column == 1 ? with_group : row + column == 2 ? count(0, 2) : count(1, 2) + count(3, 2)));
      CHECK(m.shade[k] == Approx(m.value[k] / most));
    }
  }
  CHECK(m.names[1].size() == 30);
  CHECK(importance_matrix(*model, {{0}, {1, 3}, {2}}, {"a", "b", "c"}, {0.5, 0.1, -0.2}, "permutation", "pseudo R^2", 2).value.size() == 4);
  CHECK_THROWS_AS(importance_matrix(*model, {{0}, {4}}, {"a", "b"}, {1, 2}, "permutation", "", 2), std::invalid_argument);
}
