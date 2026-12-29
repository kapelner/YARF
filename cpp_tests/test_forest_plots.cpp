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
