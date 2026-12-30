// The tables behind the plots
#include "example.h"

#include "yarf_javascript.h"
#include "yarf_plots.h"

#include "catch_amalgamated.hpp"

#include <cstdio>
#include <limits>
#include <numeric>
#include <tuple>

using Catch::Approx;
using namespace yarf;

TEST_CASE("the error after each tree, and the last steps alone") {
  std::vector<double> costs;
  for (int t = 0; t < 20; t++) {
    costs.push_back(1.0 / (t + 1));
  }
  const ErrorCurve curve = error_curve(costs, 24, 5, ErrorKind::REGRESSION);  // the first cost is that of five trees
  CHECK(curve.all.x.front() == 5);
  CHECK(curve.all.x.back() == 24);
  CHECK(curve.all.y == costs);
  CHECK(curve.recent.x == std::vector<double>{19, 20, 21, 22, 23, 24});
  CHECK(curve.recent.y.back() == costs.back());
  CHECK(curve.recent.y_limits.low == 0.05);
  CHECK(curve.recent.y_limits.high == Approx(1 / 15.0));
  CHECK(curve.labels.y == "OOB 1-R^2");
  CHECK(error_curve(costs, 20, 20, ErrorKind::CUSTOM).recent.x.empty());
  CHECK(error_curve(costs, 20, 0, ErrorKind::CUSTOM).recent.x.empty());
  CHECK(error_curve(costs, 20, 0, ErrorKind::CUSTOM).labels.y == "OOB total cost (custom)");
}

TEST_CASE("rates are joined from left to right, without the missing ones") {
  const RateCurve curve = rate_curve({0.5, 0.1, 0.9, MISSING, 0.5}, {0.4, 0.8, 0.2, 0.5, 0.3}, "fdr", "fnr");
  CHECK(curve.curve.x == std::vector<double>{0.1, 0.5, 0.5, 0.9});
  CHECK(curve.curve.y == std::vector<double>{0.8, 0.4, 0.3, 0.2});
  CHECK(curve.curve.x_limits.low == 0);
  CHECK(curve.curve.y_limits.high == 1);
  CHECK(curve.labels.x == "fdr");
}

TEST_CASE("halves are printed with an even last digit on every system") {
  for (const auto& [format, value, text] : std::vector<std::tuple<const char*, double, std::string>>{
           {"%.2f", 0.125, "0.12"}, {"%.2f", 0.375, "0.38"}, {"%.2f", -827.875, "-827.88"}, {"%.1f", 0.25, "0.2"}, {"%.1f", 2.75, "2.8"}, {"%.0f", 2.5, "2"}, {"%.0f", 3.5, "4"}, {"%.0f", 0.5, "0"},
           {"%.3g", 0.0625, "0.0625"}, {"%.2g", 0.0625, "0.062"}, {"%.2g", 0.09375, "0.094"}, {"%.3g", 1235, "1.24e+03"}, {"%.3g", 1245, "1.24e+03"}, {"%.10g", 0.25048828125, "0.2504882812"},
           {"%.3g", 100.5, "100"}, {"%.3g", 101.5, "102"}, {"%.3g", 1000, "1e+03"}, {"%.5g", 0.1, "0.1"}, {"%.2f", 0, "0.00"}}) {
    CHECK(number_text(format, value) == text);
  }
  // What is printed is that of the C library here, which rounds halves to even, and no half is left to it. All numbers with a few binary digits, among which there are many halves
  int num_halves = 0;
  for (const char* format : {"%.0f", "%.1f", "%.2f", "%.3f", "%.1g", "%.2g", "%.3g", "%.5g", "%.10g"}) {
    for (int e = -14; e <= 14; e++) {
      for (int m = -1501; m <= 1501; m += 2) {
        const double value = std::ldexp(m, e), moved = off_the_half(format, value);
        char exact[100], half[100];
        std::snprintf(exact, sizeof(exact), format, value);
        std::snprintf(half, sizeof(half), format, moved);
#if defined(__GLIBC__)
        REQUIRE(std::string(exact) == half);
#endif
        num_halves += moved != value ? 1 : 0;
        REQUIRE(off_the_half(format, moved) == moved);
        REQUIRE(std::abs(moved - value) <= std::abs(value) * 1e-15);
        // both neighbours are printed alike only if the value is no half
        char below[100], above[100];
        std::snprintf(below, sizeof(below), format, std::nextafter(value, -HUGE_VAL));
        std::snprintf(above, sizeof(above), format, std::nextafter(value, HUGE_VAL));
        REQUIRE((std::string(below) != above) == (moved != value));
      }
    }
  }
  CHECK(num_halves > 1000);
  // the next number is further away than the last digit
  CHECK(off_the_half("%.1f", 660798895029563.75) == 660798895029563.75);
#if defined(__GLIBC__)
  Random rng(3);
  for (int i = 0; i < 200000; i++) {
    const double value = std::floor(std::ldexp(rng.rand(), 30 + i % 24)) / 8;
    for (const char* format : {"%.0f", "%.1f", "%.2f"}) {
      char exact[100];
      std::snprintf(exact, sizeof(exact), format, value);
      REQUIRE(number_text(format, value) == exact);
    }
  }
#endif
}

TEST_CASE("the borders of bins are round, as those of pretty() in R") {
  const auto same = [](const std::vector<double>& a, const std::vector<double>& b) {
    REQUIRE(a.size() == b.size());
    for (std::size_t i = 0; i < a.size(); i++) {
      CHECK(a[i] == Approx(b[i]).margin(1e-12));
    }
  };
  // from R
  same(round_borders(0.11, 0.93, 5), {0, 0.2, 0.4, 0.6, 0.8, 1});
  same(round_borders(0.612, 0.634, 10), {0.612, 0.614, 0.616, 0.618, 0.62, 0.622, 0.624, 0.626, 0.628, 0.63, 0.632, 0.634});
  same(round_borders(-3, 17, 3), {-5, 0, 5, 10, 15, 20});
  same(round_borders(1234, 5678, 4), {1000, 2000, 3000, 4000, 5000, 6000});
  same(round_borders(0, 0, 1), {0});
}

TEST_CASE("the histogram of a permutation test has every known error once") {
  const std::vector<double> permuted = {0.1, 0.12, 0.2, 0.2, 0.31, MISSING, 0.4, 0.4, 0.4, 0.15, 0.17, 0.22, 0.18, 0.29, 0.33, 0.36, 0.11, 0.13, 0.19, 0.21};
  const Histogram h = permutation_histogram(permuted, 0.9, 1 / 21.0, {"a", "b"}, ErrorKind::REGRESSION);
  CHECK(std::accumulate(h.count.begin(), h.count.end(), 0) == 19);
  for (std::size_t k = 0; k < h.count.size(); k++) {
    int count = 0;
    for (double error : permuted) {
      count += (error > h.left[k] + 1e-9 || k == 0) && error <= h.right[k] + 1e-9 ? 1 : 0;
    }
    CHECK(h.count[k] == count);
  }
  CHECK(h.x_limits.high == 0.9);  // the original model is in the picture
  CHECK(h.y_limits.low == 0);
  CHECK(h.labels.title == "YARF test for importance of covariate(s): a, b");
  CHECK(h.labels.subtitle == "Blue: the original model. p-value: 0.0476");
  const Histogram equal = permutation_histogram(std::vector<double>(5, 0.2), 0.2, 1, {}, ErrorKind::CLASSIFICATION);
  CHECK(std::accumulate(equal.count.begin(), equal.count.end(), 0) == 5);
  CHECK(equal.labels.title == "YARF omnibus test for covariate importance");
  const Histogram none = permutation_histogram({MISSING}, MISSING, MISSING, {"a", "b", "c", "d"}, ErrorKind::CUSTOM);
  CHECK(none.count.empty());
  CHECK(is_missing(none.line));
  CHECK(none.labels.title == "YARF test for importance of 4 covariates");
}

TEST_CASE("bars of interactions and of importance") {
  const Bars pairs = interaction_bars({0, 1, 0}, {1, 2, 2}, {7, 3, 0}, {"a", "b", "c"}, 50);
  CHECK(pairs.names == std::vector<std::string>{"a x b", "b x c"});
  CHECK(pairs.value == std::vector<double>{7, 3});
  CHECK(pairs.value_limits.low == 0);
  CHECK(interaction_bars({0, 1, 0}, {1, 2, 2}, {7, 3, 0}, {"a", "b", "c"}, 1).names.size() == 1);

  const Bars bars = importance_bars({"a", "b", "c"}, {5, 1, -0.5}, {1, MISSING, 0.5}, "permutation", "mean squared error", 2);
  CHECK(bars.names.size() == 2);
  CHECK(bars.low[0] == 3);
  CHECK(bars.high[0] == 7);
  CHECK(is_missing(bars.low[1]));
  CHECK(bars.value_limits.high == 7);
  CHECK(bars.labels.subtitle == "Lines: two standard errors on each side. The 2 highest of 3");
  const Bars without = importance_bars({"a", "b"}, {5, -1}, {MISSING, MISSING}, "permutation", "mean squared error", 20);
  CHECK(without.low.empty());
  CHECK(without.value_limits.low == -1);
  CHECK(without.labels.subtitle.empty());
}

TEST_CASE("the race of tuning has a line for each value of the second setting") {
  const TuningCurves both = tuning_curves({{"mtry", {4, 2, 4, 2}}, {"nodesize", {5, 5, 1, 1}}, {"max_leaves", {8, 8, 8, 8}}}, {0.4, 0.3, 0.2, 0.1}, 1, "RMSE", 25);
  CHECK(both.along == "mtry");
  CHECK(both.x == std::vector<double>{2, 4, 2, 4});
  CHECK(both.y == std::vector<double>{0.1, 0.2, 0.3, 0.4});
  CHECK(both.line == std::vector<int>{0, 0, 1, 1});
  CHECK(both.line_names == std::vector<std::string>{"1", "5"});
  CHECK(both.legend == "nodesize");
  CHECK(both.best_x == 2);
  CHECK(both.best_y == 0.3);
  CHECK(both.x_marks == std::vector<double>{2, 4});
  CHECK(both.x_names.empty());
  CHECK(both.labels.y == "out-of-bag RMSE with 25 trees");
  const TuningCurves one = tuning_curves({{"mtry", {3, 3}}, {"nodesize", {5, 1}}}, {0.4, 0.3}, 0, "average cost", 0);
  CHECK(one.along == "nodesize");
  CHECK(one.x == std::vector<double>{1, 5});
  CHECK(one.line_names.empty());
  CHECK(one.labels.y == "out-of-bag average cost in the first round");
  CHECK_THROWS_AS(tuning_curves({{"mtry", {3}}}, {0.4}, 0, "RMSE", 25), std::invalid_argument);
  CHECK_THROWS_AS(tuning_curves({{"mtry", {3, 4}}}, {0.4}, 0, "RMSE", 25), std::invalid_argument);
}

TEST_CASE("a setting without a limit has places and names on the axis") {
  const double none = std::numeric_limits<double>::infinity();
  const TuningCurves c = tuning_curves({{"max_leaves", {none, 8, 32}}, {"sample_fraction", {1, 1, 1}}}, {0.1, 0.3, 0.2}, 0, "RMSE", 25);
  CHECK(c.x == std::vector<double>{1, 2, 3});
  CHECK(c.y == std::vector<double>{0.3, 0.2, 0.1});
  CHECK(c.x_marks == std::vector<double>{1, 2, 3});
  CHECK(c.x_names == std::vector<std::string>{"8", "32", "none"});
  CHECK(c.best_x == 3);
}

TEST_CASE("more than two settings that were tuned have a panel each") {
  const double none = std::numeric_limits<double>::infinity();
  const std::vector<TunedSetting> settings = {{"mtry", {2, 2, 4, 4, 4}}, {"nodesize", {5, 5, 5, 5, 5}}, {"sample_fraction", {0.632, 1, 1, 0.632, 1}}, {"max_leaves", {8, none, 8, none, none}}};
  CHECK_THROWS_AS(tuning_curves(settings, {1, 2, 3, 4, 9}, 2, "RMSE", 0), std::invalid_argument);
  const TuningPanels p = tuning_panels(settings, {1, 2, 3, 4, 9}, 2, "RMSE", 0);
  CHECK(p.settings == std::vector<std::string>{"mtry", "sample_fraction", "max_leaves"});
  CHECK(p.steps == std::vector<std::string>{"0.632", "1", "2", "4", "8", "none"});
  CHECK(p.all.y.size() == 15);
  CHECK(p.medians.setting == std::vector<int>{0, 0, 1, 1, 2, 2});
  CHECK(p.medians.step == std::vector<int>{2, 3, 0, 1, 4, 5});
  CHECK(p.medians.y == std::vector<double>{1.5, 4, 2.5, 3, 2, 4});
  CHECK(p.best.step == std::vector<int>{3, 1, 4});
  CHECK(p.best.y == std::vector<double>{3, 3, 3});
  CHECK(p.y_limits.low == 1);
  CHECK(p.y_limits.high == 9);
}

TEST_CASE("a tree is drawn with its leaves at equal distances and parents midway") {
  TrainingData data = example_data(100, 2);
  data.feature_names = {"gr\xc3\xb6\xc3\x9f" "e", "b"};
  const auto model = example_forest(data, 3, 1);
  model->set_hooks([](Hooks& hooks) {
    set_javascript_hook(hooks, {"print_at_leaf", std::string(JAVASCRIPT_MARK) + "\nfunction printAtLeaf(node) { return 'depth ' + node.depth; }"}, "");
  });
  for (int max_depth : {0, 3}) {
    TreeOptions options;
    options.max_depth = max_depth;
    const TreeDrawing d = tree_drawing(*model, 1, options);
    const Tree& tree = model->tree(1);
    const ForestModel::TreeShape shape = model->shape_of(1);
    const auto row_of = [&](const Node* node) { return std::find(d.id.begin(), d.id.end(), node->id) - d.id.begin(); };
    int num_ends = 0;
    for (std::size_t k = 0; k < d.id.size(); k++) {
      const Node& node = *tree.nodes[d.id[k]];
      CHECK(d.y[k] == options.margin + 100 * (node.depth - 1));
      const bool end = node.is_leaf || node.depth == max_depth;
      if (end) {
        CHECK(d.x[k] == options.margin + 80 * num_ends + 40);
        num_ends++;
      } else {
        CHECK(d.x[k] == Approx((d.x[row_of(node.left)] + d.x[row_of(node.right)]) / 2));
      }
      CHECK(d.text[k] == (node.is_leaf ? "depth " + std::to_string(node.depth) : ""));
      const std::string start = node.is_leaf ? "Leaf: " : node.split_attribute == 0 ? data.feature_names[0] + " <= " : "b <= ";
      CHECK(d.label[k].compare(0, start.size(), start) == 0);
      const double characters = static_cast<double>(d.label[k].size()) - (d.label[k][0] == 'g' ? 2 : 0);  // two of them have two bytes
      CHECK(d.label_x[k] == Approx(d.x[k] - characters / 2 * 4.2));
    }
    CHECK(d.from_x.size() == 2 * (d.id.size() - 1));  // two lines to every node but the root
    CHECK(d.width == 140 + 80 * num_ends);
    CHECK(d.height == 140 + 100 * ((max_depth == 0 ? shape.max_depth : max_depth) - 1));
    if (max_depth == 0) {
      CHECK(static_cast<int>(d.id.size()) == shape.num_nodes);
    }
  }
  TreeOptions numbered;
  numbered.real_names = false;
  CHECK(tree_drawing(*model, 0, numbered).label[0].compare(0, 2, "X_") == 0);
  CHECK_THROWS(tree_drawing(*model, 3, numbered));
}
