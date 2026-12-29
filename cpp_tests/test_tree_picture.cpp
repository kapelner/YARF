// The drawing of a tree with colors, widths and the path of an observation
#include "example.h"

#include "yarf_javascript.h"
#include "yarf_tree_picture.h"

#include "catch_amalgamated.hpp"

#include <map>
#include <set>

using Catch::Approx;
using namespace yarf;

namespace {

// the same with a factor in groups as the second feature, and missing values in the first
TrainingData mixed_data(int n, int num_classes) {
  TrainingData data = example_data(n, 3, num_classes);
  data.levels = {{}, {"a level with a very long name indeed", "b", "c", "d", "e", "f"}, {}};
  for (int i = 0; i < n; i++) {
    data.X(i, 1) = 1 + i % 6;
    data.y[i] = num_classes == 0 ? data.y[i] + (i % 6 == 0 || i % 6 == 3 ? 2 : 0) : (i % 6 == 0 ? 1 : data.y[i]);
    if (i % 9 == 0) {
      data.X(i, 0) = MISSING;
    }
  }
  data.feature_names = {"x0", "a feature whose name is much too long for a box", "x2"};
  return data;
}

std::size_t row_of(const TreePicture& p, const Node* node) { return static_cast<std::size_t>(std::find(p.id.begin(), p.id.end(), node->id) - p.id.begin()); }

// what a node would predict if it were a leaf: the mean, or the class with the largest weight
double prediction_of_node(const Node& node, bool regression) {
  const VectorXd ys = node.node_ys(), weights = node.weights();
  std::map<double, double> of_class;
  double sum = 0;
  for (int i = 0; i < ys.size(); i++) {
    of_class[ys[i]] += weights[i];
    sum += weights[i] * ys[i];
  }
  if (node.is_leaf || regression) {
    return node.is_leaf ? node.y_pred : sum / weights.sum();
  }
  return std::max_element(of_class.begin(), of_class.end(), [](const auto& a, const auto& b) { return a.second < b.second; })->first;
}

// no box touches another one or the border, and each text has space in its box
void check_boxes(const TreePicture& p, const TreePictureOptions& options) {
  for (std::size_t a = 0; a < p.id.size(); a++) {
    CHECK(p.left[a] >= 0);
    CHECK(p.top[a] >= 0);
    CHECK(p.right[a] <= p.width);
    CHECK(p.bottom[a] <= p.height);
    CHECK((p.left[a] + p.right[a]) / 2 == Approx(p.x[a]));
    std::string line;
    for (char c : p.label[a] + "\n") {
      if (c == '\n') {
        CHECK(text_width(line, options) <= p.right[a] - p.left[a]);
        line.clear();
      } else {
        line += c;
      }
    }
    for (std::size_t b = 0; b < a; b++) {
      const bool apart = p.right[a] < p.left[b] || p.right[b] < p.left[a] || p.bottom[a] < p.top[b] || p.bottom[b] < p.top[a];
      CHECK(apart);
    }
  }
}

}  // namespace

TEST_CASE("the colors of a regression tree go from the lowest to the highest prediction") {
  const auto model = example_forest(mixed_data(200, 0), 3, 1);
  TreePictureOptions options;
  options.color = true;
  for (int max_depth : {0, 3}) {
    options.max_depth = max_depth;
    const TreePicture p = tree_picture(*model, 1, options);
    const Tree& tree = model->tree(1);
    double low = INFINITY, high = -INFINITY;
    for (const auto& node : tree.nodes) {
      low = std::min(low, prediction_of_node(*node, true));
      high = std::max(high, prediction_of_node(*node, true));
    }
    for (std::size_t k = 0; k < p.id.size(); k++) {
      const Node& node = *tree.nodes[static_cast<std::size_t>(p.id[k])];
      CHECK(p.shade[k] == Approx((prediction_of_node(node, true) - low) / (high - low)).margin(1e-12));
      CHECK(p.color_class[k] == 0);
      CHECK(p.label[k].find("n = " + std::to_string(node.nodeSize())) != std::string::npos);
      if (!node.is_leaf && node.depth != max_depth) {
        CHECK(p.x[k] == Approx((p.x[row_of(p, node.left)] + p.x[row_of(p, node.right)]) / 2));
        CHECK(p.y[row_of(p, node.left)] == p.y[row_of(p, node.right)]);
      }
    }
    check_boxes(p, options);
    CHECK(p.legend.label.size() == 5);
    CHECK(p.legend.shade == std::vector<double>{0, 0.25, 0.5, 0.75, 1});
    for (double y : p.legend.y) {
      CHECK(y > *std::max_element(p.bottom.begin(), p.bottom.end()));
      CHECK(y < p.height);
    }
  }
}

TEST_CASE("the colors of a classification are the classes, stronger with a larger share") {
  for (bool weighted : {false, true}) {
    TrainingData data = mixed_data(200, 3);
    if (weighted) {
      data.class_weights = {5, 1, 1};
      for (int i = 0; i < data.n; i++) {
        data.weights.push_back(1 + i % 3);
      }
    }
    const auto model = example_forest(data, 2, 1);
    TreePictureOptions options;
    options.color = true;
    options.class_names = {"low", "a class with a name that does not fit anywhere at all", "high"};
    const TreePicture p = tree_picture(*model, 0, options);
    for (std::size_t k = 0; k < p.id.size(); k++) {
      const Node& node = *model->tree(0).nodes[static_cast<std::size_t>(p.id[k])];
      const int predicted = static_cast<int>(prediction_of_node(node, false));
      CHECK(p.color_class[k] == predicted);
      const VectorXd ys = node.node_ys(), weights = node.weights();
      double of_class = 0, total = 0;
      for (int i = 0; i < ys.size(); i++) {
        of_class += ys[i] == predicted ? weights[i] : 0;
        total += weights[i];
      }
      CHECK(p.shade[k] == Approx((of_class / total - 1 / 3.0) / (2 / 3.0)).margin(1e-12));
      CHECK((p.label[k].find(predicted == 2 ? "a class with" : options.class_names[static_cast<std::size_t>(predicted - 1)]) != std::string::npos));
    }
    check_boxes(p, options);
    CHECK(p.legend.color_class == std::vector<int>{1, 2, 3});
  }
}

TEST_CASE("branches are as wide as their share of the observations") {
  const auto model = example_forest(mixed_data(200, 0), 1, 1);
  TreePictureOptions options;
  options.branch_width = 20;
  const TreePicture p = tree_picture(*model, 0, options);
  REQUIRE(p.line_to.size() == 2 * (p.id.size() - 1));
  std::set<int> seen;
  for (std::size_t l = 0; l < p.line_to.size(); l++) {
    const Node& node = *model->tree(0).nodes[static_cast<std::size_t>(p.id[static_cast<std::size_t>(p.line_to[l])])];
    seen.insert(node.id);
    CHECK(p.line_width[l] == Approx(std::max(1.0, 20.0 * node.nodeSize() / 200)));
    CHECK(p.to_x[l] == p.x[static_cast<std::size_t>(p.line_to[l])]);
    CHECK(p.line_on_path[l] == 0);
  }
  CHECK(seen.size() == p.id.size() - 1);
  CHECK(p.legend.label.empty());
  CHECK(is_missing(p.shade[0]));
}

TEST_CASE("the path of an observation ends in its leaf and has its values") {
  const TrainingData data = mixed_data(200, 0);
  const auto model = example_forest(data, 2, 1);
  for (int row : {0, 5, 9, 77}) {  // 0 and 9 have a missing value
    TreePictureOptions options;
    for (int j = 0; j < data.p; j++) {
      options.observation.push_back(data.X(row, j));
    }
    std::vector<int> leaves(2);
    model->predict_node_ids(options.observation.data(), 1, false, leaves.data(), 1, no_poll);
    const TreePicture p = tree_picture(*model, 1, options);
    const Node* node = model->tree(1).nodes[static_cast<std::size_t>(leaves[1])].get();
    CHECK(p.own_value[row_of(p, node)].empty());
    CHECK(std::count(p.on_path.begin(), p.on_path.end(), 1) == node->depth);
    CHECK(std::count(p.line_on_path.begin(), p.line_on_path.end(), 1) == 2 * (node->depth - 1));
    for (; node != nullptr; node = node->parent) {
      const std::size_t k = row_of(p, node);
      CHECK(p.on_path[k] == 1);
      if (!node->is_leaf) {
        const int j = node->split_attribute;
        const std::string own = p.own_value[k];
        if (j == 1) {
          CHECK(own.substr(own.find(" = ") + 3).substr(0, 5) == data.levels[1][static_cast<std::size_t>(data.X(row, 1)) - 1].substr(0, 5));
        } else if (is_missing(data.X(row, j))) {
          CHECK(own == "x0 is missing");
        } else {
          CHECK(own.compare(0, 5, "x" + std::to_string(j) + " = ") == 0);
          CHECK(std::stod(own.substr(5)) == Approx(data.X(row, j)).epsilon(1e-4));
        }
      }
    }
    check_boxes(p, options);
    options.max_depth = 2;
    CHECK(std::count_if(p.on_path.begin(), p.on_path.end(), [](int on) { return on == 1; }) >= 2);
    const TreePicture top = tree_picture(*model, 1, options);
    CHECK(std::count(top.on_path.begin(), top.on_path.end(), 1) == 2);
  }
  TreePictureOptions wrong;
  wrong.observation = {1, 2};
  CHECK_THROWS_AS(tree_picture(*model, 0, wrong), std::invalid_argument);
}

TEST_CASE("the predictions of split nodes are bounded and shrunk like those of leaves") {
  const TrainingData data = mixed_data(200, 0);
  Settings settings;
  settings.mtry = 2;
  settings.nodesize = 20;
  settings.monotone = {1, 0, 0};
  settings.sample_size = 200;
  ForestModel whole(data, settings, {{}}, {}, {5}, 1), model(data, settings, {{}}, {}, {5}, 1);
  for (ForestModel* forest : {&whole, &model}) {
    forest->build(1);
    forest->wait(no_poll);
  }
  whole.change_all_leaves(0, 30, 1);
  TreePictureOptions options;
  options.max_depth = 3;
  const TreePicture before = tree_picture(whole, 0, options);
  // a split node that becomes a leaf predicts what it showed before
  model.set_hooks([](Hooks& hooks) { set_javascript_hook(hooks, {"prune_if", std::string(JAVASCRIPT_MARK) + "\nfunction pruneIf(node) { return node.depth == 3; }"}, ""); });
  model.prune(0);
  model.change_all_leaves(0, 30, 1);
  const TreePicture now = tree_picture(model, 0, options);
  REQUIRE(now.id.size() == 7);
  for (std::size_t k = 0; k < now.id.size(); k++) {
    const std::string shown = before.label[k];
    CHECK((now.label[k] == shown || now.label[k] == shown.substr(shown.rfind('\n') + 1)));
  }
}

TEST_CASE("the text of a custom function has space in the box") {
  const auto model = example_forest(mixed_data(100, 0), 1, 1);
  model->set_hooks([](Hooks& hooks) {
    set_javascript_hook(hooks, {"print_at_leaf", std::string(JAVASCRIPT_MARK) + "\nfunction printAtLeaf(node) { return 'a rather long text of my own\\n' + node.depth; }"}, "");
  });
  TreePictureOptions options;
  options.color = true;
  const TreePicture p = tree_picture(*model, 0, options);
  check_boxes(p, options);
  for (std::size_t k = 0; k < p.id.size(); k++) {
    const Node& node = *model->tree(0).nodes[static_cast<std::size_t>(p.id[k])];
    CHECK(p.text[k].empty() == !node.is_leaf);
    if (node.is_leaf) {
      CHECK(p.text_x[k] >= p.left[k]);
      CHECK(p.text_x[k] + text_width("a rather long text of my own", options) <= p.right[k]);
      CHECK(p.text_y[k] > p.top[k]);
      CHECK(p.text_y[k] + 2 * options.font_size < p.bottom[k]);
    }
  }
}

TEST_CASE("numbers and names are short") {
  CHECK(short_number(1998.5) == "1998.5");
  CHECK(short_number(123456.7) == "123457");
  CHECK(short_number(0.123456) == "0.12346");
  CHECK(short_number(2) == "2");
  CHECK(short_number(-0.0) == "0");
  CHECK(shortened("gr\xc3\xb6\xc3\x9f" "enwahn", 7) == "gr\xc3\xb6\xc3\x9f...");
  CHECK(shortened("short", 7) == "short");
}

TEST_CASE("the small plots have the observations of each side on its side of the cutoff") {
  for (int num_classes : {0, 3}) {
    for (bool weighted : {false, true}) {
      TrainingData data = mixed_data(300, num_classes);
      for (int i = 0; weighted && i < data.n; i++) {
        data.weights.push_back(i % 3);
      }
      const auto model = example_forest(data, 2, 1);
      TreePictureOptions options;
      options.show_data = true;
      options.max_depth = 5;
      const TreePicture p = tree_picture(*model, 1, options);
      check_boxes(p, options);
      CHECK(!p.note.empty());
      CHECK(p.legend.label.empty() == (num_classes == 0));
      const Tree& tree = model->tree(1);
      const auto unique_rows = [](const Node& node) {
        std::vector<int> rows = node.indices();
        std::sort(rows.begin(), rows.end());
        rows.erase(std::unique(rows.begin(), rows.end()), rows.end());
        return rows;
      };
      for (std::size_t k = 0; k < p.id.size(); k++) {
        const Node& node = *tree.nodes[static_cast<std::size_t>(p.id[k])];
        CHECK((p.panel_left[k] >= p.left[k] && p.panel_right[k] <= p.right[k] && p.panel_top[k] >= p.top[k] && p.panel_bottom[k] <= p.bottom[k]));
        double cutoff = MISSING;
        int num_marks = 0;
        for (std::size_t m = 0; m < p.mark_node.size(); m++) {
          if (p.mark_node[m] == static_cast<int>(k)) {
            num_marks++;
            cutoff = p.mark_kind[m] == 1 ? p.mark_from_x[m] : cutoff;
            CHECK(p.mark_from_x[m] >= p.left[k]);
            CHECK(p.mark_to_y[m] <= p.bottom[k]);
          }
        }
        if (num_classes == 0) {
          CHECK(num_marks == (node.is_leaf ? 1 : 4));
          int num_points = 0, num_left = 0;
          for (std::size_t i = 0; i < p.point_x.size(); i++) {
            if (p.point_node[i] == static_cast<int>(k)) {
              num_points++;
              num_left += p.point_x[i] <= cutoff + 1e-9 ? 1 : 0;
              CHECK((p.point_x[i] >= p.left[k] && p.point_x[i] <= p.right[k] && p.point_y[i] >= p.top[k] && p.point_y[i] <= p.bottom[k]));
            }
          }
          CHECK(num_points == std::min<int>(200, static_cast<int>(unique_rows(node).size())));
          CHECK((node.is_leaf || num_left == static_cast<int>(unique_rows(*node.left).size())));
          continue;
        }
        // the areas of the bars on each side, or in a leaf their widths, are the weights of the classes
        std::map<std::pair<int, bool>, double> sizes, expected;
        double all = 0, all_expected = 0;
        for (std::size_t b = 0; b < p.bar_node.size(); b++) {
          if (p.bar_node[b] == static_cast<int>(k)) {
            const double size = node.is_leaf ? p.bar_right[b] - p.bar_left[b] : p.bar_bottom[b] - p.bar_top[b];
            sizes[{p.bar_class[b], !node.is_leaf && p.bar_left[b] >= cutoff - 1e-9}] += size;
            all += size;
            CHECK((node.is_leaf || (p.bar_right[b] <= cutoff + 1e-9) != (p.bar_left[b] >= cutoff - 1e-9)));
            CHECK(p.bar_top[b] > p.top[k]);
          }
        }
        for (const Node* side : node.is_leaf ? std::vector<const Node*>{&node} : std::vector<const Node*>{node.left, node.right}) {
          const VectorXd ys = side->node_ys(), weights = side->weights();
          for (int i = 0; i < ys.size(); i++) {
            expected[{static_cast<int>(ys[i]), side == node.right}] += weights[i];
            all_expected += weights[i];
          }
        }
        for (const auto& one : expected) {
          CHECK(sizes[one.first] / all == Approx(one.second / all_expected).margin(1e-9));
        }
      }
    }
  }
}
