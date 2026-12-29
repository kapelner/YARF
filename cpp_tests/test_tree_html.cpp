// The HTML file of a tree
#include "example.h"

#include "yarf_javascript.h"
#include "yarf_tree_html.h"

#include "catch_amalgamated.hpp"

using namespace yarf;

namespace {

int count_of(const std::string& text, const std::string& part) {
  int count = 0;
  for (std::size_t at = text.find(part); at != std::string::npos; at = text.find(part, at + part.size())) {
    count++;
  }
  return count;
}

const std::string EVIL = "</script><script>alert('x')</script><img src=x onerror=\"a&b\">";

}  // namespace

TEST_CASE("text is escaped") {
  CHECK(escape_html("a<b>&\"'") == "a&lt;b&gt;&amp;&quot;&#39;");
  CHECK(escape_html(std::string("a\0b\x1b", 4)) == "a\xEF\xBF\xBD" "b\xEF\xBF\xBD");
  CHECK(escape_html("gr\xc3\xb6\xc3\x9f" "e") == "gr\xc3\xb6\xc3\x9f" "e");
}

TEST_CASE("no name of a column, level, class, title or custom text gets out of the text") {
  TrainingData data = example_data(200, 3, 3);
  for (int i = 0; i < data.n; i++) {
    data.X(i, 1) = 1 + i % 3;
  }
  // short, so that they are not cut in the boxes
  data.feature_names = {"<b>\"&'", EVIL, "x2"};
  data.levels = {{}, {EVIL, "</svg>", "<!--"}, {}};
  const auto model = example_forest(data, 2, 1);
  model->set_hooks([](Hooks& hooks) {
    set_javascript_hook(hooks, {"print_at_leaf", std::string(JAVASCRIPT_MARK) + "\nfunction printAtLeaf(node) { return '<i>\"&</i>'; }"}, "");
  });
  TreePictureOptions options;
  options.color = options.show_data = true;
  options.branch_width = 5;
  options.observation = {0.5, 1, 0.5};
  options.class_names = {"</dl>", EVIL, "<svg onload=alert(1)>"};
  HtmlStyle style;
  style.title = EVIL;
  const std::string html = tree_html(*model, 1, options, style);
  CHECK(count_of(html, "<script") == 1);
  CHECK(count_of(html, "</script") == 1);
  CHECK(count_of(html, "<img") == 0);
  CHECK(count_of(html, "<!--") == 0);
  CHECK(count_of(html, "<svg") == 1);
  CHECK(count_of(html, "</svg") == 1);
  CHECK(count_of(html, "<i>") == 0);
  CHECK(count_of(html, "<b>") == 0);
  CHECK(count_of(html, "&lt;img src=x onerror=&quot;a&amp;b&quot;&gt;") > 2);
  CHECK(count_of(html, "&lt;i&gt;&quot;&amp;&lt;/i&gt;") > 0);
  // nothing from elsewhere
  CHECK(count_of(html, "http") == 2);  // http-equiv, and the name space of SVG, which is only a name
  CHECK(count_of(html, "default-src 'none'") == 1);
  // tags are balanced
  for (const std::string tag : {"g", "text", "dl", "dd", "dt", "ol", "li", "div", "title", "ul"}) {
    CHECK(count_of(html, "<" + tag + ">") + count_of(html, "<" + tag + " ") == count_of(html, "</" + tag + ">"));
  }
  style.font_family = "a;}</style>";
  CHECK_THROWS_AS(tree_html(*model, 1, options, style), std::invalid_argument);
}

TEST_CASE("the page has every node, with its way from the root") {
  const auto model = example_forest(example_data(200, 2), 1, 1);
  TreePictureOptions options;
  HtmlStyle style;
  style.title = "Tree 1";
  const std::string html = tree_html(*model, 0, options, style);
  const ForestModel::TreeShape shape = model->shape_of(0);
  CHECK(count_of(html, "role=\"treeitem\"") == shape.num_nodes);
  CHECK(count_of(html, "<dl hidden") == shape.num_nodes);
  CHECK(count_of(html, "class=\"link") == shape.num_nodes - 1);
  CHECK(count_of(html, ", a leaf") == shape.num_leaves);
  CHECK(count_of(html, "<dt>Prediction</dt>") == shape.num_leaves);
  CHECK(count_of(html, "<dt>Prediction if it were a leaf</dt>") == shape.num_nodes - shape.num_leaves);
  int steps = 0;
  for (const auto& node : model->tree(0).nodes) {
    steps += node->depth - 1;
  }
  CHECK(count_of(html, "<li>") == steps);
  options.max_depth = 2;
  const std::string top = tree_html(*model, 0, options, style);
  CHECK(count_of(top, "role=\"treeitem\"") == 3);
  CHECK(count_of(top, "not in this file") == 2);
}

TEST_CASE("the colors of the page") {
  CHECK(hex_color(0, 0, 1) == "#257de0");
  CHECK(hex_color(0, 0, MISSING).empty());
  CHECK(hex_color(1, 3, 1) != hex_color(2, 3, 1));
  CHECK(hex_color(3, 3, 0.5) != hex_color(3, 3, 1));
}
