// Custom functions in JavaScript do what the same functions in C++ do
#include "catch_amalgamated.hpp"

#include <thread>

#include "example.h"
#include "yarf_javascript.h"
#include "yarf_oob.h"
#include "yarf_toolchain.h"

using namespace yarf;
using Catch::Matchers::ContainsSubstring;

namespace {

Hooks js(const std::string& hook, const std::string& code, const std::string& shared = "") {
  Hooks hooks;
  set_javascript_hook(hooks, {hook, std::string(JAVASCRIPT_MARK) + "\n" + code}, shared);
  return hooks;
}

typedef std::function<void(Hooks&)> Change;
std::function<void(Hooks&)> add(const std::string& hook, const std::string& code) {
  const Hooks from = js(hook, code);
  return [=](Hooks& to) { copy_hook(to, from, hook); };
}

TrainingData data_with_missings(int num_classes = 0) {
  TrainingData data = example_data(120, 3, num_classes);
  for (int i = 0; i < 40; i++) {
    data.X(i, 1) = MISSING;
  }
  data.Xother = data.X.leftCols(1) * 2;
  return data;
}

std::unique_ptr<ForestModel> build(const std::vector<Change>& changes, int threads = 1, int num_classes = 0, int num_trees = 4) {
  auto model = example_forest(data_with_missings(num_classes), num_trees, threads, false);
  for (const Change& change : changes) {
    model->set_hooks(change);
  }
  model->build(threads);
  model->wait(no_poll);
  return model;
}

std::vector<double> predictions(ForestModel& model) { return model.predict(model.data().X.data(), model.n(), 2, no_poll); }

// all that is saved but the time that it took to build
std::vector<unsigned char> trees_of(const ForestModel& model) {
  std::vector<unsigned char> bytes = model.serialize();
  const std::size_t before = 8 + sizeof(std::int32_t) + 2;  // the magic, the number of trees, stopped and converged
  bytes.erase(bytes.begin() + before, bytes.begin() + before + sizeof(double));
  return bytes;
}

// NaN equals NaN here
void check_same(const std::vector<double>& a, const std::vector<double>& b) {
  REQUIRE(a.size() == b.size());
  for (std::size_t i = 0; i < a.size(); i++) {
    REQUIRE(((a[i] == b[i]) || (is_missing(a[i]) && is_missing(b[i]))));
  }
}

// the forests of a hook in C++ and in JavaScript, with one thread and with several
void compare(const Change& cpp, const Change& javascript, const std::vector<Change>& others = {}, bool differs = true) {
  std::vector<Change> with_cpp = others, with_js = others;
  with_cpp.push_back(cpp);
  with_js.push_back(javascript);
  const auto expected = build(with_cpp);
  const std::vector<double> y_hat = predictions(*expected);
  for (int threads : {1, 3}) {
    const auto model = build(with_js, threads);
    const bool same_trees = trees_of(*model) == trees_of(*expected);
    CHECK(same_trees);
    check_same(predictions(*model), y_hat);
  }
  if (differs) {
    const bool same_as_usual = predictions(*build(others)) == y_hat;
    CHECK_FALSE(same_as_usual);
  }
}

// in the order of the loop of JavaScript: Eigen's sum() has another one, whose rounding decides between splits that are tied
double absolute_deviations(const VectorXd& y) {
  double sum = 0;
  for (const double value : y) {
    sum += std::abs(value - y[0]);
  }
  return sum;
}

}  // namespace

TEST_CASE("JavaScript: the functions of a node") {
  compare([](Hooks& h) { h.mtry = +[](Node& node, std::vector<int>& r, std::string&) { r = {node.rng().rand_int(2) + 1}; }; },
          add("mtry", "function tryVars(node) { return [node.rng().rand_int(2) + 1]; }"));
  compare([](Hooks& h) {
            h.split_vals = +[](Node& node, int j, std::vector<double>& r, std::string&) {
              const VectorXd x = node.uniqueXvals(j);
              r.assign(1, x.size() == 0 ? 0 : x[x.size() / 2] + node.rng().rand() / 100);
            };
          },
          add("split_vals", "function tryVals(node, j) { const x = node.uniqueXvals(j);"
                            "return [x.length == 0 ? 0 : x[Math.floor(x.length / 2)] + Math.random() / 100]; }"));
  compare([](Hooks& h) { h.make_node_to_leaf = +[](Node& node, bool& r, std::string&) { r = node.depth >= 3 || node.nodeSize() < 9; }; },
          add("make_node_to_leaf", "const makeNodeIntoLeaf = (node) => node.depth >= 3 || node.nodeSize() < 9;"));
  compare([](Hooks& h) { h.cost_single_node = +[](Node& node, double& r, std::string&) { r = absolute_deviations(node.node_ys()); }; },
          add("cost_single_node", "function nodeCost(node) { const y = node.node_ys(); return y.reduce((a, b) => a + Math.abs(b - y[0]), 0); }"));
  compare([](Hooks& h) {
            h.cost_both_children = +[](Node& l, Node& r, double& cost, std::string&) { cost = std::max(l.cost(), r.cost()) + 0.1 * l.depth; };
          },
          add("cost_both_children", "function totalChildrenCost(l, r) { return Math.max(l.cost(), r.cost()) + 0.1 * l.depth; }"));
  compare([](Hooks& h) { h.node_assign = +[](Node& node, std::vector<double>& r, std::string&) { r = {median(node.node_ys()), node.y_quantile(20)}; }; },
          add("node_assign", "function assignYhatToNode(node) { return [median(node.node_ys()), node.y_quantile(20)]; }"));
  compare([](Hooks& h) {
            h.missing_direction = +[](Node& node, int j, double value, int& r, std::string&) { r = j == 1 && value > 0.5 && node.depth > 1 ? 1 : -1; };
          },
          add("missing_direction", "function missingDirection(node, j, value) { return j == 1 && value > 0.5 && node.depth > 1 ? 1 : -1; }"), {}, false);
}

TEST_CASE("JavaScript: splits") {
  const Change cpp_candidates = [](Hooks& h) {
    h.split_candidates = +[](Node&, std::vector<CustomSplit>& r, std::string&) {
      r = {CustomSplit{{0, 2}, {0.8}}, CustomSplit{{0, 2}, {1.2}}, CustomSplit{{0}, {0.3}}};
    };
    h.split_direction = +[](const double* rows, int p, int n, const CustomSplit& s, char* right, std::string&) {
      for (int i = 0; i < n; i++) {
        double sum = 0;
        for (int j : s.features) sum += rows[i * p + j];
        right[i] = sum > s.values[0];
      }
    };
  };
  const Change a = add("split_candidates",
                       "function trySplits(node) { return [{features: [0, 2], values: [0.8]}, {features: [0, 2], values: [1.2]}, {features: [0], values: [0.3]}]; }");
  const Change b = add("split_direction", "function goesRight(x, split) { let s = 0; for (const j of split.features) s += x[j]; return s > split.values[0]; }");
  compare(cpp_candidates, [=](Hooks& h) { a(h); b(h); });
  compare([](Hooks& h) {
            h.choose_split = +[](Node& node, const Candidates& c, int& r, std::string&) {
              r = -1;
              double best = node.cost();
              for (int k = 0; k < c.size(); k++) {
                if (c[k].cost < best && c[k].num_left >= 10 && static_cast<int>(c.right_indices(k).size()) >= 10 && !c[k].on_missing) {
                  best = c[k].cost;
                  r = k;
                }
              }
            };
          },
          add("choose_split", "function chooseSplit(node, c) { let r = -1, best = node.cost(); for (let k = 0; k < c.size(); k++) { const s = c.get(k);"
                              "if (s.cost < best && s.num_left >= 10 && c.right_indices(k).length >= 10 && !s.on_missing) { best = s.cost; r = k; } } return r; }"));
  const Change few = [](Hooks& h) { h.make_node_to_leaf = +[](Node& n, bool& r, std::string&) { r = n.tree->num_leaves >= 5 || n.nodeSize() < 6; }; };
  compare([](Hooks& h) { h.split_priority = +[](Node& node, const Candidate& s, double& r, std::string&) { r = s.cost - node.cost() + node.depth; }; },
          add("split_priority", "function splitPriority(node, s) { return s.cost - node.cost() + node.depth; }"), {few}, false);
}

TEST_CASE("JavaScript: predictions") {
  const Change keep = add("after_node_birth", "function nodeAfterNodeBirth(node) { node.set_other_info('m', [node.y_mean(), node.nodeSize()]); }");
  const Change cpp_keep = [](Hooks& h) {
    h.after_node_birth = +[](Node& node, std::string&) { node.other_info["m"] = {node.y_mean(), static_cast<double>(node.nodeSize())}; };
  };
  const Change cpp_leaf = [](Hooks& h) {
    h.leaf_predict = +[](const Node& leaf, const double* x, int, std::vector<double>& r, std::string&) {
      r = {leaf.other_info.at("m")[0] + x[0], leaf.other_info.at("m")[1]};
    };
  };
  const Change leaf = add("leaf_predict", "function predictAtLeaf(leaf, x) { const m = leaf.get_other_info('m'); return [m[0] + x[0], m[1]]; }");
  compare([=](Hooks& h) { cpp_keep(h); cpp_leaf(h); }, [=](Hooks& h) { keep(h); leaf(h); });

  compare([](Hooks& h) {
            h.aggregation = +[](const double* y, int num, int, const double*, int, int, const int*, const Node* const*, Forest&, std::vector<double>& r,
                                std::string&) { r.assign(1, *std::max_element(y, y + num)); };
          },
          add("aggregation", "function aggregateYhatsIntoOneYhat(y_hats, yarf) { return Math.max(...y_hats); }"));
  // with a query: the mean of y with the weights of the forest is the usual prediction
  const auto usual = build({});
  const auto weighted = build({add("aggregation", "function aggregateYhatsIntoOneYhat(y_hats, query, yarf) { const w = query.weights(); let s = 0;"
                                                  "if (query.trees.length != y_hats.length || query.leaves[0].nodeSize() < 1 || yarf.trees.length != yarf.num_trees) throw 'x';"
                                                  "for (let i = 0; i < query.n; i++) if (w[i] > 0) s += w[i] * yarf.data.y_at(i); return s; }")});
  const std::vector<double> a = predictions(*usual), b = predictions(*weighted);
  for (std::size_t i = 0; i < a.size(); i++) {
    REQUIRE(a[i] == Catch::Approx(b[i]));
  }
}

TEST_CASE("JavaScript: costs, rounds and convergence") {
  const auto cost = [](const Change& change) {
    const auto model = build({change});
    return oob_summary(*model, 0, nullptr, true, 1, no_poll).costs;
  };
  const std::vector<double> expected = cost([](Hooks& h) {
    h.oob_cost = +[](const double* y_hat, int, double y, int, const TrainingData&, double& r, std::string&) { r = std::abs(y_hat[0] - y); };
  });
  check_same(cost(add("oob_cost", "function oobCost(y_hat, y) { return Math.abs(y_hat - y); }")), expected);
  check_same(cost(add("oob_cost", "function oobCost(y_hat, row, data) { return Math.abs(y_hat[0] - data.y_at(row)); }")), expected);

  // boosting: rounds of one tree
  compare([](Hooks& h) {
            h.prepare_tree = +[](Tree& tree, Forest& forest, std::string&) {
              VectorXd r = forest.data.y;
              for (int t = 0; t < tree.tree_num; t++) r -= 0.5 * forest.fitted(t);
              tree.y.assign(r.data(), r.data() + r.size());
              tree.weights.assign(static_cast<std::size_t>(r.size()), 1);
            };
          },
          add("prepare_tree", "function prepareTree(tree, yarf) { const r = yarf.data.y; for (let t = 0; t < tree.tree_num; t++) {"
                              "const f = yarf.fitted(t); for (let i = 0; i < r.length; i++) r[i] -= 0.5 * f[i]; }"
                              "tree.y = r; tree.weights = Array(r.length).fill(1); }"));
  auto model = example_forest(example_data(100, 3), 50, 1, false, 0.001);
  model->set_hooks(add("converged", "function hasConverged(costs, yarf) { return costs.length >= 3 && yarf.num_trees == 50; }"));
  model->build(1);
  model->wait(no_poll);
  CHECK(model->converged());
  CHECK(model->progress() < 50);
}

TEST_CASE("JavaScript: functions of finished trees") {
  const auto model = build({add("print_at_leaf", "function printAtLeaf(node) { return 'n = ' + node.nodeSize() + ' ' + node.stringLocation(); }"),
                            add("print_at_split_node", "function printAtSplitNode(node) { return node.data().feature_names[node.split_attribute]; }"),
                            add("predict_if", "function predictIf(leaf) { return leaf.tree.tree_num == 1; }"),
                            add("prox_single_node", "function proxNodeCost(node) { return -node.depth; }")});
  const Node& root = *model->tree(0).root;
  CHECK(model->print_at(root) == model->data().feature_names[root.split_attribute]);
  CHECK(model->print_at(*root.left).size() > 0);
  std::vector<double> of_one(static_cast<std::size_t>(model->n()) * 4);
  model->predict_all_trees(model->data().X.data(), model->n(), false, of_one.data(), 1, no_poll);
  check_same(model->predict_if(model->data().X.data(), model->n(), 3, no_poll),
             std::vector<double>(of_one.begin() + model->n(), of_one.begin() + 2 * model->n()));
  std::vector<std::string> paths;
  std::vector<std::vector<double>> costs;
  model->proximity(model->data().X.data(), 5, paths, costs, 1, no_poll);
  CHECK(costs[0][0] == -1);
  bool leaf = false;
  std::string error;
  js("prune_if", "function pruneIf(node) { return node.depth > 1; }").prune_if(*root.left, leaf, error);
  CHECK(error.empty());
  CHECK(leaf);
}

TEST_CASE("JavaScript: errors") {
  CHECK_THROWS_WITH(js("node_assign", "function other(node) { return 1; }"), ContainsSubstring("assignYhatToNode"));
  CHECK_THROWS_WITH(js("node_assign", "\nfunction assignYhatToNode(node) { return 1 1; }"), ContainsSubstring("node_assign_script:2"));
  CHECK_THROWS_WITH(js("node_assign", "const assignYhatToNode = 3;"), ContainsSubstring("not a function"));
  const auto fails = [](const std::string& body, const std::string& message) {
    CHECK_THROWS_WITH(build({add("node_assign", "function assignYhatToNode(node) { " + body + " }")}, 3), ContainsSubstring(message));
  };
  fails("return node.no_such();", "not a function");
  fails("\nthrow new Error('mine');", "node_assign_script:2");
  fails("node.y_mean();", "undefined");
  fails("return 'text';", "an array is needed");
  fails("return [];", "returned no number");
  fails("return node.node_Xs_by_feature(99)[0];", "there is no feature 99");
  fails("return node.data().X_at(-1, 0);", "there is no row");
  fails("return node.node_Xs_by_feature(0.5)[0];", "an integer is needed");
  fails("const f = () => f() + 1; return f();", "call stack");
  fails("return node.node_ys.call({});", "Node object expected");
  // an object of an earlier call may point to what is gone
  fails("if (globalThis.kept) return globalThis.kept.y_mean(); globalThis.kept = node; return 1;", "only during the call");
  // finished trees are read by several threads
  const auto model = build({add("leaf_predict", "function predictAtLeaf(leaf, x) { leaf.y_pred = 1; return 1; }")});
  CHECK_THROWS_WITH(predictions(*model), ContainsSubstring("only while the tree is built"));
  // no way out of the interpreter
  for (const char* name : {"std", "os", "require", "process", "fetch", "load"}) {
    CHECK_THROWS(js("node_assign", std::string(name) + "; function assignYhatToNode(node) { return 1; }"));
  }
}

namespace {
// f() with `kilobytes` more of the stack in use
#if defined(__GNUC__)
__attribute__((noinline))
#endif
void deeper(int kilobytes, const std::function<void()>& f) {
  volatile char used[1024];
  used[0] = used[1023] = 1;
  if (kilobytes > 0) {
    deeper(kilobytes - 1, f);
  } else {
    f();
  }
  used[1] = used[0];
}
}  // namespace

TEST_CASE("JavaScript: a script has the same room on the stack wherever it is called") {
  const auto model = build({add("node_assign", "function assignYhatToNode(node) { return node.y_mean(); }")});
  Node& root = *model->tree(0).root;
  const Hooks known = js("prune_if", "function pruneIf(node) { return true; }");  // the interpreter of this thread is made here
  deeper(600, [&] {
    bool prune = false;
    std::string error;
    known.prune_if(root, prune, error);
    CHECK(error == "");
    CHECK(prune);
    CHECK_NOTHROW(js("prune_if", "function pruneIf(node) { return node.depth > 7; }"));  // loaded down here
    // and there is still an end to it
    js("prune_if", "function pruneIf(node) { const f = () => f() + 1; return f() > 0; }").prune_if(root, prune, error);
    CHECK_THAT(error, ContainsSubstring("call stack"));
  });
}

TEST_CASE("JavaScript: an error of QuickJS itself is an error of the hook, and the next script works") {
  javascript_can_fail_inside = true;
  const std::string message = "found an error in itself";
  // through functions of C++ and of QuickJS that are being run, on the threads of a forest
  const Change fails = add("node_assign", "function assignYhatToNode(node) { return node.depth > 1 ? [1, 2].map(() => fail_inside()) : 1; }");
  for (int threads : {1, 4}) {
    CHECK_THROWS_WITH(build({fails}, threads), ContainsSubstring(message));
  }
  // on this thread, when called and when loaded
  Node node;
  Tree tree;
  node.tree = &tree;
  node.depth = 2;
  for (int i = 0; i < 3; i++) {
    std::vector<double> result;
    std::string error;
    js("node_assign", "function assignYhatToNode(node) { return node.depth > 1 ? [1, 2].map(() => fail_inside()) : 1; }").node_assign(node, result, error);
    CHECK_THAT(error, ContainsSubstring(message));
    CHECK_THROWS_WITH(js("node_assign", "fail_inside(); function assignYhatToNode(node) { return 1; }"), ContainsSubstring(message));
    error.clear();
    js("node_assign", "function assignYhatToNode(node) { return node.depth; }").node_assign(node, result, error);
    CHECK(error.empty());
    CHECK(result == std::vector<double>(1, 2));
  }
  javascript_can_fail_inside = false;
}

TEST_CASE("JavaScript: threads close their interpreters when they end") {
  const std::string code = "function assignYhatToNode(node) { return node.y_mean() + 1; }";
  const Change assign = add("node_assign", code);
  const Change leaf = add("leaf_predict", "function predictAtLeaf(leaf, x) { return leaf.y_pred + x[0]; }");
  const int before = num_open_javascript();  // that of this thread
  CHECK(before == 1);
  for (int i = 0; i < 20; i++) {
    const auto model = build({assign, leaf}, 4, 0, 8);
    predictions(*model);
  }
  CHECK(num_open_javascript() == before);
  // a thread of the program, which runs scripts, closes and runs again
  std::thread([&] {
    for (int i = 0; i < 2; i++) {
      js("node_assign", code);
      CHECK(num_open_javascript() == before + 1);
      close_javascript();
      close_javascript();
      CHECK(num_open_javascript() == before);
    }
  }).join();
  // a broken one is not counted
  javascript_can_fail_inside = true;
  CHECK_THROWS(js("node_assign", "fail_inside();"));
  javascript_can_fail_inside = false;
  CHECK(num_open_javascript() == before - 1);
  js("node_assign", code + " ");
  CHECK_NOTHROW(build({assign}));
}

TEST_CASE("JavaScript and C++ together, and shared code") {
  const std::string mark = std::string(JAVASCRIPT_MARK) + "\n";
  const std::vector<CustomScript> scripts = {{"node_assign", mark + "function assignYhatToNode(node) { return shared(); }"},
                                             {"make_node_to_leaf", mark + "function makeNodeIntoLeaf(node) { return shared() == 7; }"}};
  Toolchain none;
  none.command = [](const std::string&, const std::string&) -> std::string { throw std::logic_error("nothing is compiled"); };
  const Hooks hooks = compile_custom_functions(scripts, mark + "function shared() { return 7; }", none, CompileOptions());
  const auto model = build({[&](Hooks& h) { h = hooks; }});
  check_same(predictions(*model), std::vector<double>(120, 7));
}
