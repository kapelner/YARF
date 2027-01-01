// The forest itself: threads, predictions of some trees, convergence
#include "example.h"
#include "yarf_options.h"

#include "catch_amalgamated.hpp"

#include <chrono>
#include <limits>
#include <cstring>
#include <set>
#include <thread>

namespace {
// without the time of completion, bytes 14 to 21
std::vector<unsigned char> trees_of(const yarf::ForestModel& model) {
  std::vector<unsigned char> bytes = model.serialize();
  std::memset(bytes.data() + 14, 0, sizeof(double));
  return bytes;
}
}  // namespace

TEST_CASE("the same seed gives the same forest on 1 and 4 threads") {
  for (int num_classes : {0, 3}) {
    const yarf::TrainingData data = example_data(200, 4, num_classes);
    const auto one = example_forest(data, 20, 1), four = example_forest(data, 20, 4);
    CHECK(one->progress() == 20);
    CHECK(trees_of(*one) == trees_of(*four));
  }
}

namespace {
std::atomic<int> num_tests{0};
void in_even_tree(yarf::Node& leaf, bool& result, std::string&) {
  num_tests++;
  result = leaf.is_leaf && leaf.tree->tree_num % 2 == 0;
}
}  // namespace

TEST_CASE("predictions of the trees that pass a test, which is done once for each leaf") {
  const yarf::TrainingData data = example_data(300, 3);
  const auto model = example_forest(data, 10, 2);
  CHECK_THROWS(model->predict_if(data.X.data(), data.n, 1, no_poll));  // no test
  model->set_hooks([](yarf::Hooks& hooks) { hooks.predict_if = in_even_tree; });
  std::vector<double> of_trees(static_cast<std::size_t>(data.n) * 10);
  model->predict_all_trees(data.X.data(), data.n, false, of_trees.data(), 1, no_poll);
  std::vector<int> ids(of_trees.size());
  model->predict_node_ids(data.X.data(), data.n, false, ids.data(), 1, no_poll);
  std::set<std::pair<int, int>> leaves;
  for (std::size_t k = 0; k < ids.size(); k++) {
    leaves.emplace(static_cast<int>(k) / data.n, ids[k]);
  }
  for (int num_threads : {1, 4}) {
    num_tests = 0;
    const std::vector<double> y_hats = model->predict_if(data.X.data(), data.n, num_threads, no_poll);
    CHECK(num_tests == static_cast<int>(leaves.size()));
    for (int i = 0; i < data.n; i++) {
      double sum = 0;
      for (int t = 0; t < 10; t += 2) {
        sum += of_trees[static_cast<std::size_t>(t) * data.n + i];
      }
      CHECK(y_hats[i] == Catch::Approx(sum / 5));
    }
  }
}

TEST_CASE("a tree knows the features that it splits on") {
  const auto model = example_forest(example_data(100, 3), 1, 1);
  yarf::Tree& tree = model->tree(0);
  for (int j = 0; j < 3; j++) {
    CHECK(tree.splits_on(j) == (model->attribute_counts(false)[j] > 0));
  }
  CHECK_THROWS(tree.splits_on(-1));
  CHECK_THROWS(tree.splits_on(3));
  tree.root->is_leaf = true;  // pruned
  CHECK_FALSE((tree.splits_on(0) || tree.splits_on(1) || tree.splits_on(2)));
}

TEST_CASE("a tree that still grows can be asked for the features that it splits on") {
  const auto model = example_forest(example_data(100, 3), 1, 1);
  yarf::Tree& tree = model->tree(0);
  const int j = tree.root->split_attribute;
  yarf::Node& daughter = *tree.root->left;
  REQUIRE_FALSE(daughter.is_leaf);
  // as a node is before it is split: no leaf, and without daughters
  tree.root->right->is_leaf = true;
  daughter.left = daughter.right = nullptr;
  daughter.split_attribute = -1;
  for (int k = 0; k < 3; k++) {
    CHECK(tree.splits_on(k) == (k == j));
  }
  tree.root = nullptr;  // as in prepareTree()
  CHECK_FALSE(tree.splits_on(j));
}

TEST_CASE("infinite features are split between their neighbors, and predictions go where the training data went") {
  const double INF = std::numeric_limits<double>::infinity();
  for (const std::vector<double>& values : std::vector<std::vector<double>>{{-INF, INF}, {-INF, 0}, {0, INF}, {-1.7e308, -1.6e308}, {1.6e308, 1.7e308}}) {
    yarf::TrainingData data = example_data(100, 1);
    for (int i = 0; i < 100; i++) {
      data.X(i, 0) = values[i % 2];
      data.y[i] = 10 * (i % 2);
    }
    const auto model = example_forest(data, 5, 1);
    const std::vector<double> y_hat = model->predict(values.data(), 2, 1, no_poll);
    CHECK(y_hat[0] == 0);
    CHECK(y_hat[1] == 10);
  }
}

namespace {
std::unique_ptr<yarf::ForestModel> until_convergence(const yarf::TrainingData& data, int num_trees, double tolerance,
                                                     const std::function<void(yarf::Hooks&)>& set_hooks = [](yarf::Hooks&) {}) {
  auto model = example_forest(data, num_trees, 1, false, tolerance);
  model->set_hooks(set_hooks);
  model->build(1);
  model->wait(no_poll);
  return model;
}

void squared_error(const double* y_hat, int, double y, int, const yarf::TrainingData&, double& result, std::string&) {
  result = (y_hat[0] - y) * (y_hat[0] - y);
}
void average(const double* y_hats, int n, int, const double*, int, int, const int*, const yarf::Node* const*, yarf::Forest&,
             std::vector<double>& result, std::string&) {
  result.assign(1, 0);
  for (int i = 0; i < n; i++) {
    result[0] += y_hats[i] / n;
  }
}
}  // namespace

TEST_CASE("a forest has at least 30 trees before it converges, and all if it does not") {
  yarf::TrainingData data = example_data(100, 3);
  CHECK(until_convergence(data, 100, 1e9)->progress() == 30);
  const auto too_few = until_convergence(data, 100, 1e-9);
  CHECK(too_few->progress() == 100);
  CHECK_FALSE(too_few->converged());
  data.y.setConstant(2);
  const auto constant = until_convergence(data, 100, 1e-9);
  CHECK(constant->progress() == 30);
  CHECK(constant->convergence().gap == 0);
}

namespace {
void slow_first_trees(yarf::Node& node, bool&, std::string&) {
  if (node.parent == nullptr && node.tree->tree_num % 7 == 0) {
    std::this_thread::sleep_for(std::chrono::milliseconds(3));  // so that later trees are completed before it
  }
}
void after_20_trees(const double*, int num, yarf::Forest&, bool& result, std::string&) { result = num == 20; }
}  // namespace

TEST_CASE("a forest that converges is the same with any number of threads") {
  for (int num_classes : {0, 2}) {
    yarf::TrainingData data = example_data(150, 3, num_classes);
    for (int i = 0; i < data.n; i += 4) {
      data.y[i] = num_classes == 0 ? data.y[i] + 1 : 3 - data.y[i];
    }
    for (bool own_rule : {false, true}) {
      const auto build = [&](int num_threads) {
        auto model = example_forest(data, 3000, 1, false, num_classes == 0 ? 0.004 : 0.02);
        model->set_hooks([&](yarf::Hooks& hooks) {
          hooks.make_node_to_leaf = slow_first_trees;
          if (own_rule) {
            hooks.converged = after_20_trees;
          }
        });
        model->build(num_threads);
        model->wait(no_poll);
        return model;
      };
      const auto one = build(1);
      REQUIRE(one->converged());
      const int num_trees = one->progress();
      CHECK((own_rule ? num_trees == 20 : num_trees >= 30));
      for (int repetition = 0; repetition < 3; repetition++) {
        const auto many = build(8);
        CHECK(many->progress() == num_trees);
        CHECK(trees_of(*many) == trees_of(*one));
        CHECK(many->oob_costs_by_iteration() == one->oob_costs_by_iteration());
        CHECK(many->predict(data.X.data(), data.n, 2, no_poll) == one->predict(data.X.data(), data.n, 2, no_poll));
        CHECK((many->convergence().gap == one->convergence().gap || own_rule));
      }
    }
  }
}

TEST_CASE("the cost after each tree does not depend on the number of threads either") {
  const yarf::TrainingData data = example_data(100, 3);
  const auto costs = [&](int num_threads) {
    auto model = example_forest(data, 60, 1, false);
    model->track_oob_costs(true);
    model->set_hooks([](yarf::Hooks& hooks) { hooks.make_node_to_leaf = slow_first_trees; });
    model->build(num_threads);
    model->wait(no_poll);
    return model->oob_costs_by_iteration();
  };
  const std::vector<double> one = costs(1);
  CHECK(one.size() == 60);
  CHECK(costs(8) == one);
}

TEST_CASE("a forest without out-of-bag observations never converges") {
  yarf::Settings settings;
  settings.stop_at_convergence = true;
  settings.tolerance = 1e9;
  std::vector<int> everything(50);
  for (int i = 0; i < 50; i++) {
    everything[i] = i;
  }
  yarf::ForestModel model(example_data(50, 2), settings, std::vector<std::vector<int>>(40, everything), {},
                          std::vector<std::int64_t>(40, 1), 1);
  model.build(1);
  model.wait(no_poll);
  CHECK(model.progress() == 40);
  CHECK_FALSE(model.converged());
  CHECK(std::isnan(model.convergence().gap));
  CHECK(model.convergence().num_trees_needed == 0);  // unknown
}

TEST_CASE("resampled trees give the same gap whether or not the average is a custom function") {
  const yarf::TrainingData data = example_data(150, 3);
  const auto cost = until_convergence(data, 200, 0.004, [](yarf::Hooks& hooks) { hooks.oob_cost = squared_error; });
  const auto both = until_convergence(data, 200, 0.004, [](yarf::Hooks& hooks) {
    hooks.oob_cost = squared_error;
    hooks.aggregation = average;
  });
  CHECK(cost->convergence().gap > 0);
  CHECK(cost->progress() == both->progress());
  CHECK(cost->convergence().gap == Catch::Approx(both->convergence().gap));
}

// The error of forests of 60 trees around that of a much larger one, against what each of them thinks
TEST_CASE("the gap of a classification is the size of the error that comes from having few trees") {
  const int num_trees = 60, num_forests = 40;
  yarf::TrainingData data = example_data(200, 4, 2);
  for (int i = 0; i < data.n; i += 5) {
    data.y[i] = 3 - data.y[i];  // noise
  }
  const auto oob_error = [&](yarf::ForestModel& model) {
    const std::vector<double> y_hats = model.predict_out_of_bag(4, no_poll);
    double errors = 0;
    for (int i = 0; i < data.n; i++) {
      errors += y_hats[i] != data.y[i];
    }
    return errors / data.n;
  };
  const double limit = oob_error(*example_forest(data, 4000, 4));
  double sum_sq = 0, sum_gaps = 0;
  for (int k = 0; k < num_forests; k++) {
    const auto model = example_forest(data, num_trees, 4, true, 1e-9, 1000 * (k + 1));
    sum_sq += std::pow(oob_error(*model) - limit, 2);
    sum_gaps += model->convergence().gap;
  }
  const double actual = std::sqrt(sum_sq / num_forests), estimated = sum_gaps / num_forests;
  CAPTURE(actual, estimated);
  CHECK(estimated > actual / 2);
  CHECK(estimated < actual * 2);
}

TEST_CASE("rows with weight 0 do not count for the gap, and equal weights change nothing") {
  for (int num_classes : {0, 2}) {
    yarf::TrainingData data = example_data(120, 3, num_classes);
    const double plain = until_convergence(data, 60, 1e-9)->convergence().gap;
    data.weights.assign(data.n, 2);
    CHECK(until_convergence(data, 60, 1e-9)->convergence().gap == Catch::Approx(plain));
    data.weights.assign(data.n, 1);
    data.weights[5] = 0;
    const double without = until_convergence(data, 60, 1e-9)->convergence().gap;
    data.y[5] = num_classes == 0 ? 1e6 : 3 - data.y[5];
    CHECK(until_convergence(data, 60, 1e-9)->convergence().gap == Catch::Approx(without));
  }
}

namespace {
// samples: whether they are given; otherwise the forest draws them when it needs them
std::unique_ptr<yarf::ForestModel> with_samples(const yarf::TrainingData& data, int num_trees, bool given, int num_threads,
                                                const std::function<void(yarf::Hooks&)>& set_hooks = [](yarf::Hooks&) {}, double tolerance = 0) {
  const std::vector<std::int64_t> seeds = yarf::tree_seeds(3, num_trees);
  yarf::Settings settings;
  settings.nodesize = 5;
  settings.sample_size = given ? 0 : 80;
  settings.stop_at_convergence = tolerance > 0;
  settings.tolerance = tolerance;
  std::unique_ptr<yarf::ForestModel> model(new yarf::ForestModel(
      data, settings, given ? yarf::bootstrap(data.n, 80, seeds) : std::vector<std::vector<int>>(), {}, seeds, 1));
  model->set_hooks(set_hooks);
  model->build(num_threads);
  model->wait(no_poll);
  return model;
}

std::atomic<int> num_drawn{0};
void count_samples(const double*, int num, yarf::Forest& forest, bool& result, std::string&) {
  num_drawn = 0;
  for (const auto& tree : forest.trees) {
    num_drawn += tree->bootstrap_indices.empty() ? 0 : 1;
  }
  result = num == 7;
}
void add_row_0(yarf::Tree& tree, yarf::Forest&, std::string&) { tree.bootstrap_indices.push_back(0); }

yarf::ForestModel* tracked = nullptr;
void track_some(yarf::Tree& tree, yarf::Forest&, std::string&) {
  if (tree.tree_num == 5 || tree.tree_num == 10) {
    tracked->track_oob_costs(tree.tree_num == 10);
  }
}
}  // namespace

TEST_CASE("samples that are drawn when they are needed give the same forest as given ones") {
  const yarf::TrainingData data = example_data(100, 3);
  const auto given = with_samples(data, 40, true, 1);
  CHECK(given->num_trees() == 40);
  for (int num_threads : {1, 4}) {
    const auto drawn = with_samples(data, 40, false, num_threads);
    CHECK(drawn->num_trees() == 40);
    CHECK(trees_of(*drawn) == trees_of(*given));
    CHECK(drawn->predict_out_of_bag(1, no_poll) == given->predict_out_of_bag(1, no_poll));
    // refits: the same samples, also if only the seeds of the trees change
    yarf::Refit change;
    CHECK(trees_of(*drawn->refit(change, num_threads, no_poll)) == trees_of(*given));
    change.tree_seeds = yarf::tree_seeds(99, 40);
    CHECK(trees_of(*drawn->refit(change, num_threads, no_poll)) == trees_of(*given->refit(change, num_threads, no_poll)));
    // saved and read into a model that has not drawn anything yet
    yarf::Settings settings;
    settings.nodesize = 5;
    settings.sample_size = 80;
    yarf::ForestModel back(data, settings, {}, {}, yarf::tree_seeds(3, 40), 1);
    const std::vector<unsigned char> bytes = drawn->serialize();
    back.deserialize(bytes.data(), bytes.size());
    CHECK(back.predict_out_of_bag(1, no_poll) == given->predict_out_of_bag(1, no_poll));
    CHECK(back.tree(7).bootstrap_indices == given->tree(7).bootstrap_indices);
  }
  // a hook that changes the samples gets them
  const auto change_them = [](yarf::Hooks& hooks) { hooks.prepare_tree = add_row_0; };
  const auto changed = with_samples(data, 10, false, 2, change_them);
  CHECK(trees_of(*changed) == trees_of(*with_samples(data, 10, true, 2, change_them)));
  CHECK(trees_of(*changed->refit(yarf::Refit(), 2, no_poll)) == trees_of(*changed));
}

TEST_CASE("no samples are drawn for trees that are not built") {
  const auto model = with_samples(example_data(100, 3), 5000, false, 1, [](yarf::Hooks& hooks) { hooks.converged = count_samples; }, 1);
  CHECK(model->progress() == 7);
  CHECK(num_drawn == 7);
}

TEST_CASE("trees that are completed while nobody tracks the cost are taken in later") {
  const yarf::TrainingData data = example_data(100, 3);
  const auto costs = [&](void (*hook)(yarf::Tree&, yarf::Forest&, std::string&)) {
    const auto model = example_forest(data, 20, 1, false);
    tracked = model.get();
    model->track_oob_costs(true);
    model->set_hooks([&](yarf::Hooks& hooks) { hooks.prepare_tree = hook; });
    model->build(1);
    model->wait(no_poll);
    return model->oob_costs_by_iteration();
  };
  const std::vector<double> all = costs(nullptr), some = costs(track_some);
  CHECK(all.size() == 20);
  REQUIRE(some.size() == 15);  // 0 to 4, then 5 to 10 at once, then the rest
  CHECK(some[4] == all[4]);
  CHECK(some[5] == Catch::Approx(all[10]));
  CHECK(some.back() == Catch::Approx(all.back()));
}

TEST_CASE("the costs of a custom aggregation begin when somebody asks for them, and are the same then") {
  const yarf::TrainingData data = example_data(100, 3);
  const auto build = [&](void (*prepare)(yarf::Tree&, yarf::Forest&, std::string&), bool track) {
    auto model = example_forest(data, 40, 1, false, 1e-9);
    tracked = model.get();
    model->track_oob_costs(track);
    model->set_hooks([&](yarf::Hooks& hooks) {
      hooks.prepare_tree = prepare;
      hooks.aggregation = average;
    });
    model->build(1);
    model->wait(no_poll);
    return model;
  };
  const auto untracked = build(nullptr, false), all = build(nullptr, true);
  const auto some = build([](yarf::Tree& tree, yarf::Forest&, std::string&) { tracked->track_oob_costs(tree.tree_num >= 25); }, false);
  CHECK(untracked->oob_costs_by_iteration().empty());
  CHECK(untracked->num_trees_of_last_cost() == 0);
  const std::vector<double> costs = all->oob_costs_by_iteration(), last = some->oob_costs_by_iteration();
  REQUIRE(costs.size() == 40);
  CHECK(all->num_trees_of_last_cost() == 40);
  REQUIRE(last.size() == 15);  // trees 26 to 40
  CHECK(some->num_trees_of_last_cost() == 40);
  CHECK(last == std::vector<double>(costs.end() - 15, costs.end()));
  CHECK(untracked->convergence().gap == all->convergence().gap);
  CHECK(untracked->convergence().num_trees_needed == all->convergence().num_trees_needed);
}

// --- Finished trees are compact, unless there is a custom function ---

namespace {

void does_nothing(yarf::Node&, std::string&) {}
void prints(yarf::Node& node, std::string& text, std::string&) { text = std::to_string(node.nodeSize()); }

int num_compact(const yarf::ForestModel& model) {
  int num = 0;
  for (int t = 0; t < model.num_trees(); t++) {
    num += model.has_nodes(t) ? 0 : 1;
  }
  return num;
}

yarf::TrainingData data_with_missing(int num_classes) {
  yarf::TrainingData data = example_data(200, 3, num_classes);
  for (int i = 0; i < data.n; i += 4) {
    data.X(i, i % 3) = yarf::MISSING;
  }
  return data;
}

// everything that a custom function can read of a node
void check_same(const yarf::Node& a, const yarf::Node& b) {
  const auto same = [](double x, double y) { return x == y || (yarf::is_missing(x) && yarf::is_missing(y)); };
  const auto id_of = [](const yarf::Node* node) { return node == nullptr ? -1 : node->id; };
  CHECK(a.id == b.id);
  CHECK(id_of(a.parent) == id_of(b.parent));
  CHECK(id_of(a.left) == id_of(b.left));
  CHECK(id_of(a.right) == id_of(b.right));
  CHECK(a.depth == b.depth);
  CHECK(a.is_leaf == b.is_leaf);
  CHECK(a.split_attribute == b.split_attribute);
  CHECK(same(a.split_value, b.split_value));
  CHECK(a.split_on_missing == b.split_on_missing);
  CHECK(a.send_missing_data_right == b.send_missing_data_right);
  CHECK(same(a.y_pred, b.y_pred));
  CHECK(same(a.node_cost, b.node_cost));
  CHECK(a.nodeSize() == b.nodeSize());
  CHECK(a.indices() == b.indices());
  CHECK(a.y_preds == b.y_preds);
  CHECK(a.other_info == b.other_info);
}

}  // namespace

TEST_CASE("without custom functions trees are compact, and look the same to all who ask") {
  for (int num_classes : {0, 3}) {
    const yarf::TrainingData data = data_with_missing(num_classes);
    const auto compact = example_forest(data, 12, 3);
    auto full = example_forest(data, 12, 3, false);
    full->set_hooks([](yarf::Hooks& hooks) { hooks.after_node_birth = &does_nothing; });
    full->build(3);
    full->wait(no_poll);
    CHECK(num_compact(*compact) == 12);
    CHECK(num_compact(*full) == 0);
    std::vector<unsigned char> compact_bytes = compact->serialize(), full_bytes = full->serialize();
    for (std::vector<unsigned char>* bytes : {&compact_bytes, &full_bytes}) {
      bytes->erase(bytes->begin() + 14, bytes->begin() + 22);  // when the forest was completed
    }
    CHECK((compact_bytes == full_bytes));
    CHECK(compact->attribute_counts(true) == full->attribute_counts(true));
    CHECK(compact->attribute_counts(false) == full->attribute_counts(false));
    CHECK(compact->interaction_counts() == full->interaction_counts());
    for (int t = 0; t < 12; t++) {
      const auto a = compact->shape_of(t), b = full->shape_of(t);
      CHECK(a.num_nodes == b.num_nodes);
      CHECK(a.num_leaves == b.num_leaves);
      CHECK(a.max_depth == b.max_depth);
    }
    CHECK(num_compact(*compact) == 12);  // none of this needed the nodes for good
    for (int t = 0; t < 12; t++) {
      const yarf::Tree &a = compact->tree(t), &b = full->tree(t);
      REQUIRE(a.nodes.size() == b.nodes.size());
      for (std::size_t i = 0; i < a.nodes.size(); i++) {
        check_same(*a.nodes[i], *b.nodes[i]);
        CHECK(a.nodes[i]->tree == &a);
      }
    }
  }
}

TEST_CASE("a custom function that is set after the fit finds all nodes, which then stay") {
  const auto model = example_forest(data_with_missing(0), 8, 2);
  const std::vector<unsigned char> before = model->serialize();
  REQUIRE(num_compact(*model) == 8);
  model->set_hooks([](yarf::Hooks& hooks) { hooks.print_at_leaf = &prints; });
  CHECK(num_compact(*model) == 0);
  model->set_hooks([](yarf::Hooks& hooks) { hooks.print_at_leaf = nullptr; });
  CHECK(num_compact(*model) == 0);  // somebody may still have a pointer to a node
  CHECK((model->serialize() == before));
}

TEST_CASE("refits and loaded forests follow the same rule") {
  const yarf::TrainingData data = data_with_missing(0);
  for (bool custom : {false, true}) {
    auto model = example_forest(data, 6, 2, false);
    if (custom) {
      model->set_hooks([](yarf::Hooks& hooks) { hooks.after_node_birth = &does_nothing; });
    }
    model->build(2);
    model->wait(no_poll);
    CHECK(num_compact(*model->refit({}, 2, no_poll)) == (custom ? 0 : 6));
    auto loaded = example_forest(data, 6, 2, false);
    if (custom) {
      loaded->set_hooks([](yarf::Hooks& hooks) { hooks.after_node_birth = &does_nothing; });
    }
    const std::vector<unsigned char> bytes = model->serialize();
    loaded->deserialize(bytes.data(), bytes.size());
    CHECK(num_compact(*loaded) == (custom ? 0 : 6));
    CHECK((loaded->serialize() == bytes));
    CHECK(loaded->predict(data.X.data(), data.n, 2, no_poll) == model->predict(data.X.data(), data.n, 2, no_poll));
  }
}

TEST_CASE("a custom function that is set while the trees are built finds the nodes of all of them") {
  const yarf::TrainingData data = data_with_missing(0);
  for (int repeat = 0; repeat < 20; repeat++) {
    auto model = example_forest(data, 60, 4, false);
    model->build(4);
    std::thread reader([&] { model->progress(); });
    model->set_hooks([](yarf::Hooks& hooks) { hooks.print_at_leaf = &prints; });
    reader.join();
    model->wait(no_poll);
    CHECK(num_compact(*model) == 0);
  }
}

// --- While a tree grows, its row numbers are in two arrays and not in the nodes, unless somebody else looks at the nodes ---

namespace {

typedef std::function<void(yarf::Settings&)> SetUp;

// data and settings with which the row numbers are in arrays, for regressions and classifications
struct GrowthExample {
  const char* name;
  int num_classes;
  SetUp set;
  bool weighted = false;
  bool ordered = false;  // are the levels of feature 0 split in groups?
};

const std::vector<GrowthExample> IN_ARRAYS = {
    {"a regression", 0, [](yarf::Settings&) {}},
    {"a classification", 3, [](yarf::Settings&) {}},
    {"few leaves", 0, [](yarf::Settings& s) { s.max_leaves = 12; }},
    {"few leaves of a classification with weights", 3, [](yarf::Settings& s) { s.max_leaves = 12; }, true},
    {"weights and sides by quantile", 0, [](yarf::Settings& s) { s.missing_by_quantile = true; }, true},
    {"factors in groups", 0, [](yarf::Settings&) {}, false, true},
    {"factors in groups of a classification with weights", 3, [](yarf::Settings&) {}, true, true},
    {"limits", 0, [](yarf::Settings& s) { s.max_depth = 5; s.min_leaf_size = 4; }},
    {"a tree without splits", 0, [](yarf::Settings& s) { s.max_depth = 1; }},
    {"drawing of features", 0, [](yarf::Settings& s) { s.mtry = 1; s.feature_weights = {1, 0.5, 2}; s.always_try = {1}; s.redraw_constant = true; }},
    {"groups of features", 0, [](yarf::Settings& s) { s.interaction_groups = {{0, 1}, {1, 2}}; }},
    {"entropy", 3, [](yarf::Settings& s) { s.split_rule = yarf::SplitRule::ENTROPY; }},
};

const std::vector<GrowthExample> IN_NODES = {
    {"extremely randomized trees", 0, [](yarf::Settings& s) { s.split_rule = yarf::SplitRule::EXTRATREES; }},
    {"ranks", 0, [](yarf::Settings& s) { s.split_rule = yarf::SplitRule::RANK; }},
    {"absolute errors", 0, [](yarf::Settings& s) { s.split_rule = yarf::SplitRule::ABSOLUTE; }},
    {"Poisson deviances", 0, [](yarf::Settings& s) { s.split_rule = yarf::SplitRule::POISSON; }},
    {"entropy with weights", 3, [](yarf::Settings& s) { s.split_rule = yarf::SplitRule::ENTROPY; }, true},
    {"monotone features", 0, [](yarf::Settings& s) { s.monotone = {1, 0, 0}; }},
    {"penalties", 0, [](yarf::Settings& s) { s.feature_penalties = {0.1, 0.5, 0.5}; }},
    {"trimming", 0, [](yarf::Settings& s) { s.trim_alpha = 0.1; }},
    {"shrinking", 0, [](yarf::Settings& s) { s.shrink_lambda = 1; }},
};

yarf::TrainingData data_of(const GrowthExample& example) {
  yarf::TrainingData data = data_with_missing(example.num_classes);
  for (int i = 0; i < data.n; i++) {
    if (example.weighted) {
      data.weights.push_back(i % 5);
    }
    if (example.ordered && !yarf::is_missing(data.X(i, 0))) {
      data.X(i, 0) = 1 + i % 6;
    }
  }
  if (example.ordered) {
    data.levels = {{"a", "b", "c", "d", "e", "f"}, {}, {}};
  }
  return data;
}

yarf::Settings settings_of(const GrowthExample& example) {
  yarf::Settings settings;
  settings.mtry = 2;
  settings.nodesize = 2;
  example.set(settings);
  return settings;
}

// Are the row numbers of a tree that was just built in the memory of the thread? If so, they must not be in the nodes, too.
bool grows_in_arrays(const GrowthExample& example, bool with_others = false, bool with_hook = false) {
  const yarf::TrainingData data = data_of(example);
  const yarf::Settings settings = settings_of(example);
  yarf::FeatureRanks ranks;
  ranks.compute(data);
  yarf::Hooks hooks;
  if (with_hook) {
    hooks.after_node_birth = &does_nothing;
  }
  yarf::Tree tree;
  tree.data = &data;
  tree.is_a_regression = data.is_a_regression;
  tree.bootstrap_indices = yarf::bootstrap_sample(data.n, data.n, 7);
  if (with_others) {
    tree.other_indices = {1, 2, 3};
  }
  const std::atomic<bool> stop{false};
  yarf::BuildMemory memory;
  REQUIRE(yarf::build_tree(tree, ranks, settings, hooks, stop, memory));
  const bool in_arrays = !memory.rows.empty();
  for (const auto& node : tree.nodes) {
    CHECK(node->own_indices.empty() == (in_arrays || !node->is_leaf));
  }
  if (in_arrays) {
    std::vector<int> rows = memory.rows, sample = tree.bootstrap_indices;
    std::sort(rows.begin(), rows.end());
    std::sort(sample.begin(), sample.end());
    CHECK(rows == sample);
  }
  return in_arrays;
}

}  // namespace

TEST_CASE("the row numbers of a growing tree are in arrays unless somebody needs them in the nodes") {
  for (const GrowthExample& example : IN_ARRAYS) {
    INFO(example.name);
    CHECK(grows_in_arrays(example));
    CHECK_FALSE(grows_in_arrays(example, true, false));
    CHECK_FALSE(grows_in_arrays(example, false, true));
  }
  for (const GrowthExample& example : IN_NODES) {
    INFO(example.name);
    CHECK_FALSE(grows_in_arrays(example));
  }
}

TEST_CASE("a tree is the same wherever its row numbers are while it grows, and whether or not its nodes are kept") {
  const int num_trees = 8;
  for (const GrowthExample& example : IN_ARRAYS) {
    INFO(example.name);
    const yarf::TrainingData data = data_of(example);
    const std::vector<std::int64_t> seeds = yarf::tree_seeds(4, num_trees);
    const auto forest = [&](bool hook, bool keep) {
      std::unique_ptr<yarf::ForestModel> model(new yarf::ForestModel(data, settings_of(example), yarf::bootstrap(data.n, data.n, seeds), {}, seeds, 1));
      if (keep) {
        model->set_hooks([](yarf::Hooks& hooks) { hooks.after_node_birth = &does_nothing; });
      }
      if (!hook) {  // nodes are kept if there ever was a custom function, but these trees grow without one
        model->set_hooks([](yarf::Hooks& hooks) { hooks.after_node_birth = nullptr; });
      }
      model->build(2);
      model->wait(no_poll);
      REQUIRE(model->error().empty());
      return model;
    };
    const auto in_nodes = forest(true, true), dropped = forest(false, false), kept = forest(false, true);
    CHECK(num_compact(*dropped) == num_trees);
    CHECK(num_compact(*kept) == 0);
    for (yarf::ForestModel* other : {dropped.get(), kept.get()}) {
      CHECK((trees_of(*other) == trees_of(*in_nodes)));
      CHECK(other->predict(data.X.data(), data.n, 2, no_poll) == in_nodes->predict(data.X.data(), data.n, 2, no_poll));
      for (int t = 0; t < num_trees; t++) {
        const yarf::Tree &a = other->tree(t), &b = in_nodes->tree(t);
        REQUIRE(a.nodes.size() == b.nodes.size());
        for (std::size_t i = 0; i < a.nodes.size(); i++) {
          check_same(*a.nodes[i], *b.nodes[i]);
          CHECK(a.nodes[i]->own_indices == b.nodes[i]->own_indices);
          CHECK(a.nodes[i]->size == b.nodes[i]->size);
        }
      }
    }
  }
}

TEST_CASE("the gap of large data is that of a sample of the observations") {
  yarf::TrainingData data = example_data(3000, 3, 2);
  for (int i = 0; i < data.n; i += 4) {
    data.y[i] = 3 - data.y[i];  // noise
  }
  const yarf::ReplicateLimits usual = yarf::replicate_limits;
  const double all = example_forest(data, 60, 1, true, 1e-9)->convergence().gap;
  yarf::replicate_limits.max_cells = 1;
  yarf::replicate_limits.min_rows = 1000;
  const double sampled = example_forest(data, 60, 1, true, 1e-9)->convergence().gap;
  const double again = example_forest(data, 60, 1, true, 1e-9)->convergence().gap;
  yarf::replicate_limits.min_rows = 3000;
  const double not_fewer = example_forest(data, 60, 1, true, 1e-9)->convergence().gap;
  yarf::replicate_limits = usual;
  CAPTURE(all, sampled);
  CHECK(sampled != all);
  CHECK(sampled > all / 2);
  CHECK(sampled < all * 2);
  CHECK(again == sampled);
  CHECK(not_fewer == all);
  // a data set of this size is not large
  CHECK(static_cast<std::size_t>(100000) * 51 * 3 < usual.max_cells);
}

TEST_CASE("a tree is the same whether or not it is made of the nodes of finished trees") {
  for (int num_classes : {0, 3}) {
    yarf::TrainingData data = example_data(200, 4, num_classes);
    for (int i = 0; i < data.n; i += 7) {
      data.X(i, 1) = yarf::MISSING;
    }
    // trees of very different sizes, one after the other on one thread
    const int num_trees = 8;
    const std::vector<std::int64_t> seeds = yarf::tree_seeds(4, num_trees);
    std::vector<std::vector<int>> samples = yarf::bootstrap(data.n, data.n, seeds);
    for (int t = 0; t < num_trees; t += 2) {
      samples[t].resize(3 + 5 * t);
    }
    const auto forest = [&](int first, int last) {
      yarf::Settings settings;
      std::unique_ptr<yarf::ForestModel> model(new yarf::ForestModel(data, settings, std::vector<std::vector<int>>(samples.begin() + first, samples.begin() + last), {},
                                                                     std::vector<std::int64_t>(seeds.begin() + first, seeds.begin() + last), 1));
      model->build(1);
      model->wait(no_poll);
      return model;
    };
    const auto all = forest(0, num_trees);
    std::vector<double> together(static_cast<std::size_t>(data.n) * num_trees), alone(data.n);
    all->predict_all_trees(data.X.data(), data.n, false, together.data(), 1, no_poll);
    for (int t = 0; t < num_trees; t++) {
      const auto one = forest(t, t + 1);
      one->predict_all_trees(data.X.data(), data.n, false, alone.data(), 1, no_poll);
      CHECK(std::equal(alone.begin(), alone.end(), together.begin() + static_cast<std::ptrdiff_t>(t) * data.n));
      const yarf::Tree &a = all->tree(t), &b = one->tree(0);
      REQUIRE(a.nodes.size() == b.nodes.size());
      for (std::size_t i = 0; i < a.nodes.size(); i++) {
        CHECK(a.nodes[i]->indices() == b.nodes[i]->indices());
        CHECK(a.nodes[i]->node_cost == b.nodes[i]->node_cost);
        CHECK(a.nodes[i]->split_attribute == b.nodes[i]->split_attribute);
        CHECK(a.nodes[i]->split_on_missing == b.nodes[i]->split_on_missing);
      }
    }
  }
}

TEST_CASE("features are ranked in the same way on any number of threads") {
  yarf::TrainingData data = example_data(600, 101);  // enough numbers for several threads
  for (int i = 0; i < data.n; i++) {
    data.X(i, 3) = std::floor(5 * data.X(i, 3));
    data.X(i, 4) = i % 3 == 0 ? yarf::MISSING : data.X(i, 4);
    data.X(i, 5) = yarf::MISSING;
  }
  yarf::FeatureRanks one, many;
  one.compute(data);
  many.compute(data, 7);
  for (int j = 0; j < data.p; j++) {
    CHECK(std::equal(one.ranks(j), one.ranks(j) + data.n, many.ranks(j)));
    CHECK(one.num_values(j) == many.num_values(j));
    CHECK(one.has_missing(j) == many.has_missing(j));
  }
  // and rightly
  CHECK(one.num_values(3) == 5);
  CHECK(one.num_values(5) == 0);
  for (int i = 0; i < data.n; i++) {
    CHECK(one.ranks(3)[i] == static_cast<std::uint32_t>(data.X(i, 3)));
  }
}

// --- Without custom functions, a thread that has completed a tree does not wait for its turn: another one counts it ---

TEST_CASE("trees are counted once each and in order, whoever counts them") {
  for (int num_classes : {0, 2, 4}) {
    yarf::TrainingData data = example_data(num_classes == 4 ? 400 : 60, 3, num_classes);
    for (int i = 0; i < data.n; i += 3) {
      data.y[i] = num_classes == 0 ? data.y[i] + 1 : 1 + (static_cast<int>(data.y[i]) + i) % num_classes;  // noise
    }
    for (bool weighted : {false, true}) {
      for (int i = 0; weighted && i < data.n; i++) {
        data.weights.push_back(i % 5);
      }
      for (double tolerance : {1e-9, num_classes == 0 ? 0.003 : 0.03}) {
        const auto one = example_forest(data, 700, 1, true, tolerance);
        CHECK(one->converged() == (tolerance > 1e-9));
        CHECK(one->oob_costs_by_iteration().size() == static_cast<std::size_t>(one->progress()));
        for (int num_threads : {2, 8, 8, 8}) {
          const auto many = example_forest(data, 700, num_threads, true, tolerance);
          CHECK(many->progress() == one->progress());
          CHECK(many->oob_costs_by_iteration() == one->oob_costs_by_iteration());
          CHECK(many->convergence().gap == one->convergence().gap);
          CHECK(many->convergence().num_trees_needed == one->convergence().num_trees_needed);
          CHECK(trees_of(*many) == trees_of(*one));
        }
      }
    }
  }
}

TEST_CASE("the cost after some trees does not depend on how many costs were noted before") {
  const yarf::TrainingData data = example_data(80, 3, 2);
  const auto tracked = example_forest(data, 60, 1, false);
  tracked->track_oob_costs(true);
  tracked->build(1);
  tracked->wait(no_poll);
  int num_compared = 0;
  for (int first = 2; first < 58; first++) {  // few trees have many ties between the classes, which are broken at random
    const auto late = example_forest(data, 60, 1, false);
    late->build(1, first);
    late->wait(no_poll);
    late->track_oob_costs(true);
    late->build(1, first + 2);
    late->wait(no_poll);
    const int num = late->num_trees_of_last_cost();
    if (num > 0) {
      CHECK(late->oob_costs_by_iteration().back() == tracked->oob_costs_by_iteration()[static_cast<std::size_t>(num) - 1]);
      num_compared++;
    }
  }
  CHECK(num_compared > 40);
}

TEST_CASE("the cost can be tracked and not tracked in turns while many threads build") {
  const yarf::TrainingData data = example_data(80, 3, 2);
  const int num_trees = 1500;
  const auto reference = example_forest(data, num_trees, 1, false);
  reference->track_oob_costs(true);
  reference->build(1);
  reference->wait(no_poll);
  const std::vector<double> costs = reference->oob_costs_by_iteration();
  REQUIRE(costs.size() == static_cast<std::size_t>(num_trees));
  int num_to_the_end = 0;
  for (int repetition = 0; repetition < 30; repetition++) {
    const auto model = example_forest(data, num_trees, 1, false);
    model->build(6);
    for (int k = 0; k < 41 && model->is_building(); k++) {
      model->track_oob_costs(k % 2 == 0);  // on at last
      std::this_thread::sleep_for(std::chrono::microseconds(50 * (repetition % 5)));
    }
    model->wait(no_poll);
    CHECK(model->progress() == num_trees);
    const int num = model->num_trees_of_last_cost();
    if (num > 0) {
      CHECK(model->oob_costs_by_iteration().size() <= static_cast<std::size_t>(num));
      CHECK(model->oob_costs_by_iteration().back() == costs[num - 1]);  // so all trees before are in it, once each
    }
    num_to_the_end += num == num_trees ? 1 : 0;
  }
  CHECK(num_to_the_end > 0);
}

namespace {
std::atomic<int> num_at_once{0};
std::atomic<bool> at_the_same_time{false};
void alone(const double*, int num, yarf::Forest&, bool& result, std::string&) {
  at_the_same_time = at_the_same_time || num_at_once.fetch_add(1) != 0;
  std::this_thread::yield();
  num_at_once--;
  result = num == 150;
}
void alone_too(yarf::Tree&, yarf::Forest&, std::string&) {
  at_the_same_time = at_the_same_time || num_at_once.fetch_add(1) != 0;
  std::this_thread::yield();
  num_at_once--;
}
void fails_at_40(const double*, int num, yarf::Forest&, bool&, std::string& error) { error = num == 40 ? "as expected" : ""; }
}  // namespace

TEST_CASE("custom functions about convergence and rounds are still called one at a time") {
  const yarf::TrainingData data = example_data(60, 2);
  for (int repetition = 0; repetition < 10; repetition++) {
    const auto model = example_forest(data, 400, 1, false, 1e-9);
    model->set_hooks([](yarf::Hooks& hooks) {
      hooks.converged = alone;
      hooks.prepare_tree = alone_too;
    });
    model->build(8);
    model->wait(no_poll);
    CHECK(model->progress() == 150);
  }
  CHECK_FALSE(at_the_same_time);
}

TEST_CASE("building ends well when it is stopped, fails or gets custom functions while trees wait to be counted") {
  yarf::TrainingData data = example_data(60, 2, 2);
  for (int i = 0; i < data.n; i += 3) {
    data.y[i] = 3 - data.y[i];  // noise, or it converges
  }
  const auto reference = example_forest(data, 2000, 1, true, 1e-9);
  REQUIRE(reference->progress() == 2000);
  for (int repetition = 0; repetition < 24; repetition++) {
    const auto model = example_forest(data, 2000, 1, false, 1e-9);
    if (repetition % 4 == 0) {
      model->set_hooks([](yarf::Hooks& hooks) { hooks.converged = fails_at_40; });
    }
    model->build(8);
    std::this_thread::sleep_for(std::chrono::microseconds(200 * (repetition / 4)));
    if (repetition % 4 == 0) {
      CHECK_THROWS(model->wait(no_poll));
      CHECK(model->oob_costs_by_iteration().size() >= 40);  // another thread may count until the first one has stopped all
      continue;
    }
    if (repetition % 4 == 1) {
      model->stop_building();
    } else if (repetition % 4 == 2) {
      model->set_hooks([](yarf::Hooks& hooks) { hooks.print_at_leaf = prints; });  // from now on threads wait
    }  // 3: let it be, or drop it while it builds
    if (repetition == 23) {
      continue;
    }
    model->wait(no_poll);
    const std::vector<double> all = reference->oob_costs_by_iteration(), costs = model->oob_costs_by_iteration();
    REQUIRE(costs.size() <= static_cast<std::size_t>(model->progress()));
    CHECK(std::equal(costs.begin(), costs.end(), all.begin()));
    if (repetition % 4 != 1) {
      CHECK(costs.size() == 2000);
      CHECK(model->convergence().gap == reference->convergence().gap);
    }
  }
}

TEST_CASE("a forest that is built in stages and then converges is the same as one that is built at once, on any number of threads") {
  for (int num_classes : {0, 3}) {
    const yarf::TrainingData data = example_data(150, 4, num_classes);
    const double tolerance = num_classes == 0 ? 0.002 : 0.01;
    // the rule for convergence from the start, or only after the first stage
    const auto forest = [&](int num_threads, bool in_stages, bool late) {
      auto model = example_forest(data, 1500, num_threads, false, late ? 0 : tolerance);
      if (in_stages) {
        for (int until : {7, 20}) {
          model->build(num_threads, until);
          model->wait(no_poll);
          CHECK(model->progress() == until);
        }
      }
      if (late) {
        model->stop_at_convergence(true, tolerance);
      }
      model->build(num_threads);
      model->wait(no_poll);
      return model;
    };
    const auto at_once = forest(1, false, false);
    REQUIRE(at_once->converged());
    REQUIRE(at_once->progress() > 20);
    for (int num_threads : {1, 4}) {
      for (bool late : {false, true}) {
        const auto staged = forest(num_threads, true, late);
        CHECK(staged->converged());
        CHECK(staged->progress() == at_once->progress());
        CHECK(staged->convergence().gap == at_once->convergence().gap);
        CHECK(staged->predict_out_of_bag(1, no_poll) == at_once->predict_out_of_bag(1, no_poll));
        if (!late) {
          CHECK(staged->oob_costs_by_iteration() == at_once->oob_costs_by_iteration());
        }
      }
    }
  }
}

TEST_CASE("a forest that is halted has the out-of-bag cost of each of its trees") {
  const auto data = example_data(60, 2);
  for (int repetition = 0; repetition < 300; repetition++) {
    const auto model = example_forest(data, 20000, 1, false);
    model->track_oob_costs(true);
    model->build(1);
    while (model->progress() < 1 + repetition % 20) {
    }
    model->stop_building();
    model->wait(no_poll);
    REQUIRE(model->progress() < 20000);
    REQUIRE(model->num_trees_of_last_cost() == model->progress());
  }
}
