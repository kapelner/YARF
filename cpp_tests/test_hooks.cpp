// The hooks that choose and shape splits, as plain function pointers
#include "example.h"

#include "catch_amalgamated.hpp"

#include <set>

using Catch::Matchers::ContainsSubstring;
using namespace yarf;

namespace {

std::unique_ptr<ForestModel> hooked_forest(const TrainingData& data, int num_trees, int num_threads, const std::function<void(Hooks&)>& set) {
  auto model = example_forest(data, num_trees, num_threads, false);
  model->set_hooks(set);
  model->build(num_threads);
  model->wait(no_poll);
  return model;
}

TrainingData with_missing(TrainingData data) {
  for (int i = 0; i < data.n; i += 5) {
    data.X(i, i % data.p) = MISSING;
  }
  return data;
}

// all nodes of all trees as numbers
std::vector<double> nodes_of(ForestModel& model) {
  std::vector<double> all;
  for (int t = 0; t < model.num_trees(); t++) {
    for (const std::unique_ptr<Node>& node : model.tree(t).nodes) {
      for (double value : {static_cast<double>(node->id), static_cast<double>(node->split_attribute), node->split_value, node->y_pred}) {
        all.push_back(is_missing(value) ? -99 : value);
      }
    }
  }
  return all;
}

void lowest(Node& node, const Candidates& candidates, int& result, std::string&) {
  double cost = node.cost();
  for (int k = 0; k < candidates.size(); k++) {
    if (candidates[k].cost < cost) {
      cost = candidates[k].cost;
      result = k;
    }
  }
}
void last(Node&, const Candidates& candidates, int& result, std::string&) { result = candidates.size() - 1; }
void too_far(Node&, const Candidates& candidates, int& result, std::string&) { result = candidates.size(); }
void sse(Node& node, double& result, std::string&) {
  const VectorXd ys = node.node_ys();
  result = (ys.array() - ys.mean()).square().sum();
}

void mean_and_size(Node& node, std::vector<double>& result, std::string&) { result = {node.y_mean(), static_cast<double>(node.nodeSize())}; }
void one_or_two(Node& node, std::vector<double>& result, std::string&) { result.assign(node.nodeSize() % 2 + 1, 0); }
void first_x(const Node& leaf, const double* x, int, std::vector<double>& result, std::string&) { result = {x[0], leaf.y_pred, 7}; }
void by_weights(const double*, int num_used, int num_outputs, const double* x, int p, int row, const int*, const Node* const* leaves, Forest& forest,
                std::vector<double>& result, std::string& error) {
  guard(error, [&] {
    Query query;
    query.x = Eigen::Map<const VectorXd>(x, p);
    query.leaves.assign(leaves, leaves + num_used);
    query.n = forest.data.n;
    result = {query.weights().dot(forest.data.y), static_cast<double>(row), static_cast<double>(num_outputs)};
  });
}

void halves(Node& node, std::vector<CustomSplit>& result, std::string&) {
  for (int j = 0; j < node.data().p; j++) {
    result.push_back(CustomSplit{{j, 0}, {node.node_Xs_by_feature(j).mean()}});
  }
}
void beyond(Node&, std::vector<CustomSplit>& result, std::string&) { result = {CustomSplit{{9}, {}}}; }
void above_value(const double* rows, int p, int num_rows, const CustomSplit& split, char* right, std::string&) {
  for (int i = 0; i < num_rows; i++) {
    right[i] = rows[i * p + split.features[0]] > split.values[0];
  }
}

void residuals(Tree& tree, Forest& forest, std::string& error) {
  guard(error, [&] {
    const int first = tree.tree_num / 5 * 5;
    VectorXd r = forest.data.y;
    for (int t = 0; t < forest.num_trees; t++) {
      if (forest.trees[t]->completed != (t < first)) {
        throw std::runtime_error("wrong trees are completed");
      }
      if (t < first) {
        r -= 0.1 * forest.fitted(t);
      }
    }
    tree.y.assign(r.data(), r.data() + r.size());
    tree.weights.assign(r.size(), 1);
    tree.bootstrap_indices.push_back(0);
  });
}
void fails_later(Tree& tree, Forest&, std::string& error) { error = tree.tree_num == 11 ? "as expected" : ""; }
void nothing(Tree&, Forest&, std::string&) {}

void always_right(Node&, int, double, int& result, std::string&) { result = 1; }
void undecided(Node&, int, double, int& result, std::string&) { result = 0; }

void shallow_first(Node& node, const Candidate&, double& result, std::string&) { result = -node.depth; }
void below_2(Node& node, bool& result, std::string&) { result = node.depth >= 2 && node.nodeSize() % 3 == 0; }
void after_3(const double*, int num, Forest&, bool& result, std::string&) { result = num >= 3; }

// what ForestModel::interaction_counts() must give, in the simplest way: every split with every split above it
std::vector<int> pairs_by_hand(ForestModel& model) {
  const int p = model.p();
  std::vector<int> counts(static_cast<std::size_t>(p) * p, 0);
  for (int t = 0; t < model.num_trees(); t++) {
    std::set<std::pair<int, int>> pairs;
    std::vector<const Node*> todo(1, model.tree(t).root);
    while (!todo.empty()) {
      const Node* node = todo.back();
      todo.pop_back();
      if (node->is_leaf) {
        continue;
      }
      todo.push_back(node->left);
      todo.push_back(node->right);
      for (const Node* above = node->parent; above != nullptr; above = above->parent) {
        for (int a : features_of(*above)) {
          for (int b : features_of(*node)) {
            pairs.insert({std::min(a, b), std::max(a, b)});
          }
        }
      }
    }
    for (const std::pair<int, int>& pair : pairs) {
      counts[static_cast<std::size_t>(pair.second) * p + pair.first]++;
    }
  }
  return counts;
}

}  // namespace

TEST_CASE("choosing the lowest cost is what is done without the hook") {
  for (const TrainingData& data : {example_data(150, 3), with_missing(example_data(150, 3))}) {
    const auto usual = hooked_forest(data, 5, 1, [](Hooks& h) { h.cost_single_node = &sse; });
    for (int threads : {1, 4}) {
      const auto chosen = hooked_forest(data, 5, threads, [](Hooks& h) {
        h.cost_single_node = &sse;
        h.choose_split = &lowest;
      });
      CHECK(nodes_of(*chosen) == nodes_of(*usual));
    }
  }
}

TEST_CASE("any candidate can be chosen, and no other") {
  const TrainingData data = with_missing(example_data(60, 2, 3));
  const auto model = hooked_forest(data, 3, 1, [](Hooks& h) { h.choose_split = &last; });
  CHECK(model->tree(0).nodes.size() > 20);
  CHECK_THROWS_WITH(hooked_forest(data, 3, 4, [](Hooks& h) { h.choose_split = &too_far; }), ContainsSubstring("choose_split_script"));
}

TEST_CASE("refits use the hooks") {
  const auto model = hooked_forest(example_data(100, 3), 5, 1, [](Hooks& h) { h.choose_split = &last; });
  CHECK(nodes_of(*model->refit(Refit(), 2, no_poll)) == nodes_of(*model));
}

TEST_CASE("the hook for missing values decides, or leaves it to YARF") {
  for (int num_classes : {0, 3}) {
    for (const TrainingData& data : {example_data(150, 3, num_classes), with_missing(example_data(150, 3, num_classes))}) {
      const auto right = hooked_forest(data, 5, 1, [](Hooks& h) { h.missing_direction = &always_right; });
      for (int t = 0; t < 5; t++) {
        for (const std::unique_ptr<Node>& node : right->tree(t).nodes) {
          CHECK((node->is_leaf || node->send_missing_data_right));
        }
      }
      const auto usual = hooked_forest(data, 5, 1, [](Hooks&) {});
      CHECK(nodes_of(*hooked_forest(data, 5, 4, [](Hooks& h) { h.missing_direction = &undecided; })) == nodes_of(*usual));
    }
  }
}

TEST_CASE("best-first growth stops at the limit and follows the priority") {
  for (int num_classes : {0, 3}) {
    const TrainingData data = example_data(200, 3, num_classes);
    Settings settings;
    settings.max_leaves = 4;
    settings.mtry = 3;
    std::vector<int> rows;
    for (int i = 0; i < data.n; i++) {
      rows.push_back(i);
    }
    for (bool by_depth : {false, true}) {
      ForestModel model(data, settings, {rows, rows}, {}, {1, 2}, 1);
      model.set_hooks([&](Hooks& h) { h.split_priority = by_depth && num_classes == 0 ? &shallow_first : nullptr; });
      model.build(2);
      model.wait(no_poll);
      for (int t = 0; t < 2; t++) {
        int num_leaves = 0;
        for (const std::unique_ptr<Node>& node : model.tree(t).nodes) {
          num_leaves += node->is_leaf ? 1 : 0;
          CHECK((num_classes > 0 || !by_depth || node->is_leaf == (node->depth == 3)));
        }
        CHECK(num_leaves == (num_classes == 0 ? 4 : 3));  // three classes that x_0 separates need no more
        CHECK(model.tree(t).num_leaves == num_leaves);
      }
      const std::vector<unsigned char> bytes = model.serialize();
      ForestModel back(data, settings, {rows, rows}, {}, {1, 2}, 1);
      back.deserialize(bytes.data(), bytes.size());
      CHECK(back.tree(1).num_leaves == model.tree(1).num_leaves);
    }
  }
}

TEST_CASE("a hook ends the building of trees") {
  const TrainingData data = example_data(100, 3);
  Settings settings;
  settings.stop_at_convergence = true;
  ForestModel model(data, settings, std::vector<std::vector<int>>(50, {1, 2, 3, 4, 5, 60, 70, 80}), {}, std::vector<std::int64_t>(50, 1), 1);
  model.set_hooks([](Hooks& h) { h.converged = &after_3; });
  model.build(1);
  model.wait(no_poll);
  CHECK(model.converged());
  CHECK(model.progress() == 3);
}

TEST_CASE("whole weights are repeated rows") {
  for (int num_classes : {0, 3}) {
    TrainingData data = example_data(80, 1, num_classes);
    std::vector<int> once, repeated;
    for (int i = 0; i < data.n; i++) {
      once.push_back(i);
      repeated.insert(repeated.end(), i % 3, i);  // some never
    }
    Settings settings;
    ForestModel usual(data, settings, {repeated}, {}, {7}, 1);
    for (int i = 0; i < data.n; i++) {
      data.weights.push_back(i % 3);
    }
    ForestModel weighted(data, settings, {once}, {}, {7}, 1);
    for (ForestModel* model : {&usual, &weighted}) {
      model->build(1);
      model->wait(no_poll);
    }
    REQUIRE(usual.tree(0).nodes.size() == weighted.tree(0).nodes.size());
    const std::vector<double> a = usual.predict(data.X.data(), data.n, 1, no_poll), b = weighted.predict(data.X.data(), data.n, 1, no_poll);
    for (int i = 0; i < data.n; i++) {
      CHECK(a[i] == Catch::Approx(b[i]));
    }
    CHECK(weighted.tree(0).root->weights().sum() == 79);
    CHECK(usual.tree(0).root->weights() == VectorXd::Ones(79));
  }
}

TEST_CASE("wrong weights are refused") {
  TrainingData data = example_data(10, 1);
  for (const std::vector<double>& weights : {std::vector<double>(9, 1.0), std::vector<double>(10, 0.0), std::vector<double>(10, MISSING), std::vector<double>(10, -1.0)}) {
    data.weights = weights;
    CHECK_THROWS_WITH(ForestModel(data, Settings(), {{1, 2, 3}}, {}, {1}, 1), ContainsSubstring("weights"));
  }
  data.weights = {0, 0, 0, 0, 0, 0, 0, 0, 0, 1};
  ForestModel model(data, Settings(), {{1, 2, 3}}, {}, {1}, 1);
  model.build(1);
  CHECK_THROWS_WITH(model.wait(no_poll), ContainsSubstring("positive weight"));
}

TEST_CASE("other observations go where the rules send them, and change nothing") {
  const TrainingData data = with_missing(example_data(120, 3));
  std::vector<int> sample, others;
  for (int i = 0; i < data.n; i++) {
    (i % 2 == 0 ? sample : others).push_back(i);
  }
  const auto fit = [&](bool with_others) {
    std::unique_ptr<ForestModel> model(new ForestModel(data, Settings(), {sample, sample}, with_others ? std::vector<std::vector<int>>{others, {1}} : std::vector<std::vector<int>>(), {1, 2}, 1));
    model->build(2);
    model->wait(no_poll);
    return model;
  };
  const auto with = fit(true), without = fit(false);
  CHECK(nodes_of(*with) == nodes_of(*without));
  const std::vector<unsigned char> bytes = with->serialize();
  ForestModel back(data, Settings(), {sample, sample}, {others, {1}}, {1, 2}, 1);
  back.deserialize(bytes.data(), bytes.size());
  for (ForestModel* model : {with.get(), &back}) {
    std::vector<int> ids(2 * data.n);
    model->predict_node_ids(data.X.data(), data.n, false, ids.data(), 1, no_poll);
    CHECK(model->tree(0).root->otherSize() == 60);
    CHECK(model->tree(1).root->otherSize() == 1);
    for (const std::unique_ptr<Node>& node : model->tree(0).nodes) {
      if (node->is_leaf) {
        for (int row : node->other_node_indices()) {
          CHECK(ids[row] == node->id);
        }
      }
    }
  }
}

TEST_CASE("leaves with several numbers, predictions from x and aggregations with weights") {
  const TrainingData data = example_data(300, 3);  // more than one block of rows
  const double* X = data.X.data();
  const auto usual = hooked_forest(data, 10, 1, [](Hooks&) {});
  const std::vector<double> means = usual->predict(X, 300, 1, no_poll);
  int K = 0;
  const auto two = hooked_forest(data, 10, 3, [](Hooks& h) { h.node_assign = &mean_and_size; });
  const std::vector<double> y_hats = two->predict(X, 300, 2, no_poll, &K);
  REQUIRE(K == 2);
  CHECK(two->num_outputs() == 2);
  std::vector<double> by_tree(300 * 10 * 2);
  two->predict_all_trees(X, 300, false, by_tree.data(), 1, no_poll, 2);
  const std::vector<unsigned char> bytes = two->serialize();
  const auto back = example_forest(data, 10, 1, false);
  back->deserialize(bytes.data(), bytes.size());
  CHECK(back->predict(X, 300, 1, no_poll) == y_hats);
  for (int i = 0; i < 300; i++) {
    double sizes = 0;
    for (int t = 0; t < 10; t++) {
      sizes += by_tree[(10 + t) * 300 + i] / 10;
    }
    CHECK(y_hats[i] == Catch::Approx(means[i]));
    CHECK(y_hats[300 + i] == Catch::Approx(sizes));
  }
  CHECK_THROWS_WITH(hooked_forest(data, 10, 2, [](Hooks& h) { h.node_assign = &one_or_two; }), ContainsSubstring("same number"));

  const auto from_x = hooked_forest(data, 10, 1, [](Hooks& h) { h.leaf_predict = &first_x; });
  const std::vector<double> x_hats = from_x->predict(X, 300, 2, no_poll, &K);
  REQUIRE(K == 3);
  const auto weighted = hooked_forest(data, 10, 1, [](Hooks& h) { h.aggregation = &by_weights; });
  const std::vector<double> averages = weighted->predict(X, 300, 2, no_poll, &K), oob = weighted->predict_out_of_bag(1, no_poll);
  REQUIRE(K == 3);
  for (int i = 0; i < 300; i++) {
    CHECK(x_hats[i] == Catch::Approx(data.X(i, 0)));
    CHECK(x_hats[300 + i] == Catch::Approx(means[i]));
    CHECK(averages[i] == Catch::Approx(means[i]));
    CHECK(averages[300 + i] == -1);
    CHECK((oob[300 + i] == i || is_missing(oob[300 + i])));
  }
}

TEST_CASE("custom splits are made, walked, counted, saved and refitted") {
  const TrainingData data = example_data(300, 3);
  const auto set = [](Hooks& h) {
    h.split_candidates = &halves;
    h.split_direction = &above_value;
  };
  Settings settings;
  settings.mtry = 0;
  std::vector<int> rows(data.n);
  for (int i = 0; i < data.n; i++) {
    rows[i] = i;
  }
  ForestModel model(data, settings, {rows, rows, rows}, {}, {1, 2, 3}, 1);
  model.set_hooks(set);
  model.build(2);
  model.wait(no_poll);
  int num_splits = 0;
  for (const std::unique_ptr<Node>& node : model.tree(0).nodes) {
    CHECK(node->is_leaf == (node->custom_split == nullptr));
    CHECK(node->split_attribute == -1);
    num_splits += node->is_leaf ? 0 : 1;
  }
  CHECK(num_splits > 20);
  CHECK(model.attribute_counts(false)[0] == 3 * num_splits);  // feature 0 is in all of them, once each
  CHECK(model.attribute_counts(true)[0] == 3);
  CHECK(model.interaction_counts()[0] == 3);
  const std::vector<double> y_hat = model.predict(data.X.data(), data.n, 2, no_poll);
  std::vector<int> ids(3 * data.n);
  model.predict_node_ids(data.X.data(), data.n, false, ids.data(), 1, no_poll);
  for (int i = 0; i < data.n; i++) {
    const std::vector<int> in_leaf = model.tree(1).nodes[ids[data.n + i]]->indices();
    CHECK(std::count(in_leaf.begin(), in_leaf.end(), i) == 1);
  }
  const std::vector<unsigned char> bytes = model.serialize();
  ForestModel back(data, settings, {rows, rows, rows}, {}, {1, 2, 3}, 1);
  back.deserialize(bytes.data(), bytes.size());
  CHECK_THROWS_WITH(back.predict(data.X.data(), data.n, 1, no_poll), ContainsSubstring("split_direction_script"));
  back.set_hooks(set);
  CHECK(back.predict(data.X.data(), data.n, 1, no_poll) == y_hat);
  CHECK(model.refit(Refit(), 1, no_poll)->predict(data.X.data(), data.n, 1, no_poll) == y_hat);

  CHECK_THROWS_WITH(hooked_forest(data, 2, 1, [](Hooks& h) { h.split_candidates = &halves; }), ContainsSubstring("together"));
  CHECK_THROWS_WITH(hooked_forest(data, 2, 1, [](Hooks& h) { h.split_candidates = &beyond; h.split_direction = &above_value; }), ContainsSubstring("feature 9"));
}

TEST_CASE("trees in rounds see the trees before their round, on any number of threads") {
  const TrainingData data = with_missing(example_data(100, 3));
  Settings settings;
  settings.trees_per_round = 5;
  const std::vector<std::vector<int>> samples(23, {1, 2, 3, 5, 8, 13, 21, 34, 55, 89, 4, 6, 7, 9, 10, 11, 12, 14, 15});
  std::vector<std::int64_t> seeds;
  for (int t = 0; t < 23; t++) {
    seeds.push_back(t);
  }
  const auto build = [&](int threads, void (*hook)(Tree&, Forest&, std::string&)) {
    std::unique_ptr<ForestModel> model(new ForestModel(data, settings, samples, {}, seeds, 1));
    model->set_hooks([&](Hooks& h) { h.prepare_tree = hook; });
    model->build(threads);
    model->wait(no_poll);
    return model;
  };
  const auto one = build(1, &residuals);
  for (int i = 0; i < 20; i++) {
    CHECK(nodes_of(*build(4, &residuals)) == nodes_of(*one));
  }
  CHECK(one->tree(3).bootstrap_indices.size() == 20);
  CHECK(!one->tree(3).is_oob[0]);
  // a refit begins with the samples that were given
  const auto again = one->refit(Refit(), 2, no_poll);
  CHECK(again->tree(3).bootstrap_indices.size() == 20);
  CHECK(nodes_of(*again) == nodes_of(*one));
  // the changes are saved with the trees
  const std::vector<unsigned char> bytes = one->serialize();
  ForestModel back(data, settings, samples, {}, seeds, 1);
  back.set_hooks([](Hooks& h) { h.prepare_tree = &residuals; });
  back.deserialize(bytes.data(), bytes.size());
  CHECK(back.tree(22).y == one->tree(22).y);
  CHECK(back.tree(22).fitted_values == one->tree(22).fitted_values);
  CHECK(back.tree(22).root->node_ys() == one->tree(22).root->node_ys());
  CHECK(back.serialize() == bytes);
  CHECK(nodes_of(*back.refit(Refit(), 2, no_poll)) == nodes_of(*one));
  for (int threads : {1, 4}) {
    CHECK_THROWS_WITH(build(threads, &fails_later), ContainsSubstring("as expected"));
  }
}

TEST_CASE("building in rounds can be stopped and dropped at any moment") {
  const TrainingData data = example_data(50, 2);
  for (int i = 0; i < 60; i++) {
    Settings settings;
    settings.trees_per_round = i % 4 + 1;
    ForestModel model(data, settings, std::vector<std::vector<int>>(20000, {1, 2, 3, 4, 5, 6, 7, 8}), {}, std::vector<std::int64_t>(20000, 1), 1);
    model.set_hooks([](Hooks& h) { h.prepare_tree = &nothing; });
    model.build(4);
    std::this_thread::sleep_for(std::chrono::microseconds(100 * i));
    if (i % 2 == 0) {
      model.stop_building();
      model.wait(no_poll);
      CHECK(model.stopped());
    }
  }
}

TEST_CASE("a refit keeps every setting, the weights and the other observations") {
  TrainingData data = with_missing(example_data(120, 3));
  for (int i = 0; i < data.n; i++) {
    data.weights.push_back(1 + i % 4);
  }
  Settings settings;
  settings.max_leaves = 7;
  settings.missing_by_quantile = true;
  std::vector<int> sample, others;
  for (int i = 0; i < data.n; i++) {
    (i % 3 == 0 ? others : sample).push_back(i);
  }
  ForestModel model(data, settings, {sample, sample, sample}, {others, others, others}, {1, 2, 3}, 1);
  model.set_hooks([](Hooks& h) { h.leaf_predict = &first_x; });
  model.build(1);
  model.wait(no_poll);
  const auto again = model.refit(Refit(), 2, no_poll);
  CHECK(nodes_of(*again) == nodes_of(model));
  CHECK(again->tree(2).num_leaves == 7);
  CHECK(again->tree(2).root->other_node_indices() == model.tree(2).root->other_node_indices());
  CHECK(again->data().weights == data.weights);
  CHECK(again->num_outputs() == 3);
}

namespace {
// A random data set with weights: many ties or none, missing values, neighbors whose midpoint is one of them, weights of 0 and of very different sizes
struct WeightedCase {
  yarf::TrainingData data;
  yarf::Settings settings;
  std::vector<std::vector<int>> samples, others;
  std::vector<std::int64_t> seeds;
};
WeightedCase random_case(int seed) {
  yarf::Random rng(seed);
  WeightedCase c;
  const int n = 10 + rng.rand_int(150), p = 1 + rng.rand_int(4), num_classes = rng.rand_int(3) == 0 ? 0 : rng.rand_int(4);
  c.data = example_data(n, p, num_classes < 2 ? 0 : num_classes, seed + 1);
  const int levels = rng.rand_int(3) == 0 ? 0 : 2 + rng.rand_int(12), kind = rng.rand_int(5);
  const double missing = rng.rand_int(2) == 0 ? 0 : 0.3 * rng.rand();
  const double zeros = rng.rand_int(2) == 0 ? 0 : 0.6 * rng.rand();
  for (int j = 0; j < p; j++) {
    const bool close = rng.rand_int(6) == 0;
    for (int i = 0; i < n; i++) {
      double& x = c.data.X(i, j);
      if (close) {
        x = 1 + rng.rand_int(5) * std::numeric_limits<double>::epsilon();
      } else if (levels > 0) {
        x = std::floor(x * levels);
      }
      if (rng.rand() < missing) {
        x = yarf::MISSING;
      }
    }
  }
  for (int i = 0; i < n; i++) {
    if (c.data.is_a_regression && kind % 2 == 0) {
      c.data.y[i] = std::floor(3 * c.data.y[i]);  // equal costs are common
    }
    const double u = rng.rand();
    c.data.weights.push_back(i > 0 && rng.rand() < zeros ? 0
                             : kind == 0                 ? 1
                             : kind == 1                 ? 1 + rng.rand_int(4)
                             : kind == 2                 ? std::pow(10.0, 16 * u - 8)
                                                         : u + 1e-3);
  }
  c.settings.mtry = 1 + rng.rand_int(p);
  c.settings.nodesize = 1 + rng.rand_int(6);
  c.settings.max_leaves = rng.rand_int(3) == 0 ? 2 + rng.rand_int(10) : 0;
  c.settings.missing_by_quantile = rng.rand_int(3) == 0;
  const bool with_others = rng.rand_int(3) == 0;
  for (int t = 0; t < 3; t++) {
    c.samples.emplace_back(1, 0);  // row 0 has a positive weight
    for (int i = 1; i < n; i++) {
      c.samples.back().push_back(rng.rand_int(n));
    }
    if (with_others) {
      c.others.emplace_back();
      for (int i = 0; i < n / 2; i++) {
        c.others.back().push_back(rng.rand_int(n));
      }
    }
    c.seeds.push_back(seed * 10 + t);
  }
  return c;
}
std::vector<unsigned char> trees_of_case(const WeightedCase& c, bool slow) {
  yarf::ForestModel model(c.data, c.settings, c.samples, c.others, c.seeds, 1);
  if (slow) {  // it leaves every side undecided, but for it all splits are listed, each with its cost: the slow way
    model.set_hooks([](yarf::Hooks& hooks) { hooks.missing_direction = undecided; });
  }
  model.build(1);
  model.wait(no_poll);
  std::vector<unsigned char> bytes = model.serialize();
  std::fill(bytes.begin() + 14, bytes.begin() + 22, 0);  // the time of completion
  return bytes;
}
}  // namespace

TEST_CASE("the fast search with weights makes the same trees as listing all splits") {
  for (int seed = 0; seed < 1000; seed++) {
    const WeightedCase c = random_case(seed);
    CAPTURE(seed, c.data.n, c.data.p, c.data.is_a_regression, c.settings.max_leaves, c.settings.missing_by_quantile, c.others.size());
    const bool same = trees_of_case(c, false) == trees_of_case(c, true);
    REQUIRE(same);
  }
}

namespace {
int leaves_at_root = -1, leaves_at_birth = -1;
void cost_that_looks(yarf::Node& node, double& result, std::string&) {
  if (node.parent == nullptr) {
    leaves_at_root = node.tree->num_leaves;
  }
  const yarf::VectorXd ys = node.node_ys();
  result = (ys.array() - ys.mean()).square().sum();
}
void birth_that_looks(yarf::Node& node, std::string&) {
  if (node.parent == nullptr) {
    leaves_at_birth = node.tree->num_leaves;
  }
}
int num_pruned = 0;
void prune_deep_ones(yarf::Node& node, bool& result, std::string& error) {
  result = node.depth == 3;
  if (result && ++num_pruned == 3) {
    error = "not this one";
  }
}
void prune_all_deep_ones(yarf::Node& node, bool& result, std::string&) { result = node.depth == 3; }
void note_and_assign(yarf::Node& node, std::vector<double>& result, std::string&) {
  node.other_info["seen"].push_back(node.is_leaf ? 1 : 0);
  result.assign(1, node.node_ys().mean() + 100 * static_cast<double>(node.other_info["seen"].size()));
}
}  // namespace

TEST_CASE("a tree has one leaf when its root is made") {
  const auto model = example_forest(example_data(60, 2), 1, 1, false);
  model->set_hooks([](yarf::Hooks& hooks) {
    hooks.cost_single_node = cost_that_looks;
    hooks.after_node_birth = birth_that_looks;
  });
  model->build(1);
  model->wait(no_poll);
  CHECK(leaves_at_root == 1);
  CHECK(leaves_at_birth == 1);
}

TEST_CASE("an error while a tree is pruned leaves it as it was") {
  const auto model = example_forest(example_data(200, 3), 1, 1, false);
  model->set_hooks([](yarf::Hooks& hooks) {
    hooks.node_assign = note_and_assign;
    hooks.prune_if = prune_deep_ones;
  });
  model->build(1);
  model->wait(no_poll);
  const auto predictions = [&] { return model->predict(model->data().X.data(), model->n(), 1, no_poll); };
  const std::vector<unsigned char> before = model->serialize();
  const std::vector<double> y_hat = predictions();
  num_pruned = 0;
  CHECK_THROWS(model->prune(0));
  CHECK(num_pruned == 3);
  const bool same = model->serialize() == before;
  CHECK(same);
  CHECK(predictions() == y_hat);
  model->set_hooks([](yarf::Hooks& hooks) { hooks.prune_if = prune_all_deep_ones; });
  model->prune(0);
  CHECK(predictions() != y_hat);
}

TEST_CASE("a saved node whose size is not that of its observations is refused") {
  const auto model = example_forest(example_data(60, 2), 1, 1);
  yarf::Tree& tree = model->tree(0);
  const auto load = [&] {
    const std::vector<unsigned char> bytes = model->serialize();
    example_forest(example_data(60, 2), 1, 1, false)->deserialize(bytes.data(), bytes.size());
  };
  CHECK_NOTHROW(load());
  yarf::Node* leaf = tree.root;
  while (!leaf->is_leaf) {
    leaf = leaf->left;
  }
  for (yarf::Node* node : {leaf, tree.root}) {
    for (int change : {1000, -1}) {
      const int size = node->size;
      node->size = node->nodeSize() + change;
      CHECK_THROWS(load());
      node->size = size;
    }
  }
  CHECK_NOTHROW(load());
}

TEST_CASE("the pairs of features on a way from the root are counted once for each tree") {
  Random rng(3);
  for (int k = 0; k < 60; k++) {
    const int n = 20 + rng.rand_int(300), p = k % 10 == 0 ? 150 : 1 + rng.rand_int(8);
    TrainingData data = with_missing(example_data(n, p, k % 3 == 0 ? 3 : 0, k));
    if (k % 4 == 1) {  // a chain: each split takes one observation away
      data.X.resize(n, 1);
      data.p = 1;
      data.is_a_regression = true;
      for (int i = 0; i < n; i++) {
        data.X(i, 0) = i;
        data.y[i] = std::pow(1.2, i);
      }
    }
    const auto model = example_forest(data, 4, 1);
    const std::vector<int> compact = model->interaction_counts();  // while the trees have no Node objects
    const std::vector<int> expected = pairs_by_hand(*model);       // makes them
    CHECK(compact == expected);
    CHECK(model->interaction_counts() == expected);
    model->set_hooks([](Hooks& h) { h.prune_if = &below_2; });
    model->prune(0);
    model->prune(2);
    CHECK(model->interaction_counts() == pairs_by_hand(*model));
  }
  for (int p : {1, 2, 7}) {  // splits on two features, or twice on the same one
    const auto model = hooked_forest(example_data(200, p), 3, 1, [](Hooks& h) {
      h.split_candidates = &halves;
      h.split_direction = &above_value;
    });
    CHECK(model->interaction_counts() == pairs_by_hand(*model));
  }
}
