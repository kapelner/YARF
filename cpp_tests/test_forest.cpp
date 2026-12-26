// The forest itself: threads, predictions of some trees, convergence
#include "example.h"

#include "catch_amalgamated.hpp"

#include <limits>
#include <cstring>
#include <set>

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
