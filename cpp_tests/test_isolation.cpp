// Isolation forests against their definition
#include "example.h"
#include "yarf_isolation.h"
#include "yarf_math.h"
#include "yarf_options.h"

#include "catch_amalgamated.hpp"

#include <cmath>
#include <numeric>
#include <set>

using namespace yarf;
using Catch::Matchers::ContainsSubstring;
using Catch::Matchers::WithinAbs;

namespace {

// samples of 32 without replacement, and random splits of one feature
std::unique_ptr<ForestModel> isolation_forest(TrainingData data, int num_trees, int num_threads, int max_depth = 6) {
  const std::vector<double> y = isolation_responses(data.n, 7);
  std::copy(y.begin(), y.end(), data.y.data());
  Settings settings;
  settings.nodesize = 2;
  settings.max_depth = max_depth;
  settings.split_rule = SplitRule::EXTRATREES;
  settings.redraw_constant = true;
  Random rng(3);
  std::vector<std::vector<int>> samples(num_trees);
  for (std::vector<int>& sample : samples) {
    std::vector<int> rows(data.n);
    std::iota(rows.begin(), rows.end(), 0);
    for (int i = 0; i < 32; i++) {
      std::swap(rows[i], rows[i + rng.rand_int(data.n - i)]);
    }
    sample.assign(rows.begin(), rows.begin() + 32);
  }
  std::unique_ptr<ForestModel> model(new ForestModel(data, settings, samples, {}, tree_seeds(5, num_trees), 1));
  model->build(num_threads);
  model->wait(no_poll);
  return model;
}

double c(int n) {
  double harmonic = 0;
  for (int i = 1; i < n; i++) {
    harmonic += 1.0 / i;
  }
  return n < 2 ? 0 : 2 * harmonic - 2.0 * (n - 1) / n;
}

// the mean over both sides where the value is missing
double length_by_hand(const Node& node, const VectorXd& x) {
  if (node.is_leaf) {
    return node.depth - 1 + c(node.nodeSize());
  }
  const double value = x[node.split_attribute];
  if (is_missing(value)) {
    const double left = node.left->nodeSize(), right = node.right->nodeSize();
    return (left * length_by_hand(*node.left, x) + right * length_by_hand(*node.right, x)) / (left + right);
  }
  return length_by_hand(value <= node.split_value ? *node.left : *node.right, x);
}

void one_candidate(Node&, std::vector<CustomSplit>& splits, std::string&) {
  CustomSplit split;
  split.features = {0, 1};
  split.values = {1};
  splits.push_back(split);
}
void sum_above(const double* rows, int p, int num_rows, const CustomSplit& split, char* right, std::string&) {
  for (int i = 0; i < num_rows; i++) {
    right[i] = rows[i * p] + rows[i * p + 1] > split.values[0];
  }
}

}  // namespace

TEST_CASE("the mean depth of random trees") {
  const std::vector<double> averages = average_path_lengths(300);
  REQUIRE(averages.size() == 301);
  CHECK(averages[0] == 0);
  CHECK(averages[1] == 0);
  CHECK(averages[2] == 1);
  CHECK_THAT(averages[3], WithinAbs(5.0 / 3, 1e-15));
  CHECK_THAT(averages[256], WithinAbs(c(256), 1e-12));
  // its definition by random search trees: a split parts n observations into k and n - k, where all k are equally likely
  std::vector<double> slowly(51, 0.0);
  for (int n = 2; n <= 50; n++) {
    double sum = 0;
    for (int k = 1; k < n; k++) {
      sum += (k * slowly[k] + (n - k) * slowly[n - k]) / n;
    }
    slowly[n] = 1 + sum / (n - 1);
  }
  CHECK_THAT(averages[50], WithinAbs(slowly[50], 1e-12));
  CHECK(average_path_lengths(0).size() == 2);
}

TEST_CASE("path lengths are those of the leaves, and of both sides for missing values") {
  const TrainingData data = example_data(300, 4);
  const auto model = isolation_forest(data, 40, 2);
  MatrixXd X = data.X;
  for (int i = 0; i < data.n; i++) {
    if (i % 3 == 0) {
      X(i, i % 4) = MISSING;
    }
    if (i % 50 == 0) {
      X(i, 0) = X(i, 1) = X(i, 2) = X(i, 3) = MISSING;
    }
  }
  std::vector<double> columns;
  for (int j = 0; j < data.p; j++) {
    for (int i = 0; i < data.n; i++) {
      columns.push_back(X(i, j));
    }
  }
  const PathLengths all = model->path_lengths(columns.data(), data.n, false, 1, no_poll), oob = model->path_lengths(columns.data(), data.n, true, 1, no_poll);
  const PathLengths again = model->path_lengths(columns.data(), data.n, true, 3, no_poll);
  CHECK(again.means == oob.means);
  CHECK(again.scores == oob.scores);
  CHECK(again.num_trees == oob.num_trees);
  for (int i = 0; i < data.n; i += 7) {
    double sum = 0, sum_oob = 0;
    int num_oob = 0;
    for (int t = 0; t < model->num_trees(); t++) {
      const double length = length_by_hand(*model->tree(t).root, X.row(i));
      sum += length;
      if (model->out_of_bag(t)[i]) {
        sum_oob += length;
        num_oob++;
      }
    }
    CHECK(all.num_trees[i] == model->num_trees());
    CHECK(oob.num_trees[i] == num_oob);
    CHECK_THAT(all.means[i], WithinAbs(sum / model->num_trees(), 1e-12));
    CHECK_THAT(oob.means[i], WithinAbs(sum_oob / num_oob, 1e-12));
    CHECK_THAT(oob.scores[i], WithinAbs(std::pow(2, -oob.means[i] / c(32)), 1e-14));
    if (i % 50 == 0) {  // nothing is known: the mean over the sample
      CHECK(oob.scores[i] > 0.3);
    }
  }
}

TEST_CASE("every split that is drawn is made") {
  TrainingData data = example_data(200, 3);
  for (int i = 0; i < data.n; i++) {
    data.X(i, 2) = i < 20 ? 1 : 0;  // mostly constant in a node
  }
  const auto model = isolation_forest(data, 60, 2, 5);
  for (int t = 0; t < model->num_trees(); t++) {
    std::vector<const Node*> todo(1, model->tree(t).root);
    while (!todo.empty()) {
      const Node* node = todo.back();
      todo.pop_back();
      if (node->is_leaf) {
        CHECK((node->nodeSize() == 1 || node->depth == 5));
      } else {
        todo.push_back(node->left);
        todo.push_back(node->right);
      }
    }
  }
}

TEST_CASE("the response plays no role") {
  const TrainingData data = example_data(200, 3);
  const auto a = isolation_forest(data, 10, 1);
  Settings settings = a->settings();
  TrainingData other = a->data();
  const std::vector<double> y = isolation_responses(data.n, 8);
  std::copy(y.begin(), y.end(), other.y.data());
  std::vector<std::vector<int>> samples;
  for (int t = 0; t < 10; t++) {
    samples.push_back(a->sample_of(t));
  }
  ForestModel b(other, settings, samples, {}, tree_seeds(5, 10), 1);
  b.build(1);
  b.wait(no_poll);
  CHECK(a->path_lengths(data.X.data(), data.n, false, 1, no_poll).means == b.path_lengths(data.X.data(), data.n, false, 1, no_poll).means);
}

TEST_CASE("custom splits") {
  const TrainingData data = example_data(100, 2);
  TrainingData with_response = data;
  const std::vector<double> y = isolation_responses(data.n, 7);
  std::copy(y.begin(), y.end(), with_response.y.data());
  Settings settings;
  settings.mtry = 0;
  settings.nodesize = 2;
  std::vector<int> all(100);
  std::iota(all.begin(), all.end(), 0);
  ForestModel model(with_response, settings, {all}, {}, {1}, 1);
  model.set_hooks([](Hooks& hooks) {
    hooks.split_candidates = &one_candidate;
    hooks.split_direction = &sum_above;
  });
  model.build(1);
  model.wait(no_poll);
  const PathLengths paths = model.path_lengths(data.X.data(), data.n, false, 1, no_poll);
  int num_left = 0;
  for (int i = 0; i < data.n; i++) {
    num_left += data.X(i, 0) + data.X(i, 1) <= 1;
  }
  for (int i = 0; i < data.n; i++) {
    CHECK_THAT(paths.means[i], WithinAbs(1 + c(data.X(i, 0) + data.X(i, 1) <= 1 ? num_left : data.n - num_left), 1e-12));
  }
  // a missing value is for the function to understand: no sum with one is above 1
  const std::vector<double> unknown = {MISSING, 5};
  CHECK_THAT(model.path_lengths(unknown.data(), 1, false, 1, no_poll).means[0], WithinAbs(1 + c(num_left), 1e-12));
}

TEST_CASE("filling in and random responses") {
  const std::vector<char> missing = {0, 1, 0, 1, 1, 0};
  const std::vector<int> donors = isolation_donors(missing, 2, 11);
  REQUIRE(donors.size() == 3);
  for (int row : donors) {
    CHECK(missing[row] == 0);
  }
  CHECK(donors == isolation_donors(missing, 2, 11));
  CHECK(isolation_donors({1, 1}, 0, 11).empty());
  CHECK(isolation_donors({0, 0}, 0, 11).empty());
  const std::vector<double> y = isolation_responses(1000, 4);
  CHECK(std::set<double>(y.begin(), y.end()).size() == 1000);
  CHECK(y != isolation_responses(1000, 5));
}

TEST_CASE("what has no path lengths") {
  const TrainingData data = example_data(60, 2);
  const auto unbuilt = example_forest(data, 3, 1, false);
  CHECK_THROWS_WITH(unbuilt->path_lengths(data.X.data(), data.n, false, 1, no_poll), ContainsSubstring("no completed tree"));
  const auto model = isolation_forest(data, 3, 1);
  CHECK_THROWS_WITH(model->path_lengths(data.X.data(), 5, true, 1, no_poll), ContainsSubstring("out of bag"));
}
