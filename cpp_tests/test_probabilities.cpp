// Class probabilities, and their scores out of bag
#include "example.h"

#include "yarf_javascript.h"
#include "yarf_math.h"
#include "yarf_oob.h"

#include "catch_amalgamated.hpp"

using Catch::Approx;
using namespace yarf;

namespace {

TrainingData data_with(int num_classes, bool weighted, bool missing) {
  TrainingData data = example_data(400, 4, num_classes);
  Random rng(3);
  for (int i = 0; i < data.n; i++) {
    if (rng.rand() < 0.2) {
      data.y[i] = 1 + rng.rand_int(num_classes);
    }
    if (missing && rng.rand() < 0.2) {
      data.X(i, i % 4) = MISSING;
    }
    if (weighted) {
      data.weights.push_back(i % 7 == 0 ? 0 : rng.rand());
    }
  }
  return data;
}

void set_hook(ForestModel& model, const std::string& name, const std::string& code) {
  model.set_hooks([&](Hooks& hooks) { set_javascript_hook(hooks, {name, std::string(JAVASCRIPT_MARK) + "\n" + code}, ""); });
}

// slowly, from the nodes themselves: the leaf of row i in tree t
const Node& leaf_of(const Tree& tree, int i) {
  const Node* node = tree.root;
  while (!node->is_leaf) {
    node = goes_right(*node, tree.data->X(i, node->split_attribute)) ? node->right : node->left;
  }
  return *node;
}

double probability(ForestModel& model, int i, int k, bool only_oob) {
  double sum = 0;
  int num = 0;
  for (int t = 0; t < model.num_trees(); t++) {
    const Tree& tree = model.tree(t);
    if (only_oob && !tree.is_oob[i]) {
      continue;
    }
    const Node& leaf = leaf_of(tree, i);
    const VectorXd y = leaf.node_ys(), w = leaf.weights();
    double of_class = 0, all = 0;
    for (int j = 0; j < y.size(); j++) {
      of_class += y[j] == k ? w[j] : 0;
      all += w[j];
    }
    sum += of_class / all;
    num++;
  }
  return num == 0 ? MISSING : sum / num;
}

}  // namespace

TEST_CASE("the natural logarithm is that of the system, up to the last digit") {
  Random rng(8);
  for (int i = 0; i < 20000; i++) {
    const double x = i < 10000 ? rng.rand() : std::ldexp(0.5 + rng.rand() / 2, rng.rand_int(200) - 100);
    CHECK(std::abs(log_of(x) - std::log(x)) <= 2.3e-16 * std::max(1e-3, std::abs(std::log(x))) * 2);
  }
  CHECK(log_of(1) == 0);
  CHECK(log_of(0) == -std::numeric_limits<double>::infinity());
  CHECK(log_of(5e-324) == Approx(std::log(5e-324)));
  CHECK(is_missing(log_of(-1)));
  CHECK(is_missing(log_of(MISSING)));
}

TEST_CASE("the exponential function is that of the system, up to the last digit") {
  Random rng(9);
  for (int i = 0; i < 20000; i++) {
    const double x = i < 10000 ? -16 * rng.rand() : 1400 * rng.rand() - 700, expected = std::exp(x);
    CHECK(std::abs(exp_of(x) - expected) <= 2 * (std::nextafter(expected, HUGE_VAL) - expected));
  }
  CHECK(exp_of(0) == 1);
  CHECK(exp_of(-745) == std::exp(-745));  // the smallest number
  CHECK(exp_of(-746) == 0);
  CHECK(exp_of(709.78) == Approx(std::exp(709.78)));
  CHECK(exp_of(710) == HUGE_VAL);
  CHECK(exp_of(-HUGE_VAL) == 0);
  CHECK(is_missing(exp_of(MISSING)));
}

TEST_CASE("powers by products") {
  CHECK(power_of(3, 0) == 1);
  CHECK(power_of(3, 13) == 1594323);
  CHECK(power_of(1 - 1.0 / 5000, 7500) == Approx(std::pow(1 - 1.0 / 5000, 7500)).epsilon(1e-12));
}

TEST_CASE("probabilities are the mean shares of the classes in the leaves") {
  for (bool weighted : {false, true}) {
    for (bool missing : {false, true}) {
      const TrainingData data = data_with(3, weighted, missing);
      const auto model = example_forest(data, 15, 1);
      const std::vector<double> p = model->class_probabilities(data.X.data(), data.n, 3, 1, no_poll);
      const std::vector<double> oob = model->class_probabilities_out_of_bag(3, 1, no_poll);
      REQUIRE(p.size() == 1200);
      for (int i = 0; i < data.n; i++) {
        double sum = 0;
        for (int k = 0; k < 3; k++) {
          sum += p[k * data.n + i];
          CHECK(p[k * data.n + i] == Approx(probability(*model, i, k + 1, false)).margin(1e-12));
          const double expected = probability(*model, i, k + 1, true);
          CHECK((is_missing(expected) ? is_missing(oob[k * data.n + i]) : oob[k * data.n + i] == Approx(expected).margin(1e-12)));
        }
        CHECK(sum == Approx(1).epsilon(1e-12));
      }
    }
  }
}

TEST_CASE("probabilities do not depend on the threads, and asking for the nodes does not change them") {
  const TrainingData data = data_with(3, true, true);
  const auto one = example_forest(data, 40, 1), four = example_forest(data, 40, 4);
  const std::vector<double> p = one->class_probabilities(data.X.data(), data.n, 3, 1, no_poll);
  CHECK(p == four->class_probabilities(data.X.data(), data.n, 3, 4, no_poll));
  for (int t = 0; t < 40; t++) {
    one->tree(t);
  }
  CHECK(p == one->class_probabilities(data.X.data(), data.n, 3, 1, no_poll));
  const auto again = example_forest(data, 40, 1, false);
  const std::vector<unsigned char> bytes = four->serialize();
  again->deserialize(bytes.data(), bytes.size());
  CHECK(p == again->class_probabilities(data.X.data(), data.n, 3, 1, no_poll));
}

TEST_CASE("a class without observations has the probability 0, and one too many is an error") {
  const TrainingData data = data_with(3, false, false);
  const auto model = example_forest(data, 5, 1);
  const std::vector<double> p = model->class_probabilities(data.X.data(), data.n, 4, 1, no_poll);
  for (int i = 0; i < data.n; i++) {
    CHECK(p[3 * data.n + i] == 0);
  }
  CHECK_THROWS(model->class_probabilities(data.X.data(), data.n, 2, 1, no_poll));
  CHECK_THROWS(example_forest(example_data(100, 3), 5, 1)->class_probabilities_out_of_bag(3, 1, no_poll));
}

TEST_CASE("custom predictions and splits leave the shares in the leaves as they are") {
  const TrainingData data = data_with(3, false, false);
  const auto custom = example_forest(data, 10, 1, false);
  set_hook(*custom, "node_assign", "function assignYhatToNode(node) { return [node.y_mean(), 7]; }");
  set_hook(*custom, "aggregation", "function aggregateYhatsIntoOneYhat(y_hats, query, yarf) { return 5; }");
  custom->build(2);
  custom->wait(no_poll);
  CHECK(custom->num_outputs() == 2);
  const std::vector<double> of_custom = custom->class_probabilities(data.X.data(), data.n, 3, 2, no_poll);
  for (int i = 0; i < data.n; i++) {
    CHECK(of_custom[data.n + i] == Approx(probability(*custom, i, 2, false)).margin(1e-12));
  }

  const auto shapes = example_forest(data, 10, 1, false);
  set_hook(*shapes, "split_candidates", "function trySplits(node) { return [{features: [0, 1], values: [1]}]; }");
  set_hook(*shapes, "split_direction", "function goesRight(x, split) { return x[0] + x[1] > split.values[0]; }");
  shapes->build(2);
  shapes->wait(no_poll);
  const std::vector<double> p = shapes->class_probabilities(data.X.data(), data.n, 3, 2, no_poll);
  for (int i = 0; i < data.n; i++) {
    CHECK(p[i] + p[data.n + i] + p[2 * data.n + i] == Approx(1).epsilon(1e-12));
  }
}

TEST_CASE("probabilities of the trees that pass a test") {
  const TrainingData data = data_with(2, false, false);
  const auto model = example_forest(data, 10, 1);
  set_hook(*model, "predict_if", "function predictIf(leaf) { return leaf.tree.tree_num == 3; }");
  const std::vector<double> p = model->class_probabilities_if(data.X.data(), data.n, 2, 2, no_poll);
  for (int i = 0; i < data.n; i++) {
    const VectorXd y = leaf_of(model->tree(3), i).node_ys();
    CHECK(p[i] == Approx((y.array() == 1).count() / static_cast<double>(y.size())));
  }
}

TEST_CASE("the scores of the out-of-bag probabilities") {
  for (bool weighted : {false, true}) {
    const TrainingData data = data_with(3, weighted, false);
    const auto model = example_forest(data, 6, 1);
    const ProbabilitySummary s = oob_probabilities(*model, 3, nullptr, 1, no_poll);
    double log_score = 0, brier = 0, total = 0;
    int num_missing = 0, num_impossible = 0;
    for (int i = 0; i < data.n; i++) {
      if (is_missing(s.probabilities[i])) {
        num_missing++;
        continue;
      }
      const double weight = weighted ? data.weights[i] : 1;
      const double p = s.probabilities[(static_cast<int>(data.y[i]) - 1) * data.n + i];
      num_impossible += p == 0 ? 1 : 0;
      log_score -= weight * std::log(std::max(p, 0x1p-52));
      for (int k = 0; k < 3; k++) {
        const double d = s.probabilities[k * data.n + i] - (data.y[i] == k + 1 ? 1 : 0);
        brier += weight * d * d;
      }
      total += weight;
    }
    REQUIRE(num_missing > 0);
    REQUIRE(num_impossible > 0);
    CHECK(s.num_missing == num_missing);
    CHECK(s.num_impossible == num_impossible);
    CHECK(s.log_score == Approx(log_score / total));
    CHECK(s.brier_score == Approx(brier / total));
    const std::vector<int> rows = {5, 100, 7};
    const ProbabilitySummary some = oob_probabilities(*model, 3, &rows, 1, no_poll);
    CHECK(some.probabilities.size() == 9);
  }
}
