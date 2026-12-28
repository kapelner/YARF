// Trimming and shrinking, against their definitions
#include "yarf_leaves.h"
#include "yarf_math.h"
#include "yarf_oob.h"
#include "yarf_options.h"
#include "yarf_studies.h"

#include "example.h"

#include "catch_amalgamated.hpp"

#include <functional>
#include <map>

using namespace yarf;
using Catch::Matchers::ContainsSubstring;
using Catch::Matchers::WithinAbs;
using Catch::Matchers::WithinRel;

namespace {

const double PI = 3.14159265358979323846;

TrainingData noisy_data(bool weights = false, int n = 120) {
  TrainingData data = example_data(n, 3);
  Random rng(8);
  for (int i = 0; i < n; i++) {
    data.y[i] = data.X(i, 0) + rng.rand() * 2;
    data.X(i, 2) = i % 5 == 0 ? MISSING : data.X(i, 2);
    if (weights) {
      data.weights.push_back(i % 11 == 0 ? 0 : 1 + i % 3);
    }
  }
  return data;
}

std::unique_ptr<ForestModel> forest(const TrainingData& data, double alpha = 0, double lambda = 0, int num_threads = 1, int num_trees = 25) {
  Settings settings;
  settings.sample_size = data.n;
  settings.nodesize = 3;
  settings.trim_alpha = alpha;
  settings.shrink_lambda = lambda;
  std::unique_ptr<ForestModel> model(new ForestModel(data, settings, {}, {}, tree_seeds(3, num_trees), 3));
  model->build(num_threads);
  model->wait(no_poll);
  return model;
}

std::vector<double> fitted(ForestModel& model) { return model.predict(model.data().X.data(), model.n(), 1, no_poll); }

// copies, as node_ys() returns a temporary
std::vector<double> values(const VectorXd& v) { return std::vector<double>(v.data(), v.data() + v.size()); }

void below_2(Node& node, bool& result, std::string&) { result = node.depth > 2; }
void constant_leaf(Node&, std::vector<double>& y_hat, std::string&) { y_hat = {1}; }

}  // namespace

TEST_CASE("the logarithm agrees with that of the library") {
  Random rng(4);
  for (int i = 0; i < 20000; i++) {
    const double x = std::ldexp(0.5 + rng.rand() / 2, rng.rand_int(200) - 100);
    CHECK_THAT(log_of(x), WithinRel(std::log(x), 1e-15) || WithinAbs(std::log(x), 1e-16));
  }
  CHECK(log_of(1) == 0);
  CHECK(log_of(0) == -std::numeric_limits<double>::infinity());
  CHECK(is_missing(log_of(-1)));
}

TEST_CASE("a shrunk leaf is the root plus the shrunk steps") {
  for (bool weights : {false, true}) {
    const TrainingData data = noisy_data(weights);
    const double lambda = 7;
    const auto model = forest(data);
    const std::vector<double> before = fitted(*model);
    model->change_all_leaves(0, lambda, 3);
    const auto same = forest(data, 0, lambda, 4);  // from the start
    CHECK(fitted(*same) == fitted(*model));
    for (int t = 0; t < 3; t++) {
      const std::function<void(const Node&, double)> check = [&](const Node& node, double expected) {
        const double of_node = weighted_mean(values(node.node_ys()), values(node.weights()));
        if (node.parent != nullptr) {
          expected += (of_node - weighted_mean(values(node.parent->node_ys()), values(node.parent->weights()))) / (1 + lambda / node.parent->nodeSize());
        } else {
          expected = of_node;
        }
        if (node.is_leaf) {
          CHECK_THAT(node.y_pred, WithinAbs(expected, 1e-12));
        } else {
          check(*node.left, expected);
          check(*node.right, expected);
        }
      };
      check(*model->tree(t).root, 0);
    }
    // refits and other values
    CHECK(fitted(*model->refit(Refit(), 1, no_poll)) == fitted(*model));
    model->change_all_leaves(0, 1e12, 1);
    for (int t = 0; t < 3; t++) {
      CHECK_THAT(model->tree(t).nodes.back()->y_pred, WithinAbs(weighted_mean(values(model->tree(t).root->node_ys()), values(model->tree(t).root->weights())), 1e-8));
    }
    model->change_all_leaves(0, 0, 1);
    CHECK(fitted(*model) == before);  // exactly
  }
}

TEST_CASE("trimming follows algorithm 1 of the paper") {
  for (bool weights : {false, true}) {
    const TrainingData data = noisy_data(weights);
    for (double alpha : {0.05, 0.4, 1.0, 3.0}) {
      const auto full = forest(data), trimmed = forest(data);
      trimmed->change_all_leaves(alpha, 0, 2);
      CHECK(fitted(*forest(data, alpha, 0, 4)) == fitted(*trimmed));
      for (int t = 0; t < full->num_trees(); t++) {
        const Node& root = *full->tree(t).root;
        const double scale = root.nodeSize() / root.weights().sum();
        const auto squares = [&](const Node& node) { return scale * weighted_sum_sq_err(values(node.node_ys()), values(node.weights())); };
        const auto size = [&](const Node& node) { return scale * node.weights().sum(); };
        const std::function<double(const Node&)> of_leaves = [&](const Node& node) { return node.is_leaf ? squares(node) : of_leaves(*node.left) + of_leaves(*node.right); };
        const double least = of_leaves(root) / root.nodeSize();
        // returns whether the node is a leaf in the end, its information and the squares of the leaves below
        struct Result { bool leaf; double information, squares; };
        std::map<std::string, bool> leaf_at;
        const std::function<Result(const Node&)> trim = [&](const Node& node) {
          if (node.is_leaf) {
            leaf_at[node.stringLocation()] = true;
            return Result{true, 0, squares(node)};
          }
          const Result l = trim(*node.left), r = trim(*node.right);
          const double n = size(node), variance = std::max(least, (l.squares + r.squares) / n), own = std::max(least, squares(node) / n);
          const double left = l.leaf ? size(*node.left) * std::log(2 * PI * variance) + l.squares / variance : l.information;
          const double right = r.leaf ? size(*node.right) * std::log(2 * PI * variance) + r.squares / variance : r.information;
          const double alone = n * std::log(2 * PI * own) + squares(node) / own, logarithm = std::log(std::max(1.0, n));
          if (alone + alpha * 2 * logarithm <= left + right + alpha * 5 * logarithm) {
            leaf_at[node.stringLocation()] = true;
            return Result{true, 0, squares(node)};
          }
          return Result{false, left + right + alpha * 3 * logarithm, l.squares + r.squares};
        };
        trim(root);
        const std::function<void(const Node&)> check = [&](const Node& node) {
          CHECK(node.is_leaf == (leaf_at.count(node.stringLocation()) > 0));
          if (node.is_leaf) {
            CHECK_THAT(node.y_pred, WithinAbs(weighted_mean(values(node.node_ys()), values(node.weights())), 1e-12));
          } else {
            check(*node.left);
            check(*node.right);
          }
        };
        check(*trimmed->tree(t).root);
      }
    }
  }
}

TEST_CASE("more alpha gives smaller trees, and the errors are those of the changed forests") {
  const TrainingData data = noisy_data();
  const auto model = forest(data);
  const std::vector<unsigned char> before = model->serialize();
  const std::vector<LeafSettings> all = {{0, 0}, {0.5, 0}, {3, 0}, {0, 20}, {0.5, 20}};
  const std::vector<double> errors = errors_of_leaves(*model, all, 3, no_poll);
  CHECK(model->serialize() == before);
  std::vector<int> leaves;
  for (std::size_t k = 0; k < all.size(); k++) {
    const auto changed = forest(data);
    changed->change_all_leaves(all[k].alpha, 0, 1);
    changed->change_all_leaves(0, all[k].lambda, 1);
    CHECK(oob_summary(*changed, 0, nullptr, false, 1, no_poll).rmse == errors[k]);
    CHECK(fitted(*forest(data, all[k].alpha, all[k].lambda)) == fitted(*changed));
    leaves.push_back(0);
    for (int t = 0; t < changed->num_trees(); t++) {
      leaves.back() += changed->shape_of(t).num_leaves;
    }
    const std::vector<unsigned char> bytes = changed->serialize();
    ForestModel loaded(data, changed->settings(), {}, {}, tree_seeds(3, 25), 3);
    loaded.deserialize(bytes.data(), bytes.size());
    CHECK(fitted(loaded) == fitted(*changed));
  }
  CHECK(leaves[0] > leaves[1]);
  CHECK(leaves[1] > leaves[2]);
  CHECK(leaves[0] == leaves[3]);
}

TEST_CASE("changes of leaves that would give a wrong result are errors") {
  const TrainingData data = noisy_data();
  const auto model = forest(data);
  CHECK_THROWS_AS(model->change_all_leaves(-1, 0, 1), std::invalid_argument);
  model->change_all_leaves(0, 5, 1);
  CHECK_THROWS_WITH(model->change_all_leaves(1, 0, 1), ContainsSubstring("before you shrink"));
  model->set_hooks([](Hooks& h) { h.prune_if = below_2; });
  CHECK_THROWS_WITH(model->prune(0), ContainsSubstring("before you shrink"));
  model->change_all_leaves(0, 0, 1);
  model->change_all_leaves(1, 0, 1);
  CHECK_THROWS_WITH(model->change_all_leaves(1, 0, 1), ContainsSubstring("already"));
  model->prune(0);
  CHECK(model->pruned_by_hand());
  CHECK_THROWS_WITH(model->refit(Refit(), 1, no_poll), ContainsSubstring("function of your own"));
  model->change_all_leaves(0, 5, 1);

  CHECK_THROWS_WITH(example_forest(example_data(60, 2, 3), 3, 1)->change_all_leaves(0, 1, 1), ContainsSubstring("regression"));
  const auto custom = forest(data);
  custom->set_hooks([](Hooks& h) { h.node_assign = constant_leaf; });
  CHECK_THROWS_WITH(custom->change_all_leaves(0, 1, 1), ContainsSubstring("custom function"));
}
