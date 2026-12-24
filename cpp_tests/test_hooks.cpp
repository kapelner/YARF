// The hooks that choose and shape splits, as plain function pointers
#include "example.h"

#include "catch_amalgamated.hpp"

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

void always_right(Node&, int, double, int& result, std::string&) { result = 1; }
void undecided(Node&, int, double, int& result, std::string&) { result = 0; }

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
