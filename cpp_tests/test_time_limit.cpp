// max_seconds: which trees a forest has when its time is over
#include "yarf_options.h"

#include "example.h"

#include "catch_amalgamated.hpp"

#include <thread>

using namespace yarf;

namespace {

std::unique_ptr<ForestModel> forest(const TrainingData& data, double max_seconds, int num_trees, int num_threads, const std::function<void(Settings&, Hooks&)>& change = {}) {
  Settings settings;
  settings.sample_size = data.n;
  settings.max_seconds = max_seconds;
  Hooks hooks;
  if (change) {
    change(settings, hooks);
  }
  std::unique_ptr<ForestModel> model(new ForestModel(data, settings, {}, {}, tree_seeds(3, num_trees), 3));
  model->set_hooks([&](Hooks& own) { own = hooks; });
  model->build(num_threads);
  model->wait(no_poll);
  return model;
}

void add_first_row(Tree& tree, Forest&, std::string&) { tree.bootstrap_indices.push_back(0); }

void slow_leaf(Node& node, std::vector<double>& y_hat, std::string&) {
  std::this_thread::sleep_for(std::chrono::microseconds(200));
  y_hat = {node.y_mean()};
}

}  // namespace

TEST_CASE("when the time is over, the forest has the first trees of its seed") {
  const TrainingData data = example_data(200, 3);
  for (int num_threads : {1, 4}) {
    const auto model = forest(data, 0.05, 250000, num_threads);
    const int k = model->progress();
    REQUIRE(k >= 1);
    REQUIRE(k < model->num_trees());
    CHECK(model->out_of_time());
    CHECK(model->stopped());
    CHECK_FALSE(model->converged());
    CHECK(model->completed(k - 1));
    CHECK_FALSE(model->completed(k));
    const std::vector<double> y_hat = model->predict_out_of_bag(1, no_poll), expected = forest(data, 0, k, 1)->predict_out_of_bag(1, no_poll);
    CHECK(std::equal(y_hat.begin(), y_hat.end(), expected.begin(), [](double a, double b) { return a == b || (is_missing(a) && is_missing(b)); }));
    CHECK_THROWS_AS(model->build(1), std::logic_error);

    // a refit has as many trees, and no time limit
    const auto again = model->refit(Refit(), num_threads, no_poll);
    CHECK(again->num_trees() == k);
    CHECK(again->progress() == k);
    CHECK_FALSE(again->out_of_time());

    // a saved forest still knows how it ended
    const std::vector<unsigned char> bytes = model->serialize();
    Settings settings;
    settings.sample_size = data.n;
    ForestModel loaded(data, settings, {}, {}, tree_seeds(3, model->num_trees()), 3);
    loaded.deserialize(bytes.data(), bytes.size());
    CHECK(loaded.out_of_time());
    CHECK(loaded.progress() == k);
  }
}

TEST_CASE("there is at least one tree, and at most one more for each thread that has begun it") {
  const TrainingData data = example_data(200, 3);
  CHECK(forest(data, 1e-9, 1000, 1)->progress() == 1);
  const int k = forest(data, 1e-9, 1000, 4)->progress();
  CHECK(k >= 1);
  CHECK(k <= 4);
}

TEST_CASE("a forest that is complete, converges or is stopped before its time is over is not out of time") {
  const TrainingData data = example_data(200, 3);
  const auto complete = forest(data, 1000, 20, 4);
  CHECK(complete->progress() == 20);
  CHECK_FALSE(complete->out_of_time());
  CHECK_FALSE(complete->stopped());
  CHECK_FALSE(forest(data, 1e-9, 1, 1)->out_of_time());
  const auto converged = forest(data, 1e12, 5000, 4, [](Settings& settings, Hooks&) {
    settings.stop_at_convergence = true;
    settings.tolerance = 0.05;
  });
  CHECK(converged->converged());
  CHECK_FALSE(converged->out_of_time());
  Settings settings;
  settings.sample_size = data.n;
  settings.max_seconds = 1000;
  ForestModel halted(data, settings, {}, {}, tree_seeds(3, 250000), 3);
  halted.build(4);
  halted.stop_building();
  halted.wait(no_poll);
  CHECK(halted.stopped());
  CHECK_FALSE(halted.out_of_time());
}

TEST_CASE("the time limit works with rounds, slow custom functions and convergence") {
  const TrainingData data = example_data(200, 3);
  const auto change = [](Settings& settings, Hooks& hooks) {
    settings.trees_per_round = 3;
    settings.stop_at_convergence = true;
    settings.tolerance = 1e-12;
    settings.nodesize = 50;
    hooks.prepare_tree = add_first_row;
    hooks.node_assign = slow_leaf;
  };
  const auto model = forest(data, 0.05, 100000, 4, change);
  const int k = model->progress();
  CHECK(model->out_of_time());
  CHECK(model->completed(k - 1));
  CHECK_FALSE(model->completed(k));
  CHECK(model->oob_costs_by_iteration().size() == static_cast<std::size_t>(k));
}

TEST_CASE("a forest with a time limit that was not built cannot be compared with others") {
  const TrainingData data = example_data(50, 2);
  Settings settings;
  settings.sample_size = 50;
  settings.max_seconds = 1;
  const ForestModel model(data, settings, {}, {}, tree_seeds(3, 10), 3);
  CHECK_THROWS_AS(model.prepare_refit(Refit()), std::invalid_argument);
}
