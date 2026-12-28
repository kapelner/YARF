// Refits, permutation tests, the ROC search, the area under a curve and interactions
#include "example.h"

#include "yarf_oob.h"
#include "yarf_options.h"
#include "yarf_studies.h"

#include "catch_amalgamated.hpp"

namespace {
void first_tree_only(const double* y_hats, int, int, const double*, int, int, const int*, const yarf::Node* const*, yarf::Forest&,
                     std::vector<double>& result, std::string&) {
  result = {y_hats[0]};
}
std::atomic<int> root_size{0};
void root_is_leaf(yarf::Node& node, bool& result, std::string&) {
  root_size = node.nodeSize();
  result = true;
}
void absolute_error(const double* y_hat, int, double y, int, const yarf::TrainingData&, double& result, std::string&) { result = std::abs(y_hat[0] - y); }
}  // namespace

TEST_CASE("a refit without changes is the same forest") {
  const auto model = example_forest(example_data(100, 3), 10, 1);
  const auto again = model->refit(yarf::Refit(), 3, no_poll);
  const std::vector<double> y_hat = model->predict_out_of_bag(1, no_poll), y_hat_again = again->predict_out_of_bag(1, no_poll);
  for (std::size_t i = 0; i < y_hat.size(); i++) {
    CHECK((y_hat[i] == y_hat_again[i] || (yarf::is_missing(y_hat[i]) && yarf::is_missing(y_hat_again[i]))));
  }
}

TEST_CASE("a model that was prepared but not built can be refitted, with its custom functions") {
  const yarf::TrainingData data = example_data(100, 3);
  const auto model = example_forest(data, 10, 1, false);
  model->set_hooks([](yarf::Hooks& hooks) { hooks.aggregation = &first_tree_only; });
  yarf::Refit change;
  change.y.assign(100, 5.0);
  const auto refit = model->refit(change, 1, no_poll);
  CHECK(refit->progress() == 10);
  CHECK(model->progress() == 0);
  CHECK(refit->predict(data.X.data(), 100, 1, no_poll) == std::vector<double>(100, 5.0));
  change.y.assign(100, 0.0);
  change.y[3] = 100;
  const auto other = model->refit(change, 1, no_poll);
  std::vector<double> by_tree(1000);
  other->predict_all_trees(data.X.data(), 100, false, by_tree.data(), 1, no_poll);
  CHECK(other->predict(data.X.data(), 100, 1, no_poll) == std::vector<double>(by_tree.begin(), by_tree.begin() + 100));
  change.y.pop_back();
  CHECK_THROWS(model->refit(change, 1, no_poll));
}

TEST_CASE("the permutation test finds the feature that matters") {
  const auto model = example_forest(example_data(100, 3), 20, 1);
  int steps = 0;
  const auto count = [&](int) { steps++; };
  const auto matters = yarf::permutation_test(*model, 0, false, {0}, 19, 3, 2, count, no_poll);
  CHECK(steps == 19);
  CHECK(matters.permuted.size() == 19);
  CHECK(matters.p_value == 1 / 20.0);  // never 0: the model itself is one of the 20 arrangements
  CHECK(matters.observed > *std::max_element(matters.permuted.begin(), matters.permuted.end()));
  CHECK(yarf::permutation_test(*model, 0, false, {}, 19, 3, 1, count, no_poll).p_value == 1 / 20.0);  // y
  CHECK(yarf::permutation_test(*model, 0, false, {0}, 19, 3, 1, count, no_poll).permuted == matters.permuted);
}

TEST_CASE("p-values of features without influence are uniform") {
  const int num_data_sets = 200, num_permutations = 9;
  std::vector<double> counts(num_permutations + 1, 0);
  for (int d = 0; d < num_data_sets; d++) {
    const auto model = example_forest(example_data(40, 3, 0, 1000 + d), 10, 1);
    const double p = yarf::permutation_test(*model, 0, false, {1, 2}, num_permutations, d, 1, [](int) {}, no_poll).p_value;
    counts[static_cast<std::size_t>(std::lround(p * (num_permutations + 1))) - 1]++;
  }
  double chi_squared = 0;
  const double expected = static_cast<double>(num_data_sets) / (num_permutations + 1);
  for (double count : counts) {
    chi_squared += (count - expected) * (count - expected) / expected;
  }
  CAPTURE(counts);
  CHECK(chi_squared < 33.7);  // the 0.9999 quantile with 9 degrees of freedom
}

TEST_CASE("a lower custom cost and a lower misclassification rate are better") {
  const auto regression = example_forest(example_data(100, 3), 20, 1);
  regression->set_hooks([](yarf::Hooks& hooks) { hooks.oob_cost = &absolute_error; });
  CHECK(yarf::permutation_test(*regression, 0, true, {0}, 19, 3, 1, [](int) {}, no_poll).p_value == 1 / 20.0);
  const auto classes = example_forest(example_data(100, 3, 2), 20, 1);
  CHECK(yarf::permutation_test(*classes, 2, false, {0}, 19, 3, 1, [](int) {}, no_poll).p_value == 1 / 20.0);
}

TEST_CASE("the metrics of a confusion matrix") {
  // actual 1: 30 predicted 1, 10 predicted 2; actual 2: 5 and 55
  const std::vector<int> confusion = {30, 5, 10, 55};
  using yarf::Metric;
  const std::vector<std::pair<Metric, double>> expected = {
      {Metric::TPR, 30. / 40}, {Metric::FNR, 10. / 40}, {Metric::FPR, 5. / 60},   {Metric::TNR, 55. / 60},
      {Metric::PPV, 30. / 35}, {Metric::FDR, 5. / 35},  {Metric::FOMR, 10. / 65}, {Metric::NPV, 55. / 65}};
  for (const auto& e : expected) {
    CHECK(yarf::metric(confusion, e.first) == e.second);
  }
  CHECK(yarf::is_missing(yarf::metric({0, 5, 0, 5}, Metric::TPR)));
  CHECK_THROWS(yarf::metric({1, 2, 3}, Metric::TPR));
}

TEST_CASE("the ROC search refines until neighbors are close") {
  yarf::TrainingData data = example_data(200, 3, 2);
  yarf::Random rng(3);
  for (int i = 0; i < 200; i++) {  // noise, so that there is a trade-off
    data.y[i] = rng.rand() < 0.3 ? 3 - data.y[i] : data.y[i];
  }
  const auto model = example_forest(data, 20, 1, false);
  yarf::RocOptions options;
  options.x = yarf::Metric::FPR;
  options.y = yarf::Metric::TPR;
  options.seed = 4;
  int steps = 0;
  const auto points = yarf::roc_search(*model, options, 1, [&](const std::vector<yarf::RocPoint>&) { steps++; }, no_poll);
  REQUIRE(points.size() >= 3);
  CHECK(steps > 0);
  CHECK(std::is_sorted(points.begin(), points.end(), [](const auto& a, const auto& b) { return a.x < b.x; }));
  std::vector<yarf::RocPoint> by_p = points;
  std::sort(by_p.begin(), by_p.end(), [](const auto& a, const auto& b) { return a.p_pos < b.p_pos; });
  CHECK(by_p.front().p_pos == options.min_proportion);
  CHECK(by_p.back().p_pos == 1 - options.min_proportion);
  for (std::size_t i = 1; i < by_p.size(); i++) {
    CHECK(by_p[i].p_pos > by_p[i - 1].p_pos);  // each proportion once
    CHECK((std::abs(by_p[i].x - by_p[i - 1].x) <= options.desired_interval ||
           by_p[i].p_pos - by_p[i - 1].p_pos < 2 * options.tolerance));
  }
  CHECK(by_p.back().y > by_p.front().y);  // more positives in the samples, more predicted positives
  const auto again = yarf::roc_search(*model, options, 4, [](const std::vector<yarf::RocPoint>&) {}, no_poll);
  REQUIRE(again.size() == points.size());
  for (std::size_t i = 0; i < points.size(); i++) {
    CHECK((again[i].x == points[i].x && again[i].y == points[i].y && again[i].p_pos == points[i].p_pos));
  }
  options.fine_y = true;
  CHECK(yarf::roc_search(*model, options, 1, [](const std::vector<yarf::RocPoint>&) {}, no_poll).size() > points.size());
  CHECK_THROWS(yarf::roc_search(*example_forest(example_data(50, 2), 2, 1), options, 1, [](const auto&) {}, no_poll));
}

TEST_CASE("the ROC search can use a part of the data for each tree") {
  const auto model = example_forest(example_data(200, 3, 2), 5, 1, false);
  std::vector<int> sizes;
  model->set_hooks([](yarf::Hooks& hooks) { hooks.make_node_to_leaf = &root_is_leaf; });
  yarf::RocOptions options;
  options.desired_interval = 1;  // no refinement
  for (double proportion : {1.0, 0.25}) {
    options.use_proportion = proportion;
    root_size = 0;
    yarf::roc_search(*model, options, 1, [](const auto&) {}, no_poll);
    sizes.push_back(root_size);
  }
  CHECK(sizes == std::vector<int>{200, 50});
  for (double proportion : {0.0, -1.0, 1.5}) {
    options.use_proportion = proportion;
    CHECK_THROWS(yarf::roc_search(*model, options, 1, [](const auto&) {}, no_poll));
  }
}

TEST_CASE("the area under a curve") {
  CHECK(yarf::simpson_auc({0, 1}, {0, 1}) == Catch::Approx(0.5));
  CHECK(yarf::simpson_auc({1, 0, 0.5}, {1, 0, 1}) == Catch::Approx(0.75).epsilon(1e-6));  // in any order
  CHECK(yarf::simpson_auc({0, 1, 1}, {1, 0, 2}) == Catch::Approx(1));                     // the mean of tied values
  CHECK_THROWS(yarf::simpson_auc({1, 1}, {0, 1}));
  CHECK_THROWS(yarf::simpson_auc({0, 1}, {0}));
}

TEST_CASE("interactions are ranked, with ties in the order of the pairs") {
  // the upper triangle of a 3 x 3 matrix, column-major: 00 = 1, 01 = 5, 11 = 5, 02 = 2, 12 = 7, 22 = 0
  const std::vector<int> counts = {1, 0, 0, 5, 5, 0, 2, 7, 0};
  std::vector<std::vector<int>> all;
  for (const yarf::Interaction& i : yarf::rank_interactions(counts, 3, false)) {
    all.push_back({i.first, i.second, i.count});
  }
  CHECK(all == std::vector<std::vector<int>>{{1, 2, 7}, {0, 1, 5}, {1, 1, 5}, {0, 2, 2}, {0, 0, 1}, {2, 2, 0}});
  CHECK(yarf::rank_interactions(counts, 3, true).size() == 3);
}

TEST_CASE("the ROC search ends for any tolerance") {
  yarf::TrainingData data = example_data(60, 2, 2);
  yarf::Random rng(3);
  for (int i = 0; i < 60; i++) {
    data.y[i] = rng.rand() < 0.3 ? 3 - data.y[i] : data.y[i];
  }
  const auto model = example_forest(data, 3, 1, false);
  yarf::RocOptions options;
  options.desired_interval = 0;
  options.tolerance = 1e-300;
  int steps = 0;
  const auto count = [&](const auto&) {
    if (++steps > 20000) {
      throw std::runtime_error("no end");
    }
  };
  CHECK_NOTHROW(yarf::roc_search(*model, options, 1, count, no_poll));
}

// --- Tuning ---

namespace {
// a few features matter among many, so that a small mtry is bad
yarf::TrainingData data_to_tune(int num_classes = 0, int n = 150) {
  yarf::TrainingData data = example_data(n, 8, num_classes);
  yarf::Random rng(5);
  for (int i = 0; i < n; i++) {
    if (num_classes == 0) {
      data.y[i] += 2 * data.X(i, 1) + rng.rand();
    } else if (rng.rand() < 0.2) {
      data.y[i] = 1 + rng.rand_int(num_classes);
    }
  }
  return data;
}

yarf::TuneOptions small_grid() {
  yarf::TuneOptions options;
  for (int mtry : {2, 1, 4, 8}) {
    for (int nodesize : {5, 1, 20}) {
      options.grid.push_back({mtry, nodesize});
    }
  }
  options.first_trees = 5;
  options.last_trees = 20;
  options.seed = 3;
  return options;
}

const auto ignore = [](int, int) {};

std::vector<double> predictions(yarf::ForestModel& model) { return model.predict(model.data().X.data(), model.n(), 1, no_poll); }
}  // namespace

TEST_CASE("a forest that is built in steps is the same as one built at once") {
  const yarf::TrainingData data = data_to_tune();
  const auto at_once = example_forest(data, 40, 1);
  for (int threads : {1, 4}) {
    const auto in_steps = example_forest(data, 40, 1, false);
    for (int trees : {7, 7, 20, 40}) {
      in_steps->build(threads, trees);
      in_steps->wait(no_poll);
      CHECK(in_steps->progress() == trees);
    }
    CHECK(predictions(*in_steps) == predictions(*at_once));
    CHECK_THROWS(in_steps->build(1));
  }
  const auto rest = example_forest(data, 40, 1, false);
  rest->build(2, 10);
  rest->wait(no_poll);
  rest->build(2);
  rest->wait(no_poll);
  CHECK(predictions(*rest) == predictions(*at_once));
}

TEST_CASE("a refit can have only the first trees") {
  const yarf::TrainingData data = data_to_tune();
  yarf::Refit change;
  change.num_trees = 7;
  const auto few = example_forest(data, 40, 1, false)->refit(change, 1, no_poll);
  CHECK(few->num_trees() == 7);
  CHECK(predictions(*few) == predictions(*example_forest(data, 7, 1)));
}

TEST_CASE("tuning finds the best settings and gives their forest") {
  for (int num_classes : {0, 3}) {
    const auto model = example_forest(data_to_tune(num_classes), 60, 1, false);
    const yarf::TuneOptions options = small_grid();
    std::vector<std::pair<int, int>> steps;
    const yarf::Tuning tuning = yarf::tune(*model, options, 1, [&](int trees, int forests) { steps.push_back({trees, forests}); }, no_poll);
    REQUIRE(tuning.candidates.size() == 12);
    REQUIRE(steps.size() == 4);
    CHECK(steps[0] == std::pair<int, int>(5, 12));
    CHECK((steps[1].first == 10 && steps[1].second >= 6 && steps[1].second < 12));
    CHECK((steps[2].first == 20 && steps[2].second < steps[1].second));
    CHECK(steps[3] == std::pair<int, int>(60, 1));
    const yarf::TuneCandidate& best = tuning.candidates[tuning.best];
    CHECK(best.num_trees == 20);
    for (const yarf::TuneCandidate& c : tuning.candidates) {
      CHECK((c.num_trees < 20 || c.error >= best.error));
      CHECK((c.num_trees > 5 || c.error == c.first_error));
      CHECK(!yarf::is_missing(c.first_error));
    }
    CHECK(tuning.optimism >= 0);
    // the forest is that of a usual fit with these settings, and so is its error
    yarf::Refit change;
    change.mtry = best.mtry;
    change.nodesize = best.nodesize;
    const auto usual = model->refit(change, 2, no_poll);
    CHECK(tuning.model->progress() == 60);
    CHECK(predictions(*tuning.model) == predictions(*usual));
    const yarf::OobSummary s = yarf::oob_summary(*usual, num_classes, nullptr, false, 1, no_poll);
    CHECK(tuning.error == Catch::Approx(num_classes == 0 ? s.rmse * s.rmse : s.misclassification));
    // neither threads nor memory matter
    const std::size_t usual_memory = yarf::max_tuning_memory;
    for (std::size_t memory : {usual_memory, std::size_t(0)}) {
      yarf::max_tuning_memory = memory;
      const yarf::Tuning again = yarf::tune(*model, options, 4, ignore, no_poll);
      CHECK(again.best == tuning.best);
      CHECK(again.error == tuning.error);
      CHECK(again.optimism == tuning.optimism);
      for (int c = 0; c < 12; c++) {
        CHECK((again.candidates[c].error == tuning.candidates[c].error && again.candidates[c].num_trees == tuning.candidates[c].num_trees));
      }
    }
    yarf::max_tuning_memory = usual_memory;
  }
}

TEST_CASE("the halves for the corrected error of tuning have whole clusters") {
  const yarf::TrainingData data = data_to_tune();
  yarf::Settings settings;
  settings.nodesize = 5;
  settings.sample_size = data.n;
  for (int i = 0; i < data.n; i++) {
    settings.clusters.push_back(i % 15);
  }
  const yarf::ForestModel model(data, settings, {}, {}, yarf::tree_seeds(9, 20), 9);
  yarf::TuneOptions options = small_grid();
  options.first_trees = 20;  // one round
  const yarf::Tuning tuning = yarf::tune(model, options, 2, ignore, no_poll);

  const std::vector<int> order = yarf::validation_order(data.n, options.seed, settings.clusters);
  const int half = yarf::validation_size(order, settings.clusters, data.n / 2);
  std::vector<std::vector<double>> errors(2);
  for (const auto& [mtry, nodesize] : options.grid) {
    yarf::Refit change;
    change.mtry = mtry;
    change.nodesize = nodesize;
    int num_outputs = 0;
    const std::vector<double> y_hat = model.refit(change, 1, no_poll)->predict_out_of_bag(1, no_poll, &num_outputs);
    double sum[2] = {0, 0};
    int num[2] = {0, 0};
    for (int k = 0; k < data.n; k++) {
      const int i = order[k], part = k < half ? 0 : 1;
      if (!yarf::is_missing(y_hat[i])) {
        sum[part] += (y_hat[i] - data.y[i]) * (y_hat[i] - data.y[i]);
        num[part]++;
      }
    }
    errors[0].push_back(sum[0] / num[0]);
    errors[1].push_back(sum[1] / num[1]);
  }
  const auto lowest = [](const std::vector<double>& e) { return std::min_element(e.begin(), e.end()) - e.begin(); };
  const double judged = errors[1][lowest(errors[0])] + errors[0][lowest(errors[1])];
  CHECK(tuning.optimism == Catch::Approx(std::max(0.0, (judged - errors[0][tuning.best] - errors[1][tuning.best]) / 2)));
  CHECK(tuning.optimism > 0);
}

TEST_CASE("tuning keeps the default unless something is clearly better") {
  int num_default = 0;
  for (int seed = 0; seed < 20; seed++) {
    yarf::TrainingData noise = example_data(80, 8, 0, 100 + seed);
    yarf::Random rng(seed);
    for (int i = 0; i < 80; i++) {
      noise.y[i] = rng.rand();  // nothing to find
    }
    const auto model = example_forest(noise, 40, 1, false);
    yarf::TuneOptions options = small_grid();
    options.first_is_default = true;
    const yarf::Tuning tuning = yarf::tune(*model, options, 1, ignore, no_poll);
    CHECK(tuning.candidates[0].num_trees == 20);  // it was there until the end
    num_default += tuning.best == 0;
  }
  CHECK(num_default >= 6);
  // but a much better one wins
  yarf::TrainingData data = example_data(300, 8);
  const auto model = example_forest(data, 40, 1, false);
  yarf::TuneOptions options;
  options.grid = {{1, 100}, {8, 5}, {4, 5}};
  options.first_is_default = true;
  CHECK(yarf::tune(*model, options, 1, ignore, no_poll).best != 0);
}

TEST_CASE("tuning with convergence stops when the best forest has converged") {
  const auto model = example_forest(data_to_tune(), 2000, 1, false);
  yarf::TuneOptions options = small_grid();
  options.tolerance = 0.005;
  const yarf::Tuning tuning = yarf::tune(*model, options, 1, ignore, no_poll);
  CHECK(tuning.model->converged());
  CHECK(tuning.model->progress() >= 30);
  CHECK(tuning.model->progress() < 2000);
  CHECK(tuning.model->convergence().gap <= 0.005);
  const std::size_t usual_memory = yarf::max_tuning_memory;
  yarf::max_tuning_memory = 0;
  CHECK(yarf::tune(*model, options, 3, ignore, no_poll).model->progress() == tuning.model->progress());
  yarf::max_tuning_memory = usual_memory;
  // only the number of trees
  options.grid = {{2, 5}};
  const yarf::Tuning trees = yarf::tune(*model, options, 1, ignore, no_poll);
  CHECK(trees.model->converged());
  CHECK(trees.optimism == 0);
  const auto usual = example_forest(data_to_tune(), 2000, 1, true, 0.005);
  yarf::TuneOptions as_there = options;
  as_there.grid = {{1, 5}};
  CHECK(yarf::tune(*model, as_there, 1, ignore, no_poll).model->progress() == usual->progress());
}

TEST_CASE("tuning uses custom functions, and refuses what it cannot compare") {
  const auto model = example_forest(data_to_tune(), 30, 1, false);
  model->set_hooks([](yarf::Hooks& hooks) { hooks.oob_cost = &absolute_error; });
  const yarf::Tuning tuning = yarf::tune(*model, small_grid(), 2, ignore, no_poll);
  CHECK(tuning.error == Catch::Approx(yarf::oob_summary(*tuning.model, 0, nullptr, false, 1, no_poll).mae));
  yarf::TuneOptions options = small_grid();
  options.grid = {};
  CHECK_THROWS(yarf::tune(*model, options, 1, ignore, no_poll));
  options.grid = {{9, 1}, {1, 1}};
  CHECK_THROWS(yarf::tune(*model, options, 1, ignore, no_poll));
  // no row is out of bag
  std::vector<int> all(50);
  for (int i = 0; i < 50; i++) {
    all[i] = i;
  }
  yarf::ForestModel in_bag(example_data(50, 8), yarf::Settings(), std::vector<std::vector<int>>(30, all), {}, std::vector<std::int64_t>(30, 1), 1);
  CHECK_THROWS(yarf::tune(in_bag, small_grid(), 1, ignore, no_poll));
  struct Interrupted {};
  CHECK_THROWS_AS(yarf::tune(*model, small_grid(), 1, [](int trees, int) { if (trees == 10) throw Interrupted(); }, no_poll), Interrupted);
}
