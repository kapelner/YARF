// Refits, permutation tests, the ROC search, the area under a curve and interactions
#include "example.h"

#include "yarf_oob.h"
#include "yarf_options.h"
#include "yarf_studies.h"

#include "catch_amalgamated.hpp"

#include <set>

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
void fewer_rows(yarf::Tree& tree, yarf::Forest&, std::string&) { tree.bootstrap_indices.resize(50); }
void equal_weights(yarf::Tree& tree, yarf::Forest&, std::string&) { tree.weights.assign(150, 1); }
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

TEST_CASE("where a forest that is built in steps converges does not depend on the number of threads") {
  const yarf::TrainingData data = data_to_tune();
  for (int repetition = 0; repetition < 30; repetition++) {
    const auto model = example_forest(data, 2000, 1, false);
    model->build(4, 100);
    model->wait(no_poll);
    model->stop_at_convergence(true, 1);  // it has converged long ago, which the next tree tells
    model->build(4);
    model->wait(no_poll);
    CHECK(model->converged());
    CHECK(model->progress() == 101);
  }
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
    change.mtry = best.settings.mtry;
    change.nodesize = best.settings.nodesize;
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
  for (const yarf::TuneSettings& settings_to_try : options.grid) {
    yarf::Refit change;
    change.mtry = settings_to_try.mtry;
    change.nodesize = settings_to_try.nodesize;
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
  options.grid = {{1, 5, data.n, -1}, {1, 5, data.n / 2, -1}};
  CHECK_THROWS(yarf::tune(model, options, 1, ignore, no_poll));  // the size of samples of clusters
}

TEST_CASE("whether other settings are clearly better is judged by whole clusters") {
  int num_other = 0, num_kept_by_clusters_only = 0;
  for (int seed = 1; seed <= 40; seed++) {
    // each cluster has a level of its own, so its rows have similar errors
    yarf::TrainingData data = example_data(120, 4, 0, seed);
    yarf::Random rng(seed);
    yarf::Settings settings;
    settings.nodesize = 5;
    settings.sample_size = data.n;
    std::vector<double> level(12);
    for (double& l : level) {
      l = 4 * rng.rand();
    }
    for (int i = 0; i < data.n; i++) {
      settings.clusters.push_back(i % 12);
      data.y[i] += level[i % 12];
      data.weights.push_back(1 + i % 3);
    }
    const yarf::ForestModel model(data, settings, {}, {}, yarf::tree_seeds(seed, 20), seed);
    yarf::TuneOptions options;
    options.grid = {{1, 5}, {4, 20}};
    options.first_is_default = true;
    options.first_trees = options.last_trees = 20;  // one round
    options.seed = seed;
    const int best = yarf::tune(model, options, 1, ignore, no_poll).best;

    std::vector<std::vector<double>> y_hats;
    for (const yarf::TuneSettings& tried : options.grid) {
      yarf::Refit change;
      change.mtry = tried.mtry;
      change.nodesize = tried.nodesize;
      int num_outputs = 0;
      y_hats.push_back(model.refit(change, 1, no_poll)->predict_out_of_bag(1, no_poll, &num_outputs));
    }
    std::vector<double> gains, weights;
    std::vector<int> clusters;
    double sum = 0, sum_weights = 0;
    for (int i = 0; i < data.n; i++) {
      if (!yarf::is_missing(y_hats[0][i])) {
        gains.push_back(std::pow(y_hats[0][i] - data.y[i], 2) - std::pow(y_hats[1][i] - data.y[i], 2));
        weights.push_back(data.weights[i]);
        clusters.push_back(settings.clusters[i]);
        sum += weights.back() * gains.back();
        sum_weights += weights.back();
      }
    }
    const double mean = sum / sum_weights;
    std::vector<double> of_cluster(12, 0);
    double by_rows = 0, by_clusters = 0;
    for (std::size_t k = 0; k < gains.size(); k++) {
      of_cluster[clusters[k]] += weights[k] * (gains[k] - mean);
      by_rows += weights[k] * (gains[k] - mean) * (gains[k] - mean);
    }
    by_rows = std::sqrt(by_rows / sum_weights / (static_cast<double>(gains.size()) - 1));
    for (double total : of_cluster) {
      by_clusters += total * total;
    }
    by_clusters = std::sqrt(by_clusters * 12 / 11) / sum_weights;
    CHECK(best == (mean > by_clusters ? 1 : 0));
    num_other += best;
    num_kept_by_clusters_only += mean > by_rows && mean <= by_clusters ? 1 : 0;
  }
  CHECK(num_other > 0);
  CHECK(num_kept_by_clusters_only > 0);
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

namespace {
// like example_forest(), but its samples are drawn
std::unique_ptr<yarf::ForestModel> drawing_forest(const yarf::TrainingData& data, int num_trees, int sample_size = 0, int max_leaves = 0) {
  yarf::Settings settings;
  settings.nodesize = data.is_a_regression ? 5 : 1;
  settings.sample_size = sample_size > 0 ? sample_size : data.n;
  settings.max_leaves = max_leaves;
  return std::unique_ptr<yarf::ForestModel>(new yarf::ForestModel(data, settings, {}, {}, yarf::tree_seeds(7, num_trees), 1));
}

yarf::TuneOptions sizes_and_leaves(int n) {
  yarf::TuneOptions options;
  for (int size : {n, n / 5, n / 2, 2 * n}) {
    for (int leaves : {0, 4, 12}) {
      options.grid.push_back({2, 5, size, leaves});
    }
  }
  options.first_trees = 5;
  options.last_trees = 20;
  options.seed = 3;
  return options;
}

// the trees that predict a row out of bag, on average over the rows
double mean_oob_trees(yarf::ForestModel& model, int num_trees) {
  double sum = 0;
  for (int t = 0; t < num_trees; t++) {
    const std::vector<char> is_oob(model.tree(t).is_oob.begin(), model.tree(t).is_oob.end());
    sum += static_cast<double>(std::count(is_oob.begin(), is_oob.end(), 1)) / model.n();
  }
  return sum;
}
}  // namespace

TEST_CASE("a refit can have samples of another size and other limits of the leaves") {
  const yarf::TrainingData data = data_to_tune();
  yarf::Refit change;
  change.sample_size = 60;
  change.max_leaves = 6;
  const auto refit = drawing_forest(data, 30)->refit(change, 2, no_poll);
  const auto usual = drawing_forest(data, 30, 60, 6);
  usual->build(1);
  usual->wait(no_poll);
  CHECK(predictions(*refit) == predictions(*usual));
  CHECK(refit->tree(0).bootstrap_indices.size() == 60);
  CHECK(refit->shape_of(0).num_leaves <= 6);
  change = yarf::Refit();
  change.max_leaves = 0;
  CHECK(usual->refit(change, 1, no_poll)->shape_of(0).num_leaves > 6);
  CHECK(usual->refit(change, 1, no_poll)->tree(0).bootstrap_indices.size() == 60);
}

TEST_CASE("the share of trees for which a row is out of bag") {
  CHECK(yarf::oob_share(1000, 1000) == Catch::Approx(std::exp(-1)).epsilon(0.001));
  CHECK(yarf::oob_share(1000, 2000) == Catch::Approx(std::exp(-2)).epsilon(0.002));
  CHECK(yarf::oob_share(10, 0) == 1);
}

TEST_CASE("tuning the size of the samples compares out-of-bag forests of the same size") {
  for (int num_classes : {0, 3}) {
    const yarf::TrainingData data = data_to_tune(num_classes);
    const auto model = drawing_forest(data, 60);
    const yarf::TuneOptions options = sizes_and_leaves(data.n);
    const yarf::Tuning tuning = yarf::tune(*model, options, 1, ignore, no_poll);
    for (const yarf::TuneCandidate& c : tuning.candidates) {
      CHECK(c.round >= 1);
      if (c.round == 1) {  // all of them should have 5 * 37% trees out of bag
        CHECK(c.num_trees == (c.settings.sample_size == 300 ? 14 : c.settings.sample_size == 150 ? 5 : c.settings.sample_size == 75 ? 3 : 2));
      }
      yarf::Refit change;
      change.mtry = 2;
      change.nodesize = 5;
      change.sample_size = c.settings.sample_size;
      change.max_leaves = c.settings.max_leaves;
      change.num_trees = c.num_trees;
      const auto usual = model->refit(change, 2, no_poll);
      const yarf::OobSummary s = yarf::oob_summary(*usual, num_classes, nullptr, false, 1, no_poll);
      CHECK(c.error == Catch::Approx(num_classes == 0 ? s.rmse * s.rmse : s.misclassification));
      if (c.round > 1) {
        const double wanted = 5 * std::pow(2, c.round - 1) * yarf::oob_share(150, 150);
        CHECK(std::abs(mean_oob_trees(*usual, c.num_trees) / wanted - 1) < 0.2);
      }
    }
    // the forest is that of a usual fit
    const yarf::TuneSettings best = tuning.candidates[tuning.best].settings;
    const auto usual = drawing_forest(data, 60, best.sample_size, best.max_leaves);
    yarf::Refit change;
    change.mtry = 2;
    change.nodesize = 5;
    CHECK(predictions(*tuning.model) == predictions(*usual->refit(change, 1, no_poll)));
    // neither threads nor memory matter
    const std::size_t usual_memory = yarf::max_tuning_memory;
    for (std::size_t memory : {usual_memory, std::size_t(0)}) {
      yarf::max_tuning_memory = memory;
      const yarf::Tuning again = yarf::tune(*model, options, 4, ignore, no_poll);
      CHECK((again.best == tuning.best && again.error == tuning.error && again.optimism == tuning.optimism));
    }
    yarf::max_tuning_memory = usual_memory;
  }
}

TEST_CASE("samples of the same size have equally many trees") {
  const auto model = drawing_forest(data_to_tune(), 60, 90);
  yarf::TuneOptions options = sizes_and_leaves(150);
  for (yarf::TuneSettings& settings : options.grid) {
    settings.sample_size = 0;  // as in the model
  }
  options.grid.resize(3);
  const yarf::Tuning tuning = yarf::tune(*model, options, 1, ignore, no_poll);
  for (const yarf::TuneCandidate& c : tuning.candidates) {
    CHECK(c.num_trees == 5 << (c.round - 1));
  }
  CHECK(tuning.model->tree(0).bootstrap_indices.size() == 90);
}

TEST_CASE("the race has fewer trees if there are not enough for large samples") {
  const auto model = drawing_forest(data_to_tune(), 33);
  yarf::TuneOptions options;
  options.grid = {{2, 5, 150, 0}};
  options.first_is_default = true;  // so that it stays
  for (int leaves : {0, 4, 6, 8, 12, 16, 24}) {
    options.grid.push_back({2, 5, 300, leaves});
  }
  options.first_trees = 5;
  options.last_trees = 20;
  std::vector<int> steps;
  const yarf::Tuning tuning = yarf::tune(*model, options, 1, [&](int trees, int) { steps.push_back(trees); }, no_poll);
  CHECK(steps == std::vector<int>{5, 10, 12, 33});  // 12 * 2.7 = 33
  CHECK(tuning.candidates[0].num_trees == 12);
  for (const yarf::TuneCandidate& c : tuning.candidates) {
    CHECK((c.round < 3 || c.settings.sample_size == 150 || c.num_trees == 33));
  }
  options.grid[1].sample_size = 450;  // 5% of 33 trees are too few
  CHECK_THROWS_WITH(yarf::tune(*model, options, 1, ignore, no_poll), Catch::Matchers::ContainsSubstring("too few to judge"));
}

TEST_CASE("the size of samples that are given or changed cannot be tuned") {
  yarf::TuneOptions options;
  options.grid = {{2, 5, 0, 0}, {2, 5, 75, 0}};
  CHECK_THROWS_WITH(yarf::tune(*example_forest(data_to_tune(), 30, 1, false), options, 1, ignore, no_poll), Catch::Matchers::ContainsSubstring("are given"));
  const auto model = drawing_forest(data_to_tune(), 30);
  model->set_hooks([](yarf::Hooks& hooks) { hooks.prepare_tree = &fewer_rows; });
  CHECK_THROWS_WITH(yarf::tune(*model, options, 1, ignore, no_poll), Catch::Matchers::ContainsSubstring("changes the samples"));
  // but a hook that changes other things is fine
  model->set_hooks([](yarf::Hooks& hooks) { hooks.prepare_tree = &equal_weights; });
  CHECK_NOTHROW(yarf::tune(*model, options, 1, ignore, no_poll));
}

TEST_CASE("the combinations are all or a random part, and the default is the first") {
  yarf::TuneValues values;
  values.mtrys = {3, 1, 5};
  values.nodesizes = {5, 1};
  values.usual = {1, 1, 0, -1};
  const auto text = [](const std::vector<yarf::TuneSettings>& all) {
    std::vector<std::vector<int>> result;
    for (const yarf::TuneSettings& s : all) {
      result.push_back({s.mtry, s.nodesize, s.sample_size, s.max_leaves});
    }
    return result;
  };
  CHECK(text(yarf::combinations_to_try(values, 100, 1)) ==
        std::vector<std::vector<int>>{{1, 1, 0, -1}, {3, 5, 0, -1}, {1, 5, 0, -1}, {5, 5, 0, -1}, {3, 1, 0, -1}, {5, 1, 0, -1}});
  values.sample_sizes = {100, 50, 200};
  values.max_leaves = {0, 8, 16, 32};
  values.usual = {1, 1, 100, 0};
  const auto some = text(yarf::combinations_to_try(values, 20, 1));
  CHECK(some.size() == 20);
  CHECK(some[0] == std::vector<int>{1, 1, 100, 0});
  CHECK(std::set<std::vector<int>>(some.begin(), some.end()).size() == 20);
  CHECK(some == text(yarf::combinations_to_try(values, 20, 1)));
  CHECK(some != text(yarf::combinations_to_try(values, 20, 2)));
  CHECK(yarf::combinations_to_try(values, 72, 1).size() == 72);
  yarf::TuneValues both = values;  // redraw_constant is tried both ways
  both.redraw_constant = {0, 1};
  both.usual.redraw_constant = 0;
  const auto twice = yarf::combinations_to_try(both, 200, 1);
  CHECK(twice.size() == 144);
  CHECK(twice[0].redraw_constant == 0);
  CHECK(std::count_if(twice.begin(), twice.end(), [](const yarf::TuneSettings& s) { return s.redraw_constant == 1; }) == 72);
  values.usual.mtry = 4;  // not among them
  CHECK(yarf::combinations_to_try(values, 20, 1).size() == 20);
  values.mtrys.clear();
  // settings that came later: they multiply, and without values of their own they change nothing
  yarf::TuneValues more = values;
  more.mtrys = {3, 1, 5};
  more.nodesizes = {1};
  more.sample_sizes = {0};
  more.max_leaves = {-1};
  more.max_depths = {0, 3};
  more.min_leaf_sizes = {1, 5, 9};
  more.usual = {1, 1, 0, -1, -1, 0, 1};
  const auto with_more = yarf::combinations_to_try(more, 1000, 1);
  CHECK(with_more.size() == 6 * more.mtrys.size());
  CHECK((with_more[0].mtry == 1 && with_more[0].max_depth == 0 && with_more[0].min_leaf_size == 1));
  CHECK(std::count_if(with_more.begin(), with_more.end(), [](const yarf::TuneSettings& t) { return t.max_depth == 3 && t.min_leaf_size == 9; }) == static_cast<int>(more.mtrys.size()));
  CHECK_THROWS(yarf::combinations_to_try(values, 20, 1));
}

TEST_CASE("the medians of the errors for each value of a setting") {
  const double none = std::numeric_limits<double>::infinity();
  const auto medians = yarf::medians_by_value({none, 8, 8, none, 8, 16, none}, {5, 1, 4, 7, 2, yarf::MISSING, yarf::MISSING});
  REQUIRE(medians.size() == 2);
  CHECK((medians[0].value == 8 && medians[0].median == 2));
  CHECK((medians[1].value == none && medians[1].median == 6));
  CHECK_THROWS(yarf::medians_by_value({1}, {}));
}

TEST_CASE("the fast tests do not depend on the threads, and see what matters") {
  using namespace yarf;
  for (int num_classes : {0, 3}) {
    Settings settings;
    settings.sample_size = 200;
    settings.nodesize = 5;
    TrainingData data = example_data(200, 30, num_classes);
    data.weights.assign(200, 1);
    data.weights[3] = 0;
    for (int i = 0; i < 200; i++) {
      settings.clusters.push_back(i / 2);
    }
    ForestModel model(data, settings, {}, {}, tree_seeds(3, 40), 3);
    model.build(2);
    model.wait(no_poll);
    ExchangeOptions options;
    options.num_exchanges = 99;
    const PermutationTest one = tree_exchange_test(model, {0}, options, 1, no_poll), four = tree_exchange_test(model, {0}, options, 4, no_poll);
    CHECK(one.permuted == four.permuted);
    CHECK(one.observed == four.observed);
    CHECK(one.p_value == 0.01);
    CHECK(tree_exchange_test(model, {}, options, 2, no_poll).p_value <= 0.05);
    CHECK_THROWS_AS(tree_exchange_test(model, {30}, options, 1, no_poll), std::out_of_range);
    const NegativeImportances a = negative_importances_test(model, {}, 1, 1, no_poll), b = negative_importances_test(model, {}, 1, 4, no_poll);
    CHECK(a.importance == b.importance);
    CHECK(a.p_values == b.p_values);
    CHECK(a.p_values[0] == Catch::Approx(1.0 / (1 + 2 * a.num_negative + std::count(a.importance.begin(), a.importance.end(), 0.0))));
  }
  CHECK_THROWS_AS(tree_exchange_test(*example_forest(example_data(50, 2), 5, 1), {0}, ExchangeOptions(), 1, no_poll), std::invalid_argument);  // the samples were given
}

TEST_CASE("the probabilities of fair trials are those of the binomial distribution") {
  using namespace yarf;
  CHECK(fair_trials_at_least(0, 7) == 1);
  CHECK(fair_trials_at_least(7, 7) == 1.0 / 128);
  CHECK(fair_trials_at_least(2, 3) == 0.5);
  CHECK(fair_trials_at_least(8, 10) == Catch::Approx(56.0 / 1024));
  CHECK(fair_trials_at_most(1, 5) == Catch::Approx(6.0 / 32));
  CHECK(fair_trials_at_most(5, 5) == 1);
  CHECK(fair_trials_at_least(1001, 2001) == Catch::Approx(0.5));
  CHECK(fair_trials_at_least(1050, 2000) == Catch::Approx(0.01341207312014035));  // pbinom(1049, 2000, 0.5, lower.tail = FALSE) in R
}

TEST_CASE("features that matter are selected, with groups and without the threads playing a role") {
  using namespace yarf;
  const auto nothing = [](int, int, int, int) {};
  const TrainingData data = example_data(150, 8);
  const auto model = example_forest(data, 40, 2);
  SelectOptions options;
  options.max_rounds = 15;
  const Selection one = select_features(*model, options, 1, nothing, no_poll), four = select_features(*model, options, 4, nothing, no_poll);
  CHECK(one.importance == four.importance);
  CHECK(one.highest_shadow == four.highest_shadow);
  CHECK(one.decisions[0] == Selection::CONFIRMED);
  CHECK(one.hits[0] == one.rounds[0]);
  options.groups = {{0, 1}, {2}};
  CHECK(select_features(*model, options, 2, nothing, no_poll).decisions[0] == Selection::CONFIRMED);
  options.groups = {{0, 1}, {1}};
  CHECK_THROWS_AS(select_features(*model, options, 2, nothing, no_poll), std::invalid_argument);
}

TEST_CASE("sets that share paths do not depend on the threads") {
  using namespace yarf;
  TrainingData data = example_data(200, 6);
  for (int i = 0; i < data.n; i++) {
    data.y[i] = data.X(i, 0) > 0.4 && data.X(i, 1) > 0.4 ? 1 : 0;
  }
  Settings settings;
  settings.sample_size = 200;
  settings.max_leaves = 6;
  settings.mtry = 2;
  ForestModel model(data, settings, {}, {}, tree_seeds(3, 30), 3);
  model.build(2);
  model.wait(no_poll);
  InteractionOptions options;
  options.num_bootstraps = 6;
  options.num_intersections = 50;
  const StableInteractions one = stable_interactions(model, options, 1, no_poll), four = stable_interactions(model, options, 4, no_poll);
  REQUIRE(one.sets.size() == four.sets.size());
  CHECK(one.weights == four.weights);
  CHECK(one.sets[0].features == std::vector<int>{0, 1});
  CHECK(one.sets[0].stability == 1);
  for (std::size_t s = 0; s < one.sets.size(); s++) {
    CHECK(one.sets[s].features == four.sets[s].features);
    CHECK(one.sets[s].prevalence == four.sets[s].prevalence);
    CHECK(one.sets[s].by_chance > 0);
  }
  options.of_class = 1;
  CHECK_THROWS_AS(stable_interactions(model, options, 1, no_poll), std::invalid_argument);
}
