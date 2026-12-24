#include "example.h"

#include "yarf_oob.h"
#include "yarf_studies.h"

#include "catch_amalgamated.hpp"

namespace {
void first_tree_only(const double* y_hats, int, yarf::Forest&, double& result, std::string&) { result = y_hats[0]; }
void absolute_error(double y_hat, double y, double& result, std::string&) { result = std::abs(y_hat - y); }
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
  CHECK(matters.p_value == 0);
  CHECK(matters.observed > *std::max_element(matters.permuted.begin(), matters.permuted.end()));
  CHECK(yarf::permutation_test(*model, 0, false, {}, 19, 3, 1, count, no_poll).p_value == 0);  // y
  CHECK(yarf::permutation_test(*model, 0, false, {0}, 19, 3, 1, count, no_poll).permuted == matters.permuted);
}

TEST_CASE("p-values of features without influence are uniform") {
  const int num_data_sets = 200, num_permutations = 9;
  std::vector<double> counts(num_permutations + 1, 0);
  for (int d = 0; d < num_data_sets; d++) {
    const auto model = example_forest(example_data(40, 3, 0, 1000 + d), 10, 1);
    const double p = yarf::permutation_test(*model, 0, false, {1, 2}, num_permutations, d, 1, [](int) {}, no_poll).p_value;
    counts[static_cast<std::size_t>(std::lround(p * (num_permutations + 1)))]++;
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
  CHECK(yarf::permutation_test(*regression, 0, true, {0}, 19, 3, 1, [](int) {}, no_poll).p_value == 0);
  const auto classes = example_forest(example_data(100, 3, 2), 20, 1);
  CHECK(yarf::permutation_test(*classes, 2, false, {0}, 19, 3, 1, [](int) {}, no_poll).p_value == 0);
}
