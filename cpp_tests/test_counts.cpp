// Counts with many zeros: the Poisson distribution without zeros, rates with exposures, and errors, against direct calculations
#include "yarf_counts.h"
#include "yarf_math.h"
#include "yarf_oob.h"
#include "yarf_options.h"

#include "example.h"

#include "catch_amalgamated.hpp"

using namespace yarf;
using Catch::Approx;
using Catch::Matchers::ContainsSubstring;

namespace {

// Counts above zero that rise with x_0, and exposures
struct Example {
  TrainingData data;
  PositiveCounts counts;
};
Example example(int n, bool weighted) {
  Example e;
  e.data = example_data(n, 3);
  Random rng(3);
  for (int i = 0; i < n; i++) {
    e.counts.counts.push_back(1 + static_cast<double>(static_cast<int>(4 * rng.rand() * (1 + e.data.X(i, 0)))));
    e.counts.exposures.push_back(0.25 * (1 + rng.rand_int(12)));
    if (weighted) {
      e.counts.weights.push_back(rng.rand_int(3));  // also 0
    }
    e.data.y[i] = e.counts.counts.back() / e.counts.exposures.back();
    e.data.weights.push_back(e.counts.exposures.back() * (weighted ? e.counts.weights.back() : 1));
  }
  return e;
}

std::unique_ptr<ForestModel> forest(const TrainingData& data, const std::vector<int>& clusters = {}, int num_threads = 2) {
  Settings s;
  s.mtry = 2;
  s.nodesize = 5;
  s.split_rule = SplitRule::POISSON;
  s.sample_size = data.n;
  s.clusters = clusters;
  std::unique_ptr<ForestModel> model(new ForestModel(data, s, {}, {}, tree_seeds(5, 25), 5));
  model->build(num_threads);
  model->wait(no_poll);
  return model;
}

// the logarithm of the likelihood without its constants
double likelihood(const WeightedCounts& c, double rate) {
  double sum = 0;
  for (std::size_t i = 0; i < c.weights.size(); i++) {
    const double z = c.exposures[i] * rate;
    sum += c.weights[i] * (c.counts[i] * std::log(z) - z - std::log1p(-std::exp(-z)));
  }
  return sum;
}

}  // namespace

TEST_CASE("the mean of a Poisson number that is not zero, and its inverse") {
  CHECK(truncated_poisson_mean(0) == 1);
  for (double z : {1e-12, 1e-6, 0.01, 0.2, 0.24999, 0.25, 0.3, 1.0, 5.0, 40.0, 1000.0}) {
    CHECK(truncated_poisson_mean(z) == Approx(z / -std::expm1(-z)).epsilon(1e-14));
  }
  for (double z : {1e-4, 0.01, 0.2, 0.3, 1.0, 5.0, 40.0, 1000.0}) {
    CHECK(truncated_poisson_rate(truncated_poisson_mean(z)) == Approx(z).epsilon(1e-10));
  }
  CHECK(truncated_poisson_rate(1.0) == 0);
  CHECK(truncated_poisson_rate(0.5) == 0);
  CHECK(is_missing(truncated_poisson_rate(MISSING)));
  CHECK(is_missing(truncated_poisson_mean(MISSING)));
}

TEST_CASE("the rate with the largest likelihood") {
  const WeightedCounts c{{1, 2, 0.5, 1}, {1, 3, 7, 2}, {0.5, 1, 4, 2.5}};
  const double rate = truncated_poisson_rate(c);
  double sum = 0;
  for (std::size_t i = 0; i < 4; i++) {
    sum += c.weights[i] * (c.counts[i] - truncated_poisson_mean(c.exposures[i] * rate));
  }
  CHECK(std::abs(sum) < 1e-12);
  for (double other : {0.5, 0.9, 0.99, 1.01, 1.1, 2.0}) {
    CHECK(likelihood(c, rate) > likelihood(c, other * rate));
  }
  CHECK(truncated_poisson_rate(WeightedCounts{{1, 1}, {1, 1}, {0.1, 5}}) == 0);  // nothing says that there are more
  CHECK(is_missing(truncated_poisson_rate(WeightedCounts{})));
  CHECK(is_missing(truncated_poisson_rate(WeightedCounts{{0}, {3}, {1}})));
  // without exposures, that of the mean
  CHECK(truncated_poisson_rate(WeightedCounts{{1, 3}, {1, 5}, {}}) == Approx(truncated_poisson_rate(4.0)).epsilon(1e-13));
}

TEST_CASE("rates with exposures come from the leaves") {
  for (bool weighted : {false, true}) {
    const Example e = example(60, weighted);
    const std::vector<int> clusters = [] {
      std::vector<int> c;
      for (int i = 0; i < 60; i++) {
        c.push_back(i % 20);
      }
      return c;
    }();
    for (const std::vector<int>& of : {std::vector<int>(), clusters}) {
      const std::unique_ptr<ForestModel> model = forest(e.data, of);
      std::vector<int> all(60);
      for (int i = 0; i < 60; i++) {
        all[i] = i;
      }
      std::vector<int> without = positives_to_leave_out(60, all, of);
      without[7] = -1;  // all trees
      std::vector<double> means;
      const std::vector<double> rates = rates_above_zero(*model, e.counts, e.data.X.data(), 60, without, e.counts.exposures, &means, 3, no_poll);
      std::vector<int> ids(60 * 25);
      model->predict_node_ids(e.data.X.data(), 60, false, ids.data(), 1, no_poll);
      for (int i = 0; i < 60; i++) {
        WeightedCounts c;
        for (int t = 0; t < 25; t++) {
          const std::vector<int>& sample = model->sample_of(t);
          if (i != 7 && std::any_of(sample.begin(), sample.end(), [&](int row) { return row == i || (!of.empty() && of[row] == of[i]); })) {
            continue;
          }
          std::vector<int> neighbors;  // each as often as it is in the sample
          double total = 0;
          for (int row : sample) {
            if (ids[t * 60 + row] == ids[t * 60 + i]) {
              neighbors.push_back(row);
              total += weighted ? e.counts.weights[row] : 1;
            }
          }
          for (int row : neighbors) {
            c.weights.push_back(total > 0 ? (weighted ? e.counts.weights[row] : 1) / total : 1.0 / neighbors.size());
            c.counts.push_back(e.counts.counts[row]);
            c.exposures.push_back(e.counts.exposures[row]);
          }
        }
        if (c.weights.empty()) {
          CHECK(is_missing(rates[i]));
          continue;
        }
        const double direct = truncated_poisson_rate(c);
        CHECK(rates[i] == Approx(direct).epsilon(1e-9).margin(1e-9));
        CHECK(means[i] == Approx(truncated_poisson_mean(e.counts.exposures[i] * direct)).epsilon(1e-9));
      }
      CHECK(rates_above_zero(*model, e.counts, e.data.X.data(), 60, without, e.counts.exposures, nullptr, 1, no_poll) == rates);
    }
  }
}

TEST_CASE("exposures that are all the same do not matter, and without them the forest predicts") {
  Example e = example(60, false);
  e.counts.exposures.assign(60, 1);
  e.data.weights.clear();
  for (int i = 0; i < 60; i++) {
    e.data.y[i] = e.counts.counts[i];
  }
  const std::unique_ptr<ForestModel> model = forest(e.data);
  std::vector<double> means, of_forest;
  const std::vector<double> with = rates_above_zero(*model, e.counts, e.data.X.data(), 60, {}, {}, &means, 2, no_poll);
  const std::vector<double> none = rates_above_zero(*model, PositiveCounts(), e.data.X.data(), 60, {}, {}, &of_forest, 2, no_poll);
  CHECK(of_forest == model->predict(e.data.X.data(), 60, 1, no_poll));
  for (int i = 0; i < 60; i++) {
    CHECK(with[i] == Approx(none[i]).epsilon(1e-9).margin(1e-9));
    CHECK(means[i] == Approx(of_forest[i]).epsilon(1e-9));
  }
  // out of bag
  std::vector<int> all(60);
  for (int i = 0; i < 60; i++) {
    all[i] = i;
  }
  rates_above_zero(*model, PositiveCounts(), e.data.X.data(), 60, positives_to_leave_out(60, all, {}), {}, &of_forest, 2, no_poll);
  const std::vector<double> out_of_bag = model->predict_out_of_bag(1, no_poll);
  for (int i = 0; i < 60; i++) {
    CHECK((of_forest[i] == out_of_bag[i] || (is_missing(of_forest[i]) && is_missing(out_of_bag[i]))));
  }
}

TEST_CASE("which trees a row must not have") {
  CHECK(positives_to_leave_out(5, {1, 4}, {}) == std::vector<int>{-1, 0, -1, -1, 1});
  const std::vector<int> found = positives_to_leave_out(5, {1, 4}, {0, 0, 1, 2, 2});  // a zero is in the cluster of row 1, another one alone, and one with row 4
  CHECK(found == std::vector<int>{0, 0, -1, 1, 1});
}

TEST_CASE("errors of counts") {
  const std::vector<double> y{0, 0, 1, 3, 25}, exposures{1, 2, 0.5, 1, 4}, weights{1, 2, 1, 0.5, 1};
  const std::vector<double> zero{0.5, 0.25, 0.75, 0.125, 0.5}, rates{1, 0.5, 2, 4, 5};
  std::vector<double> above;
  for (int i = 0; i < 5; i++) {
    above.push_back(truncated_poisson_mean(rates[i] * exposures[i]));
  }
  const CountPredictions two = zero_altered_predictions(zero, rates, above, exposures), one = poisson_predictions(rates, exposures);
  double total = 0, counts = 0, time = 0;
  for (int i = 0; i < 5; i++) {
    total += weights[i];
    counts += weights[i] * y[i];
    time += weights[i] * exposures[i];
    const double z = rates[i] * exposures[i];
    CHECK(two.means[i] == Approx((1 - zero[i]) * z / (1 - std::exp(-z))));
    CHECK(two.excess[i] == Approx(std::max(0.0, (zero[i] - std::exp(-z)) / (1 - std::exp(-z)))));
    CHECK(one.means[i] == Approx(z));
    CHECK(one.zero[i] == Approx(std::exp(-z)));
  }
  for (bool truncated : {true, false}) {
    const CountPredictions& p = truncated ? two : one;
    double deviance = 0, null_deviance = 0, score = 0;
    const auto unit = [](double y, double mean) { return 2 * ((y > 0 ? y * std::log(y / mean) : 0) - (y - mean)); };
    for (int i = 0; i < 5; i++) {
      const double z = rates[i] * exposures[i], poisson = std::exp(y[i] * std::log(z) - z - std::lgamma(y[i] + 1));
      deviance += weights[i] * unit(y[i], p.means[i]) / total;
      null_deviance += weights[i] * unit(y[i], exposures[i] * counts / time) / total;
      score -= weights[i] * std::log(!truncated ? poisson : y[i] == 0 ? zero[i] : (1 - zero[i]) * poisson / (1 - std::exp(-z))) / total;
    }
    const CountErrors errors = count_errors(y, exposures, p, truncated, weights);
    CHECK(errors.deviance == Approx(deviance).epsilon(1e-12));
    CHECK(errors.null_deviance == Approx(null_deviance).epsilon(1e-12));
    CHECK(errors.log_score == Approx(score).epsilon(1e-12));
    CHECK(errors.num_impossible == 0);
    CHECK(errors.num_missing == 0);
  }
}

TEST_CASE("what cannot be, and what is missing") {
  // a probability of 0 counts as LOWEST_PROBABILITY
  const CountErrors never = count_errors({2}, {}, poisson_predictions({0}, {}), false, {});
  CHECK(never.num_impossible == 1);
  CHECK(never.log_score == Approx(-std::log(LOWEST_PROBABILITY)));
  CHECK(never.deviance == Approx(2 * (std::log(2 * std::exp(-2.0)) - std::log(LOWEST_PROBABILITY))));
  // two forests: zero for sure; a rate of 0, where a 1 is possible and a 2 is not
  CHECK(count_errors({1}, {}, zero_altered_predictions({1}, {2}, {3}, {}), true, {}).num_impossible == 1);
  CHECK(count_errors({0}, {}, zero_altered_predictions({0}, {2}, {3}, {}), true, {}).num_impossible == 1);
  CHECK(count_errors({2}, {}, zero_altered_predictions({0.5}, {0}, {1}, {}), true, {}).num_impossible == 1);
  const CountErrors possible = count_errors({1}, {}, zero_altered_predictions({0.5}, {0}, {1}, {}), true, {});
  CHECK(possible.num_impossible == 0);
  CHECK(possible.log_score == Approx(std::log(2.0)));
  const CountErrors some = count_errors({1, 5}, {}, poisson_predictions({1, MISSING}, {}), false, {});
  CHECK(some.num_missing == 1);
  CHECK(some.deviance == Approx(0).margin(1e-15));
  CHECK(is_missing(count_errors({1}, {}, poisson_predictions({MISSING}, {}), false, {}).deviance));
  CHECK_THROWS_WITH(count_errors({1}, {}, poisson_predictions({-1}, {}), false, {}), ContainsSubstring("negative"));
}

TEST_CASE("logarithms of factorials") {
  for (double y : {0.0, 1.0, 2.0, 7.0, 19.0, 20.0, 21.0, 100.0, 1e6}) {
    CHECK(log_factorial(y) == Approx(std::lgamma(y + 1)).epsilon(1e-14).margin(1e-15));
  }
}
