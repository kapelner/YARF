// Mixed-effects forests: the EM steps against direct calculations, the folds and the whole algorithm
#include "example.h"

#include "yarf_mixed.h"

#include <numeric>

#include "catch_amalgamated.hpp"

using Catch::Approx;
using namespace yarf;

namespace {

void nothing(int, const MixedIteration&) {}

// 12 clusters of 2 to 5 rows with effects that differ much
MixedOptions example_clusters(TrainingData& data) {
  MixedOptions options;
  for (int c = 0; static_cast<int>(options.clusters.size()) < data.n; c = (c + 1) % 12) {
    for (int k = 0; k < 1 + c % 4 && static_cast<int>(options.clusters.size()) < data.n; k++) {
      options.clusters.push_back(c);
    }
  }
  for (int i = 0; i < data.n; i++) {
    data.y[i] += (options.clusters[i] % 5) - 2;
  }
  return options;
}

}  // namespace

TEST_CASE("one EM step for random intercepts") {
  // For an intercept only, all is known in closed form: with n rows of mean m, b = D n m / (D n + s)
  const std::vector<double> e = {1, 2, 3, -1, -3, MISSING};
  MixedOptions options;
  options.clusters = {0, 0, 0, 1, 1, 1};
  RandomEffects effects;
  effects.covariance = {2};
  effects.residual_variance = 1;
  const MixedIteration step = mixed_em(e, options, 1, 0, effects);
  const double b0 = 2 * 3 * 2.0 / 7, b1 = 2 * 2 * -2.0 / 5;
  CHECK(effects.values[0] == Approx(b0));
  CHECK(effects.values[1] == Approx(b1));
  const double D = (b0 * b0 + 2 * 1.0 / 7 + b1 * b1 + 2 * 1.0 / 5) / 2;
  CHECK(effects.covariance[0] == Approx(D));
  // n - s tr(V^-1) = D n / (D n + s) for one random effect
  const double errors = (1 - b0) * (1 - b0) + (2 - b0) * (2 - b0) + (3 - b0) * (3 - b0) + (-1 - b1) * (-1 - b1) + (-3 - b1) * (-3 - b1);
  const double s = (errors + 6.0 / 7 + 4.0 / 5) / 5;
  CHECK(effects.residual_variance == Approx(s));
  CHECK(step.num_steps == 1);
  // |V| = s^(n - 1) (s + n D), and e'V^-1 e = |e|^2 / s - D (sum of e)^2 / (s (s + n D))
  const double deviance = 5 * std::log(2 * 3.14159265358979) + 3 * std::log(s) + std::log(s + 3 * D) + std::log(s + 2 * D) + 24 / s - D * 36 / (s * (s + 3 * D)) - D * 16 / (s * (s + 2 * D));
  CHECK(step.deviance == Approx(deviance));
  CHECK(step.gll == Approx(errors / s + (b0 * b0 + b1 * b1) / D + 2 * std::log(D) + 5 * std::log(s)));
}

TEST_CASE("EM steps never make the likelihood worse, and end") {
  TrainingData data = example_data(60, 2);
  MixedOptions options = example_clusters(data);
  options.num_slopes = 2;
  options.slopes.assign(data.X.data(), data.X.data() + 120);
  const std::vector<double> e(data.y.data(), data.y.data() + 60);
  RandomEffects effects;
  double before = mixed_em(e, options, 1, 0, effects).deviance;
  for (int step = 0; step < 50; step++) {
    const double now = mixed_em(e, options, 1, 0, effects).deviance;
    CHECK(now <= before + 1e-9);
    before = now;
  }
  CHECK(mixed_em(e, options, 100000, 1e-6, effects).num_steps < 100000);
  // no variance is negative, and no covariance too large
  for (int j = 0; j < 3; j++) {
    CHECK(effects.covariance[j * 4] >= 0);
    for (int k = 0; k < j; k++) {
      CHECK(effects.covariance[j * 3 + k] == effects.covariance[k * 3 + j]);
      CHECK(effects.covariance[j * 3 + k] * effects.covariance[j * 3 + k] <= effects.covariance[j * 4] * effects.covariance[k * 4] * (1 + 1e-9));
    }
  }
  // a covariance matrix without an inverse stays one without errors
  RandomEffects none;
  none.covariance.assign(9, 0);
  none.residual_variance = 1;
  const MixedIteration still = mixed_em(e, options, 3, 0, none);
  CHECK(none.covariance == std::vector<double>(9, 0));
  CHECK(is_missing(still.gll));
  CHECK(std::isfinite(still.deviance));
}

TEST_CASE("folds leave out rows and clusters, never both from the same cluster") {
  std::vector<int> clusters;
  for (int i = 0; i < 97; i++) {
    clusters.push_back(i < 40 ? i % 10 : i < 90 ? 10 + i % 3 : i - 77);  // 13 clusters, and 7 with one row
  }
  const MixedFolds folds = mixed_folds(clusters, 5, 9);
  std::vector<int> sizes(5, 0);
  for (int i = 0; i < 97; i++) {
    if (i >= 90) {
      CHECK(folds.of_row[i] == -1);
    } else {
      CHECK(folds.of_row[i] >= 0);
      CHECK(folds.of_row[i] != folds.of_cluster[clusters[i]]);
      sizes[folds.of_row[i]]++;
    }
  }
  for (int size : sizes) {
    CHECK(size >= 8);
  }
  // some rows of a cluster always stay: 4 rows have 4 folds
  for (int c = 0; c < 10; c++) {
    std::vector<int> of_cluster;
    for (int i = 0; i < 40; i++) {
      if (clusters[i] == c) {
        of_cluster.push_back(folds.of_row[i]);
      }
    }
    std::sort(of_cluster.begin(), of_cluster.end());
    CHECK(std::unique(of_cluster.begin(), of_cluster.end()) == of_cluster.end());
  }
  CHECK(mixed_folds(clusters, 5, 9).of_row == folds.of_row);
}

TEST_CASE("the algorithm gives the same for all numbers of threads") {
  TrainingData data = example_data(80, 3);
  MixedOptions options = example_clusters(data);
  options.num_slopes = 1;
  options.slopes.assign(data.X.data() + 80, data.X.data() + 160);
  options.num_folds = 3;
  options.max_iterations = 8;
  Settings settings;
  settings.sample_size = 80;
  std::vector<std::int64_t> seeds;
  for (int t = 0; t < 30; t++) {
    seeds.push_back(t + 5);
  }
  const ForestModel model(data, settings, {}, {}, seeds, 1);
  int num_calls = 0;
  const MixedModel one = fit_mixed(model, options, [&](int fold, const MixedIteration&) { num_calls += fold < 0 ? 1 : 0; }, 1, no_poll);
  const MixedModel three = fit_mixed(model, options, nothing, 3, no_poll);
  CHECK(num_calls == static_cast<int>(one.history.size()));
  CHECK(one.effects.values == three.effects.values);
  CHECK(one.effects.covariance == three.effects.covariance);
  CHECK(one.known_cluster == three.known_cluster);
  CHECK(one.new_cluster == three.new_cluster);
  CHECK(one.y == three.y);
  // the clusters are found
  CHECK(one.effects.covariance[0] > 0.5);

  options.clusters.assign(80, 0);
  CHECK_THROWS_AS(fit_mixed(model, options, nothing, 1, no_poll), std::invalid_argument);
  std::iota(options.clusters.begin(), options.clusters.end(), 0);
  CHECK_THROWS_AS(fit_mixed(model, options, nothing, 1, no_poll), std::invalid_argument);
}
