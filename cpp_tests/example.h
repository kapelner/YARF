// Small data sets and forests for the tests
#ifndef YARF_TESTS_EXAMPLE_H
#define YARF_TESTS_EXAMPLE_H

#include "yarf_forest.h"

#include <memory>

inline void no_poll() {}

// n observations with p features; y = 3 x_0 + noise, or for num_classes > 0 a class 1, 2, ... that depends on x_0
inline yarf::TrainingData example_data(int n, int p, int num_classes = 0, int seed = 17) {
  yarf::Random rng(seed);
  yarf::TrainingData data;
  data.n = n;
  data.p = p;
  data.is_a_regression = num_classes == 0;
  data.X.resize(n, p);
  data.y.resize(n);
  data.Xother.resize(n, 0);
  for (int j = 0; j < p; j++) {
    data.feature_names.push_back("x" + std::to_string(j));
    for (int i = 0; i < n; i++) {
      data.X(i, j) = rng.rand();
    }
  }
  for (int i = 0; i < n; i++) {
    data.y[i] = num_classes == 0 ? 3 * data.X(i, 0) + 0.1 * rng.rand()
                                 : 1 + std::min(num_classes - 1, static_cast<int>(data.X(i, 0) * num_classes));
  }
  return data;
}

// Bootstrap samples, mtry = 1 and all else as by default. build: false: only prepared, so that hooks can be set. tolerance > 0: stops at convergence
inline std::unique_ptr<yarf::ForestModel> example_forest(const yarf::TrainingData& data, int num_trees, int num_threads,
                                                         bool build = true, double tolerance = 0, int seed = 100) {
  yarf::Settings settings;
  settings.nodesize = data.is_a_regression ? 5 : 1;
  settings.stop_at_convergence = tolerance > 0;
  settings.tolerance = tolerance;
  std::vector<std::vector<int>> samples(num_trees);
  std::vector<std::int64_t> seeds;
  yarf::Random rng(seed - 95);
  for (std::vector<int>& sample : samples) {
    for (int i = 0; i < data.n; i++) {
      sample.push_back(rng.rand_int(data.n));
    }
    seeds.push_back(static_cast<std::int64_t>(seeds.size()) + seed);
  }
  std::unique_ptr<yarf::ForestModel> model(new yarf::ForestModel(data, settings, samples, {}, seeds, 1));
  if (build) {
    model->build(num_threads);
    model->wait(no_poll);
  }
  return model;
}

#endif
