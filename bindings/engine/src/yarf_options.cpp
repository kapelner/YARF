// Defaults, seeds and samples: see yarf_options.h
#include "yarf_forest.h"

#include "yarf_options.h"

namespace yarf {

int default_mtry(int p, bool is_a_regression) {
  return std::max(1, is_a_regression ? p / 3 : static_cast<int>(std::sqrt(static_cast<double>(p))));
}

int default_nodesize(bool is_a_regression) { return is_a_regression ? 5 : 1; }

namespace {

// the values in ascending order, each once, but with `first` before the others
std::vector<int> with_first(std::vector<int> values, int first) {
  std::sort(values.begin(), values.end());
  values.erase(std::unique(values.begin(), values.end()), values.end());
  values.erase(std::remove(values.begin(), values.end(), first), values.end());
  values.insert(values.begin(), first);
  return values;
}

}  // namespace

std::vector<int> mtrys_to_try(int p, bool is_a_regression) {
  std::vector<int> values = {std::max(1, static_cast<int>(std::sqrt(static_cast<double>(p))))};
  for (double part : {0.1, 0.2, 1 / 3.0, 0.5, 0.75, 1.0}) {
    values.push_back(std::max(1, static_cast<int>(part * p + 1e-9)));
  }
  return with_first(values, default_mtry(p, is_a_regression));
}

std::vector<int> nodesizes_to_try(int n, bool is_a_regression) {
  std::vector<int> values;
  for (int value : {1, 5, 10, 20, 40, 80}) {
    if (value == 1 || value <= n / 5) {
      values.push_back(value);
    }
  }
  return with_first(values, default_nodesize(is_a_regression));
}

std::vector<double> sample_fractions_to_try(int num_trees) {
  std::vector<double> values = {1};
  for (double value : {0.2, 0.3, 0.5, 0.7, 1.5, 2.0}) {
    // a row should be out of bag for as many trees as it is in the first round of the race, with 25 trees and a fraction of 1
    if (value <= 1 || num_trees * std::exp(-value) >= 25 * std::exp(-1.0)) {
      values.push_back(value);
    }
  }
  return values;
}

std::vector<int> max_leaves_to_try(int n) {
  std::vector<int> values = {0};
  for (int value = 8; value <= n / 5; value *= 2) {
    values.push_back(value);
  }
  return values;
}

// They have 53 bits, so that a double (all that R has) holds them exactly. The seed is mixed first, so that the trees of
// models with neighboring seeds have nothing in common.
std::vector<std::int64_t> tree_seeds(std::int64_t seed, int num_trees) {
  std::uint64_t state = static_cast<std::uint64_t>(seed);
  state = split_mix(state);
  std::vector<std::int64_t> seeds(num_trees);
  for (std::int64_t& tree_seed : seeds) {
    tree_seed = static_cast<std::int64_t>(split_mix(state) >> 11);
  }
  return seeds;
}

Random sampling_rng(std::int64_t tree_seed) {
  std::uint64_t state = static_cast<std::uint64_t>(tree_seed) ^ 0x53414D504C494E47ULL;  // "SAMPLING"
  return Random(static_cast<std::int64_t>(split_mix(state)));
}

std::vector<int> bootstrap_sample(int n, int size, std::int64_t tree_seed) {
  Random rng = sampling_rng(tree_seed);
  std::vector<int> sample(size);
  for (int& row : sample) {
    row = rng.rand_int(n);
  }
  return sample;
}

namespace {

// The smallest number whose distribution function is above a uniform number. Needs exp(-mean) as p_0, so the mean must not be large.
int poisson(double mean, double p_0, Random& rng) {
  const double u = rng.rand();
  int k = 0;
  double p = p_0, cumulative = p_0;
  while (u >= cumulative) {
    p *= mean / (k + 1);
    if (cumulative + p == cumulative) {  // the rest is less than the rounding error
      break;
    }
    cumulative += p;
    k++;
  }
  return k;
}

}  // namespace

std::vector<int> poisson_bootstrap_sample(int n, int size, std::int64_t tree_seed) {
  if (n <= 0 || size <= 0) {
    throw std::invalid_argument("a Poisson bootstrap needs rows and a positive size");
  }
  Random rng = sampling_rng(tree_seed);
  const double mean = static_cast<double>(size) / n;
  // a sum of Poisson numbers is one too
  const int num_parts = static_cast<int>(std::ceil(mean / 16));
  const double mean_of_part = mean / num_parts, p_0 = std::exp(-mean_of_part);
  std::vector<int> sample;
  sample.reserve(static_cast<std::size_t>(size + 4 * std::sqrt(static_cast<double>(size))));
  while (sample.empty()) {
    for (int row = 0; row < n; row++) {
      for (int part = 0; part < num_parts; part++) {
        sample.insert(sample.end(), poisson(mean_of_part, p_0, rng), row);
      }
    }
  }
  return sample;
}

std::vector<std::vector<int>> bootstrap(int n, int size, const std::vector<std::int64_t>& tree_seeds, bool poisson) {
  std::vector<std::vector<int>> samples;
  for (std::int64_t seed : tree_seeds) {
    samples.push_back(poisson ? poisson_bootstrap_sample(n, size, seed) : bootstrap_sample(n, size, seed));
  }
  return samples;
}

std::vector<std::vector<int>> stratified_bootstrap(const std::vector<int>& positives, const std::vector<int>& negatives,
                                                   int num_positive, int num_negative,
                                                   const std::vector<std::int64_t>& tree_seeds) {
  std::vector<std::vector<int>> samples;
  for (std::int64_t seed : tree_seeds) {
    Random rng = sampling_rng(seed);
    std::vector<int> sample;
    sample.reserve(static_cast<std::size_t>(num_positive) + num_negative);
    for (int i = 0; i < num_positive; i++) {
      sample.push_back(positives[rng.rand_int(static_cast<int>(positives.size()))]);
    }
    for (int i = 0; i < num_negative; i++) {
      sample.push_back(negatives[rng.rand_int(static_cast<int>(negatives.size()))]);
    }
    samples.push_back(std::move(sample));
  }
  return samples;
}

std::vector<int> validation_order(int n, std::int64_t seed) {
  std::vector<int> order(n);
  for (int i = 0; i < n; i++) {
    order[i] = i;
  }
  std::uint64_t state = static_cast<std::uint64_t>(seed) ^ 0x56414C4944415445ULL;  // "VALIDATE": not the numbers of the trees
  Random(static_cast<std::int64_t>(split_mix(state))).shuffle(order);
  return order;
}

}  // namespace yarf
