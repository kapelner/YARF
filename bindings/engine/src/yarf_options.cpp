// Defaults, seeds and samples: see yarf_options.h
#include "yarf_forest.h"

#include "yarf_blocks.h"
#include "yarf_math.h"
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
  for (double part : {0.01, 0.03, 0.1}) {
    const int value = static_cast<int>(std::nearbyint(part * n));
    if (value >= 120) {  // else too close to 80
      values.push_back(value);
    }
  }
  return with_first(values, default_nodesize(is_a_regression));
}

std::vector<double> sample_fractions_to_try(int num_trees) {
  std::vector<double> values = {1};
  for (double value : {0.2, 0.3, 0.5, 0.7, 1.5, 2.0}) {
    // a row should be out of bag for as many trees as it is in the first round of the race, with 25 trees and a fraction of 1
    if (value <= 1 || num_trees * exp_of(-value) >= 25 * exp_of(-1)) {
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

std::vector<int> max_depths_to_try() { return {0, 3, 5, 8, 12, 20}; }

std::vector<int> min_leaf_sizes_to_try(int n) {
  std::vector<int> values = {1};
  for (int value : {3, 5, 10, 20, 40}) {
    if (value <= n / 10) {
      values.push_back(value);
    }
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
// u: this uniform number
int poisson(double mean, double p_0, double u) {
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
  const double mean_of_part = mean / num_parts, p_0 = exp_of(-mean_of_part);
  std::vector<int> sample;
  sample.reserve(static_cast<std::size_t>(size + 4 * std::sqrt(static_cast<double>(size))));
  while (sample.empty()) {
    for (int row = 0; row < n; row++) {
      for (int part = 0; part < num_parts; part++) {
        sample.insert(sample.end(), poisson(mean_of_part, p_0, rng.rand()), row);
      }
    }
  }
  return sample;
}

std::vector<int> numbered_bootstrap_sample(const std::vector<int>& numbers, int n, int size, std::int64_t tree_seed) {
  if (n <= 0 || size <= 0) {
    throw std::invalid_argument("a Poisson bootstrap needs rows and a positive size");
  }
  const double mean = static_cast<double>(size) / n;
  const int num_parts = static_cast<int>(std::ceil(mean / 16));
  const double mean_of_part = mean / num_parts, p_0 = exp_of(-mean_of_part);
  Random rng = sampling_rng(tree_seed);
  std::vector<int> sample;
  sample.reserve(static_cast<std::size_t>(size + 4 * std::sqrt(static_cast<double>(size))));
  while (sample.empty()) {
    const std::uint64_t base = rng.next();
    for (int row = 0; row < n; row++) {
      std::uint64_t state = base + static_cast<std::uint64_t>(numbers.empty() ? row : numbers[static_cast<std::size_t>(row)]) * 0xD1342543DE82EF95ULL;
      state = split_mix(state);  // so that the numbers of a row are not those of the next one
      for (int part = 0; part < num_parts; part++) {
        sample.insert(sample.end(), poisson(mean_of_part, p_0, static_cast<double>(split_mix(state) >> 11) * 0x1.0p-53), row);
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

void check_groups(const std::vector<int>& groups, int n, const std::string& what) {
  if (groups.size() != static_cast<std::size_t>(n) || std::any_of(groups.begin(), groups.end(), [n](int group) { return group < 0 || group >= n; })) {
    throw std::invalid_argument(what + " must be a number from 0 for each observation");
  }
}

namespace {

// part / n of size, rounded, but at least 1. In whole numbers, so that it is the same everywhere.
int share_of(int size, int part, int n) {
  return static_cast<int>(std::max<std::int64_t>(1, (2 * static_cast<std::int64_t>(size) * part + n) / (2 * static_cast<std::int64_t>(n))));
}

// adds `size` of the numbers in `from` to `sample`
void draw_from(std::vector<int> from, int size, bool replace, Random& rng, std::vector<int>& sample) {
  const int num = static_cast<int>(from.size());
  for (int k = 0; k < size; k++) {
    if (replace) {
      sample.push_back(from[rng.rand_int(num)]);
    } else {  // the first steps of a Fisher-Yates shuffle
      std::swap(from[k], from[k + rng.rand_int(num - k)]);
      sample.push_back(from[k]);
    }
  }
}

std::vector<int> numbers_below(int n) {
  std::vector<int> numbers(n);
  for (int i = 0; i < n; i++) {
    numbers[i] = i;
  }
  return numbers;
}

}  // namespace

Sampler::Sampler(const TrainingData& data, const Settings& settings)
    : n_(data.n), size_(settings.sample_size), replace_(settings.replace), poisson_(settings.poisson_bootstrap), whole_groups_(!settings.clusters.empty()),
      block_length_(settings.block_length), circular_blocks_(settings.circular_blocks),
      numbered_(settings.poisson_bootstrap && settings.draws_by_node) {
  if (numbered_) {
    row_numbers_ = settings.row_numbers;
  }
  check_blocks(settings, n_);
  const bool has_strata = settings.stratify_by_class || !settings.strata.empty();
  if (!settings.stratum_sizes.empty() && !has_strata) {
    throw std::invalid_argument("the sizes of the strata need strata");
  }
  if (whole_groups_ && has_strata) {
    throw std::invalid_argument("samples cannot have both strata and clusters");
  }
  if (poisson_ && (!replace_ || whole_groups_ || has_strata)) {
    throw std::invalid_argument("a Poisson bootstrap draws each row independently of the others, so it has neither strata nor clusters, and rows can come more than once");
  }
  if (!replace_ && size_ > n_) {
    throw std::invalid_argument("a sample without replacement cannot have more than the " + std::to_string(n_) + " observations");
  }
  if (!whole_groups_ && !has_strata) {
    return;
  }
  std::vector<int> group = whole_groups_ ? settings.clusters : settings.strata;
  if (settings.stratify_by_class) {
    const double MAX_CLASS = 1e5;
    if (data.is_a_regression || std::any_of(data.y.begin(), data.y.end(), [&](double y) { return !(y >= 1 && y <= MAX_CLASS); })) {
      throw std::invalid_argument("only the classes 1, 2, ... of a classification, without missing ones, can be strata");
    }
    group.assign(data.y.begin(), data.y.end());
    std::for_each(group.begin(), group.end(), [](int& g) { g--; });
  } else {
    check_groups(group, n_, whole_groups_ ? "a cluster" : "a stratum");
  }
  // a class may have no observations
  groups_.resize(std::max(settings.stratum_sizes.size(), static_cast<std::size_t>(num_groups(group))));
  if (!settings.stratum_sizes.empty() && settings.stratum_sizes.size() != groups_.size()) {
    throw std::invalid_argument("each stratum needs a size");
  }
  for (int i = 0; i < n_; i++) {
    groups_[group[i]].push_back(i);
  }
  if (whole_groups_) {
    groups_.erase(std::remove_if(groups_.begin(), groups_.end(), [](const std::vector<int>& rows) { return rows.empty(); }), groups_.end());
    return;
  }
  int num_drawn = 0;
  for (std::size_t s = 0; s < groups_.size(); s++) {
    const int num = static_cast<int>(groups_[s].size());
    const int size = !settings.stratum_sizes.empty() ? settings.stratum_sizes[s] : num == 0 ? 0 : share_of(size_, num, n_);
    if (size < 0 || (size > 0 && num == 0) || (!replace_ && size > num)) {
      throw std::invalid_argument("stratum " + std::to_string(s + 1) + " has " + std::to_string(num) + " observations, which is not enough for " +
                                  std::to_string(size) + (replace_ ? "" : " without replacement"));
    }
    group_sizes_.push_back(size);
    num_drawn += size > 0 ? 1 : 0;
  }
  if (num_drawn == 0) {
    throw std::invalid_argument("no stratum has observations in the samples");
  }
}

std::vector<int> Sampler::draw(std::int64_t tree_seed) const {
  if (numbered_) {
    return numbered_bootstrap_sample(row_numbers_, n_, size_, tree_seed);
  }
  if (poisson_) {
    return poisson_bootstrap_sample(n_, size_, tree_seed);
  }
  if (block_length_ > 0) {
    return block_sample(n_, size_, block_length_, circular_blocks_, tree_seed);
  }
  if (groups_.empty() && replace_) {
    return bootstrap_sample(n_, size_, tree_seed);
  }
  Random rng = sampling_rng(tree_seed);
  std::vector<int> sample;
  if (groups_.empty()) {
    draw_from(numbers_below(n_), size_, false, rng, sample);
  } else if (whole_groups_) {
    const int num = static_cast<int>(groups_.size());
    std::vector<int> drawn;
    draw_from(numbers_below(num), share_of(size_, num, n_), replace_, rng, drawn);
    for (int g : drawn) {
      sample.insert(sample.end(), groups_[g].begin(), groups_[g].end());
    }
  } else {
    for (std::size_t s = 0; s < groups_.size(); s++) {
      draw_from(groups_[s], group_sizes_[s], replace_, rng, sample);
    }
  }
  return sample;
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

std::vector<int> validation_order(int n, std::int64_t seed, const std::vector<int>& clusters) {
  std::vector<int> order = numbers_below(clusters.empty() ? n : num_groups(clusters));
  std::uint64_t state = static_cast<std::uint64_t>(seed) ^ 0x56414C4944415445ULL;  // "VALIDATE": not the numbers of the trees
  Random(static_cast<std::int64_t>(split_mix(state))).shuffle(order);
  if (clusters.empty()) {
    return order;
  }
  std::vector<std::vector<int>> rows(order.size());
  for (int i = 0; i < n; i++) {
    rows[clusters[i]].push_back(i);
  }
  std::vector<int> by_cluster;
  by_cluster.reserve(n);
  for (int cluster : order) {
    by_cluster.insert(by_cluster.end(), rows[cluster].begin(), rows[cluster].end());
  }
  return by_cluster;
}

int validation_size(const std::vector<int>& order, const std::vector<int>& clusters, int wanted) {
  const int n = static_cast<int>(order.size());
  if (clusters.empty() || wanted <= 0 || wanted >= n) {
    return wanted;
  }
  int closest = n;  // with one cluster
  for (int size = 1; size < n; size++) {
    if (clusters[order[size - 1]] != clusters[order[size]] && (closest == n || std::abs(size - wanted) < std::abs(closest - wanted))) {
      closest = size;
    }
  }
  return closest;
}

}  // namespace yarf
