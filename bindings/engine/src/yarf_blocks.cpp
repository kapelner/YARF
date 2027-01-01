// Samples of blocks of consecutive rows: see yarf_blocks.h
#include "yarf_forest.h"

#include "yarf_blocks.h"
#include "yarf_options.h"

namespace yarf {

std::vector<int> block_sample(int n, int size, int length, bool circular, std::int64_t tree_seed) {
  if (n < 1 || size < 1 || length < 1 || length > n) {
    throw std::invalid_argument("a sample of blocks needs a positive size, and blocks that are not longer than the data");
  }
  Random rng = sampling_rng(tree_seed);
  const std::int64_t num_blocks = std::max<std::int64_t>(1, (2 * static_cast<std::int64_t>(size) + length) / (2 * static_cast<std::int64_t>(length)));
  const int num_starts = circular ? n : n - length + 1;
  std::vector<int> sample;
  sample.reserve(static_cast<std::size_t>(num_blocks) * static_cast<std::size_t>(length));
  for (std::int64_t block = 0; block < num_blocks; block++) {
    int row = rng.rand_int(num_starts);
    for (int k = 0; k < length; k++) {
      sample.push_back(row);
      row = row + 1 == n ? 0 : row + 1;
    }
  }
  return sample;
}

void check_blocks(const Settings& settings, int n) {
  if (settings.block_length < 0 || settings.oob_gap < 0) {
    throw std::invalid_argument("the length of the blocks and the gap must not be negative");
  }
  if (settings.circular_blocks && settings.block_length == 0) {
    throw std::invalid_argument("without blocks, they cannot be circular");
  }
  if ((settings.block_length > 0 || settings.oob_gap > 0) && static_cast<std::int64_t>(std::max(1, settings.block_length)) + settings.oob_gap >= n) {
    throw std::invalid_argument("the blocks and the gap are so long that no observation could be out of bag");
  }
  if (settings.block_length > 0 && (!settings.replace || settings.poisson_bootstrap || settings.stratify_by_class || !settings.strata.empty() || !settings.clusters.empty())) {
    throw std::invalid_argument("blocks are drawn with replacement, and have neither strata nor clusters nor a Poisson bootstrap");
  }
}

void leave_gap(std::vector<char>& is_oob, int gap) {
  if (gap <= 0) {
    return;
  }
  const std::int64_t n = static_cast<std::int64_t>(is_oob.size());
  const std::vector<char> before = is_oob;
  std::int64_t last = -static_cast<std::int64_t>(gap) - 1;  // the last row that is used
  for (std::int64_t i = 0; i < n; i++) {
    last = before[static_cast<std::size_t>(i)] == 0 ? i : last;
    if (i - last <= gap) {
      is_oob[static_cast<std::size_t>(i)] = 0;
    }
  }
  std::int64_t next = n + gap;
  for (std::int64_t i = n - 1; i >= 0; i--) {
    next = before[static_cast<std::size_t>(i)] == 0 ? i : next;
    if (next - i <= gap) {
      is_oob[static_cast<std::size_t>(i)] = 0;
    }
  }
}

std::vector<int> dependent_groups(const Settings& settings, int n) {
  if (!settings.clusters.empty()) {
    return settings.clusters;
  }
  const int size = std::max(settings.block_length, settings.oob_gap);
  std::vector<int> groups;
  for (int i = 0; size > 1 && i < n; i++) {
    groups.push_back(i / size);
  }
  return groups;
}

}  // namespace yarf
