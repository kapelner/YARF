// The gap around what a tree has seen: see yarf_oob_gap.h
#include "yarf_forest.h"

#include "yarf_oob_gap.h"

namespace yarf {

void check_oob_gap(const Settings& settings, int n) {
  if (settings.oob_gap < 0) {
    throw std::invalid_argument("the gap around the observations of a tree must not be negative");
  }
  if (settings.oob_gap > 0 && settings.oob_gap >= n - 1) {
    throw std::invalid_argument("the gap is so long that no observation could be out of bag");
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
  std::vector<int> groups;
  for (int i = 0; settings.oob_gap > 0 && i < n; i++) {
    groups.push_back(static_cast<int>(i / (static_cast<std::int64_t>(settings.oob_gap) + 1)));
  }
  return groups;
}

}  // namespace yarf
