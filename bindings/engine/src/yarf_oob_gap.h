// What is out of bag for observations in the order of time: only what is far enough from all that a tree has seen
#ifndef YARF_OOB_GAP_H
#define YARF_OOB_GAP_H

#include "yarf_forest.h"

namespace yarf {

// Throws std::invalid_argument if Settings::oob_gap makes no sense for n rows
void check_oob_gap(const Settings& settings, int n);

// Sets is_oob to 0 for all rows that are at most `gap` rows before or after one for which it is 0
void leave_gap(std::vector<char>& is_oob, int gap);

// Which rows must stay together when the data are divided at random, as for the halves of the tuning: the clusters, or with a gap but no clusters, groups of oob_gap + 1 rows that follow each other.
// 0, 1, ... for each row; empty if each row is on its own.
std::vector<int> dependent_groups(const Settings& settings, int n);

}  // namespace yarf

#endif
