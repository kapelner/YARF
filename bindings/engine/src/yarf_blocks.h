// Samples of blocks of consecutive rows, for observations in the order of time, and what is out of bag then
#ifndef YARF_BLOCKS_H
#define YARF_BLOCKS_H

#include "yarf_forest.h"

namespace yarf {

// About `size` of the rows 0, ..., n - 1: round(size / length) blocks of `length` rows that follow each other, but at least one, drawn with replacement. The first row of a block is one of 0, ..., n - length, all
// equally likely (the moving block bootstrap), or with `circular` any row, where row 0 comes after the last one. With length = 1 it is bootstrap_sample(). Goehry, Yan, Goude, Massart and Poggi (2023), Random forests
// for time series, https://www.ine.pt/revstat/pdf/Randomforestsfortimeseries.pdf, section 2.1. Their third way, blocks that do not overlap, is that of Settings::clusters, if these are the blocks.
std::vector<int> block_sample(int n, int size, int length, bool circular, std::int64_t tree_seed);

// Throws std::invalid_argument if Settings::block_length, circular_blocks and oob_gap make no sense for n rows, or with the other ways to draw samples
void check_blocks(const Settings& settings, int n);

// Sets is_oob to 0 for all rows that are at most `gap` rows before or after one for which it is 0
void leave_gap(std::vector<char>& is_oob, int gap);

// Which rows must stay together when the data are divided at random, as for the halves of the tuning: the clusters, or groups of rows that follow each other, as many as are in a block or in the gap, whichever is more.
// 0, 1, ... for each row; empty if each row is on its own.
std::vector<int> dependent_groups(const Settings& settings, int n);

}  // namespace yarf

#endif
