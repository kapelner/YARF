// The tables of the plots that look at a whole forest: where and how early features are split, and what the forest predicts. See yarf_plots.h
#ifndef YARF_FOREST_PLOTS_H
#define YARF_FOREST_PLOTS_H

#include "yarf_plots.h"

namespace yarf {

// --- Where a feature is split ---

struct SplitValues {
  // Bars from left to right. Of a number, or a factor whose levels are ordered: the bins with their numbers of splits. Of any other factor there is a bar for each level, with the number of splits that send it left,
  // or that ask for it if the factor has a 0/1 column for each level.
  std::vector<double> left, right;
  std::vector<int> count;
  std::vector<double> x_marks;       // of a factor: the places of its levels, 1, 2, ..., for the axis
  std::vector<std::string> x_names;  // and their names
  bool turn_names = false;           // are they too long to be written beside each other?
  int num_splits = 0;                // the splits by a value or level. Not among them:
  int num_missing = 0;               // splits on whether the value is missing
  int num_custom = 0;                // custom splits, whose cutoffs are not known
  int num_infinite = 0;              // cutoffs that are infinite, as next to infinite values
  Limits x_limits, y_limits;
  Labels labels;
};
// Of all trees that there are, each split once. features: those of one column of the data, from 0. levels: its levels, if it is a factor. num_bins: about so many, with round borders; 0: 30, or fewer if there are few
// splits. Throws std::invalid_argument if there is no such feature
SplitValues split_values(ForestModel& model, const std::vector<int>& features, const std::vector<std::string>& levels, int num_bins, const std::string& name = "");

}  // namespace yarf

#endif
