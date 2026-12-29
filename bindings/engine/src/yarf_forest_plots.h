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

// --- How early a feature is used ---

// A horizontal bar for each group of features, the earliest first, made of parts: the number of trees whose first split of the group is at a depth, where the root has 1
struct FirstDepths {
  std::vector<std::string> names;
  // The mean over the trees. In a tree that never splits the group it is the depth of the deepest leaf, one more than a split could have (Ishwaran, Kogalur, Gorodeski, Minn and Lauer 2010, High-dimensional variable
  // selection for survival data, https://doi.org/10.1198/jasa.2009.tm08622)
  std::vector<double> mean;
  std::vector<std::string> mean_text;  // of the same, to be written at text_x
  double text_x = 0;
  // The parts, from left to right. depth: a place in depth_names, from 0
  std::vector<int> row, depth;
  std::vector<int> count;         // of trees
  std::vector<double> low, high;  // where the part begins and ends
  std::vector<std::string> depth_names;  // "1", "2", ..., the last ones together, and "never"
  std::vector<double> depth_shades;      // of a color, from 1 for the root. MISSING: never
  Limits x_limits;
  Labels labels;
};
// Of all trees that there are. groups: of features from 0, one for each name. most: so many bars. Throws std::invalid_argument if a feature does not exist
FirstDepths first_depths(ForestModel& model, const std::vector<std::vector<int>>& groups, const std::vector<std::string>& names, int most);

}  // namespace yarf

#endif
