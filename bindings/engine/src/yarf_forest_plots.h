// The tables of the plots that look at a whole forest: where and how early features are split, and what the forest predicts. See yarf_plots.h
#ifndef YARF_FOREST_PLOTS_H
#define YARF_FOREST_PLOTS_H

#include "yarf_data.h"
#include "yarf_oob.h"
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

// --- Out-of-bag predictions against the actual responses ---

// Two panels with the prediction along x: the actual responses (0) and the residuals, actual - predicted (1)
struct Diagnostics {
  std::vector<std::string> panels;  // what is along y
  // The observations with a prediction, one after the other in each panel
  std::vector<int> panel;
  std::vector<double> x, y;
  std::vector<double> size;  // the weight of each, 1 for the largest one; empty: all count the same
  // Or, if there are many, squares with their numbers. The more, the larger is the shade, up to 1, on a logarithmic scale. Empty squares are left out.
  std::vector<int> bin_panel, count;
  std::vector<double> left, right, bottom, top, shade;
  // Where a prediction is right: a line in each panel
  std::vector<double> from_x, from_y, to_x, to_y;
  Limits x_limits;
  std::vector<Limits> y_limits;  // of each panel. That of the first one is that of x.
  Labels labels;
};
// rows: only these (from 0), or nullptr for all. most_points: with more observations there are squares. Throws std::invalid_argument for a classification or if the predictions have several numbers.
// line: as in oob_summary()
Diagnostics oob_diagnostics(ForestModel& model, const std::vector<int>* rows, int most_points, int num_threads, const Poll& poll, bool line = false);

// The confusion matrix: a row of squares for each actual class
struct ConfusionPicture {
  std::vector<std::string> names;    // of the classes; "" where there is no space for all
  std::vector<int> actual, predicted;  // of each cell, from 0
  std::vector<int> count;
  std::vector<double> share;          // of the observations of the actual class, which is also the shade of the cell. MISSING if there are none
  std::vector<std::string> text;      // the count, and the share if there are few classes; "" if it does not fit
  double text_points = 0, name_points = 0;  // the sizes of the fonts
  bool turn_names = false;
  Labels labels;
};
// as oob_diagnostics(), for a classification with these classes. threshold: as in oob_summary()
ConfusionPicture confusion_picture(ForestModel& model, const std::vector<std::string>& classes, const std::vector<int>* rows, int num_threads, const Poll& poll,
                                   const ClassThreshold& threshold = ClassThreshold());

// --- What the forest predicts for two columns of the data, with all others fixed ---

struct BoundaryOptions {
  int first = 0, second = 1;  // the columns along x and y, from 0
  int num_cells = 100;        // along the axis of a number. Those of a factor are its levels.
  // For each column of the data a value, and whether it is given; empty: none is. Others are at their median, or most frequent level, by the weights of the observations.
  std::vector<double> at;
  std::vector<char> is_set;
  std::vector<std::string> class_names;  // of a classification
  Calibration calibration;               // of its probabilities, or of the predictions of a regression
  std::vector<double> shares;            // as in ClassThreshold: the classes come from these probabilities; empty: from the votes of the trees
  int most_points = 1000;                // of the data on top; with more observations, a random part of them. 0: none
};
struct Boundaries {
  // The cells, with their centers, borders, predictions and colors (as in TreePicture). The shade of a class is the larger, the more likely the class is: 0 if it is not more likely than others, or than its share if there are shares.
  std::vector<double> x, y, left, right, bottom, top, value, shade;
  std::vector<int> color_class;
  // Observations with their response, in the same colors. Those with a missing value are left out. At the levels of a factor, they are spread at random.
  std::vector<double> point_x, point_y, point_shade;
  std::vector<int> point_class;
  // for the axes, if they are those of factors: the places and names of the levels
  std::vector<double> x_marks, y_marks;
  std::vector<std::string> x_names, y_names;
  bool turn_names = false;  // on the x axis
  // the colors: of a regression from the lowest prediction to the highest one, otherwise of the classes
  std::vector<double> legend_shade;
  std::vector<int> legend_class;
  std::vector<std::string> legend_label;
  Limits x_limits, y_limits;
  Labels labels;
};
// training: the columns that the matrix of the features was made from, with their values. Throws std::invalid_argument if a column does not exist or has no values, or if a prediction has several numbers
Boundaries boundaries(ForestModel& model, const std::vector<DataColumn>& training, const BoundaryOptions& options, int num_threads, const Poll& poll);

// --- Importance and interactions in one picture ---

// A cell for each pair of groups of features, in the order of the groups: on the diagonal the importance of the group, elsewhere the number of splits of a feature of the one group in a daughter of a
// split of the other. ForestModel::interaction_counts() has the number of trees with such splits, which is that of all trees for most pairs if the trees are deep.
struct ImportanceMatrix {
  std::vector<std::string> names;
  std::vector<int> row, column;  // from 0
  std::vector<int> is_importance;
  std::vector<double> value;
  std::vector<double> shade;      // relative to the highest importance, 0 if it is not positive, or to the most frequent pair
  std::vector<std::string> text;  // "" if there is no space
  double text_points = 0, name_points = 0;
  bool turn_names = false;
  Labels labels;
};
// groups: of features from 0, with their names and importance, from the most important one. type and unit: those of the importance. most: only the first ones. Throws std::invalid_argument if a feature does not exist
ImportanceMatrix importance_matrix(ForestModel& model, const std::vector<std::vector<int>>& groups, const std::vector<std::string>& names, const std::vector<double>& importance,
                                   const std::string& type, const std::string& unit, int most);

}  // namespace yarf

#endif
