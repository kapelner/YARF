// The drawing of a tree with more than its rules: nodes colored by their predictions, branches as wide as their share of the observations, and the path of an observation. Without any of these,
// tree_drawing() of yarf_plots.h draws the tree. As there, a language only draws what the tables say.
#ifndef YARF_TREE_PICTURE_H
#define YARF_TREE_PICTURE_H

#include "yarf_plots.h"

namespace yarf {

struct TreePictureOptions : TreeOptions {
  bool color = false;               // by the prediction
  double branch_width = 0;          // in pixels, of a branch with all observations of the tree; 0: all lines are thin
  std::vector<double> observation;  // its p features, as the trees know them: its path is marked. Empty: none
  bool show_data = false;           // a small plot of the responses in each node
  std::vector<std::string> class_names;  // of a classification, for the predictions; empty: their numbers
};

// Pixels from the left and from the top. Leaves are at equal distances of at least TreeOptions::leaf_distance, so that no two boxes touch, and a split node is midway between its daughters. Each node is a box with its
// center at x, y. The lines run between the centers, and the boxes are drawn on top of them.
// A color is a class 1, 2, ... or 0 for numbers and unknown classes, and a shade: for numbers 0 for the lowest prediction of the tree and 1 for the highest one, for a class 1 if all observations are of it
// and 0 if they are not more than their equal share. MISSING: no color.
struct TreePicture {
  double width = 0, height = 0;
  std::vector<int> id;  // of the nodes, parents first and left before right
  std::vector<double> x, y, left, right, top, bottom;
  std::vector<double> prediction;  // of a split node what it would predict if it were a leaf; MISSING if that is not known
  std::vector<int> color_class;
  std::vector<double> shade;
  std::vector<int> on_path;  // 1: the observation gets there
  std::vector<std::string> label;  // the rule, the size and the prediction in lines, centered at x
  std::vector<double> label_y;     // the middle of its lines
  std::vector<std::string> own_value;  // of the observation, in the features of the rule; "": it is not there, or in a leaf
  std::vector<double> own_value_y;     // the middle of its lines
  std::vector<std::string> text;       // of the custom functions for printing; "" if there is none
  std::vector<double> text_x, text_y;  // its upper left corner
  // Two for each node but the root: from its parent to the side, and down
  std::vector<int> line_to;  // the row of the node
  std::vector<double> from_x, from_y, to_x, to_y, line_width;
  std::vector<int> line_on_path;
  // Below the tree, if it is colored: a square for each color, centered at x, y, with a label that begins at label_x
  struct Legend {
    std::string title;
    double title_x = 0, title_y = 0, size = 0;  // size: of a square
    std::vector<double> x, y, label_x, shade;
    std::vector<int> color_class;
    std::vector<std::string> label;
  } legend;
  // With show_data: a small plot at the lower end of each box, of the observations in the sample of the tree. At a split, they are along the feature, from the lowest to the highest value in the node, and
  // those that go left are left of the cutoff. The levels of a factor that is split in groups have a column each, those on the left first. If there is no cutoff, as with a custom split, there is a column for
  // each side. Missing values are in a strip of their own, on the side where they go.
  // Of a regression there is a point for each observation, but at most MOST_POINTS at random, with its response from the lowest one of the tree at the bottom to the highest one on top. In a leaf, and where
  // there are columns, the points are spread sideways at random.
  static constexpr int MOST_POINTS = 200;
  std::vector<double> panel_left, panel_right, panel_top, panel_bottom;  // of the plot in each node, in white
  std::vector<int> point_node;  // the row of the node
  std::vector<double> point_x, point_y;
  // Of a classification there are bars with a part for each class, as high as the weights of its observations, relative to the highest bar of the node. In a leaf, there is one bar from left to right with the
  // shares of the classes.
  std::vector<int> bar_node, bar_class;
  std::vector<double> bar_left, bar_right, bar_top, bar_bottom;
  // Lines: 0 for the axis, 1 for the cutoff, 2 for what the daughters, or the leaf, predict
  std::vector<int> mark_node, mark_kind;
  std::vector<double> mark_from_x, mark_from_y, mark_to_x, mark_to_y;
  std::string note;  // below the tree: what these plots show
  double note_x = 0, note_y = 0;
};
// of tree t (from 0), which must be completed. Throws std::invalid_argument unless the observation has p features
TreePicture tree_picture(ForestModel& model, int t, const TreePictureOptions& options);

// About how many pixels a line of text takes: with the widths of the characters of Arial, times character_width / 4.2 for other fonts
double text_width(const std::string& text, const TreeOptions& options);

}  // namespace yarf

#endif
