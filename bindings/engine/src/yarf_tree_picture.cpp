// The drawing of a tree with colors, widths and a path: see yarf_tree_picture.h
#include "yarf_forest.h"

#include "yarf_math.h"
#include "yarf_tree_picture.h"

#include <map>
#include <numeric>

namespace yarf {

namespace {

constexpr double LINE_HEIGHT = 1.2;  // of the size of the font
constexpr double PADDING = 6;        // pixels between the text of a box and its border
constexpr double GAP = 10;           // at least this between two boxes
constexpr int LONGEST_NAME = 28, MOST_LEVELS = 3, MOST_CLASSES_IN_LEGEND = 20;

std::vector<std::string> lines_of(const std::string& text) {
  std::vector<std::string> lines(1);
  for (char c : text) {
    if (c == '\n') {
      lines.push_back("");
    } else {
      lines.back() += c;
    }
  }
  return lines;
}

double widest_line(const std::string& text, const TreeOptions& options) {
  double widest = 0;
  for (const std::string& line : lines_of(text)) {
    widest = std::max(widest, text_width(line, options));
  }
  return widest;
}

double height_of(const std::string& text, const TreeOptions& options) {
  return text.empty() ? 0 : static_cast<double>(lines_of(text).size()) * LINE_HEIGHT * options.font_size;
}

// What each node, by its id, would predict if it were a leaf. For leaves this is what they do predict. MISSING for split nodes with a custom function for the predictions, unless their cost function has set it.
std::vector<double> predictions_of(const ForestModel& model, const Tree& tree) {
  std::vector<double> result(tree.nodes.size(), MISSING);
  const Settings& settings = model.settings();
  const bool has_default = model.current_hooks().node_assign == nullptr;
  const bool shares = !tree.is_a_regression && !settings.monotone.empty();
  std::vector<double> bounded;
  if (has_default && !settings.monotone.empty()) {
    bounded = bounded_values(*tree.root, tree.nodes.size(), settings.monotone, settings.split_rule);
  }
  std::vector<double> shrunk(tree.nodes.size(), MISSING), values(tree.nodes.size(), MISSING);
  std::vector<const Node*> todo(1, tree.root);
  while (!todo.empty()) {
    const Node& node = *todo.back();
    todo.pop_back();
    const std::size_t id = static_cast<std::size_t>(node.id);
    if (!node.is_leaf) {
      todo.push_back(node.left);
      todo.push_back(node.right);
    }
    if (node.is_leaf || !is_missing(node.y_pred)) {
      result[id] = node.y_pred;
    } else if (has_default && (tree.is_a_regression || shares)) {
      values[id] = shrunk[id] = bounded.empty() ? value_of_leaf(tree, node.indices(), settings.split_rule) : bounded[id];
      if (settings.shrink_lambda > 0 && node.parent != nullptr) {  // see yarf_leaves.h
        const std::size_t above = static_cast<std::size_t>(node.parent->id);
        shrunk[id] = shrunk[above] + (values[id] - values[above]) / (1 + settings.shrink_lambda / node.parent->nodeSize());
      }
      result[id] = shares ? vote_of_share(tree, shrunk[id]) : shrunk[id];
    } else if (has_default) {
      const VectorXd ys = node.node_ys(), weights = node.weights();
      const std::vector<double> most = weighted_modes_of(std::vector<double>(ys.data(), ys.data() + ys.size()), std::vector<double>(weights.data(), weights.data() + weights.size()));
      result[id] = most.empty() ? MISSING : most.front();
    }
  }
  return result;
}

// The texts of the nodes
class NodeTexts {
 public:
  // predictions: of the nodes by their ids
  NodeTexts(const TrainingData& data, const TreePictureOptions& options, const std::vector<double>& predictions) : data_(data), options_(options), predictions_(predictions) {}

  std::string label(const Node& node) const {
    const std::string size = "n = " + std::to_string(node.nodeSize()), prediction = prediction_of(node);
    const std::string end = prediction.empty() ? size : prediction + " (" + size + ")";
    return node.is_leaf ? end : rule(node) + "\n" + end;
  }

  std::string own_value(const Node& node) const {
    std::string result;
    for (int j : features_of(node)) {
      const double value = options_.observation[static_cast<std::size_t>(j)];
      const std::string text = is_missing(value) ? " is missing" : " = " + (data_.is_grouped(j) ? level(j, value) : short_number(value));
      result += (result.empty() ? "" : "\n") + name(j) + text;
    }
    return result;
  }

  std::string class_name(int k) const {
    return options_.class_names.empty() ? std::to_string(k) : shortened(options_.class_names[static_cast<std::size_t>(k) - 1], LONGEST_NAME);
  }

  // the class that the node predicts; 0: none
  int class_of(const Node& node) const {
    const int num_classes = static_cast<int>(options_.class_names.size());
    const double predicted = predictions_[static_cast<std::size_t>(node.id)];
    if (data_.is_a_regression || is_missing(predicted) || predicted < 1 || predicted != std::floor(predicted) || (num_classes > 0 ? predicted > num_classes : predicted > 1e6)) {
      return 0;
    }
    return static_cast<int>(predicted);
  }

 private:
  const TrainingData& data_;
  const TreePictureOptions& options_;
  const std::vector<double>& predictions_;

  std::string name(int j) const { return options_.real_names ? shortened(data_.feature_names.at(static_cast<std::size_t>(j)), LONGEST_NAME) : "X_" + std::to_string(j + 1); }

  std::string level(int j, double number) const {
    const std::vector<std::string>& levels = data_.levels[static_cast<std::size_t>(j)];
    if (!(number >= 1 && number <= static_cast<double>(levels.size()))) {
      return "a new level";
    }
    return options_.real_names ? shortened(levels[static_cast<std::size_t>(number) - 1], LONGEST_NAME) : short_number(number);
  }

  std::string prediction_of(const Node& node) const {
    const double predicted = predictions_[static_cast<std::size_t>(node.id)];
    if (is_missing(predicted)) {
      return "";
    }
    const int k = class_of(node);
    return k > 0 ? class_name(k) : short_number(predicted);
  }

  std::string rule(const Node& node) const {
    if (node.custom_split != nullptr) {
      std::string names;
      const std::vector<int> features = features_of(node);
      for (std::size_t k = 0; k < std::min<std::size_t>(features.size(), MOST_LEVELS); k++) {
        names += (k > 0 ? ",\n" : "") + name(features[k]);
      }
      return names + (features.size() > MOST_LEVELS ? ",\n... (" + std::to_string(features.size()) + " features)" : "") + ": custom";
    }
    const int j = node.split_attribute;
    if (node.split_on_missing) {
      return name(j) + (node.send_missing_data_right ? " is not missing" : " is missing");
    }
    const std::string missing = node.send_missing_data_right ? " M->" : " <-M";
    if (node.left_levels.empty()) {
      return name(j) + " <= " + short_number(node.split_value) + missing;
    }
    const std::vector<int> left = node.left_levels.levels();
    std::string names;
    for (std::size_t k = 0; k < std::min<std::size_t>(left.size(), MOST_LEVELS); k++) {
      names += (k > 0 ? ",\n" : "") + level(j, left[k]);
    }
    if (left.size() > MOST_LEVELS) {
      names += ",\n... (" + std::to_string(left.size()) + " of " + std::to_string(data_.levels[static_cast<std::size_t>(j)].size()) + ")";
    }
    return name(j) + " in\n{" + names + "}" + missing;
  }
};

struct Box {
  const Node* node = nullptr;
  int parent = -1, left = -1, right = -1;  // rows
  double x = 0;                            // in leaves
  double width = 0, height = 0;
};

// parents first, left before right, down to max_depth
std::vector<Box> boxes_of(const Node* root, int max_depth) {
  std::vector<Box> boxes;
  std::vector<std::pair<const Node*, int>> todo(1, std::make_pair(root, -1));
  while (!todo.empty()) {
    Box box;
    box.node = todo.back().first;
    box.parent = todo.back().second;
    todo.pop_back();
    const int row = static_cast<int>(boxes.size());
    if (box.parent >= 0) {
      Box& parent = boxes[static_cast<std::size_t>(box.parent)];
      (parent.node->left == box.node ? parent.left : parent.right) = row;
    }
    boxes.push_back(box);
    if (!box.node->is_leaf && (max_depth <= 0 || box.node->depth < max_depth)) {
      todo.push_back(std::make_pair(box.node->right, row));
      todo.push_back(std::make_pair(box.node->left, row));
    }
  }
  int num_ends = 0;
  for (Box& box : boxes) {
    box.x = box.left < 0 ? ++num_ends : 0;
  }
  for (std::size_t k = boxes.size(); k-- > 0;) {  // daughters come after their parents
    if (boxes[k].left >= 0) {
      boxes[k].x = (boxes[static_cast<std::size_t>(boxes[k].left)].x + boxes[static_cast<std::size_t>(boxes[k].right)].x) / 2;
    }
  }
  return boxes;
}

// The small plot of a node, in pixels from its upper left corner
struct Inset {
  double width = 0, height = 0;
  std::vector<double> x, y;                             // points
  std::vector<double> left, right, top, bottom;         // bars
  std::vector<int> bar_class;
  std::vector<double> from_x, from_y, to_x, to_y;       // lines
  std::vector<int> kind;
  void add_mark(int which, double x0, double y0, double x1, double y1) {
    kind.push_back(which);
    from_x.push_back(x0);
    from_y.push_back(y0);
    to_x.push_back(x1);
    to_y.push_back(y1);
  }
};

class Insets {
 public:
  // responses: the lowest and the highest one of the tree
  Insets(const TrainingData& data, const std::vector<double>& predictions, const Limits& responses, double font_size) : data_(data), predictions_(predictions), responses_(responses), font_size_(font_size) {}

  Inset of(const Node& node) const { return node.is_leaf ? of_leaf(node) : of_split(node); }

 private:
  const TrainingData& data_;
  const std::vector<double>& predictions_;
  const Limits responses_;
  const double font_size_;

  // an observation: where it is along x, from 0 to 1, or the number of its column
  struct Place {
    int row;
    double x;
    int bin;
  };

  double height_of_response(double y, double height) const {
    return responses_.high > responses_.low ? height * (1 - (std::min(responses_.high, std::max(responses_.low, y)) - responses_.low) / (responses_.high - responses_.low)) : height / 2;
  }

  double weight_of(const Node& node, int row) const {
    const std::vector<double>* weights = node.tree->row_weights();
    return weights == nullptr ? 1 : (*weights)[static_cast<std::size_t>(row)];
  }

  // Each row once, in a random but fixed order, and at most so many
  std::vector<Place> some_of(std::vector<Place> places, int seed) const {
    std::stable_sort(places.begin(), places.end(), [](const Place& a, const Place& b) { return a.row < b.row; });
    places.erase(std::unique(places.begin(), places.end(), [](const Place& a, const Place& b) { return a.row == b.row; }), places.end());
    Random rng(seed);
    rng.shuffle(places);
    if (places.size() > static_cast<std::size_t>(TreePicture::MOST_POINTS)) {
      places.resize(static_cast<std::size_t>(TreePicture::MOST_POINTS));
    }
    return places;
  }

  Inset of_leaf(const Node& node) const {
    Inset inset;
    inset.width = 6 * font_size_;
    const std::vector<int> rows = node.indices();
    const double* y = node.tree->responses();
    if (data_.is_a_regression) {
      inset.height = 5 * font_size_;
      std::vector<Place> places;
      for (int row : rows) {
        places.push_back(Place{row, 0, 0});
      }
      Random rng(node.id);
      for (const Place& place : some_of(places, node.id)) {
        if (std::isfinite(y[place.row])) {
          inset.x.push_back(inset.width * (0.1 + 0.8 * rng.rand()));
          inset.y.push_back(height_of_response(y[place.row], inset.height));
        }
      }
      add_prediction(inset, node, 0, inset.width);
      return inset;
    }
    inset.height = font_size_;
    std::map<int, Sum> of_class;
    Sum total;
    for (int row : rows) {
      of_class[static_cast<int>(y[row])].add(weight_of(node, row));
      total.add(weight_of(node, row));
    }
    double at = 0;
    for (const auto& one : of_class) {
      if (total.value() > 0 && one.second.value() > 0) {
        const double end = at + inset.width * one.second.value() / total.value();
        add_bar(inset, one.first, at, end, 0, inset.height);
        at = end;
      }
    }
    return inset;
  }

  static void add_bar(Inset& inset, int k, double left, double right, double top, double bottom) {
    inset.bar_class.push_back(k);
    inset.left.push_back(left);
    inset.right.push_back(right);
    inset.top.push_back(top);
    inset.bottom.push_back(bottom);
  }

  void add_prediction(Inset& inset, const Node& node, double from, double to) const {
    const double predicted = predictions_[static_cast<std::size_t>(node.id)];
    if (std::isfinite(predicted)) {
      const double y = height_of_response(predicted, inset.height);
      inset.add_mark(2, from, y, to, y);
    }
  }

  Inset of_split(const Node& node) const {
    Inset inset;
    inset.width = 11 * font_size_;
    inset.height = 5 * font_size_;
    const std::vector<int> left = node.left->indices(), right = node.right->indices();
    const int j = node.custom_split != nullptr ? -1 : node.split_attribute;
    const double* values = j < 0 ? nullptr : data_.X.col(j).data();
    const bool by_level = j >= 0 && !node.split_on_missing && !node.left_levels.empty();
    const bool by_value = j >= 0 && !node.split_on_missing && !by_level && std::isfinite(node.split_value);

    // the bins, from left to right, with their borders between 0 and 1
    std::vector<double> borders(1, 0);
    std::vector<Place> places;
    double cutoff = 0.5;
    int num_missing = 0;
    for (const std::vector<int>* side : {&left, &right}) {
      for (int row : *side) {
        num_missing += (by_level || by_value) && is_missing(values[row]) ? 1 : 0;
      }
    }
    const double STRIP = 0.1;
    const bool missing_right = node.send_missing_data_right;
    const double begin = num_missing > 0 && !missing_right ? STRIP : 0, end = num_missing > 0 && missing_right ? 1 - STRIP : 1;
    if (begin > 0) {
      borders.push_back(begin);
    }
    const int first_bin = begin > 0 ? 1 : 0;
    if (by_level) {
      std::map<int, int> column_of;  // the levels in the node, those that go left first
      std::vector<int> levels;
      int num_left = 0;
      for (const std::vector<int>* side : {&left, &right}) {
        std::map<int, bool> there;
        for (int row : *side) {
          if (!is_missing(values[row])) {
            there[static_cast<int>(values[row])] = true;
          }
        }
        for (const auto& level : there) {
          if (column_of.emplace(level.first, static_cast<int>(column_of.size())).second) {
            num_left += side == &left ? 1 : 0;
          }
        }
      }
      const int num_columns = std::max(1, static_cast<int>(column_of.size()));
      for (int k = 1; k <= num_columns; k++) {
        borders.push_back(begin + (end - begin) * k / num_columns);
      }
      cutoff = begin + (end - begin) * num_left / num_columns;
      add_places(places, left, right, [&](int row) { return is_missing(values[row]) ? -1 : first_bin + column_of[static_cast<int>(values[row])]; });
    } else if (by_value) {
      Limits limits;
      limits.include(node.split_value);
      for (const std::vector<int>* side : {&left, &right}) {
        for (int row : *side) {
          limits.include(values[row]);
        }
      }
      const double range = limits.high > limits.low ? limits.high - limits.low : 1;
      const int NUM_BINS = 12, num_left = std::min(NUM_BINS - 1, std::max(1, static_cast<int>(std::floor(NUM_BINS * (node.split_value - limits.low) / range + 0.5))));
      const double share = std::min(0.98, std::max(0.02, (node.split_value - limits.low) / range));  // so that a line at the border can be seen
      cutoff = begin + (end - begin) * share;
      for (int k = 1; k <= NUM_BINS; k++) {
        borders.push_back(k <= num_left ? begin + (cutoff - begin) * k / num_left : cutoff + (end - cutoff) * (k - num_left) / (NUM_BINS - num_left));
      }
      add_places(places, left, right, [&](int row) {
        const double x = values[row];
        if (is_missing(x)) {
          return -1;
        }
        if (x <= node.split_value) {
          const double part = node.split_value > limits.low ? (std::max(x, limits.low) - limits.low) / (node.split_value - limits.low) : 1;
          return first_bin + std::min(num_left - 1, static_cast<int>(part * num_left));
        }
        const double part = (std::min(x, limits.high) - node.split_value) / (limits.high - node.split_value);
        return first_bin + num_left + std::min(NUM_BINS - num_left - 1, static_cast<int>(part * (NUM_BINS - num_left)));
      });
      for (Place& place : places) {
        const double x = values[place.row];
        if (!is_missing(x)) {
          place.x = x <= node.split_value ? begin + (cutoff - begin) * (node.split_value > limits.low ? (std::max(x, limits.low) - limits.low) / (node.split_value - limits.low) : 1)
                                          : cutoff + (end - cutoff) * (std::min(x, limits.high) - node.split_value) / (limits.high - node.split_value);
        }
      }
    } else {
      borders = {0, 0.5, 1};
      for (int row : left) {
        places.push_back(Place{row, -1, 0});
      }
      for (int row : right) {
        places.push_back(Place{row, -1, 1});
      }
    }
    if (end < 1) {
      borders.push_back(1);
    }
    const int num_bins = static_cast<int>(borders.size()) - 1;
    for (Place& place : places) {
      place.bin = place.bin >= 0 ? place.bin : missing_right ? num_bins - 1 : 0;
    }

    inset.add_mark(0, 0, inset.height, inset.width, inset.height);
    const double* y = node.tree->responses();
    if (data_.is_a_regression) {
      Random rng(node.id);
      for (const Place& place : some_of(places, node.id)) {
        if (std::isfinite(y[place.row])) {
          const double low = borders[static_cast<std::size_t>(place.bin)], high = borders[static_cast<std::size_t>(place.bin) + 1], at = place.x >= 0 ? place.x : low + (high - low) * (0.15 + 0.7 * rng.rand());
          inset.x.push_back(inset.width * at);
          inset.y.push_back(height_of_response(y[place.row], inset.height));
        }
      }
      add_prediction(inset, *node.left, 0, inset.width * cutoff);
      add_prediction(inset, *node.right, inset.width * cutoff, inset.width);
    } else {
      std::vector<std::map<int, Sum>> of_bin(static_cast<std::size_t>(num_bins));
      std::vector<double> totals(static_cast<std::size_t>(num_bins), 0);
      for (const Place& place : places) {
        of_bin[static_cast<std::size_t>(place.bin)][static_cast<int>(y[place.row])].add(weight_of(node, place.row));
      }
      double highest = 0;
      for (std::size_t bin = 0; bin < of_bin.size(); bin++) {
        Sum total;
        for (const auto& one : of_bin[bin]) {
          total.add(one.second.value());
        }
        totals[bin] = total.value();
        highest = std::max(highest, totals[bin]);
      }
      for (std::size_t bin = 0; bin < of_bin.size() && highest > 0; bin++) {
        double at = inset.height;
        for (const auto& one : of_bin[bin]) {
          const double top = at - inset.height * one.second.value() / highest;
          if (top < at) {
            add_bar(inset, one.first, inset.width * borders[bin], inset.width * borders[bin + 1], top, at);
          }
          at = top;
        }
      }
    }
    inset.add_mark(1, inset.width * cutoff, 0, inset.width * cutoff, inset.height);
    return inset;
  }

  // bin_of(row): -1 if the value is missing
  template <class BinOf>
  static void add_places(std::vector<Place>& places, const std::vector<int>& left, const std::vector<int>& right, BinOf bin_of) {
    for (const std::vector<int>* side : {&left, &right}) {
      for (int row : *side) {
        places.push_back(Place{row, -1, bin_of(row)});
      }
    }
  }
};

// how much more than its equal share the class has in the node, from 0 to 1, with the weights that decide what the node predicts
double shade_of_class(const Node& node, int predicted, int num_classes) {
  const VectorXd ys = node.node_ys(), weights = node.weights();
  Sum of_class, total;
  for (int i = 0; i < ys.size(); i++) {
    total.add(weights[i]);
    of_class.add(ys[i] == predicted ? weights[i] : 0);
  }
  if (!(total.value() > 0)) {
    return MISSING;
  }
  const double equal = 1.0 / std::max(num_classes, 2);
  return std::max(0.0, (of_class.value() / total.value() - equal) / (1 - equal));
}

// The predictions of all nodes, also of those that are not drawn, so that a color means the same whatever max_depth is
Limits limits_of_predictions(const std::vector<double>& predictions) {
  Limits limits;
  for (double value : predictions) {  // MISSING for nodes that were pruned
    limits.include(value);
  }
  return limits;
}

int num_classes_of(const TrainingData& data, const TreePictureOptions& options) {
  return options.class_names.empty() ? static_cast<int>(data.y.size() == 0 ? 0 : data.y.maxCoeff()) : static_cast<int>(options.class_names.size());
}

// Squares and labels from left to right, in as many rows as are needed. Returns the height, and the least width in `width`
double place_legend(TreePicture::Legend& legend, double left, double top, const TreeOptions& options, double& width) {
  const double line = 1.6 * options.font_size, right = width - left;
  legend.size = options.font_size;
  legend.title_x = left;
  legend.title_y = top + line / 2;
  double x = left, y = legend.title_y + line;
  for (const std::string& label : legend.label) {
    const double needed = legend.size + PADDING + text_width(label, options);
    if (x > left && x + needed > right) {
      x = left;
      y += line;
    }
    legend.x.push_back(x + legend.size / 2);
    legend.y.push_back(y);
    legend.label_x.push_back(x + legend.size + PADDING);
    width = std::max(width, x + needed + left);
    x += needed + 2 * GAP;
  }
  width = std::max(width, 2 * left + text_width(legend.title, options));
  return y + line - top;
}

}  // namespace

double text_width(const std::string& text, const TreeOptions& options) {
  // of the characters from the space to ~, in thousandths of the size of the font
  static constexpr short WIDTHS[] = {278, 278, 355, 556, 556, 889, 667, 191, 333, 333, 389, 584, 278, 333, 278, 278, 556, 556, 556, 556, 556, 556, 556, 556, 556, 556, 278, 278, 584, 584, 584, 556,
                                     1015, 667, 667, 722, 722, 667, 611, 778, 722, 278, 500, 667, 556, 833, 722, 778, 667, 778, 722, 667, 611, 722, 667, 944, 667, 667, 611, 278, 278, 278, 469, 556,
                                     333, 556, 556, 500, 556, 556, 278, 556, 556, 222, 222, 500, 222, 833, 556, 556, 556, 556, 333, 500, 278, 556, 500, 722, 500, 500, 500, 334, 260, 334, 584};
  int sum = 0;
  for (char c : text) {
    const unsigned char byte = static_cast<unsigned char>(c);
    if (byte >= 32 && byte < 127) {
      sum += WIDTHS[byte - 32];
    } else if (byte >= 0xC0) {
      sum += byte < 0xE0 ? 600 : 1000;  // letters with accents, Greek or Cyrillic have two bytes, and Chinese characters three
    }
  }
  return sum / 1000.0 * options.font_size * options.character_width / 4.2 * 1.05;  // a little more, for bold letters
}

TreePicture tree_picture(ForestModel& model, int t, const TreePictureOptions& options) {
  const TrainingData& data = model.data();
  const bool follows = !options.observation.empty();
  if (follows && static_cast<int>(options.observation.size()) != data.p) {
    throw std::invalid_argument("the observation must have a number for each of the " + std::to_string(data.p) + " features");
  }
  const Tree& tree = model.tree(t);
  const Node* root = tree.root;
  const std::vector<double> predictions = predictions_of(model, tree);
  const NodeTexts texts(data, options, predictions);
  std::vector<Box> boxes = boxes_of(root, options.max_depth);
  const std::size_t num = boxes.size();
  TreePicture result;

  // which nodes the observation gets to
  result.on_path.assign(num, 0);
  if (follows) {
    const Hooks hooks = model.current_hooks();
    const Node* node = root;
    for (int row = 0; row >= 0;) {
      result.on_path[static_cast<std::size_t>(row)] = 1;
      const Box& box = boxes[static_cast<std::size_t>(row)];
      if (box.left < 0) {
        break;
      }
      const Node* next = next_node(*node, options.observation.data(), data.p, hooks);
      row = next == node->left ? box.left : box.right;
      node = next;
    }
  }

  // what is in the boxes, and how large they are
  std::vector<Inset> insets(num);
  Limits responses;
  if (options.show_data) {
    for (int row : root->indices()) {
      responses.include(tree.responses()[row]);
    }
    const Insets all(data, predictions, responses, options.font_size);
    for (std::size_t k = 0; k < num; k++) {
      insets[k] = all.of(*boxes[k].node);
    }
  }
  for (std::size_t k = 0; k < num; k++) {
    const Node& node = *boxes[k].node;
    result.id.push_back(node.id);
    result.label.push_back(texts.label(node));
    result.own_value.push_back(result.on_path[k] == 1 && !node.is_leaf ? texts.own_value(node) : "");
    result.text.push_back(model.print_at(node));
    double widest = 0, height = 0;
    for (const std::string* text : {&result.label[k], &result.own_value[k], &result.text[k]}) {
      widest = std::max(widest, widest_line(*text, options));
      height += height_of(*text, options);
    }
    boxes[k].width = std::max(widest, insets[k].width) + 2 * PADDING;
    boxes[k].height = height + 2 * PADDING + (options.show_data ? insets[k].height + PADDING : 0);
  }

  // The distances: at least so that the boxes of a depth do not touch. The boxes come from left to right in each depth.
  int deepest = 1;
  for (const Box& box : boxes) {
    deepest = std::max(deepest, box.node->depth);
  }
  double leaf_distance = options.leaf_distance, depth_distance = options.depth_distance;
  std::vector<const Box*> last(static_cast<std::size_t>(deepest) + 1, nullptr);
  std::vector<double> heights(static_cast<std::size_t>(deepest) + 1, 0);
  for (const Box& box : boxes) {
    const std::size_t depth = static_cast<std::size_t>(box.node->depth);
    if (last[depth] != nullptr) {
      leaf_distance = std::max(leaf_distance, ((last[depth]->width + box.width) / 2 + GAP) / (box.x - last[depth]->x));
    }
    last[depth] = &box;
    heights[depth] = std::max(heights[depth], box.height);
  }
  for (std::size_t depth = 1; depth < static_cast<std::size_t>(deepest); depth++) {
    depth_distance = std::max(depth_distance, (heights[depth] + heights[depth + 1]) / 2 + 2 * GAP);
  }

  // the places
  double first_left = 0, last_right = 0;
  for (const Box& box : boxes) {
    first_left = std::max(first_left, box.width / 2 - leaf_distance * (box.x - 0.5));  // how much the box sticks out on the left of the first leaf's place
    last_right = std::max(last_right, leaf_distance * (box.x - 0.5) + box.width / 2);
  }
  double num_ends = 0;
  for (const Box& box : boxes) {
    num_ends += box.left < 0 ? 1 : 0;
  }
  const double from_left = std::max(options.margin, first_left + GAP), from_top = std::max(options.margin, heights[1] / 2 + GAP);
  result.width = std::max(from_left + leaf_distance * num_ends + options.margin, from_left + last_right + GAP);
  result.height = from_top + depth_distance * (deepest - 1) + std::max(options.margin, heights[static_cast<std::size_t>(deepest)] / 2 + GAP);
  for (std::size_t k = 0; k < num; k++) {
    const Box& box = boxes[k];
    const double x = from_left + leaf_distance * (box.x - 0.5), y = from_top + depth_distance * (box.node->depth - 1);
    result.x.push_back(x);
    result.y.push_back(y);
    result.left.push_back(x - box.width / 2);
    result.right.push_back(x + box.width / 2);
    result.top.push_back(y - box.height / 2);
    result.bottom.push_back(y + box.height / 2);
    double at = y - box.height / 2 + PADDING;
    result.label_y.push_back(at + height_of(result.label[k], options) / 2);
    at += height_of(result.label[k], options);
    result.own_value_y.push_back(at + height_of(result.own_value[k], options) / 2);
    at += height_of(result.own_value[k], options);
    result.text_x.push_back(x - box.width / 2 + PADDING);
    result.text_y.push_back(at);

    const Inset& inset = insets[k];
    const double to_right = x - inset.width / 2, down = y + box.height / 2 - PADDING - inset.height;
    const auto add = [](std::vector<double>& to, const std::vector<double>& from, double shift) {
      for (double value : from) {
        to.push_back(value + shift);
      }
    };
    const int row = static_cast<int>(k);
    if (options.show_data) {
      result.panel_left.push_back(to_right);
      result.panel_right.push_back(to_right + inset.width);
      result.panel_top.push_back(down);
      result.panel_bottom.push_back(down + inset.height);
    }
    result.point_node.insert(result.point_node.end(), inset.x.size(), row);
    add(result.point_x, inset.x, to_right);
    add(result.point_y, inset.y, down);
    result.bar_node.insert(result.bar_node.end(), inset.left.size(), row);
    result.bar_class.insert(result.bar_class.end(), inset.bar_class.begin(), inset.bar_class.end());
    add(result.bar_left, inset.left, to_right);
    add(result.bar_right, inset.right, to_right);
    add(result.bar_top, inset.top, down);
    add(result.bar_bottom, inset.bottom, down);
    result.mark_node.insert(result.mark_node.end(), inset.kind.size(), row);
    result.mark_kind.insert(result.mark_kind.end(), inset.kind.begin(), inset.kind.end());
    add(result.mark_from_x, inset.from_x, to_right);
    add(result.mark_from_y, inset.from_y, down);
    add(result.mark_to_x, inset.to_x, to_right);
    add(result.mark_to_y, inset.to_y, down);
  }

  for (std::size_t k = 1; k < num; k++) {
    const std::size_t parent = static_cast<std::size_t>(boxes[k].parent);
    const double share = static_cast<double>(boxes[k].node->nodeSize()) / root->nodeSize();
    for (bool horizontal : {true, false}) {
      result.line_to.push_back(static_cast<int>(k));
      result.from_x.push_back(horizontal ? result.x[parent] : result.x[k]);
      result.from_y.push_back(result.y[parent]);
      result.to_x.push_back(result.x[k]);
      result.to_y.push_back(horizontal ? result.y[parent] : result.y[k]);
      result.line_width.push_back(options.branch_width > 0 ? std::max(1.0, options.branch_width * share) : 1);
      result.line_on_path.push_back(result.on_path[k]);
    }
  }

  // the colors
  const Limits limits = limits_of_predictions(predictions);
  const int num_classes = data.is_a_regression ? 0 : num_classes_of(data, options);
  for (const Box& box : boxes) {
    const double value = predictions[static_cast<std::size_t>(box.node->id)];
    result.prediction.push_back(value);
    const int predicted = options.color ? texts.class_of(*box.node) : 0;
    result.color_class.push_back(predicted);
    if (!options.color || !std::isfinite(value) || (!data.is_a_regression && predicted == 0)) {
      result.shade.push_back(MISSING);
    } else if (predicted > 0) {
      result.shade.push_back(shade_of_class(*box.node, predicted, num_classes));
    } else {
      result.shade.push_back(limits.high > limits.low ? (value - limits.low) / (limits.high - limits.low) : 0.5);
    }
  }
  if (options.show_data) {
    result.note = data.is_a_regression ? "Points: the responses, from " + short_number(responses.low) + " (bottom) to " + short_number(responses.high) + " (top), against the feature. Lines: the cutoff and the predictions"
                                       : "Bars: the classes along the feature, with their weights if there are any. Line: the cutoff. In a leaf: the shares of the classes";
    result.note_x = 2 * GAP;
    result.note_y = result.height + 0.8 * options.font_size;
    result.height += 2 * options.font_size;
    result.width = std::max(result.width, 4 * GAP + text_width(result.note, options));
  }
  if ((options.color || (options.show_data && !data.is_a_regression)) && (num_classes > 0 || !is_missing(limits.low))) {
    TreePicture::Legend& legend = result.legend;
    if (data.is_a_regression) {
      legend.title = "Prediction";
      const int num_steps = limits.high > limits.low ? 5 : 1;
      for (int step = 0; step < num_steps; step++) {
        legend.shade.push_back(num_steps == 1 ? 0.5 : step / 4.0);
        legend.color_class.push_back(0);
        legend.label.push_back(short_number(step == 4 ? limits.high : limits.low + (limits.high - limits.low) * step / 4));
      }
    } else {
      legend.title = options.color ? "Prediction (the paler, the smaller its share)" : "Class";
      for (int k = 1; k <= std::min(num_classes, MOST_CLASSES_IN_LEGEND); k++) {
        legend.shade.push_back(1);
        legend.color_class.push_back(k);
        legend.label.push_back(texts.class_name(k));
      }
      if (num_classes > MOST_CLASSES_IN_LEGEND) {
        legend.title += ". The first " + std::to_string(MOST_CLASSES_IN_LEGEND) + " of " + std::to_string(num_classes) + " classes";
      }
    }
    result.height += place_legend(legend, 2 * GAP, result.height, options, result.width);
  }
  return result;
}

}  // namespace yarf
