#include <array>

// feature 0 is the temperature outside. The best line through the observations of a node: intercept, slope, and what it leaves over
std::array<double, 3> line_through(Node& node) {
  const VectorXd x = node.node_Xs_by_feature(0), y = node.node_ys();
  const int n = x.size();
  double x_bar = 0, y_bar = 0, sxx = 0, sxy = 0, syy = 0;
  for (int i = 0; i < n; i++) { x_bar += x[i] / n; y_bar += y[i] / n; }
  for (int i = 0; i < n; i++) {
    sxx += (x[i] - x_bar) * (x[i] - x_bar);
    sxy += (x[i] - x_bar) * (y[i] - y_bar);
    syy += (y[i] - y_bar) * (y[i] - y_bar);
  }
  const double slope = n >= 10 && sxx > 1 ? sxy / sxx : 0;  // too little to go by: a flat line
  return {y_bar - slope * x_bar, slope, syy - slope * sxy};
}

// a good split has daughters where a line fits well
double nodeCost(Node& node) { return line_through(node)[2]; }

// a leaf keeps its line ...
double assignYhatToNode(Node& node) {
  const std::array<double, 3> line = line_through(node);
  node.other_info["line"] = {line[0], line[1]};
  return node.y_mean();
}

// ... and predicts from it
double predictAtLeaf(const Node& leaf, const VectorXd& x) {
  const std::vector<double>& line = leaf.other_info.at("line");
  return line[0] + line[1] * x[0];
}
