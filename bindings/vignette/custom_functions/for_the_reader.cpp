std::string rounded(double x) { return std::to_string(static_cast<int>(std::lround(x))); }

// how much of the variation in the node its split explains
std::string printAtSplitNode(Node& node) {
  const double after = node.left->cost() + node.right->cost();
  return "explains " + rounded(100 * (1 - after / node.cost())) + "%";
}

// a mean, with twice its standard error
std::string printAtLeaf(Node& node) {
  const double n = node.nodeSize();
  return rounded(node.y_pred) + " +- " + rounded(2 * std::sqrt(node.cost() / (n - 1) / n));
}
