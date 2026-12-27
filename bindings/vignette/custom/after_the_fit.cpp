// predict_if(): only trees where the home is among at least 8 others
bool predictIf(Node& leaf) { return leaf.nodeSize() >= 8; }

// prune_YARF_model(): undo splits that save less than 3% of the cost of the node
bool pruneIf(Node& node) {
  return !node.is_leaf && node.left->cost() + node.right->cost() > 0.97 * node.cost();
}

// proximity_info(): the spread of the prices in a node
double proxNodeCost(Node& node) { return std::sqrt(node.cost() / node.nodeSize()); }

// illustrate_trees(): the price in thousand dollars, and what a split explains
std::string printAtLeaf(Node& node) {
  return "$" + std::to_string(static_cast<int>(std::round(node.y_pred))) + "k";
}
std::string printAtSplitNode(Node& node) {
  const double saved = 1 - (node.left->cost() + node.right->cost()) / node.cost();
  return "explains " + std::to_string(static_cast<int>(std::round(100 * saved))) + "%";
}
