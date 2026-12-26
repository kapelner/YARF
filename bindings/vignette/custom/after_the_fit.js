// predict_if(): only trees where the car is among at least 8 others
function predictIf(leaf) { return leaf.nodeSize() >= 8; }

// prune_YARF_model(): undo splits that save less than 10% of the cost of the node
function pruneIf(node) {
  return !node.is_leaf && node.left.cost() + node.right.cost() > 0.9 * node.cost();
}

// proximity_info(): the spread of the log prices in a node
function proxNodeCost(node) { return Math.sqrt(node.cost() / node.nodeSize()); }

// illustrate_trees(): prices in dollars, and what a split explains
function printAtLeaf(node) { return "$" + Math.round(Math.exp(node.y_pred)); }
function printAtSplitNode(node) {
  const saved = 1 - (node.left.cost() + node.right.cost()) / node.cost();
  return "explains " + Math.round(100 * saved) + "%";
}
