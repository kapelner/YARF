// predict_if(): only trees where the home is among at least 8 others
function predictIf(leaf) { return leaf.nodeSize() >= 8; }

// prune_YARF_model(): undo splits that save less than 3% of the cost of the node
function pruneIf(node) {
  return !node.is_leaf && node.left.cost() + node.right.cost() > 0.97 * node.cost();
}

// proximity_info(): the spread of the prices in a node
function proxNodeCost(node) { return Math.sqrt(node.cost() / node.nodeSize()); }

// illustrate_trees(): the price in thousand dollars, and what a split explains
function printAtLeaf(node) { return "$" + Math.round(node.y_pred) + "k"; }
function printAtSplitNode(node) {
  const saved = 1 - (node.left.cost() + node.right.cost()) / node.cost();
  return "explains " + Math.round(100 * saved) + "%";
}
