// undo a split if it explains less than noise would: a gain in the log-likelihood below a penalty, as in the BIC
bool pruneIf(Node& node) {
  if (node.is_leaf) return false;
  const double n = node.nodeSize(), after = node.left->cost() + node.right->cost();
  return n * std::log(node.cost() / std::max(after, 1e-9)) < 4 * std::log(n);
}
