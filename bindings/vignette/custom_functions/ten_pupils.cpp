// the usual sum of the two costs, but no split that leaves fewer than 10 pupils on a side
double totalChildrenCost(Node& left, Node& right) {
  if (std::min(left.nodeSize(), right.nodeSize()) < 10) return INFINITY;
  return left.cost() + right.cost();
}
