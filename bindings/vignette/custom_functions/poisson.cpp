// minus the log-likelihood of the counts of a node if all have the same rate, without the terms that no split changes
double nodeCost(Node& node) {
  const double claims = node.node_ys().sum();
  return claims == 0 ? 0 : -claims * std::log(claims / node.nodeSize());
}
