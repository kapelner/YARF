// the sum of the absolute errors around the median
double nodeCost(Node& node) {
  const VectorXd ys = node.node_ys();
  return (ys.array() - median(ys)).abs().sum();
}
