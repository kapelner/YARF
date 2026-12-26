// the sum of the absolute errors around the median, instead of the squared errors around the mean
double nodeCost(Node& node) {
  const VectorXd y = node.node_ys();
  return (y.array() - median(y)).abs().sum();
}

double assignYhatToNode(Node& node) { return median(node.node_ys()); }
