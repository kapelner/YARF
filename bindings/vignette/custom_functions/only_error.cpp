// the data sheet of the sensor: its error has a standard deviation of 3. Stop when a node varies hardly more than that
bool makeNodeIntoLeaf(Node& node) {
  const VectorXd y = node.node_ys();
  if (y.size() < 5) return true;
  const double variance = (y.array() - node.y_mean()).square().sum() / (y.size() - 1);
  return variance < 1.2 * 3 * 3;
}
