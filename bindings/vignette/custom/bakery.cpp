// the best single number to bake for the days in this node is the 75th percentile, as 3 / (3 + 1) = 0.75
double nodeCost(Node& node) {
  const VectorXd demand = node.node_ys();
  node.y_pred = percentile(demand, 75);
  double total = 0;
  for (double d : demand) total += loaf_cost(node.y_pred, d);
  return total;
}

double assignYhatToNode(Node& node) { return node.y_pred; }

double oobCost(double y_hat, double y) { return loaf_cost(y_hat, y); }
