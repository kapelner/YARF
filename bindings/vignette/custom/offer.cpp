// the best single offer for all homes of a node is the 25th percentile of their prices, as 1 / (1 + 3) = 0.25
double nodeCost(Node& node) {
  const VectorXd prices = node.node_ys();
  node.y_pred = percentile(prices, 25);
  double total = 0;
  for (double price : prices) total += offer_cost(node.y_pred, price);
  return total;
}

double assignYhatToNode(Node& node) { return node.y_pred; }

double oobCost(double y_hat, double y) { return offer_cost(y_hat, y); }
