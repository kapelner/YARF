// quantile_from_R is replaced by gsub() in R
double nodeCost(Node& node) {
  const double q = quantile_from_R;
  const VectorXd ys = node.node_ys();
  node.y_pred = percentile(ys, q * 100);  // assign the value now and not have to run the same operation twice
  double cost = 0;
  for (int i = 0; i < ys.size(); i++) {
    const double diff = ys[i] - node.y_pred;
    cost += diff > 0 ? q * diff : (q - 1) * diff;
  }
  return cost;
}
