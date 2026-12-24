// Xother has one column, the treatment (0 or 1)
double getAvgByTrt(const VectorXd& ys, const VectorXd& treatments, double tx) {
  double sum_y = 0;
  int n_tx = 0;
  for (int i = 0; i < ys.size(); i++) {
    if (treatments[i] == tx) {
      sum_y += ys[i];
      n_tx++;
    }
  }
  return n_tx == 0 ? 0 : sum_y / n_tx;
}

double nodeCost(Node& node) {
  const VectorXd ys = node.node_ys();
  const VectorXd treatments = node.node_X_others().col(0);
  node.y_pred = getAvgByTrt(ys, treatments, 1) - getAvgByTrt(ys, treatments, 0);  // assign prediction value here
  // always negative, and the more negative the better; times the size, because the costs of the daughters are summed
  return -node.nodeSize() * std::abs(node.y_pred);
}
