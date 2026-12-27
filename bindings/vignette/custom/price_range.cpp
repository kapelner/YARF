// the 10%, 50% and 90% quantiles of the training prices, weighted by how often each home shares a leaf with this one
std::vector<double> aggregateYhatsIntoOneYhat(MatrixXd& y_hats, const Query& query, Forest& yarf) {
  const VectorXd w = query.weights();
  const VectorXd& y = yarf.data.y;
  std::vector<int> order(y.size());
  for (int i = 0; i < y.size(); i++) order[i] = i;
  std::stable_sort(order.begin(), order.end(), [&](int i, int j) { return y[i] < y[j]; });
  std::vector<double> quantiles;
  for (double p : {0.1, 0.5, 0.9}) {
    double sum = 0, quantile = y[order.back()];
    for (int i : order) {
      sum += w[i];
      if (sum >= p - 1e-9) { quantile = y[i]; break; }
    }
    quantiles.push_back(quantile);
  }
  return quantiles;
}
