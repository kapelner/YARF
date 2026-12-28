// stop when the last 50 trees have lowered the out-of-bag error by less than 1% of itself
bool hasConverged(const VectorXd& oob_costs, Forest& yarf) {
  const int n = oob_costs.size();
  return n >= 100 && oob_costs[n - 51] - oob_costs[n - 1] < 0.01 * oob_costs[n - 1];
}
