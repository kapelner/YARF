// the line through the sales of the leaf over the months (feature 0), read off at the month that is asked for
double predictAtLeaf(const Node& leaf, const VectorXd& x) {
  const VectorXd month = leaf.node_Xs_by_feature(0), sales = leaf.node_ys();
  const double mean_month = month.mean(), mean_sales = sales.mean();
  const double spread = (month.array() - mean_month).square().sum();
  if (spread == 0) return mean_sales;
  const double slope = ((month.array() - mean_month) * (sales.array() - mean_sales)).sum() / spread;
  return mean_sales + slope * (x[0] - mean_month);
}
