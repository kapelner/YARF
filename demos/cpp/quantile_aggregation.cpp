// quantile_from_R is replaced by gsub() in R
double aggregateYhatsIntoOneYhat(VectorXd& y_hat_trees, Forest& yarf) {  // yarf unused
  return percentile(y_hat_trees, quantile_from_R * 100);
}
