// Quantiles of the predictions of the trees. They vary less than the responses do, so these are no quantiles of the response, unless each leaf has a single one: for those, see
// predict(type = "quantiles"), which needs no custom function.
// quantile_from_R is replaced by gsub() in R
double aggregateYhatsIntoOneYhat(VectorXd& y_hat_trees, Forest& yarf) {  // yarf unused
  return percentile(y_hat_trees, quantile_from_R * 100);
}
