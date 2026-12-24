// quantile_from_R is replaced by gsub() in R
double oobCost(double y_hat, double y) {
  const double q = quantile_from_R;
  const double diff = y - y_hat;
  return diff > 0 ? q * diff : (q - 1) * diff;
}
