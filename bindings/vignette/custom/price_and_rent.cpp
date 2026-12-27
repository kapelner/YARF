// y is the price, Xother the monthly rent. Each is measured in units of its spread, so that both count the same.
const double PRICE_SD = 170, RENT_SD = 400;

double sum_of_squares(const VectorXd& v) {
  double mean = 0, sum = 0;
  for (double x : v) mean += x / v.size();
  for (double x : v) sum += (x - mean) * (x - mean);
  return sum;
}

double nodeCost(Node& node) {
  return sum_of_squares(node.node_ys()) / (PRICE_SD * PRICE_SD) + sum_of_squares(node.node_X_others().col(0)) / (RENT_SD * RENT_SD);
}

std::vector<double> assignYhatToNode(Node& node) {
  const VectorXd rents = node.node_X_others().col(0);
  double mean_rent = 0;
  for (double rent : rents) mean_rent += rent / rents.size();
  return {node.y_mean(), mean_rent};
}

// with the row and the data, the cost can look up the second outcome
double oobCost(const VectorXd& y_hat, int row, const TrainingData& data) {
  const double off_price = (y_hat[0] - data.y[row]) / PRICE_SD, off_rent = (y_hat[1] - data.Xother(row, 0)) / RENT_SD;
  return off_price * off_price + off_rent * off_rent;
}
