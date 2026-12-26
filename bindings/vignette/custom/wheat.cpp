// y is the yield (t/ha), Xother the protein (%). Each is measured in units of its spread, so that both count the same.
const double YIELD_SD = 1.5, PROTEIN_SD = 1.2;

double nodeCost(Node& node) {
  const VectorXd yield = node.node_ys(), protein = node.node_X_others().col(0);
  return (yield.array() - yield.mean()).square().sum() / (YIELD_SD * YIELD_SD) +
         (protein.array() - protein.mean()).square().sum() / (PROTEIN_SD * PROTEIN_SD);
}

std::vector<double> assignYhatToNode(Node& node) {
  return {node.y_mean(), node.node_X_others().col(0).mean()};
}

// with the row and the data, the cost can look up the second outcome
double oobCost(const VectorXd& y_hat, int row, const TrainingData& data) {
  return std::pow((y_hat[0] - data.y[row]) / YIELD_SD, 2) + std::pow((y_hat[1] - data.Xother(row, 0)) / PROTEIN_SD, 2);
}
