// y is the time in months; Xother has one column: 1 if the machine failed then, 0 if it still ran when we last looked

// minus the log-rank statistic: how different are the lifetimes on the two sides?
double totalChildrenCost(Node& left, Node& right) {
  const VectorXd y_l = left.node_ys(), y_r = right.node_ys();
  const VectorXd failed_l = left.node_X_others().col(0), failed_r = right.node_X_others().col(0);
  if (failed_l.sum() < 3 || failed_r.sum() < 3) return INFINITY;
  double observed_minus_expected = 0, variance = 0;
  for (int month = 1; month <= 36; month++) {
    const double at_risk_l = (y_l.array() >= month).count(), at_risk = at_risk_l + (y_r.array() >= month).count();
    const double deaths_l = ((y_l.array() == month) && (failed_l.array() == 1)).count();
    const double deaths = deaths_l + ((y_r.array() == month) && (failed_r.array() == 1)).count();
    if (deaths == 0 || at_risk < 2) continue;
    const double share = at_risk_l / at_risk;
    observed_minus_expected += deaths_l - deaths * share;
    variance += deaths * share * (1 - share) * (at_risk - deaths) / (at_risk - 1);
  }
  return variance > 0 ? -observed_minus_expected * observed_minus_expected / variance : INFINITY;
}

// the split with the largest statistic, if it is at least 2
int chooseSplit(Node& node, const Candidates& candidates) {
  int best = -1;
  double lowest = -2;
  for (int k = 0; k < candidates.size(); k++) {
    if (candidates[k].cost < lowest) { best = k; lowest = candidates[k].cost; }
  }
  return best;
}

// the Kaplan-Meier curve of the leaf, at 12, 24 and 36 months
std::vector<double> assignYhatToNode(Node& node) {
  const VectorXd y = node.node_ys(), failed = node.node_X_others().col(0);
  std::vector<double> curve;
  double alive = 1;
  for (int month = 1; month <= 36; month++) {
    const double at_risk = (y.array() >= month).count();
    const double deaths = ((y.array() == month) && (failed.array() == 1)).count();
    if (at_risk > 0) alive *= 1 - deaths / at_risk;
    if (month % 12 == 0) curve.push_back(alive);
  }
  return curve;
}
