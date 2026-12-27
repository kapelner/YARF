// y is the time in weeks; Xother has one column: 1 if the home was sold then, 0 if it was still for sale when we last looked

// minus the log-rank statistic: how different are the times on the two sides?
double totalChildrenCost(Node& left, Node& right) {
  const VectorXd y_l = left.node_ys(), y_r = right.node_ys();
  const VectorXd sold_l = left.node_X_others().col(0), sold_r = right.node_X_others().col(0);
  if (sold_l.sum() < 3 || sold_r.sum() < 3) return INFINITY;
  double observed_minus_expected = 0, variance = 0;
  for (int week = 1; week <= 26; week++) {
    const double for_sale_l = (y_l.array() >= week).count(), for_sale = for_sale_l + (y_r.array() >= week).count();
    const double sales_l = ((y_l.array() == week) && (sold_l.array() == 1)).count();
    const double sales = sales_l + ((y_r.array() == week) && (sold_r.array() == 1)).count();
    if (sales == 0 || for_sale < 2) continue;
    const double share = for_sale_l / for_sale;
    observed_minus_expected += sales_l - sales * share;
    variance += sales * share * (1 - share) * (for_sale - sales) / (for_sale - 1);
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

// the Kaplan-Meier curve of the leaf: the share of homes that are still for sale, at 4, 13 and 26 weeks
std::vector<double> assignYhatToNode(Node& node) {
  const VectorXd y = node.node_ys(), sold = node.node_X_others().col(0);
  std::vector<double> curve;
  double unsold = 1;
  for (int week = 1; week <= 26; week++) {
    const double for_sale = (y.array() >= week).count();
    const double sales = ((y.array() == week) && (sold.array() == 1)).count();
    if (for_sale > 0) unsold *= 1 - sales / for_sale;
    if (week == 4 || week == 13 || week == 26) curve.push_back(unsold);
  }
  return curve;
}
