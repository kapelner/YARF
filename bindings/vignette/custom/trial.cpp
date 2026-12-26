// Xother has one column: 1 for the drug, 0 for the placebo
struct Arms { double n1 = 0, n0 = 0, sum1 = 0, sum0 = 0; };

Arms arms_of(const VectorXd& y, const MatrixXd& drug) {
  Arms a;
  for (int i = 0; i < y.size(); i++) {
    if (drug(i, 0) == 1) { a.n1++; a.sum1 += y[i]; } else { a.n0++; a.sum0 += y[i]; }
  }
  return a;
}

double effect(const Arms& a) { return a.sum1 / a.n1 - a.sum0 / a.n0; }

// a good split has daughters whose effects are far apart
double totalChildrenCost(Node& left, Node& right) {
  const Arms l = arms_of(left.node_ys(), left.node_X_others());
  const Arms r = arms_of(right.node_ys(), right.node_X_others());
  if (std::min({l.n1, l.n0, r.n1, r.n0}) < 5) return INFINITY;  // too few patients in an arm to compare
  const double n_l = l.n1 + l.n0, n_r = r.n1 + r.n0, gap = effect(l) - effect(r);
  return -n_l * n_r / (n_l + n_r) * gap * gap;
}

// the cost of a node plays no role here, only which split is best: the engine's rule "lower than the node" does not apply
int chooseSplit(Node& node, const Candidates& candidates) {
  int best = -1;
  double lowest = 0;
  for (int k = 0; k < candidates.size(); k++) {
    if (candidates[k].cost < lowest) { best = k; lowest = candidates[k].cost; }
  }
  if (best == -1) return -1;
  // honesty: the leaves are estimated from the other half of the patients, who must be there in both arms on both sides
  for (const std::vector<int>& rows : {candidates.left_other_indices(best), candidates.right_other_indices(best)}) {
    int treated = 0;
    for (int i : rows) treated += node.data().Xother(i, 0) == 1;
    if (treated < 5 || static_cast<int>(rows.size()) - treated < 5) return -1;
  }
  return best;
}

double assignYhatToNode(Node& node) { return effect(arms_of(node.other_ys(), node.other_X_others())); }
