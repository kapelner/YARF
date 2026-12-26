// Xother has one column: 1 for the drug, 0 for the placebo
function arms_of(y, drug) {
  const a = {n1: 0, n0: 0, sum1: 0, sum0: 0};
  for (let i = 0; i < y.length; i++) {
    if (drug[i][0] === 1) { a.n1++; a.sum1 += y[i]; } else { a.n0++; a.sum0 += y[i]; }
  }
  return a;
}

function effect(a) { return a.sum1 / a.n1 - a.sum0 / a.n0; }

// a good split has daughters whose effects are far apart
function totalChildrenCost(left, right) {
  const l = arms_of(left.node_ys(), left.node_X_others());
  const r = arms_of(right.node_ys(), right.node_X_others());
  if (Math.min(l.n1, l.n0, r.n1, r.n0) < 5) return Infinity;  // too few patients in an arm to compare
  const n_l = l.n1 + l.n0, n_r = r.n1 + r.n0, gap = effect(l) - effect(r);
  return -n_l * n_r / (n_l + n_r) * gap * gap;
}

// the cost of a node plays no role here, only which split is best: the engine's rule "lower than the node" does not apply
function chooseSplit(node, candidates) {
  let best = -1, lowest = 0;
  for (let k = 0; k < candidates.size(); k++) {
    const cost = candidates.get(k).cost;
    if (cost < lowest) { best = k; lowest = cost; }
  }
  if (best === -1) return -1;
  // honesty: the leaves are estimated from the other half of the patients, who must be there in both arms on both sides
  const data = node.data();
  for (const rows of [candidates.left_other_indices(best), candidates.right_other_indices(best)]) {
    let treated = 0;
    for (const i of rows) treated += data.Xother_at(i, 0) === 1 ? 1 : 0;
    if (treated < 5 || rows.length - treated < 5) return -1;
  }
  return best;
}

function assignYhatToNode(node) { return effect(arms_of(node.other_ys(), node.other_X_others())); }
