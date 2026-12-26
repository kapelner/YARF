// y is the time in months; Xother has one column: 1 if the machine failed then, 0 if it still ran when we last looked

// for each month: how many machines were at risk, and how many of them failed
function life_table(node) {
  const y = node.node_ys(), other = node.node_X_others();
  const at_risk = new Array(38).fill(0), deaths = new Array(38).fill(0);
  for (let i = 0; i < y.length; i++) {
    at_risk[y[i]]++;
    deaths[y[i]] += other[i][0];
  }
  for (let month = 36; month >= 1; month--) at_risk[month] += at_risk[month + 1];
  return {at_risk, deaths, failures: deaths.reduce((a, b) => a + b, 0)};
}

// minus the log-rank statistic: how different are the lifetimes on the two sides?
function totalChildrenCost(left, right) {
  const l = life_table(left), r = life_table(right);
  if (l.failures < 3 || r.failures < 3) return Infinity;
  let observed_minus_expected = 0, variance = 0;
  for (let month = 1; month <= 36; month++) {
    const at_risk = l.at_risk[month] + r.at_risk[month], deaths = l.deaths[month] + r.deaths[month];
    if (deaths === 0 || at_risk < 2) continue;
    const share = l.at_risk[month] / at_risk;
    observed_minus_expected += l.deaths[month] - deaths * share;
    variance += deaths * share * (1 - share) * (at_risk - deaths) / (at_risk - 1);
  }
  return variance > 0 ? -observed_minus_expected * observed_minus_expected / variance : Infinity;
}

// the split with the largest statistic, if it is at least 2
function chooseSplit(node, candidates) {
  let best = -1, lowest = -2;
  for (let k = 0; k < candidates.size(); k++) {
    const cost = candidates.get(k).cost;
    if (cost < lowest) { best = k; lowest = cost; }
  }
  return best;
}

// the Kaplan-Meier curve of the leaf, at 12, 24 and 36 months
function assignYhatToNode(node) {
  const {at_risk, deaths} = life_table(node), curve = [];
  let alive = 1;
  for (let month = 1; month <= 36; month++) {
    if (at_risk[month] > 0) alive *= 1 - deaths[month] / at_risk[month];
    if (month % 12 === 0) curve.push(alive);
  }
  return curve;
}
