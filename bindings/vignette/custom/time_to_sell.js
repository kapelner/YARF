// y is the time in weeks; Xother has one column: 1 if the home was sold then, 0 if it was still for sale when we last looked

// for each week: how many homes were for sale, and how many of them were sold
function life_table(node) {
  const y = node.node_ys(), other = node.node_X_others();
  const for_sale = new Array(28).fill(0), sales = new Array(28).fill(0);
  for (let i = 0; i < y.length; i++) {
    for_sale[y[i]]++;
    sales[y[i]] += other[i][0];
  }
  for (let week = 26; week >= 1; week--) for_sale[week] += for_sale[week + 1];
  return {for_sale, sales, num_sold: sales.reduce((a, b) => a + b, 0)};
}

// minus the log-rank statistic: how different are the times on the two sides?
function totalChildrenCost(left, right) {
  const l = life_table(left), r = life_table(right);
  if (l.num_sold < 3 || r.num_sold < 3) return Infinity;
  let observed_minus_expected = 0, variance = 0;
  for (let week = 1; week <= 26; week++) {
    const for_sale = l.for_sale[week] + r.for_sale[week], sales = l.sales[week] + r.sales[week];
    if (sales === 0 || for_sale < 2) continue;
    const share = l.for_sale[week] / for_sale;
    observed_minus_expected += l.sales[week] - sales * share;
    variance += sales * share * (1 - share) * (for_sale - sales) / (for_sale - 1);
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

// the Kaplan-Meier curve of the leaf: the share of homes that are still for sale, at 4, 13 and 26 weeks
function assignYhatToNode(node) {
  const {for_sale, sales} = life_table(node), curve = [];
  let unsold = 1;
  for (let week = 1; week <= 26; week++) {
    if (for_sale[week] > 0) unsold *= 1 - sales[week] / for_sale[week];
    if (week === 4 || week === 13 || week === 26) curve.push(unsold);
  }
  return curve;
}
