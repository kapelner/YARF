// stop when the last 50 trees have improved the out-of-bag error by less than half a percent of itself
function hasConverged(oob_costs, yarf) {
  const n = oob_costs.length;
  return n >= 100 && oob_costs[n - 51] - oob_costs[n - 1] < 0.005 * oob_costs[n - 1];
}
