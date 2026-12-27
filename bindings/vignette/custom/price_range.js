// the 10%, 50% and 90% quantiles of the training prices, weighted by how often each home shares a leaf with this one
function aggregateYhatsIntoOneYhat(y_hats, query, yarf) {
  const w = query.weights(), y = yarf.data.y;
  const order = Array.from(y.keys()).sort((i, j) => y[i] - y[j]);
  return [0.1, 0.5, 0.9].map(p => {
    let sum = 0;
    for (const i of order) {
      sum += w[i];
      if (sum >= p - 1e-9) return y[i];
    }
    return y[order[order.length - 1]];
  });
}
