// the best single number to bake for the days in this node is the 75th percentile, as 3 / (3 + 1) = 0.75
function nodeCost(node) {
  const demand = node.node_ys();
  node.y_pred = percentile(demand, 75);
  let total = 0;
  for (const d of demand) total += loaf_cost(node.y_pred, d);
  return total;
}

function assignYhatToNode(node) { return node.y_pred; }

function oobCost(y_hat, y) { return loaf_cost(y_hat, y); }
