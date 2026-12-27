// the best single offer for all homes of a node is the 25th percentile of their prices, as 1 / (1 + 3) = 0.25
function nodeCost(node) {
  const prices = node.node_ys();
  node.y_pred = percentile(prices, 25);
  let total = 0;
  for (const price of prices) total += offer_cost(node.y_pred, price);
  return total;
}

function assignYhatToNode(node) { return node.y_pred; }

function oobCost(y_hat, y) { return offer_cost(y_hat, y); }
