// the sum of the absolute errors around the median, instead of the squared errors around the mean
function nodeCost(node) {
  const y = node.node_ys(), m = median(y);
  let sum = 0;
  for (const v of y) sum += Math.abs(v - m);
  return sum;
}

function assignYhatToNode(node) { return median(node.node_ys()); }
