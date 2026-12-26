// feature 0 is the temperature outside. The best line through the observations of a node: intercept, slope, and what it leaves over
function line_through(node) {
  const x = node.node_Xs_by_feature(0), y = node.node_ys();
  const n = x.length;
  let x_bar = 0, y_bar = 0, sxx = 0, sxy = 0, syy = 0;
  for (let i = 0; i < n; i++) { x_bar += x[i] / n; y_bar += y[i] / n; }
  for (let i = 0; i < n; i++) {
    sxx += (x[i] - x_bar) * (x[i] - x_bar);
    sxy += (x[i] - x_bar) * (y[i] - y_bar);
    syy += (y[i] - y_bar) * (y[i] - y_bar);
  }
  const slope = n >= 10 && sxx > 1 ? sxy / sxx : 0;  // too little to go by: a flat line
  return [y_bar - slope * x_bar, slope, syy - slope * sxy];
}

// a good split has daughters where a line fits well
function nodeCost(node) { return line_through(node)[2]; }

// a leaf keeps its line ...
function assignYhatToNode(node) {
  const line = line_through(node);
  node.set_other_info("line", [line[0], line[1]]);
  return node.y_mean();
}

// ... and predicts from it
function predictAtLeaf(leaf, x) {
  const line = leaf.get_other_info("line");
  return line[0] + line[1] * x[0];
}
