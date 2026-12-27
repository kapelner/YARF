// features: 0 size, 1 rooms, 2 year built, 3 distance, 4 energy (from a certificate: not every home has one), 5 garden, 6 photos, 7 staged,
// 8 to 11 the areas

// what anybody can see is always tried, the certificate only at every second node, and never the photos or the staging
function tryVars(node) {
  const vars = [0, 1, 2, 3, 5, 8, 9, 10, 11];
  if (node.rng().rand() < 0.5) vars.push(4);
  return node.rng().shuffle(vars);  // a random order settles ties
}

// only cutoffs that appraisers use
function tryVals(node, j) {
  const cutoffs = [[50, 75, 100, 125, 150, 200], [1, 2, 3, 4, 5], [1945, 1970, 2000], [0.5, 1, 2, 5], [50, 100, 150, 200, 250]];
  return j < cutoffs.length ? cutoffs[j] : [0.5];  // yes or no
}

// at least 10 different homes: the bootstrap repeats some, and nodeSize() counts them again
function makeNodeIntoLeaf(node) { return new Set(node.indices()).size < 10; }

// who hides the certificate has a reason: a missing energy value goes with the high ones
function missingDirection(node, j, split_value) { return j === 4 ? 1 : 0; }

// keep the spread of the prices with every node, to look at later
function nodeAfterNodeBirth(node) {
  const prices = node.node_ys(), mean = node.y_mean();
  let sum = 0;
  for (const price of prices) sum += (price - mean) * (price - mean);
  node.set_other_info("sd", [Math.sqrt(sum / prices.length)]);
}
