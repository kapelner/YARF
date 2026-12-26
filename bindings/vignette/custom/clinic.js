// features: 0 age, 1 bmi, 2 systolic blood pressure, 3 hba1c (a blood test: not every patient has it)

// what is measured anyway is always tried, the blood test only at every second node
function tryVars(node) {
  const vars = [0, 1, 2];
  if (node.rng().rand() < 0.5) vars.push(3);
  return node.rng().shuffle(vars);  // a random order settles ties
}

// only cutoffs that a doctor knows
function tryVals(node, j) {
  return [[40, 50, 60, 70], [25, 30, 35], [120, 130, 140, 160], [5.7, 6.5, 8.0]][j];
}

// at least 15 different patients: the bootstrap repeats some, and nodeSize() counts them again
function makeNodeIntoLeaf(node) { return new Set(node.indices()).size < 15; }

// nobody orders the blood test for a patient who looks healthy, so a missing hba1c goes with the low ones
function missingDirection(node, j, split_value) { return j === 3 ? -1 : 0; }

// keep the spread of the outcome with every node, to look at later
function nodeAfterNodeBirth(node) {
  const y = node.node_ys(), m = node.y_mean();
  node.set_other_info("sd", [Math.sqrt(y.reduce((sum, v) => sum + (v - m) ** 2, 0) / y.length)]);
}
