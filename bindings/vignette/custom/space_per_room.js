// features 0 and 1 are the size and the number of rooms. Ten cutoffs for their ratio are tried, at random homes of the node.
function trySplits(node) {
  const size = node.node_Xs_by_feature(0), rooms = node.node_Xs_by_feature(1);
  const splits = [];
  for (let k = 0; k < 10; k++) {
    const i = node.rng().rand_int(size.length);
    splits.push({features: [0, 1], values: [size[i] / rooms[i]]});
  }
  return splits;
}

function goesRight(x, split) { return x[0] / x[1] > split.values[0]; }
