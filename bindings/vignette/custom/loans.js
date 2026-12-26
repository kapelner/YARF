// features 0 and 1 are log(loan) and log(income): their difference is the log of the loan-to-income ratio.
// Ten cutoffs are tried, at random observations of the node.
function trySplits(node) {
  const loan = node.node_Xs_by_feature(0), income = node.node_Xs_by_feature(1);
  const splits = [];
  for (let k = 0; k < 10; k++) {
    const i = node.rng().rand_int(loan.length);
    splits.push({features: [0, 1], values: [loan[i] - income[i]]});
  }
  return splits;
}

function goesRight(x, split) { return x[0] - x[1] > split.values[0]; }
