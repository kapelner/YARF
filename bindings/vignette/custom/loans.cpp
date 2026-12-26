// features 0 and 1 are log(loan) and log(income): their difference is the log of the loan-to-income ratio.
// Ten cutoffs are tried, at random observations of the node.
std::vector<CustomSplit> trySplits(Node& node) {
  const VectorXd ratio = node.node_Xs_by_feature(0) - node.node_Xs_by_feature(1);
  std::vector<CustomSplit> splits;
  for (int k = 0; k < 10; k++) splits.push_back({{0, 1}, {ratio[node.rng().rand_int(ratio.size())]}});
  return splits;
}

bool goesRight(const VectorXd& x, const CustomSplit& split) { return x[0] - x[1] > split.values[0]; }
