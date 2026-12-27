// features 0 and 1 are the size and the number of rooms. Ten cutoffs for their ratio are tried, at random homes of the node.
std::vector<CustomSplit> trySplits(Node& node) {
  const VectorXd size = node.node_Xs_by_feature(0), rooms = node.node_Xs_by_feature(1);
  std::vector<CustomSplit> splits;
  for (int k = 0; k < 10; k++) {
    const int i = node.rng().rand_int(size.size());
    splits.push_back({{0, 1}, {size[i] / rooms[i]}});
  }
  return splits;
}

bool goesRight(const VectorXd& x, const CustomSplit& split) { return x[0] / x[1] > split.values[0]; }
