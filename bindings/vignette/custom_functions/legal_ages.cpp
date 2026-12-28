// the age (feature 0) matters only where the law says so. For all others, the midpoints as usual
std::vector<double> tryVals(Node& node, int j) {
  if (j == 0) return {17.5, 64.5};
  const VectorXd x = node.uniqueXvals(j);
  std::vector<double> midpoints;
  for (int i = 1; i < x.size(); i++) midpoints.push_back((x[i - 1] + x[i]) / 2);
  return midpoints;
}
