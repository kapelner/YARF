// feature 0 is the variant of the enzyme, 0 or 1. As long as a node has patients of both, nothing else is tried
std::vector<int> tryVars(Node& node) {
  const double share = node.node_Xs_by_feature(0).mean();
  if (share > 0 && share < 1) return {0};
  std::vector<int> others;
  for (int j = 1; j < node.data().p; j++) others.push_back(j);
  node.rng().shuffle(others);  // a random order settles ties
  return others;
}
