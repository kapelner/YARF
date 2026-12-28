// what a split saves counts only as far as it is about patients of 65 and more (feature 0 is the age)
double splitPriority(Node& node, const Candidate& split) {
  const double elderly = (node.node_Xs_by_feature(0).array() >= 65).cast<double>().mean();
  return elderly * (node.cost() - split.cost);
}
