// what a split saves, halved with each level: rules with few conditions are easier to explain
double splitPriority(Node& node, const Candidate& split) {
  return (node.cost() - split.cost) / std::pow(2, node.depth - 1);
}
