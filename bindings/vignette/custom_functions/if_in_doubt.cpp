// class 1 is healthy and class 2 is sick. Missing a sick one costs 10, a needless test costs 1
double assignYhatToNode(Node& node) {
  const double sick = (node.node_ys().array() == 2).cast<double>().mean();
  return 10 * sick > 1 - sick ? 2 : 1;
}
