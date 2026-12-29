// a node keeps the median of its parent and moves away from it by what its own median says, but less so if the parent was small
void nodeAfterNodeBirth(Node& node) {
  const double middle = median(node.node_ys());
  double value = middle;
  if (node.parent != nullptr) {
    const double step = middle - node.parent->other_info["median"][0];
    value = node.parent->other_info["value"][0] + step / (1 + 50.0 / node.parent->nodeSize());
  }
  node.other_info["median"] = {middle};
  node.other_info["value"] = {value};
}

double assignYhatToNode(Node& node) { return node.other_info["value"][0]; }
