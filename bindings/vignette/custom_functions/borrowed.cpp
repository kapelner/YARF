// a node moves away from its parent's value by what its own mean says, but less so if the parent was small already
void nodeAfterNodeBirth(Node& node) {
  double value = node.y_mean();
  if (node.parent != nullptr) {
    const double step = node.y_mean() - node.parent->y_mean();
    value = node.parent->other_info["value"][0] + step / (1 + 20.0 / node.parent->nodeSize());
  }
  node.other_info["value"] = {value};
}

double assignYhatToNode(Node& node) { return node.other_info["value"][0]; }
