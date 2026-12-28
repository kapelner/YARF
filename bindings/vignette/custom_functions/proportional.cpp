// minus the log-likelihood of a node if all costs have the same mean and spread in proportion to it (a gamma distribution),
// without the terms that no split changes
double nodeCost(Node& node) { return node.nodeSize() * std::log(node.y_mean()); }
