// the standard deviation of the node, not the sum of squares, which grows with the number of deliveries
double proxNodeCost(Node& node) { return std::sqrt(node.cost() / node.nodeSize()); }
