// the usual sum of the two costs, and 60 for the split itself. A split is made only if this is less than the cost of the node
double totalChildrenCost(Node& left, Node& right) { return left.cost() + right.cost() + 60; }
