// no home of this kind costs more than 40, so a leaf with such a price holds a typing error
bool predictIf(Node& leaf) { return leaf.node_ys().maxCoeff() < 40; }
