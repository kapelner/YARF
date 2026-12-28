// SAFETY comes from shared_scripts
double assignYhatToNode(Node& node) { return percentile(node.node_ys(), SAFETY); }
