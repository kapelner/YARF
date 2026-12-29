#include <map>

// the log-likelihood of the classes of a node
double log_likelihood(Node& node) {
  std::map<double, int> count;
  for (double y : node.node_ys()) count[y]++;
  double sum = 0;
  for (const auto& [y, n] : count) sum += n * std::log(static_cast<double>(n) / node.nodeSize());
  return sum;
}

// undo a split that explains no more than noise would: its gain in the log-likelihood is below a penalty, as in the BIC
bool pruneIf(Node& node) {
  if (node.is_leaf) return false;
  const double gain = log_likelihood(*node.left) + log_likelihood(*node.right) - log_likelihood(node);
  return 2 * gain < 3 * std::log(node.nodeSize());
}
