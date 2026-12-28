// what it costs to answer (column) if the truth is (row): green, yellow, red
const double COST[3][3] = {{0, 1, 4}, {2, 0, 1}, {20, 4, 0}};

// the answer that would have cost least for the patients of the leaf. Classes are counted from 1
double assignYhatToNode(Node& node) {
  const VectorXd truth = node.node_ys();
  double total[3] = {0, 0, 0};
  for (double k : truth) {
    for (int answer = 0; answer < 3; answer++) total[answer] += COST[static_cast<int>(k) - 1][answer];
  }
  return 1 + (std::min_element(total, total + 3) - total);
}
