// the columns of the 30 shops come last, after the 2 other features
const int FIRST = 2, SHOPS = 30;

// order the shops of the node by their mean sales, and try to cut this list at each place
std::vector<CustomSplit> trySplits(Node& node) {
  const VectorXd sales = node.node_ys();
  std::vector<std::pair<double, int>> shops;
  for (int j = FIRST; j < FIRST + SHOPS; j++) {
    const VectorXd here = node.node_Xs_by_feature(j);  // 1 for the days of this shop, 0 for others
    if (here.sum() > 0) shops.push_back({here.dot(sales) / here.sum(), j});
  }
  std::sort(shops.begin(), shops.end());
  std::vector<CustomSplit> splits;
  std::vector<double> best_shops;
  for (int k = static_cast<int>(shops.size()) - 1; k > 0; k--) {
    best_shops.push_back(shops[k].second);
    splits.push_back({{FIRST}, best_shops});
  }
  return splits;
}

// the shops of the list go right
bool goesRight(const VectorXd& x, const CustomSplit& split) {
  for (double shop : split.values) {
    if (x[static_cast<int>(shop)] == 1) return true;
  }
  return false;
}
