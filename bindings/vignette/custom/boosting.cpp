// each tree is fitted to what the trees before it have left over
void prepareTree(Tree& tree, Forest& yarf) {
  VectorXd left_over = yarf.data.y;
  for (int t = 0; t < tree.tree_num; t++) left_over -= 0.1 * yarf.fitted(t);
  tree.y.assign(left_over.data(), left_over.data() + left_over.size());
}

double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { return 0.1 * y_hats.sum(); }
