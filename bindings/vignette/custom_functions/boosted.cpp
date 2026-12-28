// each tree is grown on what the forest so far leaves over. The forest predicts the mean of its 100 trees, so a tree
// that is to add 0.1 of its own fit must be grown on 0.1 * 100 times the rest
void prepareTree(Tree& tree, Forest& yarf) {
  const double num_trees = 100;
  VectorXd rest = yarf.data.y;
  for (int t = 0; t < tree.tree_num; t++) rest -= yarf.fitted(t) / num_trees;
  rest *= 0.1 * num_trees;
  tree.y.assign(rest.data(), rest.data() + rest.size());
}
