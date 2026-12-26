// each tree is fitted to what the trees before it have left over
function prepareTree(tree, yarf) {
  const left_over = yarf.data.y;
  for (let t = 0; t < tree.tree_num; t++) {
    const fitted = yarf.fitted(t);
    for (let i = 0; i < left_over.length; i++) left_over[i] -= 0.1 * fitted[i];
  }
  tree.y = left_over;
}

function aggregateYhatsIntoOneYhat(y_hats, yarf) { return 0.1 * y_hats.reduce((a, b) => a + b, 0); }
