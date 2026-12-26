// what a split saves, halved with each level: rules with few conditions are easier to explain
function splitPriority(node, split) {
  return (node.cost() - split.cost) / 2 ** (node.depth - 1);
}
