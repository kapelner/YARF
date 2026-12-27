// features: 0 size, 1 rooms, 2 year built, 3 distance, 4 energy (from a certificate: not every home has one), 5 garden, 6 photos, 7 staged,
// 8 to 11 the areas

// what anybody can see is always tried, the certificate only at every second node, and never the photos or the staging
std::vector<int> tryVars(Node& node) {
  std::vector<int> vars = {0, 1, 2, 3, 5, 8, 9, 10, 11};
  if (node.rng().rand() < 0.5) vars.push_back(4);
  node.rng().shuffle(vars);  // a random order settles ties
  return vars;
}

// only cutoffs that appraisers use
std::vector<double> tryVals(Node& node, int j) {
  switch (j) {
    case 0: return {50, 75, 100, 125, 150, 200};
    case 1: return {1, 2, 3, 4, 5};
    case 2: return {1945, 1970, 2000};
    case 3: return {0.5, 1, 2, 5};
    case 4: return {50, 100, 150, 200, 250};
    default: return {0.5};  // yes or no
  }
}

// at least 10 different homes: the bootstrap repeats some, and nodeSize() counts them again
bool makeNodeIntoLeaf(Node& node) {
  std::vector<int> rows = node.indices();
  std::sort(rows.begin(), rows.end());
  return std::unique(rows.begin(), rows.end()) - rows.begin() < 10;
}

// who hides the certificate has a reason: a missing energy value goes with the high ones
int missingDirection(Node& node, int j, double split_value) { return j == 4 ? 1 : 0; }

// keep the spread of the prices with every node, to look at later
void nodeAfterNodeBirth(Node& node) {
  const VectorXd prices = node.node_ys();
  const double mean = node.y_mean();
  double sum = 0;
  for (double price : prices) sum += (price - mean) * (price - mean);
  node.other_info["sd"] = {std::sqrt(sum / prices.size())};
}
