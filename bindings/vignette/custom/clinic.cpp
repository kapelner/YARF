// features: 0 age, 1 bmi, 2 systolic blood pressure, 3 hba1c (a blood test: not every patient has it)

// what is measured anyway is always tried, the blood test only at every second node
std::vector<int> tryVars(Node& node) {
  std::vector<int> vars = {0, 1, 2};
  if (node.rng().rand() < 0.5) vars.push_back(3);
  node.rng().shuffle(vars);  // a random order settles ties
  return vars;
}

// only cutoffs that a doctor knows
std::vector<double> tryVals(Node& node, int j) {
  switch (j) {
    case 0: return {40, 50, 60, 70};
    case 1: return {25, 30, 35};
    case 2: return {120, 130, 140, 160};
    default: return {5.7, 6.5, 8.0};
  }
}

// at least 15 different patients: the bootstrap repeats some, and nodeSize() counts them again
bool makeNodeIntoLeaf(Node& node) {
  std::vector<int> rows = node.indices();
  std::sort(rows.begin(), rows.end());
  return std::unique(rows.begin(), rows.end()) - rows.begin() < 15;
}

// nobody orders the blood test for a patient who looks healthy, so a missing hba1c goes with the low ones
int missingDirection(Node& node, int j, double split_value) { return j == 3 ? -1 : 0; }

// keep the spread of the outcome with every node, to look at later
void nodeAfterNodeBirth(Node& node) {
  const VectorXd y = node.node_ys();
  node.other_info["sd"] = {std::sqrt((y.array() - y.mean()).square().mean())};
}
