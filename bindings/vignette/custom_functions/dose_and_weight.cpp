// always try the dose (feature 0) and the weight (feature 1), and 5 of the biomarkers
std::vector<int> tryVars(Node& node) {
  std::vector<int> biomarkers;
  for (int j = 2; j < node.data().p; j++) biomarkers.push_back(j);
  node.rng().shuffle(biomarkers);
  std::vector<int> vars = {0, 1};
  vars.insert(vars.end(), biomarkers.begin(), biomarkers.begin() + 5);
  node.rng().shuffle(vars);  // a random order settles ties
  return vars;
}
