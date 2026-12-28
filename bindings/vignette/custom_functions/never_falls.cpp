double mean_response(const std::vector<int>& rows, Node& node) {
  double sum = 0;
  for (int i : rows) sum += node.data().y[i];
  return sum / rows.size();
}

// the split with the lowest cost, but on a risk factor (features 0 to 3) only if the higher values have the higher mean
int chooseSplit(Node& node, const Candidates& candidates) {
  int best = -1;
  double lowest = node.cost();
  for (int k = 0; k < candidates.size(); k++) {
    if (candidates[k].cost >= lowest) continue;
    if (candidates[k].feature <= 3 &&
        mean_response(candidates.left_indices(k), node) > mean_response(candidates.right_indices(k), node)) continue;
    best = k;
    lowest = candidates[k].cost;
  }
  return best;
}
