#include <numeric>

// the 80% quantile of the demand on the training days, weighted by how often each shares a leaf with this day
double aggregateYhatsIntoOneYhat(MatrixXd& y_hats, const Query& query, Forest& yarf) {
  const VectorXd weights = query.weights(), &demand = yarf.data.y;
  std::vector<int> days(demand.size());
  std::iota(days.begin(), days.end(), 0);
  std::sort(days.begin(), days.end(), [&](int i, int j) { return demand[i] < demand[j]; });
  double sum = 0;
  for (int i : days) {
    sum += weights[i];
    if (sum >= 0.8) return demand[i];
  }
  return demand[days.back()];
}
