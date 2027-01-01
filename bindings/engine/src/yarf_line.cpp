// The line through out-of-bag predictions: see yarf_line.h
#include "yarf_forest.h"

#include "yarf_line.h"
#include "yarf_math.h"

namespace yarf {

namespace {

// weighted sums over rows, of the distances to fixed centers
struct Moments {
  double w = 0, x = 0, y = 0, xx = 0, xy = 0;
};

class MomentSums {
 public:
  void add(double weight, double x, double y) {
    w_.add(weight);
    x_.add(weight * x);
    y_.add(weight * y);
    xx_.add(weight * x * x);
    xy_.add(weight * x * y);
  }
  Moments value() const { return Moments{w_.value(), x_.value(), y_.value(), xx_.value(), xy_.value()}; }

 private:
  Sum w_, x_, y_, xx_, xy_;
};

// What both functions need: which rows count, and the predictions and responses without their means, so that what is taken away from a sum loses no digits
class LineData {
 public:
  LineData(const std::vector<double>& y_hat, const std::vector<double>& y, const std::vector<double>& weights) : y_hat_(y_hat), y_(y), weights_(weights) {
    if (y_hat.size() != y.size() || (!weights.empty() && weights.size() != y.size())) {
      throw std::invalid_argument("line: there must be a prediction and a weight for each response");
    }
    MomentSums sums;
    for (std::size_t i = 0; i < y.size(); i++) {
      if (counts(i)) {
        sums.add(weight(i), y_hat[i], y[i]);
      }
    }
    const Moments all = sums.value();
    if (!(all.w > 0)) {
      throw std::invalid_argument("no observation has a response and an out-of-bag prediction, so the predictions cannot be corrected");
    }
    center_x_ = all.x / all.w;
    center_y_ = all.y / all.w;
  }
  bool counts(std::size_t i) const { return !is_missing(y_hat_[i]) && !is_missing(y_[i]) && weight(i) > 0; }
  void add_to(MomentSums& sums, std::size_t i) const { sums.add(weight(i), y_hat_[i] - center_x_, y_[i] - center_y_); }
  Line line_of(const Moments& m) const {
    const double mean_x = m.x / m.w, mean_y = m.y / m.w, sxx = m.xx - m.x * mean_x, sxy = m.xy - m.x * mean_y;
    // predictions that are all the same, but for rounding, have no slope
    const double rounding = 1e-14 * (std::abs(center_x_) + std::abs(mean_x));
    const double slope = sxx > m.w * rounding * rounding && sxy > 0 ? sxy / sxx : 0;
    return Line{center_y_ + mean_y - slope * (center_x_ + mean_x), slope};
  }

 private:
  double weight(std::size_t i) const { return weights_.empty() ? 1 : weights_[i]; }

  const std::vector<double>&y_hat_, &y_, &weights_;
  double center_x_ = 0, center_y_ = 0;
};

// The sums over rows in an order, up to each place
class RunningMoments {
 public:
  explicit RunningMoments(const LineData& data) : data_(data), sums_(1), counts_(1, 0) {}
  void add(std::size_t row) {
    counts_.push_back(counts_.back() + (data_.counts(row) ? 1 : 0));
    if (data_.counts(row)) {
      data_.add_to(all_, row);
    }
    sums_.push_back(all_.value());
  }
  // adds `sign` times the sums over the places from `begin` up to before `end`
  void add_to(Moments& m, int& num, std::size_t begin, std::size_t end, int sign) const {
    const Moments &a = sums_[begin], &b = sums_[end];
    m.w += sign * (b.w - a.w);
    m.x += sign * (b.x - a.x);
    m.y += sign * (b.y - a.y);
    m.xx += sign * (b.xx - a.xx);
    m.xy += sign * (b.xy - a.xy);
    num += sign * (counts_[end] - counts_[begin]);
  }

 private:
  const LineData& data_;
  MomentSums all_;
  std::vector<Moments> sums_;
  std::vector<int> counts_;
};

// Each line is fitted to all rows but those at most `gap` before or after, and those of the cluster
std::vector<double> on_lines_without_gap(const LineData& data, const std::vector<double>& y_hat, const std::vector<int>& clusters, int gap) {
  const std::size_t n = y_hat.size(), distance = static_cast<std::size_t>(gap);
  RunningMoments in_time(data), by_cluster(data);
  for (std::size_t i = 0; i < n; i++) {
    in_time.add(i);
  }
  // the rows of each cluster are next to each other in `order`, and in the order of time
  std::vector<std::size_t> order, starts;
  if (!clusters.empty()) {
    starts.assign(2 + static_cast<std::size_t>(*std::max_element(clusters.begin(), clusters.end())), 0);
    for (int cluster : clusters) {
      starts[static_cast<std::size_t>(cluster) + 1]++;
    }
    for (std::size_t c = 1; c < starts.size(); c++) {
      starts[c] += starts[c - 1];
    }
    std::vector<std::size_t> next = starts;
    order.resize(n);
    for (std::size_t i = 0; i < n; i++) {
      order[next[static_cast<std::size_t>(clusters[i])]++] = i;
    }
    for (std::size_t row : order) {
      by_cluster.add(row);
    }
  }
  std::vector<double> result(n, MISSING);
  for (std::size_t i = 0; i < n; i++) {
    if (is_missing(y_hat[i])) {
      continue;
    }
    const std::size_t begin = i - std::min(i, distance), end = std::min(n, i + distance + 1);
    Moments m;
    int num = 0;
    in_time.add_to(m, num, 0, begin, 1);
    in_time.add_to(m, num, end, n, 1);
    if (!clusters.empty()) {  // those of the cluster that are further away
      const std::size_t from = starts[static_cast<std::size_t>(clusters[i])], to = starts[static_cast<std::size_t>(clusters[i]) + 1];
      const auto place = [&](std::size_t row) { return static_cast<std::size_t>(std::lower_bound(order.begin() + static_cast<std::ptrdiff_t>(from), order.begin() + static_cast<std::ptrdiff_t>(to), row) - order.begin()); };
      by_cluster.add_to(m, num, from, place(begin), -1);
      by_cluster.add_to(m, num, place(end), to, -1);
    }
    if (num > 0) {
      const Line line = data.line_of(m);
      result[i] = line.intercept + line.slope * y_hat[i];
    }
  }
  return result;
}

}  // namespace

Line fit_line(const std::vector<double>& y_hat, const std::vector<double>& y, const std::vector<double>& weights) {
  const LineData data(y_hat, y, weights);
  MomentSums sums;
  for (std::size_t i = 0; i < y.size(); i++) {
    if (data.counts(i)) {
      data.add_to(sums, i);
    }
  }
  return data.line_of(sums.value());
}

std::vector<double> on_lines_without(const std::vector<double>& y_hat, const std::vector<double>& y, const std::vector<double>& weights, const std::vector<int>& clusters, int gap) {
  if (!clusters.empty() && clusters.size() != y.size()) {
    throw std::invalid_argument("line: there must be a cluster for each response");
  }
  const LineData data(y_hat, y, weights);
  if (gap > 0) {
    return on_lines_without_gap(data, y_hat, clusters, gap);
  }
  const auto unit_of = [&clusters](std::size_t i) { return clusters.empty() ? i : static_cast<std::size_t>(clusters[i]); };
  const std::size_t num_units = clusters.empty() ? y.size() : 1 + static_cast<std::size_t>(*std::max_element(clusters.begin(), clusters.end()));
  MomentSums all;
  std::vector<MomentSums> of_unit(num_units);
  std::vector<char> counts(num_units, 0);
  std::size_t num_known = 0;
  for (std::size_t i = 0; i < y.size(); i++) {
    if (data.counts(i)) {
      data.add_to(all, i);
      data.add_to(of_unit[unit_of(i)], i);
      num_known += counts[unit_of(i)] == 0 ? 1 : 0;
      counts[unit_of(i)] = 1;
    }
  }
  const Moments total = all.value();
  std::vector<double> result(y.size(), MISSING);
  for (std::size_t i = 0; i < y.size(); i++) {
    const std::size_t unit = unit_of(i);
    if (is_missing(y_hat[i]) || (num_known == 1 && counts[unit] != 0)) {
      continue;
    }
    const Moments own = of_unit[unit].value();
    const Line line = data.line_of(Moments{total.w - own.w, total.x - own.x, total.y - own.y, total.xx - own.xx, total.xy - own.xy});
    result[i] = line.intercept + line.slope * y_hat[i];
  }
  return result;
}

std::vector<double> on_lines_without(const ForestModel& model, const std::vector<double>& y_hat, int num_outputs) {
  const TrainingData& data = model.data();
  if (!data.is_a_regression) {
    throw std::invalid_argument("only the predictions of a regression can be put on a line");
  }
  if (num_outputs != 1) {
    throw std::invalid_argument("a line needs one prediction for each observation, but the model predicts " + std::to_string(num_outputs) + " numbers");
  }
  return on_lines_without(y_hat, std::vector<double>(data.y.data(), data.y.data() + data.n), data.weights, model.settings().clusters, model.settings().oob_gap);
}

void put_on_line(const Calibration& calibration, std::vector<double>& y_hat, bool differences) {
  if (calibration.method == CalibrationMethod::NONE) {
    return;
  }
  check_calibration(calibration, 0);
  const double intercept = differences ? 0 : calibration.curves[0].numbers[0], slope = calibration.curves[0].numbers[1];
  for (double& value : y_hat) {
    value = intercept + slope * value;
  }
}

}  // namespace yarf
