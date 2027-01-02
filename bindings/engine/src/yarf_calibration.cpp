// The correction of probabilities: see yarf_calibration.h
#include "yarf_forest.h"

#include "yarf_calibration.h"
#include "yarf_math.h"

#include <numeric>

namespace yarf {

namespace {

// a probability of the forest, whether it is the class, and a weight
struct Judged {
  double p, hit, weight;
};

double logistic(double x) { return x >= 0 ? 1 / (1 + exp_of(-x)) : exp_of(x) / (1 + exp_of(x)); }

// log(1 + exp(x)) without overflow
double log_1_exp(double x) { return x > 0 ? x + log_of(1 + exp_of(-x)) : log_of(1 + exp_of(x)); }

// Newton's method, with steps that are halved until they help (Lin, Lin and Weng 2007, A note on Platt's probabilistic outputs for support vector machines, https://doi.org/10.1007/s10994-007-5018-6).
// The function is convex, so there is only one minimum.
CalibrationCurve fit_logistic(const std::vector<Judged>& rows) {
  Sum weight_of_hits, weight_of_all;
  for (const Judged& row : rows) {
    weight_of_all.add(row.weight);
    weight_of_hits.add(row.hit * row.weight);
  }
  const double scale = static_cast<double>(rows.size()) / weight_of_all.value();  // so that the mean weight is 1
  const double hits = scale * weight_of_hits.value(), others = static_cast<double>(rows.size()) - hits;
  const double goal_of_hits = (hits + 1) / (hits + 2), goal_of_others = 1 / (others + 2);
  const auto loss = [&](double intercept, double slope) {
    Sum sum;
    for (const Judged& row : rows) {
      const double f = intercept + slope * row.p, goal = row.hit > 0 ? goal_of_hits : goal_of_others;
      sum.add(scale * row.weight * (log_1_exp(f) - goal * f));
    }
    return sum.value();
  };
  double intercept = log_of((hits + 1) / (others + 1)), slope = 0, current = loss(intercept, slope);
  for (int step = 0; step < 100; step++) {
    Sum g0, g1, h00, h01, h11;
    for (const Judged& row : rows) {
      const double q = logistic(intercept + slope * row.p), w = scale * row.weight, d = w * (q - (row.hit > 0 ? goal_of_hits : goal_of_others)), h = w * q * (1 - q);
      g0.add(d);
      g1.add(d * row.p);
      h00.add(h);
      h01.add(h * row.p);
      h11.add(h * row.p * row.p);
    }
    if (std::abs(g0.value()) + std::abs(g1.value()) < 1e-10 * static_cast<double>(rows.size())) {
      break;
    }
    const double a = h00.value() + 1e-12, b = h01.value(), c = h11.value() + 1e-12, determinant = a * c - b * b;  // the small numbers are for probabilities that are all the same
    const double to_intercept = -(c * g0.value() - b * g1.value()) / determinant, to_slope = -(a * g1.value() - b * g0.value()) / determinant;
    bool better = false;
    for (double part = 1; part > 1e-10 && !better; part /= 2) {
      const double next = loss(intercept + part * to_intercept, slope + part * to_slope);
      if (next < current) {
        better = true;
        current = next;
        intercept += part * to_intercept;
        slope += part * to_slope;
      }
    }
    if (!better) {
      break;  // as good as rounding allows
    }
  }
  return CalibrationCurve{{intercept, slope}};
}

// Neighbors that fall are joined to their mean, as often as needed (Ayer, Brunk, Ewing, Reid and Silverman 1955, An empirical distribution function for sampling with incomplete information,
// https://doi.org/10.1214/aoms/1177728423)
CalibrationCurve fit_isotonic(std::vector<Judged> rows) {
  std::stable_sort(rows.begin(), rows.end(), [](const Judged& a, const Judged& b) { return a.p < b.p; });
  struct Block {
    double first, last;  // probabilities
    double weight, hits;
    double height() const { return hits / weight; }
  };
  std::vector<Block> blocks;
  for (std::size_t i = 0; i < rows.size();) {
    // equal probabilities, but for rounding
    Block block{rows[i].p, rows[i].p, 0, 0};
    for (; i < rows.size() && rows[i].p - block.first < 1e-15; i++) {
      block.weight += rows[i].weight;
      block.hits += rows[i].hit * rows[i].weight;
    }
    while (!blocks.empty() && blocks.back().height() >= block.height()) {
      block.first = blocks.back().first;
      block.weight += blocks.back().weight;
      block.hits += blocks.back().hits;
      blocks.pop_back();
    }
    blocks.push_back(block);
  }
  std::vector<double> places, heights;
  for (const Block& block : blocks) {
    for (double place : {block.first, block.last}) {
      if (places.empty() || place > places.back()) {
        places.push_back(place);
        heights.push_back(std::min(1.0, block.height()));
      }
    }
  }
  places.insert(places.end(), heights.begin(), heights.end());
  return CalibrationCurve{places};
}

double value_of(CalibrationMethod method, const CalibrationCurve& curve, double p) {
  const std::vector<double>& numbers = curve.numbers;
  if (method == CalibrationMethod::LOGISTIC) {
    return logistic(numbers[0] + numbers[1] * p);
  }
  const std::size_t num = numbers.size() / 2;
  const auto end = numbers.begin() + static_cast<std::ptrdiff_t>(num);
  const std::size_t right = static_cast<std::size_t>(std::upper_bound(numbers.begin(), end, p) - numbers.begin());  // the first point beyond p
  if (right == 0) {
    return numbers[num];
  }
  if (right == num) {
    return numbers[2 * num - 1];
  }
  const double x0 = numbers[right - 1], x1 = numbers[right], y0 = numbers[num + right - 1], y1 = numbers[num + right];
  return y0 + (y1 - y0) * ((p - x0) / (x1 - x0));
}

std::size_t num_rows_of(const std::vector<double>& probabilities, int num_classes, const std::vector<double>* y) {
  const std::size_t num = num_classes > 0 ? probabilities.size() / static_cast<std::size_t>(num_classes) : 0;
  if (num_classes < 2 || num * static_cast<std::size_t>(num_classes) != probabilities.size() || (y != nullptr && y->size() != num)) {
    throw std::invalid_argument("calibration: there must be a probability of each of at least two classes for each response");
  }
  return num;
}

}  // namespace

Calibration fit_calibration(CalibrationMethod method, const std::vector<double>& probabilities, int num_classes, const std::vector<double>& y, const std::vector<double>& weights) {
  const std::size_t num = num_rows_of(probabilities, num_classes, &y);
  Calibration result;
  result.method = method;
  if (method == CalibrationMethod::NONE) {
    return result;
  }
  if (method == CalibrationMethod::LINE) {
    throw std::invalid_argument("calibration: a line is for the predictions of a regression, not for probabilities");
  }
  for (int k = num_classes == 2 ? 1 : 0; k < num_classes; k++) {
    std::vector<Judged> rows;
    for (std::size_t i = 0; i < num; i++) {
      const double p = probabilities[static_cast<std::size_t>(k) * num + i], weight = weights.empty() ? 1 : weights[i];
      if (!is_missing(p) && !is_missing(y[i]) && weight > 0) {
        rows.push_back(Judged{p, y[i] == k + 1 ? 1.0 : 0.0, weight});
      }
    }
    if (rows.empty()) {
      throw std::invalid_argument("no observation has a response and an out-of-bag probability, so the probabilities cannot be corrected");
    }
    result.curves.push_back(method == CalibrationMethod::LOGISTIC ? fit_logistic(rows) : fit_isotonic(std::move(rows)));
  }
  return result;
}

void calibrate(const Calibration& calibration, std::vector<double>& probabilities, int num_classes) {
  if (calibration.method == CalibrationMethod::NONE) {
    return;
  }
  check_calibration(calibration, num_classes);
  const std::size_t num = num_rows_of(probabilities, num_classes, nullptr), K = static_cast<std::size_t>(num_classes);
  for (std::size_t i = 0; i < num; i++) {
    if (is_missing(probabilities[i])) {
      continue;
    }
    if (K == 2) {
      const double p = value_of(calibration.method, calibration.curves[0], probabilities[num + i]);
      probabilities[num + i] = p;
      probabilities[i] = 1 - p;
      continue;
    }
    Sum sum;
    for (std::size_t k = 0; k < K; k++) {
      double& p = probabilities[k * num + i];
      p = value_of(calibration.method, calibration.curves[k], p);
      sum.add(p);
    }
    for (std::size_t k = 0; k < K; k++) {
      double& p = probabilities[k * num + i];
      p = sum.value() > 0 ? p / sum.value() : 1.0 / num_classes;
    }
  }
}

void check_calibration(const Calibration& calibration, int num_classes) {
  if (calibration.method == CalibrationMethod::LINE) {
    const std::vector<double> line = calibration.curves.size() == 1 ? calibration.curves[0].numbers : std::vector<double>();
    if (num_classes != 0 || line.size() != 2 || !std::isfinite(line[0]) || !std::isfinite(line[1]) || line[1] < 0) {
      throw std::invalid_argument("the line that corrects the predictions does not fit the model or makes no sense");
    }
    return;
  }
  const bool none = calibration.method == CalibrationMethod::NONE, logistic_one = calibration.method == CalibrationMethod::LOGISTIC;
  bool right = none ? calibration.curves.empty() : num_classes >= 2 && calibration.curves.size() == static_cast<std::size_t>(num_classes == 2 ? 1 : num_classes);
  for (const CalibrationCurve& curve : calibration.curves) {
    const std::vector<double>& numbers = curve.numbers;
    right = right && std::all_of(numbers.begin(), numbers.end(), [](double number) { return std::isfinite(number); });
    if (logistic_one) {
      right = right && numbers.size() == 2;
      continue;
    }
    const std::size_t num = numbers.size() / 2;
    right = right && num > 0 && numbers.size() == 2 * num && numbers[num] >= 0 && numbers.back() <= 1;
    for (std::size_t k = 1; right && k < num; k++) {
      right = numbers[k - 1] < numbers[k] && numbers[num + k - 1] <= numbers[num + k];
    }
  }
  if (!right) {
    throw std::invalid_argument("the curves that correct the probabilities do not fit the classes or make no sense");
  }
}

std::vector<int> calibration_folds(int n, const std::vector<int>& clusters, std::int64_t seed) {
  const int NUM_FOLDS = 10;
  const int num_units = clusters.empty() ? n : n == 0 ? 0 : 1 + *std::max_element(clusters.begin(), clusters.end());
  std::vector<int> of_unit(static_cast<std::size_t>(num_units));
  for (std::size_t u = 0; u < of_unit.size(); u++) {
    of_unit[u] = static_cast<int>(u) % NUM_FOLDS;
  }
  Random rng(seed);
  rng.shuffle(of_unit);
  if (clusters.empty()) {
    return of_unit;
  }
  std::vector<int> result;
  for (int cluster : clusters) {
    result.push_back(of_unit[static_cast<std::size_t>(cluster)]);
  }
  return result;
}

std::vector<double> cross_calibrated(CalibrationMethod method, const std::vector<double>& probabilities, int num_classes, const std::vector<double>& y, const std::vector<double>& weights,
                                     const std::vector<int>& clusters, std::int64_t seed) {
  const std::size_t num = num_rows_of(probabilities, num_classes, &y), K = static_cast<std::size_t>(num_classes);
  const std::vector<int> folds = calibration_folds(static_cast<int>(num), clusters, seed);
  std::vector<double> result(probabilities.size(), MISSING);
  const int last = folds.empty() ? -1 : *std::max_element(folds.begin(), folds.end());
  for (int fold = 0; fold <= last; fold++) {
    std::vector<double> others = y, corrected = probabilities;
    for (std::size_t i = 0; i < num; i++) {
      others[i] = folds[i] == fold ? MISSING : y[i];
    }
    calibrate(fit_calibration(method, probabilities, num_classes, others, weights), corrected, num_classes);
    for (std::size_t i = 0; i < num; i++) {
      for (std::size_t k = 0; k < K && folds[i] == fold; k++) {
        result[k * num + i] = corrected[k * num + i];
      }
    }
  }
  return result;
}

CalibrationPlot calibration_plot(const std::vector<double>& before, const std::vector<double>& after, const std::vector<std::string>& classes, const std::vector<double>& y,
                                 const std::vector<double>& weights, int num_points) {
  const int num_classes = static_cast<int>(classes.size());
  const std::size_t num = num_rows_of(before, num_classes, &y);
  if (!after.empty() && after.size() != before.size()) {
    throw std::invalid_argument("calibration_plot: there must be as many probabilities after the correction as before it");
  }
  CalibrationPlot result;
  for (int k = num_classes == 2 ? 1 : 0; k < num_classes; k++) {
    const int panel = static_cast<int>(result.classes.size());
    result.classes.push_back(shortened(classes[static_cast<std::size_t>(k)], 40));
    for (int corrected : {0, 1}) {
      const std::vector<double>& probabilities = corrected == 0 ? before : after;
      std::vector<Judged> rows;
      for (std::size_t i = 0; i < num && !probabilities.empty(); i++) {
        const double p = probabilities[static_cast<std::size_t>(k) * num + i], weight = weights.empty() ? 1 : weights[i];
        if (!is_missing(p) && !is_missing(y[i]) && weight > 0) {
          rows.push_back(Judged{p, y[i] == k + 1 ? 1.0 : 0.0, weight});
        }
      }
      std::stable_sort(rows.begin(), rows.end(), [](const Judged& a, const Judged& b) { return a.p < b.p; });
      std::size_t begin = 0;
      for (int point = 1; point <= num_points && begin < rows.size(); point++) {
        std::size_t end = std::max(begin + 1, static_cast<std::size_t>(static_cast<double>(rows.size()) * point / num_points + 0.5));
        while (end < rows.size() && rows[end].p == rows[end - 1].p) {  // the same probabilities stay together
          end++;
        }
        end = std::min(end, rows.size());
        Sum weight, p, hits;
        for (std::size_t i = begin; i < end; i++) {
          weight.add(rows[i].weight);
          p.add(rows[i].weight * rows[i].p);
          hits.add(rows[i].weight * rows[i].hit);
        }
        result.panel.push_back(panel);
        result.after.push_back(corrected);
        result.x.push_back(p.value() / weight.value());
        result.y.push_back(hits.value() / weight.value());
        result.count.push_back(static_cast<int>(end - begin));
        begin = end;
      }
    }
  }
  result.labels.title = "Are the probabilities right?";
  result.labels.subtitle = "Each point has about the same number of observations. Grey: where they should be";
  result.labels.x = "out-of-bag probability";
  result.labels.y = num_classes == 2 ? "share of " + shortened(classes[1], 28) : "share of the class";
  return result;
}

}  // namespace yarf
