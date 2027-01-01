// Extreme quantiles: see yarf_extremes.h
#include "yarf_forest.h"

#include "yarf_extremes.h"
#include "yarf_math.h"
#include "yarf_weights.h"

namespace yarf {

namespace {

// log(1 + shape v) / shape, which is v for the shape 0, without the digits that 1 + a small number loses
double log_growth(double shape, double v) {
  const double x = shape * v;
  if (std::abs(x) < 1e-300) {
    return v;
  }
  const double sum = 1 + x;
  return (log_of(sum) + (x - (sum - 1)) / sum) / shape;
}

// The likelihood of excesses whose weighted mean is 1, with weights that add up to 1
class Excesses {
 public:
  Excesses(const std::vector<double>& z, const std::vector<double>& weights) : z_(z), weights_(weights) {
    Sum sum, total;
    for (std::size_t i = 0; i < z.size(); i++) {
      total.add(weights[i]);
    }
    total_ = total.value();
    for (std::size_t i = 0; i < z.size(); i++) {
      weights_[i] /= total_;
      sum.add(weights_[i] * z[i]);
    }
    mean_ = sum.value();
    for (double& value : z_) {
      value /= mean_;
    }
    largest_ = *std::max_element(z_.begin(), z_.end());
  }
  double total() const { return total_; }
  double mean() const { return mean_; }

  // The best scale for a shape above -1: the root of g(s) = (1 + shape) sum_i w_i z_i / (s + shape z_i) - 1. It falls and is convex where all s + shape z_i are above 0, so Newton's method, begun
  // on the left of the root, goes up to it and never past it, apart from rounding.
  double scale(double shape) const {
    if (shape == 0) {
      return 1;  // the mean
    }
    double s = 0;
    if (shape < 0) {
      s = 1;  // z / (s + shape z) is convex in z, so g(s) is not below its value with all z at their mean, which is 0 here
      for (std::size_t i = 0; i < z_.size(); i++) {
        if (z_[i] == largest_) {
          s = std::max(s, largest_ * ((1 + shape) * weights_[i] - shape));  // the root for the largest alone. It is above -shape * largest_, where g is infinite
        }
      }
    }
    for (int step = 0; step < 200; step++) {
      Sum value, slope;
      for (std::size_t i = 0; i < z_.size(); i++) {
        const double inverse = 1 / (s + shape * z_[i]), share = weights_[i] * z_[i] * inverse;
        value.add(share);
        slope.add(share * inverse);
      }
      const double next = s + (value.value() - 1 / (1 + shape)) / slope.value();
      if (!(next > s * (1 + 1e-14))) {
        break;
      }
      s = next;
    }
    return s;
  }
  // minus the mean log-likelihood
  double loss(double shape, double s) const {
    Sum sum;
    for (std::size_t i = 0; i < z_.size(); i++) {
      sum.add(weights_[i] * log_growth(shape, z_[i] / s));
    }
    return log_of(s) + (1 + shape) * sum.value();
  }

 private:
  std::vector<double> z_, weights_;
  double total_ = 0, mean_ = 0, largest_ = 0;
};

}  // namespace

ParetoTail fit_pareto_tail(const std::vector<double>& z, const std::vector<double>& weights, double penalty, double center) {
  ParetoTail tail;
  if (z.empty()) {
    return tail;
  }
  const Excesses excesses(z, weights);
  if (std::isinf(penalty)) {
    tail.shape = center;
    tail.scale = excesses.scale(center) * excesses.mean();
    return tail;
  }
  const auto loss = [&](double shape) { return excesses.total() * excesses.loss(shape, excesses.scale(shape)) + penalty * (shape - center) * (shape - center); };
  // the likelihood of few excesses can have several minima
  const std::vector<double> grid = {LOWEST_SHAPE, -0.7, -0.5, -0.3, -0.1, 0.1, 0.3, 0.5, 0.7, 1, 1.5, 2, HIGHEST_SHAPE};
  std::size_t best = 0;
  double smallest = loss(grid[0]);
  for (std::size_t k = 1; k < grid.size(); k++) {
    const double here = loss(grid[k]);
    if (here < smallest) {
      smallest = here;
      best = k;
    }
  }
  const double GOLDEN = 0.6180339887498949;
  double low = grid[best == 0 ? 0 : best - 1], high = grid[std::min(best + 1, grid.size() - 1)];
  double left = high - GOLDEN * (high - low), right = low + GOLDEN * (high - low), at_left = loss(left), at_right = loss(right);
  while (high - low > 1e-6) {
    if (at_left <= at_right) {
      high = right;
      right = left;
      at_right = at_left;
      left = high - GOLDEN * (high - low);
      at_left = loss(left);
    } else {
      low = left;
      left = right;
      at_left = at_right;
      right = low + GOLDEN * (high - low);
      at_right = loss(right);
    }
  }
  tail.shape = (low + high) / 2;
  // the search comes close to an end but does not reach it
  if (low == LOWEST_SHAPE) {
    tail.shape = low;
  } else if (high == HIGHEST_SHAPE) {
    tail.shape = high;
  }
  tail.scale = excesses.scale(tail.shape) * excesses.mean();
  return tail;
}

double pareto_excess(const ParetoTail& tail, double probability) {
  const double growth = -log_of(probability), x = tail.shape * growth;
  // (exp(x) - 1) / shape
  return tail.scale * (std::abs(x) < 1e-4 ? growth * (1 + x / 2 * (1 + x / 3 * (1 + x / 4))) : (exp_of(x) - 1) / tail.shape);
}

ExtremeQuantiles extreme_quantiles(ForestModel& model, const double* X, int n_star, const std::vector<double>& alphas, const ExtremeOptions& options, int num_threads, const Poll& poll) {
  const TrainingData& data = model.data();
  if (!data.is_a_regression) {
    throw std::invalid_argument("only a regression has quantiles");
  }
  if (!(options.from > 0 && options.from < 1)) {
    throw std::invalid_argument("the probability where the tail begins must be between 0 and 1");
  }
  if (std::any_of(alphas.begin(), alphas.end(), [&](double alpha) { return !(alpha >= options.from && alpha < 1); })) {
    throw std::invalid_argument("the probabilities of extreme quantiles must be at least that where the tail begins, and below 1");
  }
  if (!(options.penalty >= 0)) {
    throw std::invalid_argument("the penalty of the shape must not be negative");
  }
  if (model.current_hooks().prepare_tree != nullptr) {
    throw std::invalid_argument("there are no extreme quantiles with a 'prepare_tree_script', which can make trees depend on each other, so that a tree without an observation still knows its response");
  }
  ExtremeQuantiles result;
  const std::vector<double> thresholds = model.quantiles(data.X.data(), data.n, {options.from}, num_threads, poll, true);
  std::vector<double> excess(data.n, MISSING);  // MISSING: does not count
  std::vector<double> z, weights;
  bool any = false;
  for (int i = 0; i < data.n; i++) {
    const double weight = data.weights.empty() ? 1 : data.weights[i];
    if (is_missing(data.y[i]) || weight == 0) {
      continue;
    }
    if (is_missing(thresholds[i])) {
      result.num_missing++;
      continue;
    }
    any = true;
    excess[i] = data.y[i] - thresholds[i];
    if (excess[i] > 0) {
      z.push_back(excess[i]);
      weights.push_back(weight);
    }
  }
  if (!any) {
    throw std::invalid_argument("no observation is out of bag, so there are no extreme quantiles");
  }
  if (z.empty()) {
    throw std::invalid_argument("no response is above its out-of-bag quantile, so nothing is known about the tail");
  }
  result.num_excesses = static_cast<int>(z.size());
  result.of_all = fit_pareto_tail(z, weights, 0, 0);

  const std::size_t rows = static_cast<std::size_t>(n_star);
  result.threshold = model.quantiles(X, n_star, {options.from}, num_threads, poll);
  result.tails.resize(rows);
  result.num_effective.assign(rows, 0);
  result.values.assign(rows * alphas.size(), MISSING);
  model.visit_leaves(X, n_star, false, num_threads, poll, [&]() -> LeavesVisitor {
    return [&, of_rows = SparseSums(data.n), z = std::vector<double>(), weights = std::vector<double>()](int row, const std::vector<LeafOfRow>& leaves) mutable {
      int num_used = 0;  // trees with an observation in the leaf that has a threshold
      for (const LeafOfRow& leaf : leaves) {
        num_used += add_shares(leaf, [&](int i) { return !is_missing(excess[i]); }, [&](int i, double share) { of_rows.add(i, share); }) ? 1 : 0;
      }
      of_rows.sort();
      z.clear();
      weights.clear();
      Sum sum, squares;
      for (int i : of_rows.used) {
        if (excess[i] > 0) {
          const double weight = of_rows.sums[i] / num_used / (1 - options.from);
          z.push_back(excess[i]);
          weights.push_back(weight);
          sum.add(weight);
          squares.add(weight * weight);
        }
      }
      of_rows.clear();
      if (z.empty()) {
        return;
      }
      result.num_effective[row] = sum.value() * sum.value() / squares.value();
      result.tails[row] = fit_pareto_tail(z, weights, options.penalty, result.of_all.shape);
      for (std::size_t k = 0; k < alphas.size(); k++) {
        result.values[k * rows + row] = result.threshold[row] + pareto_excess(result.tails[row], (1 - alphas[k]) / (1 - options.from));
      }
    };
  });
  return result;
}

}  // namespace yarf
