// Causal forests: see yarf_causal.h
#include "yarf_forest.h"

#include "yarf_causal.h"
#include "yarf_linear.h"
#include "yarf_math.h"
#include "yarf_options.h"
#include "yarf_weights.h"

namespace yarf {

namespace {

double weight_of(const std::vector<double>& weights, std::size_t i) { return weights.empty() ? 1 : weights[i]; }

// The sums of w~, y~, w~ y~ and w~^2, each times a weight
struct SlopeMoments {
  Sum w, y, wy, ww;
  void add(double by, double w_i, double y_i) {
    w.add(by * w_i);
    y.add(by * y_i);
    wy.add(by * w_i * y_i);
    ww.add(by * w_i * w_i);
  }
};
struct Means {
  double w = 0, y = 0, wy = 0, ww = 0;
  bool known = false;
};

// For each row, done(row, slope, mean of w~, mean of y~, variance of w~, the means in the leaf of each tree)
typedef std::function<void(int row, double slope, const Means& all, double variance, const std::vector<Means>& of_trees)> SlopeVisitor;

void visit_slopes(ForestModel& model, const double* X, int n_star, bool only_oob, const std::vector<double>& y, const std::vector<double>& w, const std::vector<double>& weights, int num_threads,
                  const Poll& poll, const SlopeVisitor& done) {
  const std::size_t n = static_cast<std::size_t>(model.n());
  if (y.size() != n || w.size() != n || (!weights.empty() && weights.size() != n)) {
    throw std::invalid_argument("the residuals must be those of the training data of the forest");
  }
  const auto known = [&](int i) { return !is_missing(y[i]) && !is_missing(w[i]); };
  model.visit_leaves(X, n_star, only_oob, num_threads, poll, [&]() -> LeavesVisitor {
    const auto of_trees = std::make_shared<std::vector<Means>>();
    return [&, of_trees](int row, const std::vector<LeafOfRow>& leaves) {
      SlopeMoments sums;
      of_trees->clear();
      double num_trees = 0;
      for (LeafOfRow leaf : leaves) {
        leaf.weights = weights.empty() ? nullptr : &weights;  // those of the tree have w~^2 in them
        SlopeMoments of_leaf;
        Means means;
        means.known = add_shares(leaf, known, [&](int i, double share) { of_leaf.add(share, w[i], y[i]); });
        if (means.known) {
          means.w = of_leaf.w.value();
          means.y = of_leaf.y.value();
          means.wy = of_leaf.wy.value();
          means.ww = of_leaf.ww.value();
          sums.w.add(means.w);
          sums.y.add(means.y);
          sums.wy.add(means.wy);
          sums.ww.add(means.ww);
          num_trees++;
        }
        of_trees->push_back(means);
      }
      Means all;
      double slope = MISSING, variance = MISSING;
      if (num_trees > 0) {
        all.known = true;
        all.w = sums.w.value() / num_trees;
        all.y = sums.y.value() / num_trees;
        all.wy = sums.wy.value() / num_trees;
        all.ww = sums.ww.value() / num_trees;
        variance = all.ww - all.w * all.w;
        if (variance > 1e-12 * all.ww) {
          slope = (all.wy - all.w * all.y) / variance;
        }
      }
      done(row, slope, all, variance, *of_trees);
    };
  });
}

}  // namespace

SlopeResponses slopes_as_responses(const std::vector<double>& y, const std::vector<double>& w, const std::vector<double>& weights) {
  const std::size_t n = y.size();
  Sum squares;
  double num = 0;
  for (std::size_t i = 0; i < n; i++) {
    if (!is_missing(y[i]) && !is_missing(w[i]) && weight_of(weights, i) > 0) {
      if (!std::isfinite(y[i]) || !std::isfinite(w[i])) {
        throw std::invalid_argument("the response and the treatment must be finite, and so must their predictions");
      }
      squares.add(w[i] * w[i]);
      num++;
    }
  }
  const double least = num > 0 ? 1e-7 * std::sqrt(squares.value() / num) : 0;
  SlopeResponses result;
  result.y.assign(n, 0);
  result.weights.assign(n, 0);
  bool any = false;
  for (std::size_t i = 0; i < n; i++) {
    if (!is_missing(y[i]) && !is_missing(w[i]) && weight_of(weights, i) > 0 && std::abs(w[i]) > least) {
      result.y[i] = y[i] / w[i];
      result.weights[i] = weight_of(weights, i) * w[i] * w[i];
      any = true;
    }
  }
  if (!any) {
    throw std::invalid_argument("the treatment is fully known from the features, so there is nobody to compare with");
  }
  return result;
}

std::vector<double> causal_effects(ForestModel& model, const double* X, int n_star, bool only_oob, const std::vector<double>& y, const std::vector<double>& w, const std::vector<double>& weights, int num_threads,
                                   const Poll& poll) {
  std::vector<double> effects(static_cast<std::size_t>(n_star), MISSING);
  visit_slopes(model, X, n_star, only_oob, y, w, weights, num_threads, poll, [&](int row, double slope, const Means&, double, const std::vector<Means>&) { effects[static_cast<std::size_t>(row)] = slope; });
  return effects;
}

StandardErrors causal_standard_errors(ForestModel& model, const double* X, int n_star, const std::vector<double>& y, const std::vector<double>& w, const std::vector<double>& weights,
                                      const StandardErrorOptions& options, int num_threads, const Poll& poll) {
  const std::size_t p = static_cast<std::size_t>(model.p());
  return standard_errors_of(model, n_star, 1, options, num_threads, poll, [&](const std::vector<int>& trees) -> TreePredictions {
    const std::size_t num_trees = trees.size();
    return [&, num_trees, p](int first, int last, std::vector<double>& result) {
      const std::size_t stride = static_cast<std::size_t>(last - first);
      result.assign(stride * num_trees, MISSING);
      std::vector<double> rows;
      rows.reserve(stride * p);
      for (std::size_t j = 0; j < p; j++) {
        const double* from = X + j * static_cast<std::size_t>(n_star) + first;
        rows.insert(rows.end(), from, from + stride);
      }
      visit_slopes(model, rows.data(), static_cast<int>(stride), false, y, w, weights, num_threads, poll, [&](int row, double slope, const Means& all, double variance, const std::vector<Means>& of_trees) {
        for (std::size_t b = 0; b < num_trees && !is_missing(slope); b++) {
          const Means& leaf = of_trees[b];
          if (leaf.known) {
            const double change = (leaf.wy - all.y * leaf.w - all.w * leaf.y + all.w * all.y - slope * (leaf.ww - 2 * all.w * leaf.w + all.w * all.w)) / variance;
            result[b * stride + static_cast<std::size_t>(row)] = std::abs(change) < 1e-12 * std::abs(slope) ? 0 : change;  // not that of rounding, where all observations have the same effect and no errors
          }
        }
      });
    };
  });
}

namespace {

// Sums of the scores of each independent unit: an observation, or a cluster
struct Units {
  std::vector<int> of_row;  // -1: does not count
  int num = 0;
  Units(const std::vector<char>& counts, const std::vector<int>& clusters) : of_row(counts.size(), -1) {
    std::vector<int> number(clusters.empty() ? 0 : num_groups(clusters), -1);
    for (std::size_t i = 0; i < counts.size(); i++) {
      if (counts[i]) {
        int& unit = clusters.empty() ? of_row[i] : number[clusters[i]];
        if (unit < 0) {
          unit = num++;
        }
        of_row[i] = unit;
      }
    }
  }
  // the root of the sum of the squares of the units' sums
  double root_of_squares(const std::vector<double>& scores) const {
    std::vector<Sum> sums(static_cast<std::size_t>(num));
    for (std::size_t i = 0; i < of_row.size(); i++) {
      if (of_row[i] >= 0) {
        sums[static_cast<std::size_t>(of_row[i])].add(scores[i]);
      }
    }
    Sum squares;
    for (const Sum& sum : sums) {
      squares.add(sum.value() * sum.value());
    }
    return std::sqrt(squares.value());
  }
};

// 1 / the propensity of what happened: 1 / w_hat if treated, and otherwise -1 / (1 - w_hat)
double inverse_propensity(double w, double w_hat, int* num_bounded) {
  const double of_arm = w == 1 ? w_hat : 1 - w_hat;
  if (of_arm < LOWEST_PROPENSITY) {
    ++*num_bounded;
  }
  return (w == 1 ? 1 : -1) / std::max(of_arm, LOWEST_PROPENSITY);
}

}  // namespace

std::vector<double> effect_scores(const CausalObservations& data, int* num_bounded) {
  const std::size_t n = data.y.size();
  std::vector<double> scores(n, MISSING);
  *num_bounded = 0;
  for (std::size_t i = 0; i < n; i++) {
    const double w = data.w[i] - data.w_hat[i], error = data.y[i] - data.y_hat[i] - w * data.effects[i];
    if (is_missing(error)) {
      continue;
    }
    if (data.variances.empty()) {
      scores[i] = data.effects[i] + inverse_propensity(data.w[i], data.w_hat[i], num_bounded) * error;
    } else if (data.variances[i] > 0) {
      scores[i] = data.effects[i] + w / data.variances[i] * error;
    }
  }
  return scores;
}

AverageEffect average_effect(const CausalObservations& data, CausalTarget target) {
  const std::size_t n = data.y.size();
  AverageEffect result;
  if (target == CausalTarget::OVERLAP) {
    std::vector<std::vector<double>> columns(2, std::vector<double>(n, 1));
    std::vector<double> y(n);
    for (std::size_t i = 0; i < n; i++) {
      columns[1][i] = data.w[i] - data.w_hat[i];
      y[i] = data.y[i] - data.y_hat[i];
    }
    const RobustRegression regression = robust_regression(columns, y, data.weights, data.clusters);
    result.estimate = regression.coefficients[1];
    result.standard_error = regression.standard_errors[1];
    result.num_rows = regression.num_rows;
    return result;
  }
  const bool all = target == CausalTarget::ALL;
  if (!all && !data.variances.empty()) {
    throw std::invalid_argument("only a treatment that is 0 or 1 has treated and untreated observations");
  }
  std::vector<double> scores = effect_scores(data, &result.num_bounded);
  // for each arm the weighted mean of a residual: for ALL there is only the mean of the scores. share[a]: the weight of the observation in the mean of arm a
  const double arm_of_target = target == CausalTarget::TREATED ? 1 : 0;
  std::vector<double> share(n, 0), values(n, 0);
  std::vector<char> counts(n, 0);
  Sum totals[2], sums[2];
  if (!all) {
    result.num_bounded = 0;
  }
  for (std::size_t i = 0; i < n; i++) {
    if (is_missing(scores[i]) || !(weight_of(data.weights, i) > 0)) {
      continue;
    }
    counts[i] = 1;
    result.num_rows++;
    share[i] = weight_of(data.weights, i);
    int arm = 0;
    if (all) {
      values[i] = scores[i];
    } else {
      // what the other arm would have: y_hat + (arm - w_hat) effect
      values[i] = data.y[i] - data.y_hat[i] - ((1 - arm_of_target) - data.w_hat[i]) * data.effects[i];
      arm = data.w[i] == 1 ? 1 : 0;
      if (data.w[i] != arm_of_target) {
        const double of_arm = arm == 1 ? data.w_hat[i] : 1 - data.w_hat[i];
        share[i] *= (1 - of_arm) * std::abs(inverse_propensity(data.w[i], data.w_hat[i], &result.num_bounded));
      }
    }
    totals[arm].add(share[i]);
    sums[arm].add(share[i] * values[i]);
  }
  const Units units(counts, data.clusters);
  if (units.num < 2 || !(totals[0].value() > 0) || (!all && !(totals[1].value() > 0))) {
    throw std::invalid_argument(units.num < 2 ? "there must be at least two independent observations with known effects" : "one of the two arms has no observation that counts");
  }
  const double means[2] = {sums[0].value() / totals[0].value(), all ? 0 : sums[1].value() / totals[1].value()};
  result.estimate = all ? means[0] : means[1] - means[0];
  for (std::size_t i = 0; i < n; i++) {
    if (counts[i]) {
      const int arm = !all && data.w[i] == 1 ? 1 : 0;
      scores[i] = (!all && arm == 0 ? -1 : 1) * share[i] / totals[arm].value() * (values[i] - means[arm]);
    }
  }
  result.standard_error = units.root_of_squares(scores) * std::sqrt(static_cast<double>(units.num) / (units.num - 1));
  return result;
}

RobustRegression robust_regression(const std::vector<std::vector<double>>& columns, const std::vector<double>& y, const std::vector<double>& weights, const std::vector<int>& clusters) {
  const std::size_t n = y.size(), k = columns.size();
  std::vector<char> counts(n, 0);
  RobustRegression result;
  for (std::size_t i = 0; i < n; i++) {
    bool known = std::isfinite(y[i]) && weight_of(weights, i) > 0;
    for (const std::vector<double>& column : columns) {
      known = known && std::isfinite(column[i]);
    }
    counts[i] = known;
    result.num_rows += known;
  }
  const Units units(counts, clusters);
  result.num_units = units.num;
  if (units.num <= static_cast<int>(k)) {
    throw std::invalid_argument("there are too few independent observations for a regression on " + std::to_string(k) + " columns");
  }
  // in units in which each column has the mean square 1
  std::vector<double> scales(k);
  for (std::size_t a = 0; a < k; a++) {
    Sum squares;
    for (std::size_t i = 0; i < n; i++) {
      if (counts[i]) {
        squares.add(weight_of(weights, i) * columns[a][i] * columns[a][i]);
      }
    }
    scales[a] = std::sqrt(squares.value());
    if (!(scales[a] > 0)) {
      throw std::invalid_argument("a column of a regression is always 0");
    }
  }
  const auto at = [&](std::size_t i, std::size_t a) { return columns[a][i] / scales[a]; };
  Square products(k);
  std::vector<double> right(k);
  for (std::size_t a = 0; a < k; a++) {
    for (std::size_t b = 0; b <= a; b++) {
      Sum sum;
      for (std::size_t i = 0; i < n; i++) {
        if (counts[i]) {
          sum.add(weight_of(weights, i) * at(i, a) * at(i, b));
        }
      }
      products(a, b) = products(b, a) = sum.value();
    }
    Sum sum;
    for (std::size_t i = 0; i < n; i++) {
      if (counts[i]) {
        sum.add(weight_of(weights, i) * at(i, a) * y[i]);
      }
    }
    right[a] = sum.value();
  }
  Square vectors = products;
  std::vector<double> values;
  symmetric_eigen(vectors, values);
  if (*std::min_element(values.begin(), values.end()) < 1e-12 * *std::max_element(values.begin(), values.end())) {
    throw std::invalid_argument("the columns of a regression depend on each other");
  }
  Square inverse(k);
  for (std::size_t a = 0; a < k; a++) {
    for (std::size_t b = 0; b < k; b++) {
      Sum sum;
      for (std::size_t d = 0; d < k; d++) {
        sum.add(vectors(d, a) * vectors(d, b) / values[d]);
      }
      inverse(a, b) = sum.value();
    }
  }
  std::vector<double> coefficients(k);
  for (std::size_t a = 0; a < k; a++) {
    Sum sum;
    for (std::size_t b = 0; b < k; b++) {
      sum.add(inverse(a, b) * right[b]);
    }
    coefficients[a] = sum.value();
    result.coefficients.push_back(coefficients[a] / scales[a]);
  }
  // what each row adds to each coefficient
  std::vector<std::vector<double>> scores(k, std::vector<double>(n, 0));
  for (std::size_t i = 0; i < n; i++) {
    if (!counts[i]) {
      continue;
    }
    double error = y[i], leverage = 0;
    for (std::size_t a = 0; a < k; a++) {
      double direction = 0;
      for (std::size_t b = 0; b < k; b++) {
        direction += inverse(a, b) * at(i, b);
      }
      error -= at(i, a) * coefficients[a];
      leverage += weight_of(weights, i) * at(i, a) * direction;
      scores[a][i] = weight_of(weights, i) * direction;
    }
    for (std::size_t a = 0; a < k; a++) {
      scores[a][i] *= clusters.empty() ? error / std::max(1 - leverage, 1e-8) : error;
    }
  }
  const double G = units.num, num = result.num_rows;
  const double factor = clusters.empty() ? 1 : std::sqrt(G / (G - 1) * (num - 1) / (num - static_cast<double>(k)));
  for (std::size_t a = 0; a < k; a++) {
    result.standard_errors.push_back(factor * units.root_of_squares(scores[a]) / scales[a]);
  }
  return result;
}

double effect_differences(const std::vector<double>& y, const std::vector<double>& w, const std::vector<double>& effects, const std::vector<double>& weights, const std::vector<int>& clusters) {
  const std::size_t n = y.size();
  Sum sum, size;
  double lowest = std::numeric_limits<double>::infinity(), highest = -lowest;
  for (std::size_t i = 0; i < n; i++) {
    if (!is_missing(effects[i]) && !is_missing(y[i]) && !is_missing(w[i]) && weight_of(weights, i) > 0) {
      sum.add(weight_of(weights, i) * effects[i]);
      size.add(weight_of(weights, i));
      lowest = std::min(lowest, effects[i]);
      highest = std::max(highest, effects[i]);
    }
  }
  if (!(highest - lowest > 1e-10 * std::max(std::abs(lowest), std::abs(highest)))) {
    return MISSING;
  }
  const double mean = sum.value() / size.value();
  std::vector<std::vector<double>> columns(2, std::vector<double>(n));
  for (std::size_t i = 0; i < n; i++) {
    columns[0][i] = is_missing(effects[i]) ? MISSING : w[i];  // times m, which changes a only
    columns[1][i] = w[i] * (effects[i] - mean);
  }
  try {
    const RobustRegression regression = robust_regression(columns, y, weights, clusters);
    return regression.standard_errors[1] > 0 ? regression.coefficients[1] / regression.standard_errors[1] : MISSING;
  } catch (const std::invalid_argument&) {
    return MISSING;
  }
}

double normal_tail(double z) {
  if (is_missing(z)) {
    return MISSING;
  }
  if (z < 0) {
    return 1 - normal_tail(-z);
  }
  const double density = 0.3989422804014327 * exp_of(-z * z / 2);
  if (z > 3) {  // the continued fraction z + 1 / (z + 2 / (z + 3 / (z + ...))), from the end
    double fraction = z;
    for (int k = 200; k > 0; k--) {
      fraction = z + k / fraction;
    }
    return density / fraction;
  }
  double term = z, series = z;  // z + z^3 / 3 + z^5 / (3 * 5) + ...
  for (int k = 3; k < 120; k += 2) {
    term *= z * z / k;
    series += term;
  }
  return 0.5 - density * series;
}

double normal_quantile_of(double p) {
  if (!(p > 0 && p < 1)) {
    throw std::invalid_argument("a quantile is for a probability between 0 and 1");
  }
  if (p > 0.5) {
    return -normal_quantile_of(1 - p);
  }
  double low = 0, high = 40;  // normal_tail() falls
  for (int i = 0; i < 100; i++) {
    const double middle = (low + high) / 2;
    (normal_tail(middle) > p ? low : high) = middle;
  }
  return -(low + high) / 2;
}

}  // namespace yarf
