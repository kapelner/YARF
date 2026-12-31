#include "yarf_forest.h"

#include "yarf_mixed.h"

#include "yarf_math.h"
#include "yarf_options.h"

#include <algorithm>
#include <numeric>

namespace yarf {

namespace {

constexpr double LOG_2_PI = 0x1.d67f1c864beb4p+0;

// The lower triangular root of a symmetric matrix without negative eigenvalues: A = L L'. A pivot that is 0 but for rounding gives a column of zeros
Square root_of(const Square& A) {
  const std::size_t q = A.size;
  Square L(q);
  for (std::size_t j = 0; j < q; j++) {
    double pivot = A(j, j);
    for (std::size_t k = 0; k < j; k++) {
      pivot -= L(j, k) * L(j, k);
    }
    if (!(pivot > 1e-14 * A(j, j))) {
      continue;
    }
    L(j, j) = std::sqrt(pivot);
    for (std::size_t i = j + 1; i < q; i++) {
      double value = A(i, j);
      for (std::size_t k = 0; k < j; k++) {
        value -= L(i, k) * L(j, k);
      }
      L(i, j) = value / L(j, j);
    }
  }
  return L;
}

// Of a cluster: how many rows count, Z'Z, Z'e and e'e
struct ClusterSums {
  int num = 0;
  std::vector<double> ZZ, Ze;
  double ee = 0;
};

// The slopes with mean 0 and variance 1, for the arithmetic: z = (1, (x - mean) / sd)
struct Scales {
  std::vector<double> means, sds;
};

Scales scales_of(const std::vector<double>& slopes, int num_slopes) {
  Scales scales;
  const std::size_t n = num_slopes == 0 ? 0 : slopes.size() / static_cast<std::size_t>(num_slopes);
  for (int j = 0; j < num_slopes; j++) {
    const std::vector<double> x(slopes.begin() + static_cast<std::ptrdiff_t>(j * n), slopes.begin() + static_cast<std::ptrdiff_t>((j + 1) * n));
    const double mean = mean_of(x), squares = sum_of(x, [mean](double value) { return (value - mean) * (value - mean); });
    scales.means.push_back(mean);
    scales.sds.push_back(squares > 0 ? std::sqrt(squares / static_cast<double>(n)) : 1);
  }
  return scales;
}

// The effects b of the slopes themselves are T times those of the scaled ones: divided by the standard deviation, and the intercept is that at 0 and not at the mean. inverse: the way back
std::vector<double> rescaled(const Scales& scales, std::vector<double> b, bool inverse) {
  for (std::size_t j = 0; j < scales.sds.size(); j++) {
    if (inverse) {
      b[0] += b[j + 1] * scales.means[j];
      b[j + 1] *= scales.sds[j];
    } else {
      b[j + 1] /= scales.sds[j];
      b[0] -= b[j + 1] * scales.means[j];
    }
  }
  return b;
}

// T A T', by both sides
Square rescaled(const Scales& scales, const Square& A, bool inverse) {
  const std::size_t q = A.size;
  Square half(q), result(q);
  for (std::size_t j = 0; j < q; j++) {
    std::vector<double> column(q);
    for (std::size_t i = 0; i < q; i++) {
      column[i] = A(i, j);
    }
    column = rescaled(scales, column, inverse);
    for (std::size_t i = 0; i < q; i++) {
      half(i, j) = column[i];
    }
  }
  for (std::size_t i = 0; i < q; i++) {
    const std::vector<double> row = rescaled(scales, std::vector<double>(half.row(i), half.row(i) + q), inverse);
    for (std::size_t j = 0; j < q; j++) {
      result(i, j) = row[j];
    }
  }
  for (std::size_t i = 0; i < q; i++) {
    for (std::size_t j = 0; j < i; j++) {
      result(i, j) = result(j, i) = (result(i, j) + result(j, i)) / 2;
    }
  }
  return result;
}

// All that a step needs of one cluster, for D = L L' and the variance s of the errors. With V = Z D Z' + s I and M = s I + L' Z'Z L, a q x q matrix that has an inverse also if D has none:
// D Z' V^-1 = L M^-1 L' Z', D - D Z' V^-1 Z D = s L M^-1 L', |V| = s^(n - q) |M| and tr(V^-1) = (n - q) / s + tr(M^-1). All follow from (Z L)' (s I + Z L (Z L)')^-1 = M^-1 (Z L)'.
struct ClusterStep {
  std::vector<double> b;
  Square inverse;  // L M^-1 L'
  double deviance = 0, trace = 0, squared_errors = 0;
  explicit ClusterStep(std::size_t q) : b(q, 0), inverse(q) {}
};

ClusterStep step_of(const ClusterSums& sums, const Square& L, double s) {
  const std::size_t q = L.size;
  ClusterStep result(q);
  Square AL(q), M(q);
  for (std::size_t i = 0; i < q; i++) {
    for (std::size_t j = 0; j < q; j++) {
      for (std::size_t k = j; k < q; k++) {
        AL(i, j) += sums.ZZ[i * q + k] * L(k, j);
      }
    }
  }
  std::vector<double> g(q, 0);
  for (std::size_t i = 0; i < q; i++) {
    for (std::size_t k = i; k < q; k++) {
      g[i] += L(k, i) * sums.Ze[k];
      for (std::size_t j = 0; j < q; j++) {
        M(i, j) += L(k, i) * AL(k, j);
      }
    }
    M(i, i) += s;
  }
  // M = C C', and W = C^-1 L', so that L M^-1 L' = W' W
  Square C(q), W(q), I(q);
  double log_det = 0;
  std::vector<double> h(q);
  for (std::size_t j = 0; j < q; j++) {
    for (std::size_t i = j; i < q; i++) {
      double value = M(i, j);
      for (std::size_t k = 0; k < j; k++) {
        value -= C(i, k) * C(j, k);
      }
      C(i, j) = i == j ? std::sqrt(std::max(value, s)) : value / C(j, j);  // no pivot of s I + something without negative eigenvalues is below s
    }
    log_det += 2 * log_of(C(j, j));
  }
  for (std::size_t i = 0; i < q; i++) {
    double value = g[i];
    for (std::size_t k = 0; k < i; k++) {
      value -= C(i, k) * h[k];
    }
    h[i] = value / C(i, i);
    for (std::size_t j = 0; j < q; j++) {
      double of_L = L(j, i), of_one = i == j ? 1 : 0;
      for (std::size_t k = 0; k < i; k++) {
        of_L -= C(i, k) * W(k, j);
        of_one -= C(i, k) * I(k, j);
      }
      W(i, j) = of_L / C(i, i);
      I(i, j) = of_one / C(i, i);
      result.trace += I(i, j) * I(i, j);
    }
  }
  double explained = 0;
  for (std::size_t k = 0; k < q; k++) {
    explained += h[k] * h[k];
    for (std::size_t i = 0; i < q; i++) {
      result.b[i] += W(k, i) * h[k];
      for (std::size_t j = 0; j < q; j++) {
        result.inverse(i, j) += W(k, i) * W(k, j);
      }
    }
  }
  const double others = static_cast<double>(sums.num) - static_cast<double>(q);
  result.trace += others / s;
  result.deviance = others * log_of(s) + log_det + std::max(0.0, sums.ee - explained) / s;
  double errors = sums.ee;
  for (std::size_t i = 0; i < q; i++) {
    double Zb = 0;
    for (std::size_t j = 0; j < q; j++) {
      Zb += sums.ZZ[i * q + j] * result.b[j];
    }
    errors += result.b[i] * (Zb - 2 * sums.Ze[i]);
  }
  result.squared_errors = std::max(0.0, errors);
  return result;
}

double deviance_of(const std::vector<ClusterSums>& sums, const Square& L, double s) {
  Sum deviance;
  for (const ClusterSums& cluster : sums) {
    if (cluster.num > 0) {
      deviance.add(step_of(cluster, L, s).deviance);
      deviance.add(LOG_2_PI * cluster.num);
    }
  }
  return deviance.value();
}

std::vector<ClusterSums> sums_of(const std::vector<double>& residuals, const MixedOptions& options, const Scales& scales) {
  const std::size_t n = residuals.size(), q = static_cast<std::size_t>(options.num_slopes) + 1;
  struct Sums {
    std::vector<Sum> ZZ, Ze;
    Sum ee;
    int num = 0;
  };
  std::vector<Sums> sums(static_cast<std::size_t>(num_groups(options.clusters)));
  std::vector<double> z(q, 1);
  for (std::size_t i = 0; i < n; i++) {
    if (is_missing(residuals[i])) {
      continue;
    }
    Sums& own = sums[static_cast<std::size_t>(options.clusters[i])];
    own.ZZ.resize(q * q);
    own.Ze.resize(q);
    for (std::size_t j = 1; j < q; j++) {
      z[j] = (options.slopes[(j - 1) * n + i] - scales.means[j - 1]) / scales.sds[j - 1];
    }
    for (std::size_t j = 0; j < q; j++) {
      own.Ze[j].add(z[j] * residuals[i]);
      for (std::size_t k = 0; k < q; k++) {
        own.ZZ[j * q + k].add(z[j] * z[k]);
      }
    }
    own.ee.add(residuals[i] * residuals[i]);
    own.num++;
  }
  std::vector<ClusterSums> result;
  for (const Sums& own : sums) {
    ClusterSums cluster;
    cluster.num = own.num;
    cluster.ee = own.ee.value();
    for (const Sum& sum : own.ZZ) {
      cluster.ZZ.push_back(sum.value());
    }
    for (const Sum& sum : own.Ze) {
      cluster.Ze.push_back(sum.value());
    }
    result.push_back(std::move(cluster));
  }
  return result;
}

// the rows of the model with these numbers, and what they need
MixedOptions options_for(const MixedOptions& options, const std::vector<int>& rows) {
  MixedOptions result = options;
  const std::size_t n = options.clusters.size();
  result.clusters.clear();
  result.slopes.clear();
  for (int row : rows) {
    result.clusters.push_back(options.clusters[static_cast<std::size_t>(row)]);  // the numbers stay, so some clusters may have no rows
  }
  for (int j = 0; j < options.num_slopes; j++) {
    for (int row : rows) {
      result.slopes.push_back(options.slopes[static_cast<std::size_t>(j) * n + static_cast<std::size_t>(row)]);
    }
  }
  return result;
}

// Is the mean of the last three values about that of the three before? Forests jump when their responses change a little, so no value ever stands still. So the two may differ by `allowed`, or by twice the
// standard error of their difference, from how much the three differ among themselves: then nothing is left that could be told from chance. A steady fall by d is seen, as the means then differ by 3 d and the
// standard error is 0.8 d.
bool has_settled(const std::vector<double>& last_six, double allowed) {
  double means[2] = {0, 0}, squares = 0;
  for (int part = 0; part < 2; part++) {
    const double* values = last_six.data() + 3 * part;
    means[part] = (values[0] + values[1] + values[2]) / 3;
    for (int r = 0; r < 3; r++) {
      squares += (values[r] - means[part]) * (values[r] - means[part]);
    }
  }
  const double standard_error = std::sqrt(squares / 4 * 2 / 3);
  return !(std::abs(means[1] - means[0]) > std::max(allowed, 2 * standard_error));  // true if they are not known, as the deviance without any error
}

// The deviance, up to `allowed`, and all variances, which can still move when the deviance does not. They may move by 1% of what they and the errors explain of y: a variance that goes to 0 falls by the same share
// of itself for ever. scales: of the slopes, whose variances are those for a feature with the variance 1 here
bool have_settled(const std::vector<MixedIteration>& history, double allowed, const Scales& scales) {
  if (history.size() < 6) {
    return false;
  }
  const auto last_six = [&](const std::function<double(const MixedIteration&)>& value) {
    std::vector<double> values;
    for (std::size_t r = history.size() - 6; r < history.size(); r++) {
      values.push_back(value(history[r]));
    }
    return values;
  };
  const double errors = history.back().residual_variance;
  bool all = has_settled(last_six([](const MixedIteration& iteration) { return iteration.deviance; }), allowed) &&
             has_settled(last_six([](const MixedIteration& iteration) { return iteration.residual_variance; }), 0.01 * errors);
  for (std::size_t j = 0; all && j < history.back().variances.size(); j++) {
    const double scale = j == 0 ? 1 : scales.sds[j - 1] * scales.sds[j - 1];
    const std::vector<double> variances = last_six([j, scale](const MixedIteration& iteration) { return scale * iteration.variances[j]; });
    all = has_settled(variances, 0.01 * (errors + variances.back()));
  }
  return all;
}

// all but the folds
MixedModel fit_all(const ForestModel& model, const std::vector<double>& y, const MixedOptions& options, int fold, const OnMixedIteration& on_iteration, int num_threads, const Poll& poll) {
  MixedModel result;
  const std::size_t n = y.size();
  result.y = y;
  std::vector<double> residuals(n);
  const Scales scales = scales_of(options.slopes, options.num_slopes);
  for (int r = 0; r < options.max_iterations && !result.converged; r++) {
    if (r > 0) {
      const std::vector<double> random = random_part(result.effects, options.clusters, options.slopes);
      for (std::size_t i = 0; i < n; i++) {
        result.y[i] = y[i] - random[i];
      }
    }
    Refit change;
    change.y = result.y;
    result.forest.reset();  // the memory of one forest is enough
    result.forest = model.refit(change, num_threads, poll);
    int num_outputs = 1;
    const std::vector<double> f = result.forest->predict_out_of_bag(num_threads, poll, &num_outputs);
    if (num_outputs != 1) {
      throw std::invalid_argument("the forest must predict one number for each observation, but your custom functions return " + std::to_string(num_outputs));
    }
    int num_known = 0;
    for (std::size_t i = 0; i < n; i++) {
      residuals[i] = is_missing(f[i]) ? MISSING : y[i] - f[i];
      num_known += is_missing(f[i]) ? 0 : 1;
    }
    if (num_known == 0) {
      throw std::invalid_argument("no observation has an out-of-bag prediction, from which the random effects are estimated: there must be more trees, or smaller samples");
    }
    result.num_without_prediction = static_cast<int>(n) - num_known;
    // Much finer than that of the forests, whose steps are more expensive
    result.history.push_back(mixed_em(residuals, options, options.em_steps, options.tolerance / 100, result.effects));
    on_iteration(fold, result.history.back());
    result.converged = r + 1 >= options.min_iterations && have_settled(result.history, options.tolerance * num_known, scales);
  }
  return result;
}

}  // namespace

std::vector<double> random_part(const RandomEffects& effects, const std::vector<int>& clusters, const std::vector<double>& slopes) {
  const std::size_t n = clusters.size(), num_clusters = effects.values.size() / static_cast<std::size_t>(effects.num_effects);
  std::vector<double> result(n, 0);
  for (std::size_t i = 0; i < n; i++) {
    if (clusters[i] >= 0) {
      const std::size_t c = static_cast<std::size_t>(clusters[i]);
      double sum = effects.values.at(c);
      for (std::size_t j = 1; j < static_cast<std::size_t>(effects.num_effects); j++) {
        sum += effects.values.at(j * num_clusters + c) * slopes.at((j - 1) * n + i);
      }
      result[i] = sum;
    }
  }
  return result;
}

MixedIteration mixed_em(const std::vector<double>& residuals, const MixedOptions& options, int max_steps, double tolerance, RandomEffects& effects) {
  const std::size_t q = static_cast<std::size_t>(options.num_slopes) + 1;
  const Scales scales = scales_of(options.slopes, options.num_slopes);
  const std::vector<ClusterSums> sums = sums_of(residuals, options, scales);
  const std::size_t num_clusters = sums.size();
  int num_rows = 0, num_used = 0;
  for (const ClusterSums& cluster : sums) {
    num_rows += cluster.num;
    num_used += cluster.num > 0 ? 1 : 0;
  }
  const double mean = mean_of(residuals), variance = sum_of(residuals, [mean](double e) { return (e - mean) * (e - mean); }) / num_rows;
  MixedIteration result;
  effects.num_effects = static_cast<int>(q);
  effects.values.assign(num_clusters * q, 0);
  if (!(variance > 0)) {  // the forest predicts all responses, but for a constant
    effects.covariance.assign(q * q, 0);
    effects.residual_variance = 0;
    result.residual_variance = 0;
    result.variances.assign(q, 0);
    return result;
  }
  const double lowest = 1e-10 * variance;  // of the errors, whose variance is a divisor
  Square D(q);
  double s = effects.residual_variance;
  if (effects.covariance.empty()) {
    s = variance / 2;
    for (std::size_t j = 0; j < q; j++) {
      D(j, j) = variance / 2 / static_cast<double>(q);
    }
  } else {
    Square given(q);
    given.values = effects.covariance;
    D = rescaled(scales, given, true);
  }
  s = std::max(s, lowest);

  std::vector<std::vector<double>> b(num_clusters);
  double before = MISSING;
  for (int step = 0; step < max_steps; step++) {
    const Square L = root_of(D);
    std::vector<Sum> next(q * q);
    Sum errors, deviance;
    for (std::size_t c = 0; c < num_clusters; c++) {
      if (sums[c].num == 0) {
        continue;
      }
      ClusterStep own = step_of(sums[c], L, s);
      deviance.add(own.deviance);
      errors.add(own.squared_errors);
      errors.add(s * (sums[c].num - s * own.trace));
      for (std::size_t i = 0; i < q; i++) {
        for (std::size_t j = 0; j < q; j++) {
          next[i * q + j].add(own.b[i] * own.b[j]);
          next[i * q + j].add(s * own.inverse(i, j));
        }
      }
      b[c] = std::move(own.b);
    }
    for (std::size_t i = 0; i < q * q; i++) {
      D.values[i] = next[i].value() / num_used;
    }
    s = std::max(errors.value() / num_rows, lowest);
    result.num_steps++;
    if (before - deviance.value() <= tolerance * num_rows) {  // of the variances before this step. False for the first one
      break;
    }
    before = deviance.value();
  }

  const Square L = root_of(D);
  result.deviance = deviance_of(sums, L, s);
  const Square original = rescaled(scales, D, false);
  effects.covariance = original.values;
  effects.residual_variance = result.residual_variance = s;
  for (std::size_t j = 0; j < q; j++) {
    result.variances.push_back(original(j, j));
  }
  // GLL: the sum of |e|^2 / s + b' D^-1 b + log |D| + n log s over the clusters
  Sum gll;
  double log_det = 0;
  for (std::size_t j = 0; j < q; j++) {
    log_det += L(j, j) > 0 ? 2 * log_of(L(j, j)) : MISSING;
    log_det -= j > 0 ? 2 * log_of(scales.sds[j - 1]) : 0;
  }
  for (std::size_t c = 0; c < num_clusters; c++) {
    if (sums[c].num == 0) {
      continue;
    }
    double errors = sums[c].ee;
    std::vector<double> u(q);
    for (std::size_t i = 0; i < q; i++) {
      double Zb = 0, value = b[c][i];
      for (std::size_t j = 0; j < q; j++) {
        Zb += sums[c].ZZ[i * q + j] * b[c][j];
      }
      errors += b[c][i] * (Zb - 2 * sums[c].Ze[i]);
      for (std::size_t k = 0; k < i; k++) {
        value -= L(i, k) * u[k];
      }
      u[i] = value / L(i, i);
      gll.add(u[i] * u[i]);
    }
    gll.add(std::max(0.0, errors) / s);
    gll.add(log_det);
    gll.add(sums[c].num * log_of(s));
    const std::vector<double> values = rescaled(scales, b[c], false);
    for (std::size_t j = 0; j < q; j++) {
      effects.values[j * num_clusters + c] = values[j];
    }
  }
  result.gll = is_missing(log_det) ? MISSING : gll.value();
  return result;
}

MixedFolds mixed_folds(const std::vector<int>& clusters, int num_folds, std::int64_t seed) {
  const std::size_t num_clusters = static_cast<std::size_t>(num_groups(clusters));
  std::vector<std::vector<int>> rows(num_clusters);
  for (std::size_t i = 0; i < clusters.size(); i++) {
    rows[static_cast<std::size_t>(clusters[i])].push_back(static_cast<int>(i));
  }
  std::vector<int> order(num_clusters);
  std::iota(order.begin(), order.end(), 0);
  Random rng = sampling_rng(seed);
  rng.shuffle(order);
  MixedFolds folds;
  folds.of_row.assign(clusters.size(), -1);
  folds.of_cluster.assign(num_clusters, 0);
  int next = 0;  // of the num_folds - 1 other folds. It goes on from cluster to cluster, so that the folds are about equally large
  for (std::size_t c = 0; c < num_clusters; c++) {
    std::vector<int>& own = rows[static_cast<std::size_t>(order[c])];
    const int fold = folds.of_cluster[static_cast<std::size_t>(order[c])] = static_cast<int>(c % static_cast<std::size_t>(num_folds));
    if (own.size() < 2) {
      continue;
    }
    rng.shuffle(own);
    for (int row : own) {
      folds.of_row[static_cast<std::size_t>(row)] = (fold + 1 + next) % num_folds;
      next = (next + 1) % (num_folds - 1);
    }
  }
  return folds;
}

MixedModel fit_mixed(const ForestModel& model, const MixedOptions& options, const OnMixedIteration& on_iteration, int num_threads, const Poll& poll) {
  const TrainingData& data = model.data();
  const std::size_t n = static_cast<std::size_t>(data.n);
  if (!data.is_a_regression || !data.weights.empty()) {
    throw std::invalid_argument("mixed effects are for regressions without weights");
  }
  if (options.clusters.size() != n || options.slopes.size() != n * static_cast<std::size_t>(options.num_slopes)) {
    throw std::invalid_argument("there must be a cluster and a value of each slope for each observation");
  }
  if (options.max_iterations < 1 || options.min_iterations < 1 || options.em_steps < 1 || !(options.tolerance > 0) || !(options.num_folds == 0 || options.num_folds >= 3)) {
    throw std::invalid_argument("there must be at least one iteration and one step, a positive tolerance, and no or at least 3 folds");
  }
  const std::vector<double> y(data.y.data(), data.y.data() + n);
  for (const std::vector<double>* values : {&y, &options.slopes}) {
    if (!std::all_of(values->begin(), values->end(), [](double value) { return std::isfinite(value); })) {
      throw std::invalid_argument("the responses and the features with a random slope must be finite numbers, none of them missing");
    }
  }
  const std::size_t num_clusters = static_cast<std::size_t>(num_groups(options.clusters));
  std::vector<int> first(num_clusters, -1);
  bool any_pair = false;
  std::vector<char> varies(static_cast<std::size_t>(options.num_slopes), 0);
  for (std::size_t i = 0; i < n; i++) {
    int& of_cluster = first[static_cast<std::size_t>(options.clusters[i])];
    if (of_cluster < 0) {
      of_cluster = static_cast<int>(i);
      continue;
    }
    any_pair = true;
    for (std::size_t j = 0; j < varies.size(); j++) {
      varies[j] = varies[j] || options.slopes[j * n + i] != options.slopes[j * n + static_cast<std::size_t>(of_cluster)];
    }
  }
  if (std::count_if(first.begin(), first.end(), [](int row) { return row >= 0; }) < 2) {
    throw std::invalid_argument("there must be at least two clusters, or nothing is known about how much they differ");
  }
  if (!any_pair) {
    throw std::invalid_argument("each cluster has only one observation, so its effect cannot be told from the error");
  }
  if (std::count(varies.begin(), varies.end(), 0) > 0) {
    throw std::invalid_argument("a feature with a random slope is constant within each cluster, so its slope cannot be told from the intercept of the cluster");
  }

  MixedModel result = fit_all(model, y, options, -1, on_iteration, num_threads, poll);
  if (options.num_folds == 0) {
    return result;
  }
  const std::vector<std::int64_t> seeds = tree_seeds(options.seed ^ 0x4D49584544LL, options.num_folds + 1);  // "MIXED": not the seeds of the trees
  const MixedFolds folds = mixed_folds(options.clusters, options.num_folds, seeds.back());
  result.known_cluster.assign(n, MISSING);
  result.new_cluster.assign(n, MISSING);
  for (int fold = 0; fold < options.num_folds; fold++) {
    std::vector<int> kept, left_out;
    std::vector<char> is_new;
    for (std::size_t i = 0; i < n; i++) {
      const bool cluster_out = folds.of_cluster[static_cast<std::size_t>(options.clusters[i])] == fold;
      if (cluster_out || folds.of_row[i] == fold) {
        left_out.push_back(static_cast<int>(i));
        is_new.push_back(cluster_out ? 1 : 0);
      } else {
        kept.push_back(static_cast<int>(i));
      }
    }
    if (left_out.empty()) {
      result.num_folds_converged++;
      continue;
    }
    if (kept.size() < 2) {
      throw std::invalid_argument("there are too few observations for these folds. More folds, or none, are possible");
    }
    std::vector<double> own_y;
    for (int row : kept) {
      own_y.push_back(y[static_cast<std::size_t>(row)]);
    }
    const std::unique_ptr<ForestModel> part = model.prepare_on_rows(kept, {}, result.forest->progress(), seeds[static_cast<std::size_t>(fold)]);
    const MixedModel own = fit_all(*part, own_y, options_for(options, kept), fold, on_iteration, num_threads, poll);
    result.num_folds_converged += own.converged ? 1 : 0;
    const std::size_t num = left_out.size();
    std::vector<double> X(num * static_cast<std::size_t>(data.p));
    for (std::size_t i = 0; i < num; i++) {
      for (int j = 0; j < data.p; j++) {
        X[static_cast<std::size_t>(j) * num + i] = data.X(left_out[i], j);
      }
    }
    const std::vector<double> f = own.forest->predict(X.data(), static_cast<int>(num), num_threads, poll);
    const MixedOptions of_left_out = options_for(options, left_out);
    std::vector<int> clusters = of_left_out.clusters;
    for (std::size_t i = 0; i < num; i++) {
      clusters[i] = is_new[i] ? -1 : clusters[i];
    }
    const std::vector<double> random = random_part(own.effects, clusters, of_left_out.slopes);
    for (std::size_t i = 0; i < num; i++) {
      (is_new[i] ? result.new_cluster : result.known_cluster)[static_cast<std::size_t>(left_out[i])] = f[i] + random[i];
    }
  }
  return result;
}

}  // namespace yarf
