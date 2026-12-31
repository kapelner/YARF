// Regression-enhanced random forests: see yarf_offset.h
#include "yarf_forest.h"

#include "yarf_linear.h"
#include "yarf_math.h"
#include "yarf_offset.h"
#include "yarf_options.h"

namespace yarf {

namespace {

const int ROWS_BETWEEN_POLLS = 256;
const int TREES_AT_ONCE = 16;
// What is smaller than this share of the largest is 0 but for rounding
const double NO_DEVIATION = 1e-10, NO_EIGENVALUE = 1e-12;

double product(const double* a, const double* b, std::size_t n) {
  double sum = 0;
  for (std::size_t k = 0; k < n; k++) {
    sum += a[k] * b[k];
  }
  return sum;
}

double weight_or_1(const std::vector<double>& weights, std::size_t i) { return weights.empty() ? 1 : weights[i]; }

std::vector<Feature> features_of(std::vector<DataColumn>& columns) {
  for (DataColumn& column : columns) {
    column.values.clear();
  }
  return model_matrix(columns, 0).features;
}

// Does the forest predict the mean over the trees of the means of the responses in the leaves? Then the prediction is linear in the responses
bool is_mean_of_means(const ForestModel& model) {
  const Hooks hooks = model.current_hooks();
  const Settings& settings = model.settings();
  return hooks.aggregation == nullptr && hooks.node_assign == nullptr && hooks.leaf_predict == nullptr && hooks.prepare_tree == nullptr && hooks.after_node_birth == nullptr &&
         settings.split_rule != SplitRule::ABSOLUTE && settings.monotone.empty();
}

}  // namespace

LinearColumns::LinearColumns(std::vector<DataColumn> columns, std::vector<int> with_indicator) : with_indicator_(std::move(with_indicator)) {
  const std::vector<Feature> features = features_of(columns);
  num_features_ = features.size();
  num_data_columns_ = static_cast<int>(columns.size());
  std::vector<int> first(columns.size(), -1);
  for (std::size_t f = 0; f < features.size(); f++) {
    const Feature& feature = features[f];
    const int number = static_cast<int>(f);
    first[feature.column] = first[feature.column] < 0 ? number : first[feature.column];
    if (feature.level != GROUPED) {
      columns_.push_back(Column{feature.level == 0 ? Kind::VALUE : Kind::DUMMY, number, 0, feature.column, feature.name});
      continue;
    }
    const DataColumn& column = columns[feature.column];
    for (std::size_t l = 0; l < column.levels.size(); l++) {
      columns_.push_back(Column{Kind::LEVEL, number, static_cast<int>(l) + 1, feature.column, column.name + "_" + column.levels[l]});
    }
  }
  for (int c : with_indicator_) {
    if (c < 0 || c >= num_data_columns_ || first[c] < 0) {
      throw std::invalid_argument("there is no column " + std::to_string(c + 1));
    }
    columns_.push_back(Column{Kind::INDICATOR, first[c], 0, c, columns[c].name + "_missing"});
  }
}

std::vector<std::string> LinearColumns::names() const {
  std::vector<std::string> result;
  for (const Column& column : columns_) {
    result.push_back(column.name);
  }
  return result;
}

void LinearColumns::read(const double* X, int n, int i, std::vector<double>& values) const {
  values.resize(columns_.size());
  std::vector<char> known(static_cast<std::size_t>(num_data_columns_), 0);  // of a factor: is it one of its levels?
  for (std::size_t j = 0; j < columns_.size(); j++) {
    const Column& column = columns_[j];
    const double x = X[static_cast<std::size_t>(column.feature) * n + i];
    values[j] = column.kind == Kind::INDICATOR ? (is_missing(x) ? 1 : 0) : column.kind != Kind::LEVEL || is_missing(x) ? x : x == column.level ? 1 : 0;
    known[column.data_column] = known[column.data_column] || values[j] == 1;
  }
  for (std::size_t j = 0; j < columns_.size(); j++) {
    if ((columns_[j].kind == Kind::DUMMY || columns_[j].kind == Kind::LEVEL) && known[columns_[j].data_column] == 0) {
      values[j] = MISSING;
    }
  }
}

std::vector<int> columns_with_missing_values(const std::vector<DataColumn>& columns, const double* X, int n) {
  std::vector<DataColumn> copy = columns;
  const std::vector<Feature> features = features_of(copy);
  std::vector<int> result;
  for (std::size_t f = 0; f < features.size(); f++) {  // the dummies of a factor are missing together
    const double* x = X + f * static_cast<std::size_t>(n);
    if (std::any_of(x, x + n, is_missing) && std::find(result.begin(), result.end(), features[f].column) == result.end()) {
      result.push_back(features[f].column);
    }
  }
  std::sort(result.begin(), result.end());
  return result;
}

double LinearPart::intercept() const {
  Sum sum;
  sum.add(constant);
  for (std::size_t j = 0; j < means.size(); j++) {
    sum.add(-coefficients[j] * means[j]);
  }
  return sum.value();
}

std::vector<double> linear_predictions(const LinearPart& part, const LinearColumns& columns, const double* X, int n) {
  if (part.means.size() != columns.size() || part.coefficients.size() != columns.size()) {
    throw std::invalid_argument("there must be a coefficient for each column");
  }
  std::vector<double> result, values;
  for (int i = 0; i < n; i++) {
    columns.read(X, n, i, values);
    Sum sum;
    sum.add(part.constant);
    for (std::size_t j = 0; j < values.size(); j++) {
      if (part.coefficients[j] != 0 && !is_missing(values[j])) {
        sum.add(part.coefficients[j] * (values[j] - part.means[j]));
      }
    }
    result.push_back(sum.value());
  }
  return result;
}

OffsetRegression::OffsetRegression(const double* X, const LinearColumns& columns, std::vector<double> y, const std::vector<double>& weights, const std::vector<int>& clusters, const Poll& poll)
    : n_(static_cast<int>(y.size())), y_(std::move(y)) {
  const std::size_t n = y_.size(), m = columns.size();
  if ((!weights.empty() && weights.size() != n) || (!clusters.empty() && clusters.size() != n)) {
    throw std::invalid_argument("there must be a weight and a cluster for each observation");
  }
  Sum total;
  std::vector<int> used;  // the rows that count
  for (std::size_t i = 0; i < n; i++) {
    w_.push_back(is_missing(y_[i]) ? 0 : weight_or_1(weights, i));
    if (!std::isfinite(w_[i]) || (w_[i] > 0 && !std::isfinite(y_[i]))) {
      throw std::invalid_argument("the responses and weights must be finite");
    }
    total.add(w_[i]);
    if (w_[i] > 0) {
      used.push_back(static_cast<int>(i));
    }
  }
  if (used.empty()) {
    throw std::invalid_argument("no observation has a response and a weight above 0");
  }
  for (double& weight : w_) {
    weight /= total.value();
  }
  // the columns with mean 0 and variance 1, row by row. What is not known is 0
  std::vector<double> Z(n * m), values;
  for (std::size_t i = 0; i < n; i++) {
    columns.read(X, n_, static_cast<int>(i), values);
    std::copy(values.begin(), values.end(), Z.begin() + static_cast<std::ptrdiff_t>(i * m));
  }
  for (std::size_t j = 0; j < m; j++) {
    Sum sum, known;
    double largest = 0;
    for (std::size_t i = 0; i < n; i++) {
      const double z = Z[i * m + j];
      if (std::isinf(z)) {
        throw std::invalid_argument("the feature " + columns.names()[j] + " has infinite values, which a regression cannot use");
      }
      if (!is_missing(z) && w_[i] > 0) {
        sum.add(w_[i] * z);
        known.add(w_[i]);
        largest = std::max(largest, std::abs(z));
      }
    }
    means_.push_back(known.value() > 0 ? sum.value() / known.value() : 0);
    Sum squares;
    for (std::size_t i = 0; i < n; i++) {
      double& z = Z[i * m + j];
      z = is_missing(z) ? 0 : z - means_[j];
      squares.add(w_[i] * z * z);
    }
    const double deviation = std::sqrt(squares.value());
    deviations_.push_back(deviation > NO_DEVIATION * largest ? deviation : 0);
    for (std::size_t i = 0; i < n; i++) {
      Z[i * m + j] = deviations_[j] > 0 ? Z[i * m + j] / deviations_[j] : 0;
    }
  }
  // The eigenvectors of the products of the columns, or of those of the rows if there are fewer, from which they follow
  const bool by_rows = used.size() < m;
  Square V(by_rows ? used.size() : m);
  if (by_rows) {
    for (std::size_t a = 0; a < used.size(); a++) {
      for (std::size_t b = 0; b <= a; b++) {
        V(a, b) = V(b, a) = std::sqrt(w_[used[a]]) * std::sqrt(w_[used[b]]) * product(Z.data() + used[a] * m, Z.data() + used[b] * m, m);
      }
      poll();
    }
  } else {
    for (std::size_t u = 0; u < used.size(); u++) {
      const double* z = Z.data() + used[u] * m;
      for (std::size_t a = 0; a < m; a++) {
        const double value = w_[used[u]] * z[a];
        double* row = V.row(a);
        for (std::size_t b = 0; b <= a; b++) {
          row[b] += value * z[b];
        }
      }
      if (u % ROWS_BETWEEN_POLLS == 0) {
        poll();
      }
    }
    for (std::size_t a = 0; a < m; a++) {
      for (std::size_t b = 0; b < a; b++) {
        V(b, a) = V(a, b);
      }
    }
  }
  std::vector<double> d;
  symmetric_eigen(V, d);
  poll();
  const double largest = d.empty() ? 0 : *std::max_element(d.begin(), d.end());
  std::vector<std::size_t> kept;
  eigenvalues_.push_back(1);  // the intercept, as the weights sum to 1 and all columns have mean 0
  for (std::size_t k = 0; k < d.size(); k++) {
    if (d[k] > NO_EIGENVALUE * largest) {
      kept.push_back(k);
      eigenvalues_.push_back(d[k]);
    }
  }
  K_ = eigenvalues_.size();
  directions_.assign(m * (K_ - 1), 0);
  for (std::size_t k = 0; k < kept.size(); k++) {
    const double* v = V.row(kept[k]);
    if (!by_rows) {
      for (std::size_t j = 0; j < m; j++) {
        directions_[j * (K_ - 1) + k] = v[j];
      }
      continue;
    }
    const double root = std::sqrt(d[kept[k]]);
    for (std::size_t u = 0; u < used.size(); u++) {
      const double factor = std::sqrt(w_[used[u]]) * v[u] / root;
      for (std::size_t j = 0; j < m; j++) {
        directions_[j * (K_ - 1) + k] += factor * Z[used[u] * m + j];
      }
    }
  }
  scores_.assign(n * K_, 0);
  gamma_.assign(K_, 0);
  Sum mean;
  for (int i : used) {
    mean.add(w_[i] * y_[i]);
  }
  gamma_[0] = mean.value();
  for (std::size_t i = 0; i < n; i++) {
    double* s = scores_.data() + i * K_;
    s[0] = 1;
    for (std::size_t j = 0; j < m; j++) {
      const double z = Z[i * m + j];
      for (std::size_t k = 1; k < K_ && z != 0; k++) {
        s[k] += z * directions_[j * (K_ - 1) + k - 1];
      }
    }
    for (std::size_t k = 1; k < K_ && w_[i] > 0; k++) {
      gamma_[k] += w_[i] * (y_[i] - gamma_[0]) * s[k];
    }
    if (i % ROWS_BETWEEN_POLLS == 0) {
      poll();
    }
  }
  for (std::size_t i = 0; i < n; i++) {
    block_of_row_.push_back(clusters.empty() ? static_cast<int>(i) : clusters[i]);
  }
  blocks_.resize(clusters.empty() ? n : num_groups(clusters));
  for (std::size_t i = 0; i < n; i++) {
    blocks_[block_of_row_[i]].push_back(static_cast<int>(i));
  }
}

OffsetRegression::Fit OffsetRegression::fit(double penalty) const {
  if (!(penalty > 0)) {
    throw std::invalid_argument("the penalty must be above 0");
  }
  Fit result;
  result.penalty = penalty;
  std::vector<double> shrink(1, 1), theta(1, gamma_[0]);
  for (std::size_t k = 1; k < K_; k++) {
    shrink.push_back(std::isinf(penalty) ? 0 : 1 / (eigenvalues_[k] + penalty));
    theta.push_back(shrink[k] * gamma_[k]);
  }
  const std::size_t K = std::isinf(penalty) ? 1 : K_;  // the directions that are used
  result.part.constant = theta[0];
  result.part.means = means_;
  for (std::size_t j = 0; j < means_.size(); j++) {
    const double sum = product(directions_.data() + j * (K_ - 1), theta.data() + 1, K_ - 1);
    result.part.coefficients.push_back(deviations_[j] > 0 && !std::isinf(penalty) ? sum / deviations_[j] : 0);
  }
  const std::size_t n = static_cast<std::size_t>(n_);
  for (std::size_t i = 0; i < n; i++) {
    result.fitted.push_back(product(scores_.data() + i * K_, theta.data(), K));
  }
  result.without.assign(n, MISSING);
  result.changes.assign(blocks_.size() * K_, 0);
  int num_used = static_cast<int>(std::count_if(w_.begin(), w_.end(), [](double weight) { return weight > 0; }));
  std::vector<int> rows;  // of the block, those that count
  for (std::size_t b = 0; b < blocks_.size(); b++) {
    rows.clear();
    std::copy_if(blocks_[b].begin(), blocks_[b].end(), std::back_inserter(rows), [&](int i) { return w_[i] > 0; });
    if (static_cast<int>(rows.size()) == num_used) {
      continue;  // nothing is left
    }
    double* change = result.changes.data() + b * K_;
    const std::size_t size = rows.size();
    if (size > K) {
      // the equations without the block: (S'WS + penalty - S_b'W_b S_b) change = S_b'W_b (y_b - fitted_b)
      Square left(K);
      std::vector<double> right(K, 0);
      for (std::size_t k = 0; k < K; k++) {
        left(k, k) = 1 / shrink[k];
      }
      for (int i : rows) {
        const double* s = scores_.data() + static_cast<std::size_t>(i) * K_;
        for (std::size_t k = 0; k < K; k++) {
          const double value = w_[i] * s[k];
          right[k] += value * (y_[i] - result.fitted[i]);
          for (std::size_t l = 0; l <= k; l++) {
            left(k, l) -= value * s[l];
          }
        }
      }
      if (!solve_positive_definite(left, right)) {
        continue;
      }
      std::copy(right.begin(), right.end(), change);
    } else if (size > 0) {
      // the errors of the block without itself: (I - H_b)^-1 (y_b - fitted_b), where H are the leverages
      Square left(size);
      std::vector<double> errors(size);
      bool known = true;
      for (std::size_t a = 0; a < size; a++) {
        const double* s = scores_.data() + static_cast<std::size_t>(rows[a]) * K_;
        for (std::size_t c = 0; c <= a; c++) {
          const double* other = scores_.data() + static_cast<std::size_t>(rows[c]) * K_;
          double leverage = 0;
          for (std::size_t k = 0; k < K; k++) {
            leverage += s[k] * shrink[k] * other[k];
          }
          left(a, c) = (a == c ? 1 : 0) - std::sqrt(w_[rows[a]]) * std::sqrt(w_[rows[c]]) * leverage;
        }
        known = known && left(a, a) > NO_EIGENVALUE;
        errors[a] = std::sqrt(w_[rows[a]]) * (y_[rows[a]] - result.fitted[rows[a]]);
      }
      if (!known || !solve_positive_definite(left, errors)) {
        continue;
      }
      for (std::size_t a = 0; a < size; a++) {
        const double* s = scores_.data() + static_cast<std::size_t>(rows[a]) * K_;
        const double factor = std::sqrt(w_[rows[a]]) * errors[a];
        for (std::size_t k = 0; k < K; k++) {
          change[k] += factor * shrink[k] * s[k];
        }
      }
    }
    for (int i : blocks_[b]) {
      result.without[i] = result.fitted[i] - product(scores_.data() + static_cast<std::size_t>(i) * K_, change, K);
    }
  }
  return result;
}

std::vector<double> OffsetRegression::squared_errors(const Fit& fit) const {
  std::vector<double> result;
  for (std::size_t i = 0; i < y_.size(); i++) {
    const double error = y_[i] - fit.without[i];
    result.push_back(w_[i] > 0 ? error * error : MISSING);
  }
  return result;
}

PenaltyChoice OffsetRegression::best_penalty(const std::vector<double>& candidates, const std::vector<char>& in_first_half) const {
  std::vector<std::vector<double>> errors;
  for (double candidate : candidates) {
    errors.push_back(squared_errors(fit(candidate)));
  }
  return choose_penalty(errors, w_, in_first_half);
}

PenaltyChoice choose_penalty(const std::vector<std::vector<double>>& errors, const std::vector<double>& weights, const std::vector<char>& in_first_half) {
  const std::size_t n = in_first_half.size();
  std::vector<double> means[3];  // of all rows and of both halves, for each penalty
  for (const std::vector<double>& of_penalty : errors) {
    if (of_penalty.size() != n) {
      throw std::invalid_argument("there must be an error for each row and penalty");
    }
    Sum sums[3], totals[3];
    bool complete = true;
    for (std::size_t i = 0; i < n; i++) {
      if (is_missing(errors[0][i])) {
        continue;
      }
      complete = complete && !is_missing(of_penalty[i]);
      const double weight = weight_or_1(weights, i);
      for (int part : {0, in_first_half[i] ? 1 : 2}) {
        sums[part].add(weight * of_penalty[i]);
        totals[part].add(weight);
      }
    }
    for (int part = 0; part < 3; part++) {
      means[part].push_back(complete && totals[part].value() > 0 ? sums[part].value() / totals[part].value() : std::numeric_limits<double>::infinity());
    }
  }
  const auto lowest = [&](int part) { return static_cast<int>(std::min_element(means[part].begin(), means[part].end()) - means[part].begin()); };
  PenaltyChoice result;
  result.best = lowest(0);
  const double judged_by_2 = means[2][lowest(1)], judged_by_1 = means[1][lowest(2)];
  const double rise = (judged_by_1 - means[1][result.best] + judged_by_2 - means[2][result.best]) / 2;
  result.optimism = std::isfinite(rise) ? std::max(0.0, rise) : MISSING;
  return result;
}

std::vector<char> half_of_rows(int n, std::int64_t seed, const std::vector<int>& clusters) {
  const std::vector<int> order = validation_order(n, seed, clusters);
  std::vector<char> result(static_cast<std::size_t>(n), 0);
  const int size = validation_size(order, clusters, n / 2);
  for (int k = 0; k < size; k++) {
    result[order[k]] = 1;
  }
  return result;
}

std::vector<double> OffsetRegression::out_of_bag(const Fit& fit, ForestModel& model, int num_threads, const Poll& poll) const {
  if (model.n() != n_) {
    throw std::invalid_argument("the forest is not for these observations");
  }
  int num_outputs = 1;
  std::vector<double> result = model.predict_out_of_bag(num_threads, poll, &num_outputs);
  if (num_outputs > 1) {
    throw std::invalid_argument("the forest must predict one number for each observation, to be added to the linear part, but it predicts " + std::to_string(num_outputs));
  }
  const std::size_t n = static_cast<std::size_t>(n_);
  if (is_mean_of_means(model)) {
    std::vector<int> ids(n * static_cast<std::size_t>(model.num_trees()));
    model.predict_node_ids(model.data().X.data(), n_, false, ids.data(), num_threads, poll);
    std::vector<double> sums(n, 0);
    std::vector<int> counts(n, 0);
    for (int begin = 0; begin < model.num_trees(); begin += TREES_AT_ONCE) {
      const int num = std::min(TREES_AT_ONCE, model.num_trees() - begin);
      std::vector<std::vector<double>> moves(static_cast<std::size_t>(num));  // of the prediction of each tree for each row
      ForestModel::parallel_for(num, num_threads, poll, [&](int b) {
        const int t = begin + b;
        if (!model.completed(t)) {
          return;
        }
        const int* leaf = ids.data() + static_cast<std::size_t>(t) * n;
        const std::size_t num_ids = static_cast<std::size_t>(*std::max_element(leaf, leaf + n)) + 1;
        std::vector<double> means(num_ids * K_, 0), weights(num_ids, 0);
        for (int row : model.sample_of(t)) {
          if (is_missing(y_[row])) {
            continue;
          }
          const double weight = weight_or_1(model.data().weights, static_cast<std::size_t>(row));
          const double* s = scores_.data() + static_cast<std::size_t>(row) * K_;
          double* mean = means.data() + static_cast<std::size_t>(leaf[row]) * K_;
          weights[leaf[row]] += weight;
          for (std::size_t k = 0; k < K_; k++) {
            mean[k] += weight * s[k];
          }
        }
        std::vector<double>& of_tree = moves[b];
        of_tree.assign(n, MISSING);
        for (std::size_t i = 0; i < n; i++) {
          if (model.out_of_bag(t)[i] && weights[leaf[i]] > 0) {
            of_tree[i] = product(means.data() + static_cast<std::size_t>(leaf[i]) * K_, fit.changes.data() + static_cast<std::size_t>(block_of_row_[i]) * K_, K_) / weights[leaf[i]];
          }
        }
      });
      for (const std::vector<double>& of_tree : moves) {
        for (std::size_t i = 0; i < of_tree.size(); i++) {
          if (!is_missing(of_tree[i])) {
            sums[i] += of_tree[i];
            counts[i]++;
          }
        }
      }
    }
    for (std::size_t i = 0; i < n; i++) {
      result[i] += counts[i] > 0 ? sums[i] / counts[i] : 0;
    }
  }
  for (std::size_t i = 0; i < n; i++) {
    result[i] += fit.without[i];
  }
  return result;
}

std::vector<double> offset_penalties(bool of_the_sum) {
  std::vector<double> result(1, std::numeric_limits<double>::infinity());
  for (int power = of_the_sum ? 4 : 10; power >= (of_the_sum ? -10 : -20); power -= of_the_sum ? 2 : 1) {
    result.push_back(std::ldexp(1, power));
  }
  return result;
}

OffsetErrors offset_errors(const std::vector<double>& y, const std::vector<double>& y_hat, const std::vector<double>& weights) {
  if (y_hat.size() != y.size() || (!weights.empty() && weights.size() != y.size())) {
    throw std::invalid_argument("there must be a prediction and a weight for each response");
  }
  OffsetErrors result;
  Sum total, responses, absolute, squares, around_mean;
  const auto counts = [&](std::size_t i) { return !is_missing(y[i]) && !is_missing(y_hat[i]) && weight_or_1(weights, i) > 0; };
  for (std::size_t i = 0; i < y.size(); i++) {
    result.num_missing += !is_missing(y[i]) && weight_or_1(weights, i) > 0 && is_missing(y_hat[i]) ? 1 : 0;
    if (counts(i)) {
      const double weight = weight_or_1(weights, i), error = y[i] - y_hat[i];
      total.add(weight);
      responses.add(weight * y[i]);
      absolute.add(weight * std::abs(error));
      squares.add(weight * error * error);
    }
  }
  if (!(total.value() > 0)) {
    return result;
  }
  const double mean = responses.value() / total.value();
  for (std::size_t i = 0; i < y.size(); i++) {
    if (counts(i)) {
      around_mean.add(weight_or_1(weights, i) * (y[i] - mean) * (y[i] - mean));
    }
  }
  result.rmse = std::sqrt(squares.value() / total.value());
  result.mae = absolute.value() / total.value();
  result.r_squared = around_mean.value() > 0 ? 1 - squares.value() / around_mean.value() : MISSING;
  return result;
}

OffsetCosts offset_costs(ForestModel& model, const std::vector<double>& y, const std::vector<double>& y_hat) {
  const Hooks hooks = model.current_hooks();
  if (hooks.oob_cost == nullptr) {
    throw std::logic_error("there is no custom function for the out-of-bag cost");
  }
  OffsetCosts result;
  result.costs.assign(y.size(), 0);
  std::vector<double> known;
  for (std::size_t i = 0; i < y.size(); i++) {
    if (!is_missing(y_hat.at(i))) {
      call_hook("oob_cost_calculation_script", hooks.oob_cost, &y_hat[i], 1, y[i], static_cast<int>(i), model.data(), result.costs[i]);
      known.push_back(result.costs[i]);
    }
  }
  // a missing cost, as of a missing response, makes all three missing
  if (!known.empty() && std::none_of(known.begin(), known.end(), is_missing)) {
    result.total = sum_of(known);
    result.average = result.total / static_cast<double>(known.size());
    result.median = median_of(known);
  }
  return result;
}

}  // namespace yarf
