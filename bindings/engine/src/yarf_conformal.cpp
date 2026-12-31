// Conformal intervals and sets of classes: see yarf_conformal.h
#include "yarf_forest.h"

#include "yarf_conformal.h"
#include "yarf_math.h"
#include "yarf_options.h"
#include "yarf_standard_errors.h"

#include <array>
#include <numeric>

namespace yarf {

namespace {

const std::size_t ROWS_TOGETHER = 64;  // new rows whose sums over the trees are computed at a time

// throws for all forests for which the trees without an observation know something of it
void check_conformal(ForestModel& model, int num_classes, double level) {
  const auto refuse = [](const std::string& why) { throw std::invalid_argument("there are no conformal intervals or sets " + why); };
  if (!(level >= 0.5 && level < 1)) {
    throw std::invalid_argument("the level of conformal intervals and sets must be at least 0.5 and below 1. For lower levels nothing is guaranteed");
  }
  if (model.is_building()) {
    refuse("while the forest is being built, as the trees change. Wait for it, or stop it");
  }
  if ((num_classes == 0) != model.data().is_a_regression) {
    refuse("of this kind: intervals are for regressions and sets for classifications");
  }
  if (model.current_hooks().prepare_tree != nullptr) {
    refuse("with a 'prepare_tree_script', which can make trees depend on each other, so that a tree without an observation is not free of it");
  }
  const std::vector<double>& penalties = model.settings().feature_penalties;
  if (std::any_of(penalties.begin(), penalties.end(), [](double penalty) { return penalty > 0; })) {
    refuse("with a 'feature_penalty', as each tree then depends on the trees before it, and so on observations that are not in its sample");
  }
}

// The units (observations or clusters) that are drawn together, and the trees without each
struct LeftOut {
  std::vector<int> trees;                 // the completed ones
  std::vector<std::vector<int>> rows;     // of each unit
  std::vector<std::vector<int>> without;  // for each unit, positions in `trees`

  explicit LeftOut(const ForestModel& model) {
    const std::vector<int>& clusters = model.settings().clusters;
    std::vector<int> number(num_groups(clusters), -1);
    for (int i = 0; i < model.n(); i++) {
      if (clusters.empty()) {
        rows.push_back({i});
        continue;
      }
      int& unit = number[clusters[i]];
      if (unit < 0) {
        unit = static_cast<int>(rows.size());
        rows.emplace_back();
      }
      rows[unit].push_back(i);
    }
    without.resize(rows.size());
    for (int t = 0; t < model.num_trees(); t++) {
      if (!model.completed(t)) {
        continue;
      }
      const std::vector<char>& is_oob = model.out_of_bag(t);
      for (std::size_t unit = 0; unit < rows.size(); unit++) {
        if (is_oob[rows[unit][0]]) {  // a cluster is in or out of bag as a whole
          without[unit].push_back(static_cast<int>(trees.size()));
        }
      }
      trees.push_back(t);
    }
    if (std::all_of(without.begin(), without.end(), [](const std::vector<int>& of_unit) { return of_unit.empty(); })) {
      throw std::invalid_argument("there are no conformal intervals or sets if all trees have all observations: they come from the trees without an observation. Use bootstrap samples, or a 'sample_fraction' below 1");
    }
  }
  int num_units() const { return static_cast<int>(rows.size()); }
};

// Does this weight of units reach the share `level` of all of them and the new one? A little less counts too, as 0.9 x 10 need not be 9 in binary numbers.
bool reaches(double weight, double level, int num_units) {
  const double all = static_cast<double>(num_units) + 1;
  return weight >= level * all - 1e-9 * all;
}

// The smallest value up to which the weights reach the level, or Inf. weights: empty: all are 1. Both are changed.
double upper_limit(std::vector<double>& values, const std::vector<double>& weights, double level, int num_units, std::vector<int>& order) {
  if (weights.empty()) {
    int rank = std::max(1, static_cast<int>(level * num_units));
    while (rank <= num_units && !reaches(rank, level, num_units)) {
      rank++;
    }
    if (rank > num_units) {
      return std::numeric_limits<double>::infinity();
    }
    std::nth_element(values.begin(), values.begin() + (rank - 1), values.end());
    return values[rank - 1];
  }
  order.resize(values.size());
  std::iota(order.begin(), order.end(), 0);
  std::sort(order.begin(), order.end(), [&](int a, int b) { return values[a] != values[b] ? values[a] < values[b] : a < b; });
  Sum sum;
  for (int i : order) {
    sum.add(weights[i]);
    if (reaches(sum.value(), level, num_units)) {
      return values[i];
    }
  }
  return std::numeric_limits<double>::infinity();
}

// The predictions of the trees for some rows, from which the means over any of the trees are made
class SumsOfRows {
 public:
  // from: tree x output blocks of `stride` rows, of which `num_rows` from `first` on are taken. centered: the deviations from the mean of all trees are added up, which are smaller
  SumsOfRows(const std::vector<double>& from, std::size_t stride, std::size_t first, std::size_t num_rows, std::size_t num_trees, std::size_t num_outputs, bool centered)
      : num_rows_(num_rows), num_outputs_(num_outputs), values_(num_trees * (num_outputs + 1) * ROWS_TOGETHER, 0) {
    centers_.fill(0);
    if (centered) {
      for (std::size_t r = 0; r < num_rows; r++) {
        std::vector<double> of_row;
        for (std::size_t b = 0; b < num_trees; b++) {
          of_row.push_back(from[b * stride + first + r]);
        }
        centers_[r] = mean_of(of_row);
      }
    }
    for (std::size_t b = 0; b < num_trees; b++) {
      for (std::size_t r = 0; r < num_rows; r++) {
        // trees without a prediction, as they know no response in the leaf, do not count
        const bool known = !is_missing(from[b * stride + first + r]);
        incomplete_ = incomplete_ || !known;
        for (std::size_t k = 0; k < num_outputs; k++) {
          at(b, k)[r] = known ? from[(k * num_trees + b) * stride + first + r] - centers_[r] : 0;
        }
        at(b, num_outputs)[r] = known ? 1 : 0;
      }
    }
  }

  // means: outputs x ROWS_TOGETHER, output by output: those of these trees, NaN where none has a prediction
  void means_of(const std::vector<int>& trees, std::vector<double>& means) const {
    const std::size_t num_columns = num_outputs_ + (incomplete_ ? 1 : 0);
    means.assign((num_outputs_ + 1) * ROWS_TOGETHER, 0);
    for (int b : trees) {
      for (std::size_t k = 0; k < num_columns; k++) {
        add(at(static_cast<std::size_t>(b), k), means.data() + k * ROWS_TOGETHER);
      }
    }
    for (std::size_t k = 0; k < num_outputs_; k++) {
      for (std::size_t r = 0; r < num_rows_; r++) {
        const double num = incomplete_ ? means[num_outputs_ * ROWS_TOGETHER + r] : static_cast<double>(trees.size());
        means[k * ROWS_TOGETHER + r] = num > 0 ? centers_[r] + means[k * ROWS_TOGETHER + r] / num : MISSING;
      }
    }
  }

 private:
  const std::size_t num_rows_, num_outputs_;
  std::array<double, ROWS_TOGETHER> centers_;
  std::vector<double> values_;  // trees x (outputs, and whether there is a prediction) x rows
  bool incomplete_ = false;

  double* at(std::size_t b, std::size_t k) { return values_.data() + (b * (num_outputs_ + 1) + k) * ROWS_TOGETHER; }
  const double* at(std::size_t b, std::size_t k) const { return values_.data() + (b * (num_outputs_ + 1) + k) * ROWS_TOGETHER; }
  static void add(const double* __restrict from, double* __restrict to) {
    for (std::size_t r = 0; r < ROWS_TOGETHER; r++) {
      to[r] += from[r];
    }
  }
};

// f(first row, number of rows, their sums) for all new rows, on all threads
void for_rows(ForestModel& model, const LeftOut& left_out, const double* X, int n_star, int num_classes, int num_threads, const Poll& poll,
              const std::function<void(std::size_t, std::size_t, const SumsOfRows&)>& f) {
  const std::size_t MOST_NUMBERS = std::size_t(1) << 23;  // 64 MB
  const std::size_t num_trees = left_out.trees.size(), K = static_cast<std::size_t>(std::max(1, num_classes)), num_rows = static_cast<std::size_t>(n_star);
  const std::size_t most = std::max<std::size_t>(1, MOST_NUMBERS / (num_trees * K * ROWS_TOGETHER)) * ROWS_TOGETHER;
  const TreePredictions predictions_of = tree_predictions(model, left_out.trees, X, n_star, num_classes, num_threads, poll);
  std::vector<double> predictions;
  for (std::size_t begin = 0; begin < num_rows; begin += most) {
    const std::size_t stride = std::min(num_rows, begin + most) - begin;
    predictions_of(static_cast<int>(begin), static_cast<int>(begin + stride), predictions);
    ForestModel::parallel_for(static_cast<int>((stride + ROWS_TOGETHER - 1) / ROWS_TOGETHER), num_threads, poll, [&](int block) {
      const std::size_t first = static_cast<std::size_t>(block) * ROWS_TOGETHER, size = std::min(ROWS_TOGETHER, stride - first);
      f(begin + first, size, SumsOfRows(predictions, stride, first, size, num_trees, K, num_classes == 0));
    });
  }
}

}  // namespace

ConformalIntervals conformal_intervals(ForestModel& model, const double* X, int n_star, double level, int num_threads, const Poll& poll) {
  check_conformal(model, 0, level);
  const LeftOut left_out(model);
  const int num_units = left_out.num_units();
  const std::size_t n = static_cast<std::size_t>(model.n()), p = static_cast<std::size_t>(model.p());
  int num_outputs = 1;
  const std::vector<double> y_oob = model.predict_out_of_bag(num_threads, poll, &num_outputs);
  if (num_outputs > 1 || model.num_outputs() > 1) {
    throw std::invalid_argument("there are no conformal intervals for forests that predict several numbers");
  }
  ConformalIntervals result;
  result.num_units = num_units;
  result.too_few = !reaches(num_units, level, num_units);
  result.lower.assign(n_star, 0);
  result.upper.assign(n_star, 0);

  std::vector<double> errors(n), weights;
  for (std::size_t i = 0; i < n; i++) {
    errors[i] = std::abs(model.data().y[static_cast<Eigen::Index>(i)] - y_oob[i]);
  }
  // in the order of the units
  std::vector<int> unit_of, row_of;
  for (int unit = 0; unit < num_units; unit++) {
    bool known = !left_out.without[unit].empty();
    for (int row : left_out.rows[unit]) {
      known = known && !is_missing(errors[row]);
      unit_of.push_back(unit);
      row_of.push_back(row);
      if (!model.settings().clusters.empty()) {
        weights.push_back(1 / static_cast<double>(left_out.rows[unit].size()));
      }
    }
    result.num_never_out += known ? 0 : 1;
  }

  // means: of each unit, `stride` numbers apart, one for each row, or NaN
  const auto limits_of = [&](std::size_t row, const double* means, std::size_t stride, std::vector<double>& values, std::vector<int>& order) {
    for (const bool upper : {false, true}) {
      values.resize(n);
      for (std::size_t at = 0; at < n; at++) {
        const double mean = means[static_cast<std::size_t>(unit_of[at]) * stride], error = errors[row_of[at]];
        const double value = upper ? mean + error : error - mean;  // the lower limits are the upper ones of the negative numbers
        values[at] = is_missing(value) ? std::numeric_limits<double>::infinity() : value;
      }
      const double limit = upper_limit(values, weights, level, num_units, order);
      (upper ? result.upper : result.lower)[row] = upper ? limit : -limit;
    }
  };

  if (model.current_hooks().aggregation != nullptr) {
    ForestModel::parallel_for(n_star, num_threads, poll, [&](int row) {
      std::vector<double> x(p), values;
      std::vector<int> order;
      for (std::size_t j = 0; j < p; j++) {
        x[j] = X[j * static_cast<std::size_t>(n_star) + static_cast<std::size_t>(row)];
      }
      const std::vector<double> means = model.predict_with_parts(x.data(), left_out.trees, left_out.without);
      limits_of(static_cast<std::size_t>(row), means.data(), 1, values, order);
    });
    return result;
  }
  for_rows(model, left_out, X, n_star, 0, num_threads, poll, [&](std::size_t first, std::size_t size, const SumsOfRows& sums) {
    std::vector<double> means, all(static_cast<std::size_t>(num_units) * size), values;
    std::vector<int> order;
    for (int unit = 0; unit < num_units; unit++) {
      sums.means_of(left_out.without[unit], means);
      std::copy_n(means.begin(), size, all.begin() + static_cast<std::size_t>(unit) * size);
    }
    for (std::size_t r = 0; r < size; r++) {
      limits_of(first + r, all.data() + r, size, values, order);
    }
  });
  return result;
}

void more_probable(const double* probabilities, int num_classes, double* scores) {
  std::vector<int> order(num_classes);
  std::iota(order.begin(), order.end(), 0);
  std::sort(order.begin(), order.end(), [&](int a, int b) { return probabilities[a] != probabilities[b] ? probabilities[a] > probabilities[b] : a < b; });
  double sum = 0;
  int next = 0;  // those before it are in the sum
  for (int k : order) {
    while (probabilities[order[next]] > probabilities[k] + PROBABILITY_TIE) {
      sum += probabilities[order[next++]];
    }
    scores[k] = sum;
  }
}

ConformalSets conformal_sets(ForestModel& model, const double* X, int n_star, int num_classes, double level, int num_threads, const Poll& poll) {
  check_conformal(model, num_classes, level);
  const LeftOut left_out(model);
  const int num_units = left_out.num_units();
  const std::size_t K = static_cast<std::size_t>(num_classes), n = static_cast<std::size_t>(model.n()), num_rows = static_cast<std::size_t>(n_star);
  const std::vector<double> oob = model.class_probabilities_out_of_bag(num_classes, num_threads, poll);  // throws if the responses are not in the classes
  std::vector<double> own(n, MISSING), p(K), scores(K);  // own: the score of the class of each observation
  for (std::size_t i = 0; i < n; i++) {
    const double y = model.data().y[static_cast<Eigen::Index>(i)];
    if (!is_missing(oob[i]) && !is_missing(y)) {
      for (std::size_t k = 0; k < K; k++) {
        p[k] = oob[k * n + i];
      }
      more_probable(p.data(), num_classes, scores.data());
      own[i] = scores[static_cast<std::size_t>(y) - 1];
    }
  }
  ConformalSets result;
  result.num_units = num_units;
  result.too_few = !reaches(num_units, level, num_units);
  result.in_set.assign(num_rows * K, 0);
  for (const std::vector<int>& rows : left_out.rows) {
    result.num_never_out += std::any_of(rows.begin(), rows.end(), [&](int row) { return is_missing(own[row]); }) ? 1 : 0;
  }
  for_rows(model, left_out, X, n_star, num_classes, num_threads, poll, [&](std::size_t first, std::size_t size, const SumsOfRows& sums) {
    std::vector<double> means, of_row(K), row_scores(K);
    std::vector<Sum> against(size * K);  // the weight of the observations that are against each class
    for (int unit = 0; unit < num_units; unit++) {
      if (left_out.without[unit].empty()) {
        continue;
      }
      sums.means_of(left_out.without[unit], means);
      const std::vector<int>& rows = left_out.rows[unit];
      for (std::size_t r = 0; r < size; r++) {
        for (std::size_t k = 0; k < K; k++) {
          of_row[k] = means[k * ROWS_TOGETHER + r];
        }
        if (is_missing(of_row[0])) {
          continue;
        }
        more_probable(of_row.data(), num_classes, row_scores.data());
        for (std::size_t k = 0; k < K; k++) {
          int num = 0;
          for (int row : rows) {
            num += row_scores[k] > own[row] + PROBABILITY_TIE ? 1 : 0;  // never if there is no own score
          }
          if (num > 0) {
            against[r * K + k].add(static_cast<double>(num) / static_cast<double>(rows.size()));
          }
        }
      }
    }
    for (std::size_t r = 0; r < size; r++) {
      double fewest = std::numeric_limits<double>::infinity();
      bool empty = true;
      for (std::size_t k = 0; k < K; k++) {
        const double weight = against[r * K + k].value();
        const bool in = !reaches(weight, level, num_units);
        result.in_set[k * num_rows + first + r] = in;
        empty = empty && !in;
        fewest = std::min(fewest, weight);
      }
      for (std::size_t k = 0; empty && k < K; k++) {
        result.in_set[k * num_rows + first + r] = against[r * K + k].value() == fewest;
      }
    }
  });
  return result;
}

}  // namespace yarf
