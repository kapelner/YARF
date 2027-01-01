// SIRUS: see yarf_rules.h
#include "yarf_forest.h"

#include "yarf_math.h"
#include "yarf_options.h"
#include "yarf_plots.h"
#include "yarf_rules.h"

#include <map>
#include <numeric>
#include <set>

namespace yarf {

namespace {

// A condition on the numbers of the parts between the quantiles: feature, the first part on the right (-1: only whether it is missing), is it below, does it hold for missing values?
struct BinnedCondition {
  int feature, part;
  bool below, missing_holds;
  bool operator<(const BinnedCondition& other) const {
    return std::tie(feature, other.below, part, missing_holds) < std::tie(other.feature, below, other.part, other.missing_holds);  // below comes first
  }
  bool operator==(const BinnedCondition& other) const {
    return feature == other.feature && part == other.part && below == other.below && missing_holds == other.missing_holds;
  }
};
typedef std::vector<BinnedCondition> Path;

// The features as the numbers 0, 1, ... of the parts between their quantiles
struct Binned {
  std::vector<double> X;                      // column-major
  std::vector<std::vector<double>> starts;    // of each feature the smallest value of part 1, 2, ...
  std::vector<char> any_missing;              // of each feature

  Binned(const TrainingData& data, int num_quantiles, int num_threads, const Poll& poll) : X(static_cast<std::size_t>(data.X.size())), starts(data.p), any_missing(data.p, 0) {
    ForestModel::parallel_for(data.p, num_threads, poll, [&](int j) {
      std::vector<double> values;
      for (int i = 0; i < data.n; i++) {
        const double x = data.X(i, j);
        if (is_missing(x)) {
          any_missing[j] = 1;
        } else {
          values.push_back(x);
        }
      }
      if (values.empty()) {
        std::fill_n(X.begin() + static_cast<std::ptrdiff_t>(j) * data.n, data.n, MISSING);
        return;
      }
      std::sort(values.begin(), values.end());
      std::vector<double> different = values;
      different.erase(std::unique(different.begin(), different.end()), different.end());
      if (different.size() <= static_cast<std::size_t>(num_quantiles)) {
        starts[j].assign(different.begin() + 1, different.end());
      } else {
        for (int r = 1; r < num_quantiles; r++) {
          const double quantile = values[static_cast<std::size_t>(static_cast<std::int64_t>(values.size()) * r / num_quantiles)];
          if (quantile > values.front() && (starts[j].empty() || quantile > starts[j].back())) {
            starts[j].push_back(quantile);
          }
        }
      }
      for (int i = 0; i < data.n; i++) {
        const double x = data.X(i, j);
        X[static_cast<std::size_t>(j) * data.n + i] = is_missing(x) ? MISSING : static_cast<double>(std::upper_bound(starts[j].begin(), starts[j].end(), x) - starts[j].begin());
      }
    });
  }
  bool holds(const BinnedCondition& condition, int n, int row) const {
    const double x = X[static_cast<std::size_t>(condition.feature) * n + row];
    return is_missing(x) ? condition.missing_holds : condition.part < 0 ? condition.below : (x < condition.part) == condition.below;
  }
  bool holds(const Path& path, int n, int row) const {
    return std::all_of(path.begin(), path.end(), [&](const BinnedCondition& condition) { return holds(condition, n, row); });
  }
};

// Adds a condition. Of two on the same side of a feature, both of which must hold, only the stricter one is kept
void add_to(Path& path, const BinnedCondition& condition) {
  for (BinnedCondition& other : path) {
    if (other.feature == condition.feature && other.below == condition.below && (other.part < 0) == (condition.part < 0)) {
      other.part = condition.below ? std::min(other.part, condition.part) : std::max(other.part, condition.part);
      other.missing_holds = other.missing_holds && condition.missing_holds;
      return;
    }
  }
  path.push_back(condition);
  std::sort(path.begin(), path.end());
}

struct FrequentPath {
  Path path;
  double frequency;
};

// all paths in the trees, the most frequent first, then those with fewer conditions, then in the order of the features
std::vector<FrequentPath> frequent_paths(const ForestModel& forest, const std::vector<char>& any_missing, int num_threads, const Poll& poll) {
  std::vector<std::set<Path>> of_trees(forest.num_trees());
  ForestModel::parallel_for(forest.num_trees(), num_threads, poll, [&](int t) {
    forest.with_nodes(t, [&](Node& root) {
      std::vector<std::pair<const Node*, Path>> todo(1, {&root, Path()});
      while (!todo.empty()) {
        const auto [node, path] = std::move(todo.back());
        todo.pop_back();
        if (!path.empty()) {
          of_trees[t].insert(path);
        }
        if (node->is_leaf) {
          continue;
        }
        for (const bool right : {false, true}) {
          const int j = node->split_attribute;
          BinnedCondition condition;
          condition.feature = j;
          condition.missing_holds = any_missing[j] != 0 && node->send_missing_data_right == right;
          condition.part = node->split_on_missing ? -1 : static_cast<int>(std::floor(node->split_value)) + 1;
          // a split on whether the value is missing: `below` says that it is not
          condition.below = node->split_on_missing ? !condition.missing_holds : !right;
          Path longer = path;
          add_to(longer, condition);
          todo.emplace_back(right ? node->right : node->left, std::move(longer));
        }
      }
    });
  });
  std::map<Path, int> counts;
  for (const std::set<Path>& of_tree : of_trees) {
    for (const Path& path : of_tree) {
      counts[path]++;
    }
  }
  std::vector<FrequentPath> result;
  for (const auto& count : counts) {
    result.push_back({count.first, static_cast<double>(count.second) / forest.num_trees()});
  }
  std::stable_sort(result.begin(), result.end(), [](const FrequentPath& a, const FrequentPath& b) {
    return a.frequency > b.frequency || (a.frequency == b.frequency && a.path.size() < b.path.size());
  });
  return result;
}

// The first ones, up to `most`, that are no linear combination of a constant and those before them, on these rows
std::vector<FrequentPath> independent_paths(const std::vector<FrequentPath>& paths, const Binned& binned, int n, const std::vector<int>& rows, int most) {
  std::vector<std::vector<double>> basis(1, std::vector<double>(rows.size(), 1 / std::sqrt(static_cast<double>(rows.size()))));
  std::vector<FrequentPath> result;
  for (const FrequentPath& candidate : paths) {
    if (static_cast<int>(result.size()) >= most) {
      break;
    }
    std::vector<double> rest;
    double size = 0;
    for (int row : rows) {
      rest.push_back(binned.holds(candidate.path, n, row) ? 1 : 0);
      size += rest.back();
    }
    double left = size;
    for (int again = 0; again < 2; again++) {  // twice, as the first time leaves rounding errors
      for (const std::vector<double>& direction : basis) {
        Sum product;
        for (std::size_t i = 0; i < rest.size(); i++) {
          product.add(rest[i] * direction[i]);
        }
        const double along = product.value();
        for (std::size_t i = 0; i < rest.size(); i++) {
          rest[i] -= along * direction[i];
        }
      }
      left = sum_of(rest, [](double value) { return value * value; });
    }
    if (!(left > 1e-9 * std::max(size, 1.0))) {
      continue;
    }
    const double length = std::sqrt(left);
    for (double& value : rest) {
      value /= length;
    }
    basis.push_back(std::move(rest));
    result.push_back(candidate);
  }
  return result;
}

double rule_response(const TrainingData& data, int row) { return data.is_a_regression ? data.y[row] : data.y[row] == 2 ? 1 : 0; }
double rule_weight(const TrainingData& data, int row) { return data.weights.empty() ? 1 : data.weights[row]; }

// the penalties to try, for columns whose centered mean squares have this mean, from the largest on
std::vector<double> penalties(double scale) {
  std::vector<double> result;
  for (int power = 4; power >= -14; power -= 2) {
    result.push_back(std::ldexp(scale, power));
  }
  return result;
}

double squared_error(const std::vector<std::vector<double>>& X, const NonnegativeRidge& fit, std::size_t i, double y) {
  Sum prediction;
  prediction.add(fit.constant);
  for (std::size_t j = 0; j < X.size(); j++) {
    prediction.add(fit.weights[j] * X[j][i]);
  }
  return (prediction.value() - y) * (prediction.value() - y);
}

// the first `num` of the paths as a list of rules with weights, from these rows. folds: of each of them, for the penalty
RuleList weighted_rules(const std::vector<FrequentPath>& paths, std::size_t num, const Binned& binned, const TrainingData& data, const std::vector<int>& rows, const std::vector<int>& folds, int num_folds) {
  RuleList result;
  std::vector<double> y, w;
  for (int row : rows) {
    y.push_back(rule_response(data, row));
    w.push_back(rule_weight(data, row));
  }
  std::vector<std::vector<double>> X;
  Sum squares;
  const double total = sum_of(w);
  for (std::size_t r = 0; r < std::min(num, paths.size()); r++) {
    Rule rule;
    rule.frequency = paths[r].frequency;
    for (const BinnedCondition& condition : paths[r].path) {
      rule.conditions.push_back(Condition{condition.feature, condition.part < 0 ? MISSING : binned.starts[condition.feature][static_cast<std::size_t>(condition.part) - 1], condition.below, condition.missing_holds});
    }
    Sum sums[2], weights[2];
    std::vector<int> holds;
    for (std::size_t i = 0; i < rows.size(); i++) {
      holds.push_back(binned.holds(paths[r].path, data.n, rows[i]) ? 1 : 0);
      sums[holds[i]].add(w[i] * y[i]);
      weights[holds[i]].add(w[i]);
      rule.num_true += holds[i];
    }
    const double mean = (sums[0].value() + sums[1].value()) / total;
    rule.if_false = weights[0].value() > 0 ? sums[0].value() / weights[0].value() : mean;
    rule.if_true = weights[1].value() > 0 ? sums[1].value() / weights[1].value() : mean;
    std::vector<double> column;
    for (std::size_t i = 0; i < rows.size(); i++) {
      column.push_back(holds[i] != 0 ? rule.if_true : rule.if_false);
      squares.add(w[i] * (column[i] - mean) * (column[i] - mean) / total);
    }
    X.push_back(std::move(column));
    result.rules.push_back(std::move(rule));
  }
  const double scale = X.empty() ? 0 : squares.value() / static_cast<double>(X.size());
  if (scale > 0) {
    const std::vector<double> candidates = penalties(scale);
    std::vector<Sum> errors(candidates.size());
    for (int fold = 0; fold < num_folds; fold++) {
      std::vector<double> w_without = w;
      bool any = false, all = true;
      for (std::size_t i = 0; i < rows.size(); i++) {
        w_without[i] = folds[i] == fold ? 0 : w[i];
        any = any || folds[i] == fold;
        all = all && w_without[i] == 0;
      }
      if (!any || all) {
        continue;
      }
      for (std::size_t c = 0; c < candidates.size(); c++) {
        const NonnegativeRidge fit = nonnegative_ridge(X, y, w_without, candidates[c]);
        for (std::size_t i = 0; i < rows.size(); i++) {
          if (folds[i] == fold) {
            errors[c].add(w[i] * squared_error(X, fit, i, y[i]));
          }
        }
      }
    }
    std::size_t best = 0;
    for (std::size_t c = 1; c < candidates.size(); c++) {
      best = errors[c].value() < errors[best].value() ? c : best;
    }
    result.penalty = candidates[best];
  }
  const NonnegativeRidge fit = nonnegative_ridge(X, y, w, result.penalty);
  result.constant = fit.constant;
  for (std::size_t r = 0; r < X.size(); r++) {
    result.rules[r].weight = fit.weights[r];
  }
  return result;
}

std::size_t num_above(const std::vector<FrequentPath>& paths, double min_frequency) {
  return static_cast<std::size_t>(std::count_if(paths.begin(), paths.end(), [min_frequency](const FrequentPath& path) { return path.frequency > min_frequency; }));
}

}  // namespace

NonnegativeRidge nonnegative_ridge(const std::vector<std::vector<double>>& X, const std::vector<double>& y, const std::vector<double>& w, double penalty) {
  const std::size_t p = X.size(), n = y.size();
  const double total = sum_of(w);
  const auto mean = [&](const std::vector<double>& values) {
    Sum sum;
    for (std::size_t i = 0; i < n; i++) {
      sum.add(w[i] * values[i]);
    }
    return sum.value() / total;
  };
  const double mean_y = mean(y);
  std::vector<double> means;
  for (const std::vector<double>& column : X) {
    means.push_back(mean(column));
  }
  const auto covariance = [&](const std::vector<double>& a, double mean_a, const std::vector<double>& b, double mean_b) {
    Sum sum;
    for (std::size_t i = 0; i < n; i++) {
      sum.add(w[i] * (a[i] - mean_a) * (b[i] - mean_b));
    }
    return sum.value() / total;
  };
  std::vector<double> products(p * p), with_y(p);
  for (std::size_t j = 0; j < p; j++) {
    with_y[j] = covariance(X[j], means[j], y, mean_y);
    for (std::size_t k = 0; k <= j; k++) {
      products[j * p + k] = products[k * p + j] = covariance(X[j], means[j], X[k], means[k]);
    }
  }
  NonnegativeRidge result;
  result.weights.assign(p, 0);
  for (int sweep = 0; sweep < 100000; sweep++) {
    double largest_change = 0;
    for (std::size_t j = 0; j < p; j++) {
      double rest = with_y[j];
      for (std::size_t k = 0; k < p; k++) {
        rest -= k == j ? 0 : products[j * p + k] * result.weights[k];
      }
      const double square = products[j * p + j] + penalty, weight = square > 0 ? std::max(0.0, rest / square) : 0;
      largest_change = std::max(largest_change, std::abs(weight - result.weights[j]));
      result.weights[j] = weight;
    }
    if (largest_change < 1e-10) {  // the columns are predictions of y, so the weights are about 1 or less
      break;
    }
  }
  Sum constant;
  constant.add(mean_y);
  for (std::size_t j = 0; j < p; j++) {
    constant.add(-result.weights[j] * means[j]);
  }
  result.constant = constant.value();
  return result;
}

double RuleList::predict(const double* x) const {
  Sum sum;
  sum.add(constant);
  for (const Rule& rule : rules) {
    const bool holds = std::all_of(rule.conditions.begin(), rule.conditions.end(), [x](const Condition& condition) { return condition.holds(x[condition.feature]); });
    sum.add(rule.weight * (holds ? rule.if_true : rule.if_false));
  }
  return sum.value();
}

std::string text_of(const Rule& rule, const std::vector<std::string>& names, const std::vector<char>& is_level) {
  std::string result;
  for (const Condition& condition : rule.conditions) {
    const std::string& name = names.at(static_cast<std::size_t>(condition.feature));
    std::string text;
    if (is_missing(condition.value)) {
      text = name + (condition.missing_holds ? " is missing" : " is known");
    } else {
      if (is_level.at(static_cast<std::size_t>(condition.feature)) != 0) {
        text = (condition.below ? "not " : "") + name;
      } else {
        text = name + (condition.below ? " < " : " >= ") + number_text("%.6g", condition.value);
      }
      text += condition.missing_holds ? " or missing" : "";
    }
    result += (result.empty() ? "" : " & ") + text;
  }
  return result;
}

RuleList extract_rules(ForestModel& model, const RuleOptions& options, int num_threads, const Poll& poll) {
  const TrainingData& data = model.data();
  if (options.depth < 1 || options.num_quantiles < 2 || options.num_trees < 1 || options.max_rules < 1 || options.num_folds < 2) {
    throw std::invalid_argument("extract_rules: there must be a condition, a tree and a rule, and at least two quantiles and folds");
  }
  if (!is_missing(options.min_frequency) && !(options.min_frequency >= 0 && options.min_frequency < 1)) {
    throw std::invalid_argument("extract_rules: min_frequency must be at least 0 and below 1");
  }
  if (!data.levels.empty()) {
    throw std::invalid_argument("rules need factors = \"dummies\", as groups of levels differ from tree to tree");
  }
  if (model.settings().honest) {
    throw std::invalid_argument("rules are chosen and estimated from the same observations, so they are not honest: there are none for a forest with honest trees");
  }
  if (model.settings().block_length > 0 || model.settings().oob_gap > 0) {
    throw std::invalid_argument("rules need forests on parts of the observations, which 'blocks' and 'oob_gap' do not allow. 'clusters' made of blocks do: see the section on time series in ?YARF");
  }
  if (!model.draws_samples()) {
    throw std::invalid_argument("the samples of the trees were given, so YARF cannot draw others");
  }
  std::vector<int> rows;  // those that count
  for (int i = 0; i < data.n; i++) {
    if (!is_missing(data.y[i])) {
      if (!data.is_a_regression && data.y[i] > 2) {
        throw std::invalid_argument("rules are for regressions and for two classes");
      }
      if (rule_weight(data, i) > 0) {
        rows.push_back(i);
      }
    }
  }
  const Binned binned(data, options.num_quantiles, num_threads, poll);
  std::vector<int> every(data.p);
  std::iota(every.begin(), every.end(), 0);
  const std::vector<std::int64_t> seeds = tree_seeds(options.seed ^ 0x52554C4553LL, options.num_folds + 2);  // "RULES"
  const std::unique_ptr<ForestModel> forest = model.prepare_with_features(binned.X, every, data.feature_groups, options.num_trees, seeds[0], options.depth + 1);
  forest->build(num_threads);
  forest->wait(poll);
  // more than are needed, as the folds can have more rules above a threshold than all data
  const std::vector<FrequentPath> paths = independent_paths(frequent_paths(*forest, binned.any_missing, num_threads, poll), binned, data.n, rows, options.max_rules + 1);

  // the folds, of whole clusters
  const std::vector<int>& clusters = model.settings().clusters;
  std::vector<int> fold_of_unit(clusters.empty() ? data.n : num_groups(clusters));
  std::vector<int> units(fold_of_unit.size());
  std::iota(units.begin(), units.end(), 0);
  sampling_rng(seeds[1]).shuffle(units);
  for (std::size_t k = 0; k < units.size(); k++) {
    fold_of_unit[units[k]] = static_cast<int>(k % static_cast<std::size_t>(options.num_folds));
  }
  const auto folds_of = [&](const std::vector<int>& of_rows) {
    std::vector<int> folds;
    for (int row : of_rows) {
      folds.push_back(fold_of_unit[clusters.empty() ? row : clusters[row]]);
    }
    return folds;
  };
  const std::vector<int> folds = folds_of(rows);

  double min_frequency = options.min_frequency;
  std::vector<RuleList::Tried> tried;
  int chosen = -1;
  if (is_missing(min_frequency)) {
    // one threshold for each number of rules that a threshold can give
    for (std::size_t num = 1; num <= std::min(paths.size(), static_cast<std::size_t>(options.max_rules)); num++) {
      RuleList::Tried one;
      one.min_frequency = num < paths.size() ? paths[num].frequency : 0;
      one.num_rules = static_cast<int>(num);
      if (one.min_frequency < paths[num - 1].frequency) {
        tried.push_back(one);
      }
    }
    if (tried.empty()) {  // more than max_rules rules are equally frequent, or there are none
      min_frequency = 0;
    }
  }
  if (!tried.empty()) {
    struct OfFold {
      std::vector<Sum> errors;                // for each threshold, of the rows left out
      std::vector<std::vector<Path>> lists;   // sorted
    };
    std::vector<OfFold> of_folds(options.num_folds);
    ForestModel::parallel_for(options.num_folds, num_threads, poll, [&](int fold) {
      OfFold& result = of_folds[fold];
      std::vector<int> kept, left_out;
      for (std::size_t i = 0; i < rows.size(); i++) {
        (folds[i] == fold ? left_out : kept).push_back(rows[i]);
      }
      if (left_out.empty() || kept.size() < 2) {
        return;
      }
      const Poll nothing = [] {};
      const std::unique_ptr<ForestModel> without = forest->prepare_on_rows(kept, {}, options.num_trees, seeds[static_cast<std::size_t>(fold) + 2]);
      without->build(1);
      without->wait(nothing);
      const std::vector<FrequentPath> own = independent_paths(frequent_paths(*without, binned.any_missing, 1, nothing), binned, data.n, kept, options.max_rules);
      const std::vector<int> own_folds = folds_of(kept);
      std::vector<double> x(static_cast<std::size_t>(data.p));
      for (const RuleList::Tried& one : tried) {
        const std::size_t num = num_above(own, one.min_frequency);
        const RuleList list = weighted_rules(own, num, binned, data, kept, own_folds, options.num_folds);
        Sum error;
        for (int row : left_out) {
          for (int j = 0; j < data.p; j++) {
            x[static_cast<std::size_t>(j)] = data.X(row, j);
          }
          const double difference = list.predict(x.data()) - rule_response(data, row);
          error.add(rule_weight(data, row) * difference * difference);
        }
        result.errors.push_back(error);
        std::vector<Path> names;
        for (std::size_t r = 0; r < num; r++) {
          names.push_back(own[r].path);
        }
        std::sort(names.begin(), names.end());
        result.lists.push_back(std::move(names));
      }
    });
    Sum sum, total, squares;
    for (int row : rows) {
      sum.add(rule_weight(data, row) * rule_response(data, row));
      total.add(rule_weight(data, row));
    }
    const double mean = sum.value() / total.value();
    for (int row : rows) {
      squares.add(rule_weight(data, row) * (rule_response(data, row) - mean) * (rule_response(data, row) - mean));
    }
    double closest = std::numeric_limits<double>::infinity();
    for (std::size_t c = 0; c < tried.size(); c++) {
      Sum error, shared;
      int num_pairs = 0;
      for (std::size_t a = 0; a < of_folds.size(); a++) {
        if (of_folds[a].lists.empty()) {
          continue;
        }
        error.add(of_folds[a].errors[c].value());
        for (std::size_t b = 0; b < a; b++) {
          if (of_folds[b].lists.empty()) {
            continue;
          }
          const std::vector<Path>&one = of_folds[a].lists[c], &other = of_folds[b].lists[c];
          std::vector<Path> both;
          std::set_intersection(one.begin(), one.end(), other.begin(), other.end(), std::back_inserter(both));
          shared.add(one.empty() && other.empty() ? 1 : 2 * static_cast<double>(both.size()) / static_cast<double>(one.size() + other.size()));
          num_pairs++;
        }
      }
      tried[c].unexplained = squares.value() > 0 ? error.value() / squares.value() : MISSING;
      tried[c].stability = num_pairs > 0 ? shared.value() / num_pairs : MISSING;
      const double distance = tried[c].unexplained * tried[c].unexplained + (0.9 - tried[c].stability) * (0.9 - tried[c].stability);
      if (distance < closest) {
        closest = distance;
        chosen = static_cast<int>(c);
      }
    }
    min_frequency = chosen >= 0 ? tried[chosen].min_frequency : 0;
  }
  RuleList result = weighted_rules(paths, std::min(num_above(paths, min_frequency), static_cast<std::size_t>(options.max_rules)), binned, data, rows, folds, options.num_folds);
  result.min_frequency = min_frequency;
  result.tried = std::move(tried);
  result.chosen = chosen;
  return result;
}

}  // namespace yarf
