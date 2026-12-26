// Permutation tests, ROC curves and interactions: see yarf_studies.h
#include "yarf_forest.h"

#include "yarf_math.h"
#include "yarf_oob.h"
#include "yarf_options.h"
#include "yarf_studies.h"

#include <map>
#include <numeric>

namespace yarf {

PermutationTest permutation_test(ForestModel& model, int num_classes, bool custom_cost, const std::vector<int>& features,
                                 int num_permutations, std::int64_t seed, int num_threads,
                                 const std::function<void(int)>& on_step, const Poll& poll) {
  const TrainingData& data = model.data();
  for (int j : features) {
    if (j < 0 || j >= data.p) {
      throw std::out_of_range("permutation_test: there is no feature " + std::to_string(j + 1));
    }
  }
  const OobSummary summary = oob_summary(model, num_classes, nullptr, custom_cost, num_threads, poll);
  const bool larger_is_better = larger_error_is_better(summary);
  PermutationTest result;
  result.observed = oob_error(summary);
  int num_as_good = 0;
  bool any_missing = is_missing(result.observed);
  // The refits have the samples and the seeds of the model, so that the error is the same function of the data in all of them. Only
  // then is the test exact: with other seeds, a model with lucky ones would look better than the permuted fits.
  const std::vector<std::int64_t> seeds = tree_seeds(seed ^ 0x5045524D55544553LL, num_permutations);  // "PERMUTES": not those of the trees
  for (int b = 0; b < num_permutations; b++) {
    std::vector<int> permutation(data.n);
    std::iota(permutation.begin(), permutation.end(), 0);
    sampling_rng(seeds[b]).shuffle(permutation);
    Refit change;
    if (features.empty()) {
      for (int row : permutation) {
        change.y.push_back(data.y[row]);
      }
    } else {
      change.X.assign(data.X.data(), data.X.data() + data.X.size());
      for (int j : features) {
        for (int i = 0; i < data.n; i++) {
          change.X[static_cast<std::size_t>(j) * data.n + i] = data.X(permutation[i], j);
        }
      }
    }
    const std::unique_ptr<ForestModel> refit = model.refit(change, num_threads, poll);
    const double error = oob_error(oob_summary(*refit, num_classes, nullptr, custom_cost, num_threads, poll));
    result.permuted.push_back(error);
    // Equal errors count: permuting what does not matter gives the same forest, which is no evidence for the model
    num_as_good += (larger_is_better ? error >= result.observed : error <= result.observed) ? 1 : 0;
    any_missing = any_missing || is_missing(error);
    on_step(b);
  }
  if (!any_missing) {
    result.p_value = (1.0 + num_as_good) / (1.0 + num_permutations);
  }
  return result;
}

double metric(const std::vector<int>& confusion, Metric m) {
  if (confusion.size() != 4) {
    throw std::invalid_argument("metric: the confusion matrix must be 2 x 2");
  }
  const double tp = confusion[0], fp = confusion[1], fn = confusion[2], tn = confusion[3];
  switch (m) {
    case Metric::TPR: return tp / (tp + fn);
    case Metric::FNR: return fn / (tp + fn);
    case Metric::FPR: return fp / (fp + tn);
    case Metric::TNR: return tn / (fp + tn);
    case Metric::PPV: return tp / (tp + fp);
    case Metric::FDR: return fp / (tp + fp);
    case Metric::FOMR: return fn / (fn + tn);
    case Metric::NPV: return tn / (fn + tn);
  }
  throw std::invalid_argument("metric: there is no such metric");
}

namespace {

// The search of roc_search(). It keeps every fit under its proportion, so none is done twice.
class RocSearch {
 public:
  RocSearch(const ForestModel& model, const RocOptions& options, int num_threads,
            const std::function<void(const std::vector<RocPoint>&)>& on_step, const Poll& poll)
      : model_(model), options_(options), num_threads_(num_threads), on_step_(on_step), poll_(poll) {
    if (!(options.use_proportion > 0 && options.use_proportion <= 1)) {
      throw std::invalid_argument("roc_search: the proportion of the data to use must be in (0, 1]");
    }
    const TrainingData& data = model.data();
    for (int i = 0; i < data.n; i++) {
      if (is_missing(data.y[i])) {
        continue;  // in no sample
      }
      if (data.y[i] != 1 && data.y[i] != 2) {
        throw std::invalid_argument("roc_search: the response must have the classes 1 and 2");
      }
      (data.y[i] == 1 ? positives_ : negatives_).push_back(i);
    }
    if (data.is_a_regression || positives_.empty() || negatives_.empty()) {
      throw std::invalid_argument("roc_search: the response must have two classes with observations");
    }
  }

  // Halves the distance between the proportions a and b as long as this metric of their fits differs too much
  void refine(double a, double b, double RocPoint::*metric) {
    if (std::abs(a - b) < options_.tolerance) {
      return;
    }
    const double middle = (a + b) / 2;
    // With a tolerance below the usual one: samples with equally many positives differ only by chance, and between neighboring numbers is nothing
    if ((std::abs(a - b) < RocOptions().tolerance && num_positive(a) == num_positive(b)) || middle == a || middle == b) {
      return;
    }
    const double at_a = fit(a).*metric, at_b = fit(b).*metric;
    on_step_(points());
    if (std::abs(at_a - at_b) > options_.desired_interval) {  // false if one is NaN
      refine(a, middle, metric);
      refine(middle, b, metric);
    }
  }

  std::vector<RocPoint> points() const {
    std::vector<RocPoint> result;
    for (const auto& point : by_proportion_) {
      result.push_back(point.second);
    }
    std::stable_sort(result.begin(), result.end(), [](const RocPoint& a, const RocPoint& b) {
      return a.x < b.x || (is_missing(b.x) && !is_missing(a.x));
    });
    return result;
  }

 private:
  const ForestModel& model_;
  const RocOptions& options_;
  const int num_threads_;
  const std::function<void(const std::vector<RocPoint>&)>& on_step_;
  const Poll& poll_;
  std::vector<int> positives_, negatives_;
  std::map<double, RocPoint> by_proportion_;

  int sample_size() const { return std::max(1, static_cast<int>(std::nearbyint(options_.use_proportion * model_.n()))); }
  // in the sample of a tree
  int num_positive(double p_pos) const { return static_cast<int>(std::nearbyint(p_pos * sample_size())); }

  // the forest for this proportion of the positive class; fitted if it is not known yet
  const RocPoint& fit(double p_pos) {
    const auto known = by_proportion_.find(p_pos);
    if (known != by_proportion_.end()) {
      return known->second;
    }
    Refit change;
    // other seeds for each fit
    const std::int64_t seed = tree_seeds(options_.seed, static_cast<int>(by_proportion_.size()) + 1).back();
    change.tree_seeds = tree_seeds(seed, model_.num_trees());
    change.bootstrap_indices =
        stratified_bootstrap(positives_, negatives_, num_positive(p_pos), sample_size() - num_positive(p_pos), change.tree_seeds);
    const std::unique_ptr<ForestModel> refit = model_.refit(change, num_threads_, poll_);
    const OobSummary summary = oob_summary(*refit, 2, nullptr, false, num_threads_, poll_);
    oob_error(summary);  // throws if there is not one prediction for each observation
    const std::vector<int>& confusion = summary.confusion;
    RocPoint point;
    point.x = metric(confusion, options_.x);
    point.y = metric(confusion, options_.y);
    point.p_pos = p_pos;
    return by_proportion_.emplace(p_pos, point).first->second;
  }
};

}  // namespace

std::vector<RocPoint> roc_search(const ForestModel& model, const RocOptions& options, int num_threads,
                                 const std::function<void(const std::vector<RocPoint>&)>& on_step, const Poll& poll) {
  RocSearch search(model, options, num_threads, on_step, poll);
  const double lowest = options.min_proportion, highest = 1 - options.min_proportion;
  search.refine(lowest, 0.5, &RocPoint::x);
  search.refine(0.5, highest, &RocPoint::x);
  if (options.fine_y) {
    // begin somewhat beside 0.5, so that the proportions are not those of the first pass
    const double start = 0.45 + 0.1 * sampling_rng(options.seed).rand();
    search.refine(lowest, start, &RocPoint::y);
    search.refine(start, highest, &RocPoint::y);
  }
  return search.points();
}

double simpson_auc(const std::vector<double>& x, const std::vector<double>& y) {
  if (x.size() != y.size()) {
    throw std::invalid_argument("the area under a curve needs as many values of y as of x");
  }
  std::map<double, std::vector<double>> y_at;
  for (std::size_t i = 0; i < x.size(); i++) {
    if (!is_missing(x[i]) && !is_missing(y[i])) {
      y_at[x[i]].push_back(y[i]);
    }
  }
  if (y_at.size() < 2) {
    throw std::invalid_argument("the area under a curve needs at least two different values of x");
  }
  std::vector<double> xs, ys;
  for (const auto& point : y_at) {
    xs.push_back(point.first);
    ys.push_back(mean_of(point.second));
  }
  const std::size_t num_intervals = 2 * std::max<std::size_t>(256, x.size());
  const double width = (xs.back() - xs.front()) / static_cast<double>(num_intervals);
  double sum = 0;
  std::size_t k = 0;
  for (std::size_t i = 0; i <= num_intervals; i++) {
    const double at = i == num_intervals ? xs.back() : xs.front() + static_cast<double>(i) * width;
    while (k + 2 < xs.size() && at > xs[k + 1]) {
      k++;
    }
    const double value = ys[k] + (ys[k + 1] - ys[k]) * ((at - xs[k]) / (xs[k + 1] - xs[k]));
    sum += (i == 0 || i == num_intervals ? 1 : (i % 2 == 1 ? 4 : 2)) * value;
  }
  return sum * width / 3;
}

std::vector<Interaction> rank_interactions(const std::vector<int>& counts, int p, bool without_self) {
  if (counts.size() != static_cast<std::size_t>(p) * p) {
    throw std::invalid_argument("rank_interactions: the counts must be a p x p matrix");
  }
  std::vector<Interaction> result;
  for (int i = 0; i < p; i++) {
    for (int j = without_self ? i + 1 : i; j < p; j++) {
      result.push_back(Interaction{i, j, counts[static_cast<std::size_t>(j) * p + i]});
    }
  }
  std::stable_sort(result.begin(), result.end(), [](const Interaction& a, const Interaction& b) { return a.count > b.count; });
  return result;
}

}  // namespace yarf
