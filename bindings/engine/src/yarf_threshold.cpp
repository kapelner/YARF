// Classes from probabilities: see yarf_threshold.h
#include "yarf_forest.h"

#include "yarf_math.h"
#include "yarf_options.h"
#include "yarf_threshold.h"

namespace yarf {

namespace {

// Does each tree have all rows equally often, as a single tree that is grown with all of them?
bool samples_have_all_rows(const ForestModel& model) {
  if (model.settings().honest) {
    return false;  // the leaves are estimated from a part of them
  }
  for (int t = 0; t < model.num_trees(); t++) {
    std::vector<int> counts(static_cast<std::size_t>(model.n()), 0);
    for (int row : model.sample_of(t)) {
      counts[static_cast<std::size_t>(row)]++;
    }
    if (std::any_of(counts.begin(), counts.end(), [&counts](int count) { return count != counts.front(); })) {
      return false;
    }
  }
  return true;
}

void check_given_shares(const std::vector<double>& given, int num_classes) {
  if (given.size() != static_cast<std::size_t>(num_classes)) {
    throw std::invalid_argument("the threshold needs a share for each of the " + std::to_string(num_classes) + " classes");
  }
  if (!std::all_of(given.begin(), given.end(), [](double share) { return share >= 0 && share <= 1; }) || !(std::abs(sum_of(given) - 1) <= 1e-8)) {
    throw std::invalid_argument("the shares of the threshold must be between 0 and 1 and add up to 1");
  }
}

}  // namespace

std::vector<double> threshold_shares(ForestModel& model, int num_classes, const std::vector<double>& given, bool corrected) {
  const TrainingData& data = model.data();
  const Settings& settings = model.settings();
  if (data.is_a_regression) {
    throw std::invalid_argument("only a classification has classes, and this is a regression");
  }
  const Hooks hooks = model.current_hooks();
  if (hooks.aggregation != nullptr || hooks.node_assign != nullptr || hooks.leaf_predict != nullptr) {
    throw std::invalid_argument("a custom function (aggregation_script, node_assign_script or leaf_predict_script) predicts the classes of this model, and a threshold would replace what it does");
  }
  if (!given.empty()) {
    check_given_shares(given, num_classes);
    return given;
  }
  const std::string instead = ". Correct the probabilities first, with YARF_calibrate(), or give the shares";
  if (!corrected) {
    if (hooks.prepare_tree != nullptr) {
      throw std::invalid_argument("the prepare_tree_script may change the samples, so the shares of the classes in them are not known" + instead);
    }
    if (!model.draws_samples() && !samples_have_all_rows(model)) {
      throw std::invalid_argument("the samples of the trees were given, so it is not known whether they have the shares of the classes in the data" + instead);
    }
    if (model.draws_samples() && !settings.stratify_by_class && !settings.stratum_sizes.empty()) {
      throw std::invalid_argument("the samples have numbers of observations from strata that are not the classes, so it is not known how likely the classes are in the data" + instead);
    }
  }
  // the total weight and the number of the known responses of each class
  std::vector<Sum> weights(static_cast<std::size_t>(num_classes));
  std::vector<int> counts(static_cast<std::size_t>(num_classes), 0);
  for (int i = 0; i < data.n; i++) {
    if (is_missing(data.y[i])) {
      continue;
    }
    if (!(data.y[i] >= 1 && data.y[i] <= num_classes)) {
      throw std::invalid_argument("the responses are not all in the classes 1, ..., " + std::to_string(num_classes));
    }
    const std::size_t k = static_cast<std::size_t>(data.y[i]) - 1;
    weights[k].add(data.weights.empty() ? 1 : data.weights[static_cast<std::size_t>(i)]);
    counts[k]++;
  }
  std::vector<double> shares;
  for (const Sum& weight : weights) {
    shares.push_back(weight.value());
  }
  if (!corrected && model.draws_samples() && settings.stratify_by_class) {
    std::vector<int> drawn = Sampler(data, settings).stratum_sizes();
    drawn.resize(shares.size(), 0);  // the last classes may have no observations
    for (std::size_t k = 0; k < shares.size(); k++) {
      shares[k] = counts[k] == 0 ? 0 : data.weights.empty() ? drawn[k] : drawn[k] * (shares[k] / counts[k]);
    }
  }
  const double total = sum_of(shares);
  if (!(total > 0)) {
    throw std::invalid_argument("no observation has a known class and a weight above 0, so the classes have no shares");
  }
  for (double& share : shares) {
    share /= total;
  }
  return shares;
}

std::vector<double> classes_above_shares(const std::vector<double>& probabilities, const std::vector<double>& shares) {
  const std::size_t K = shares.size();
  if (K == 0 || probabilities.size() % K != 0) {
    throw std::invalid_argument("there must be a share for each class");
  }
  const std::size_t num_rows = probabilities.size() / K;
  const double ALMOST = 1 - 0x1p-40;  // ratios that differ by less are equal but for rounding
  std::vector<double> classes(num_rows, MISSING), ratios(K);
  for (std::size_t i = 0; i < num_rows; i++) {
    double largest = -1;
    bool known = true;
    for (std::size_t k = 0; k < K; k++) {
      const double p = probabilities[k * num_rows + i];
      known = known && !is_missing(p);
      ratios[k] = shares[k] > 0 ? p / shares[k] : -1;
      largest = std::max(largest, ratios[k]);
    }
    if (!known) {
      continue;
    }
    std::size_t best = K;
    for (std::size_t k = 0; k < K; k++) {
      if (shares[k] > 0 && ratios[k] >= largest * ALMOST && (best == K || shares[k] < shares[best])) {
        best = k;
      }
    }
    classes[i] = static_cast<double>(best) + 1;
  }
  return classes;
}

}  // namespace yarf
