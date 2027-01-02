// Ordered classes: see yarf_ordinal.h
#include "yarf_forest.h"

#include "yarf_math.h"
#include "yarf_options.h"
#include "yarf_ordinal.h"

namespace yarf {

namespace {

const double INFINITE = std::numeric_limits<double>::infinity();
const int ROWS_AT_ONCE = 4096;

double weight_at(const std::vector<double>& weights, std::size_t i) { return weights.empty() ? 1 : weights[i]; }

void check_sizes(const std::vector<double>& y, const std::vector<double>& predicted, const std::vector<double>& weights, const std::vector<char>& use) {
  if (predicted.size() != y.size() || (!weights.empty() && weights.size() != y.size()) || (!use.empty() && use.size() != y.size())) {
    throw std::invalid_argument("there must be a prediction and a weight for each class");
  }
}

// the rows that count
std::vector<std::size_t> rows_that_count(const std::vector<double>& y, const std::vector<double>& predicted, const std::vector<double>& weights, const std::vector<char>& use) {
  check_sizes(y, predicted, weights, use);
  std::vector<std::size_t> rows;
  for (std::size_t i = 0; i < y.size(); i++) {
    if (!is_missing(y[i]) && !is_missing(predicted[i]) && weight_at(weights, i) > 0 && (use.empty() || use[i])) {
      rows.push_back(i);
    }
  }
  return rows;
}

std::size_t place_of(double of_class, std::size_t K) {
  if (!(of_class >= 1 && of_class <= static_cast<double>(K))) {
    throw std::invalid_argument("the classes must be 1, ..., " + std::to_string(K));
  }
  return static_cast<std::size_t>(of_class) - 1;
}

// All measures of classes are means over the observations of a loss for the actual and the predicted class, for kappa divided by a mean loss `chance` that depends on the predicted class only
struct Losses {
  std::size_t K;
  std::vector<double> loss;    // actual + K * predicted
  std::vector<double> chance;  // of each predicted class; empty: no kappa
  std::vector<char> there;     // does any row have the class?
  double of(std::size_t actual, std::size_t predicted) const { return loss[actual + K * predicted]; }
};

Losses losses_of(OrdinalMeasure measure, const std::vector<double>& y, const std::vector<double>& weights, std::size_t K, const std::vector<std::size_t>& rows) {
  std::vector<Sum> sums(K);
  Sum all;
  for (std::size_t i : rows) {
    sums[place_of(y[i], K)].add(weight_at(weights, i));
    all.add(weight_at(weights, i));
  }
  Losses losses{K, std::vector<double>(K * K, 0), {}, std::vector<char>(K, 0)};
  int num_there = 0;
  for (std::size_t k = 0; k < K; k++) {
    losses.there[k] = sums[k].value() > 0;
    num_there += losses.there[k];
  }
  const bool squared = measure == OrdinalMeasure::KAPPA_QUADRATIC, kappa = squared || measure == OrdinalMeasure::KAPPA_LINEAR;
  for (std::size_t predicted = 0; predicted < K; predicted++) {
    for (std::size_t actual = 0; actual < K; actual++) {
      double& loss = losses.loss[actual + K * predicted];
      const double distance = std::abs(static_cast<double>(actual) - static_cast<double>(predicted));
      if (measure == OrdinalMeasure::ACCURACY) {
        loss = actual == predicted ? 0 : 1;
      } else if (measure == OrdinalMeasure::YOUDEN) {
        // the mean of 1 - sensitivity + 1 - specificity: a wrong class costs the sensitivity of the actual one and the specificity of the predicted one
        if (actual != predicted && losses.there[actual]) {
          const double total = all.value(), others = total - sums[predicted].value();
          loss = (total / sums[actual].value() + (losses.there[predicted] && others > 0 ? total / others : 0)) / num_there;
        }
      } else {
        loss = squared ? distance * distance : distance;
      }
    }
  }
  if (kappa) {
    for (std::size_t predicted = 0; predicted < K; predicted++) {
      Sum mean;
      for (std::size_t actual = 0; actual < K; actual++) {
        mean.add(sums[actual].value() * losses.of(actual, predicted));
      }
      losses.chance.push_back(mean.value() / all.value());
    }
  }
  return losses;
}

// the rows with equal predictions, in ascending order, which no cut can divide: the weight of each class in each group
struct Groups {
  std::vector<double> predictions;
  std::vector<double> weights;  // class + K * group
};

Groups groups_of(const std::vector<double>& y, const std::vector<double>& predictions, const std::vector<double>& weights, std::size_t K, std::vector<std::size_t> rows) {
  std::sort(rows.begin(), rows.end(), [&](std::size_t a, std::size_t b) { return predictions[a] < predictions[b] || (predictions[a] == predictions[b] && a < b); });
  Groups groups;
  for (std::size_t i : rows) {
    if (groups.predictions.empty() || groups.predictions.back() != predictions[i]) {
      groups.predictions.push_back(predictions[i]);
      groups.weights.resize(groups.weights.size() + K, 0);
    }
    groups.weights[groups.weights.size() - K + place_of(y[i], K)] += weight_at(weights, i);
  }
  return groups;
}

// The ascending classes of the groups with the lowest sum of loss - ratio * chance. Ties: the lowest classes at the end, and no change of class where none is needed
std::vector<int> best_classes(const Groups& groups, const Losses& losses, double ratio) {
  const std::size_t K = losses.K, G = groups.predictions.size();
  std::vector<double> costs(K * K);
  for (std::size_t predicted = 0; predicted < K; predicted++) {
    for (std::size_t actual = 0; actual < K; actual++) {
      costs[actual + K * predicted] = losses.of(actual, predicted) - (losses.chance.empty() ? 0 : ratio * losses.chance[predicted]);
    }
  }
  std::vector<double> lowest(K, 0);           // of the groups so far, if the last one has class k
  std::vector<std::int32_t> before(G * K, 0);  // the class of the group before then
  for (std::size_t k = 0; k < K; k++) {
    lowest[k] = losses.there[k] ? 0 : INFINITE;
  }
  for (std::size_t g = 0; g < G; g++) {
    std::int32_t best = 0;  // the cheapest class up to k
    double cheapest = INFINITE;
    std::vector<double> next(K, INFINITE);
    for (std::size_t k = 0; k < K; k++) {
      if (!losses.there[k]) {
        continue;
      }
      if (lowest[k] <= cheapest) {
        cheapest = lowest[k];
        best = static_cast<std::int32_t>(k);
      }
      double cost = 0;
      for (std::size_t actual = 0; actual < K; actual++) {
        cost += groups.weights[actual + K * g] * costs[actual + K * k];
      }
      before[g * K + k] = best;
      next[k] = cheapest + cost;
    }
    lowest = next;
  }
  std::vector<int> classes(G);
  std::int32_t k = static_cast<std::int32_t>(std::min_element(lowest.begin(), lowest.end()) - lowest.begin());
  for (std::size_t g = G; g-- > 0;) {
    classes[g] = k;
    k = before[g * K + static_cast<std::size_t>(k)];
  }
  return classes;
}

double ratio_of(const Groups& groups, const Losses& losses, const std::vector<int>& classes) {
  Sum loss, chance;
  for (std::size_t g = 0; g < classes.size(); g++) {
    for (std::size_t actual = 0; actual < losses.K; actual++) {
      const double weight = groups.weights[actual + losses.K * g];
      loss.add(weight * losses.of(actual, static_cast<std::size_t>(classes[g])));
      chance.add(weight * losses.chance[static_cast<std::size_t>(classes[g])]);
    }
  }
  return loss.value() / chance.value();
}

// f(begin, size, rows) for blocks of rows, so that what is known of each row and tree need not be in memory for all of them. rows: column-major
void in_blocks(const ForestModel& model, const double* X, int num_rows, const std::function<void(int, int, const double*)>& f) {
  const std::size_t p = static_cast<std::size_t>(model.p());
  std::vector<double> rows;
  for (int begin = 0; begin < num_rows; begin += ROWS_AT_ONCE) {
    const int size = std::min(ROWS_AT_ONCE, num_rows - begin);
    rows.resize(static_cast<std::size_t>(size) * p);
    for (std::size_t j = 0; j < p; j++) {
      std::copy(X + j * num_rows + begin, X + j * num_rows + begin + size, rows.begin() + static_cast<std::ptrdiff_t>(j * size));
    }
    f(begin, size, rows.data());
  }
}

std::vector<double> only_predictions(ForestModel& model, int num_threads, const Poll& poll) {
  int num_outputs = 1;
  std::vector<double> result = model.predict_out_of_bag(num_threads, poll, &num_outputs);
  if (num_outputs > 1) {
    throw std::invalid_argument("the forest must predict one number for each observation, to be cut into classes, but it predicts " + std::to_string(num_outputs));
  }
  return result;
}

std::vector<char> rows_outside(const std::vector<int>& fold, int f) {
  std::vector<char> use(fold.size());
  std::transform(fold.begin(), fold.end(), use.begin(), [f](int of_row) { return of_row != f ? 1 : 0; });
  return use;
}

OrdinalMeasure measure_of_classes(OrdinalMeasure measure) { return measure == OrdinalMeasure::RPS ? OrdinalMeasure::MAE : measure; }

}  // namespace

std::vector<char> classes_that_are_there(const std::vector<double>& y, const std::vector<double>& weights, int num_classes) {
  std::vector<char> there(static_cast<std::size_t>(num_classes), 0);
  for (std::size_t i : rows_that_count(y, y, weights, {})) {
    there[place_of(y[i], there.size())] = 1;
  }
  return there;
}

namespace {

// of_pair: the cut between the j-th of the classes that there are and the next one
std::vector<double> cuts_between(const std::vector<char>& there, const std::vector<double>& of_pair) {
  std::vector<double> cuts;
  std::size_t num_so_far = 0;
  for (std::size_t k = 0; k + 1 < there.size(); k++) {
    num_so_far += there[k] ? 1 : 0;
    cuts.push_back(num_so_far == 0 ? -INFINITE : num_so_far > of_pair.size() ? INFINITE : of_pair[num_so_far - 1]);
  }
  return cuts;
}

}  // namespace

OrdinalScores given_scores(const std::vector<double>& scores, const std::vector<char>& there) {
  if (scores.size() != there.size()) {
    throw std::invalid_argument("there must be a score for each class");
  }
  std::vector<double> middles;
  double last = MISSING;
  for (std::size_t k = 0; k < scores.size(); k++) {
    if (!std::isfinite(scores[k]) || (k > 0 && !(scores[k] > scores[k - 1]))) {
      throw std::invalid_argument("the scores must be finite, and each larger than the one before");
    }
    if (there[k]) {
      if (!is_missing(last)) {
        middles.push_back(last + (scores[k] - last) / 2);
      }
      last = scores[k];
    }
  }
  OrdinalScores result{scores, cuts_between(there, middles)};
  for (std::size_t k = 0; k < scores.size(); k++) {
    result.scores[k] = there[k] ? scores[k] : MISSING;
  }
  return result;
}

std::vector<double> scores_of_classes(const std::vector<double>& y, const std::vector<double>& scores) {
  std::vector<double> result;
  for (double of_class : y) {
    const double score = is_missing(of_class) ? MISSING : scores[place_of(of_class, scores.size())];
    result.push_back(is_missing(score) && !is_missing(of_class) ? 0 : score);
  }
  return result;
}

double class_of(double prediction, const std::vector<double>& cuts) {
  return is_missing(prediction) ? MISSING : 1 + static_cast<double>(std::lower_bound(cuts.begin(), cuts.end(), prediction) - cuts.begin());
}

std::vector<double> classes_of(const std::vector<double>& predictions, const std::vector<double>& cuts) {
  std::vector<double> classes;
  for (double prediction : predictions) {
    classes.push_back(class_of(prediction, cuts));
  }
  return classes;
}

double mean_over(const std::vector<double>& values, const std::vector<double>& weights) {
  Sum sum, total;
  for (std::size_t i : rows_that_count(values, values, weights, {})) {
    sum.add(weight_at(weights, i) * values[i]);
    total.add(weight_at(weights, i));
  }
  return total.value() > 0 ? sum.value() / total.value() : MISSING;
}

double measure_classes(OrdinalMeasure measure, const std::vector<double>& y, const std::vector<double>& predicted, const std::vector<double>& weights, int num_classes, const std::vector<char>& use) {
  const std::size_t K = static_cast<std::size_t>(num_classes);
  const std::vector<std::size_t> rows = rows_that_count(y, predicted, weights, use);
  if (rows.empty()) {
    return MISSING;
  }
  measure = measure_of_classes(measure);
  const Losses losses = losses_of(measure, y, weights, K, rows);
  Sum loss, chance, total;
  for (std::size_t i : rows) {
    const double weight = weight_at(weights, i);
    const std::size_t k = place_of(predicted[i], K);
    loss.add(weight * losses.of(place_of(y[i], K), k));
    chance.add(weight * (losses.chance.empty() ? 1 : losses.chance[k]));
    total.add(weight);
  }
  if (!losses.chance.empty()) {
    return chance.value() > 0 ? 1 - loss.value() / chance.value() : MISSING;
  }
  const double mean = loss.value() / total.value();
  return measure == OrdinalMeasure::MAE ? mean : 1 - mean;
}

std::vector<double> best_cuts(OrdinalMeasure measure, const std::vector<double>& y, const std::vector<double>& predictions, const std::vector<double>& weights, int num_classes, const std::vector<char>& use) {
  const std::size_t K = static_cast<std::size_t>(num_classes);
  const std::vector<std::size_t> rows = rows_that_count(y, predictions, weights, use);
  if (rows.empty()) {
    throw std::invalid_argument("there is no out-of-bag prediction to choose the cuts by: more trees or smaller samples are needed");
  }
  const Losses losses = losses_of(measure_of_classes(measure), y, weights, K, rows);
  const Groups groups = groups_of(y, predictions, weights, K, rows);
  std::vector<int> classes;
  if (losses.chance.empty() || std::count(losses.there.begin(), losses.there.end(), 1) < 2) {
    classes = best_classes(groups, losses, 0);
  } else {
    // The lowest ratio of two sums: the classes with the lowest loss - ratio * chance, with the ratio of the last classes, until it does not get lower (Dinkelbach 1967, On nonlinear fractional programming,
    // https://doi.org/10.1287/mnsc.13.7.492). It begins with one class for all, whose ratio is 1
    double ratio = 1;
    classes.assign(groups.predictions.size(), static_cast<int>(std::find(losses.there.begin(), losses.there.end(), 1) - losses.there.begin()));
    for (int i = 0; i < 100; i++) {
      const std::vector<int> better = best_classes(groups, losses, ratio);
      const double of_better = ratio_of(groups, losses, better);
      if (!(of_better < ratio)) {
        break;
      }
      ratio = of_better;
      classes = better;
    }
  }
  std::vector<double> cuts;
  std::size_t g = 0;
  for (std::size_t k = 0; k + 1 < K; k++) {
    while (g < classes.size() && classes[g] <= static_cast<int>(k)) {
      g++;
    }
    if (g == 0 || g == classes.size()) {
      cuts.push_back(g == 0 ? -INFINITE : INFINITE);
      continue;
    }
    const double below = groups.predictions[g - 1], above = groups.predictions[g], middle = between(below, above);
    cuts.push_back(middle < above ? middle : below);
  }
  return cuts;
}

std::vector<double> probabilities_of_classes(ForestModel& model, const std::vector<double>& y, int num_classes, const double* X, int num_rows, int num_threads, const Poll& poll) {
  const std::size_t K = static_cast<std::size_t>(num_classes), T = static_cast<std::size_t>(model.num_trees());
  if (y.size() != static_cast<std::size_t>(model.n())) {
    throw std::invalid_argument("there must be a class for each observation of the forest");
  }
  const bool out_of_bag = X == nullptr;
  if (out_of_bag) {
    X = model.data().X.data();
    num_rows = model.n();
  }
  std::vector<std::vector<double>> shares(T);  // for each tree and node, by its number, those of the classes
  ForestModel::parallel_for(model.num_trees(), num_threads, poll, [&](int t) {
    if (!model.completed(t)) {
      return;
    }
    std::vector<double>& of_tree = shares[static_cast<std::size_t>(t)];
    model.with_nodes(t, [&](Node& root) {
      std::vector<const Node*> todo(1, &root);
      while (!todo.empty()) {
        const Node& node = *todo.back();
        todo.pop_back();
        if (!node.is_leaf) {
          todo.push_back(node.right);
          todo.push_back(node.left);
          continue;
        }
        const std::size_t first = static_cast<std::size_t>(node.id) * K;
        of_tree.resize(std::max(of_tree.size(), first + K), MISSING);
        std::vector<double> sums(K, 0);
        double total = 0;
        for (const bool weighted : {true, false}) {  // if all have weight 0, they count the same, as in ForestModel::class_shares()
          for (int row : node.own_indices) {
            if (!is_missing(y[static_cast<std::size_t>(row)])) {
              const double weight = weighted ? model.observation_weight(*root.tree, row) : 1;
              sums[place_of(y[static_cast<std::size_t>(row)], K)] += weight;
              total += weight;
            }
          }
          if (total > 0) {
            break;
          }
        }
        for (std::size_t k = 0; k < K && total > 0; k++) {
          of_tree[first + k] = sums[k] / total;
        }
      }
    });
  });
  std::vector<double> result(static_cast<std::size_t>(num_rows) * K, MISSING);
  in_blocks(model, X, num_rows, [&](int begin, int size, const double* rows) {
    std::vector<int> ids(static_cast<std::size_t>(size) * T);
    model.predict_node_ids(rows, size, false, ids.data(), num_threads, poll);
    ForestModel::parallel_for(size, num_threads, poll, [&](int i) {
      std::vector<double> sums(K, 0);
      int count = 0;
      for (std::size_t t = 0; t < T; t++) {
        const int id = ids[t * static_cast<std::size_t>(size) + static_cast<std::size_t>(i)];
        if (id < 0 || shares[t].empty() || (out_of_bag && !model.out_of_bag(static_cast<int>(t))[static_cast<std::size_t>(begin + i)])) {
          continue;
        }
        const double* of_leaf = shares[t].data() + static_cast<std::size_t>(id) * K;
        if (is_missing(of_leaf[0])) {
          continue;
        }
        for (std::size_t k = 0; k < K; k++) {
          sums[k] += of_leaf[k];
        }
        count++;
      }
      for (std::size_t k = 0; k < K && count > 0; k++) {
        result[k * static_cast<std::size_t>(num_rows) + static_cast<std::size_t>(begin + i)] = sums[k] / count;
      }
    });
  });
  return result;
}

std::vector<double> median_classes(const std::vector<double>& probabilities, int num_classes) {
  const std::size_t K = static_cast<std::size_t>(num_classes), n = probabilities.size() / K;
  std::vector<double> classes(n, MISSING);
  for (std::size_t i = 0; i < n; i++) {
    double cumulated = 0;
    for (std::size_t k = 0; k < K && is_missing(classes[i]); k++) {
      cumulated += probabilities[k * n + i];
      if (cumulated >= 0.5 - 1e-12) {  // sums of numbers like 1 / 3 are rounded
        classes[i] = static_cast<double>(k) + 1;
      }
    }
  }
  return classes;
}

std::vector<double> ranked_probability_scores(const std::vector<double>& y, const std::vector<double>& probabilities, int num_classes) {
  const std::size_t K = static_cast<std::size_t>(num_classes), n = y.size();
  if (probabilities.size() != n * K) {
    throw std::invalid_argument("there must be a probability for each row and class");
  }
  std::vector<double> scores(n, MISSING);
  for (std::size_t i = 0; i < n; i++) {
    if (is_missing(y[i])) {
      continue;
    }
    double cumulated = 0, score = 0;
    for (std::size_t k = 0; k + 1 < K; k++) {  // both are 1 for the last class
      cumulated += probabilities[k * n + i];
      const double difference = cumulated - (y[i] <= static_cast<double>(k) + 1 ? 1 : 0);
      score += difference * difference;
    }
    scores[i] = score;
  }
  return scores;
}

std::vector<int> folds_of(int n, std::int64_t seed, const std::vector<int>& clusters, int num_folds) {
  const std::vector<int> order = validation_order(n, seed, clusters);
  std::vector<int> fold(static_cast<std::size_t>(n), 0);
  int unit = -1, last = -1;
  for (int row : order) {
    const int cluster = clusters.empty() ? row : clusters[static_cast<std::size_t>(row)];
    unit += cluster != last ? 1 : 0;
    last = cluster;
    fold[static_cast<std::size_t>(row)] = unit % num_folds;
  }
  if (num_folds < 2 || unit + 1 < num_folds) {
    throw std::invalid_argument("there are only " + std::to_string(unit + 1) + (clusters.empty() ? " observations" : " clusters") + " for " + std::to_string(num_folds) + " folds");
  }
  return fold;
}

OrdinalPredictions ordinal_out_of_bag(ForestModel& model, const std::vector<double>& y, const OrdinalScores& scores, const OrdinalOptions& options, const std::vector<int>& fold, int num_threads, const Poll& poll) {
  const std::vector<double>& weights = model.data().weights;
  OrdinalPredictions result;
  result.cuts = scores.cuts;
  result.predictions = only_predictions(model, num_threads, poll);
  result.probabilities = probabilities_of_classes(model, y, options.num_classes, nullptr, 0, num_threads, poll);
  if (options.rule == ClassRule::MEDIAN) {
    result.classes = median_classes(result.probabilities, options.num_classes);
  } else {
    if (options.rule == ClassRule::CUTS) {
      result.cuts = best_cuts(options.measure, y, result.predictions, weights, options.num_classes);
    }
    result.classes = classes_of(result.predictions, result.cuts);
  }
  if (fold.empty() || options.rule != ClassRule::CUTS) {
    result.honest_classes = fold.empty() ? std::vector<double>() : result.classes;
    return result;
  }
  result.honest_classes.assign(y.size(), MISSING);
  for (int f = 0; f <= *std::max_element(fold.begin(), fold.end()); f++) {
    const std::vector<double> classes = classes_of(result.predictions, best_cuts(options.measure, y, result.predictions, weights, options.num_classes, rows_outside(fold, f)));
    for (std::size_t i = 0; i < y.size(); i++) {
      if (fold[i] == f) {
        result.honest_classes[i] = classes[i];
      }
    }
  }
  return result;
}

}  // namespace yarf
