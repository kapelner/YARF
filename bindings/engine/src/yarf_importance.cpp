// The importance of features: see yarf_importance.h
#include "yarf_forest.h"

#include "yarf_importance.h"
#include "yarf_math.h"
#include "yarf_oob.h"
#include "yarf_options.h"

#include <numeric>
#include <tuple>

namespace yarf {

const std::vector<std::string>& importance_types() {
  static const std::vector<std::string> names = {"permutation", "impurity", "impurity_oob"};
  return names;
}

ImportanceType importance_type_called(const std::string& name) {
  const std::vector<std::string>& names = importance_types();
  const auto found = std::find(names.begin(), names.end(), name);
  if (found == names.end()) {
    std::string all;
    for (const std::string& known : names) {
      all += (all.empty() ? "\"" : ", \"") + known + "\"";
    }
    throw std::invalid_argument("there is no importance of the type \"" + name + "\", only " + all);
  }
  return static_cast<ImportanceType>(found - names.begin());
}

bool permutes(ImportanceType type) { return type == ImportanceType::PERMUTATION; }

// The loss of an observation of the training data for the predictions of these trees
double ForestModel::loss_of(const TreesOfRow& of_row, int num_outputs, const double* x, int row, const Hooks& hooks, std::vector<double>& y_hat) {
  const double y = forest_.data.y[row];
  const bool one_number = hooks.aggregation == nullptr && num_outputs == 1, vote = one_number && !forest_.data.is_a_regression;
  if (vote) {
    y_hat = modes_of(of_row.y_hats);  // each is the prediction with the same probability
  } else if (one_number) {
    y_hat.assign(1, commons_mean(of_row.y_hats.data(), static_cast<int>(of_row.y_hats.size())));
  } else {
    aggregate(of_row, num_outputs, x, row, hooks, y_hat);
  }
  if (hooks.oob_cost != nullptr) {
    const int size = vote ? 1 : static_cast<int>(y_hat.size());
    double sum = 0;
    for (std::size_t k = 0; k < (vote ? y_hat.size() : 1); k++) {
      double cost = 0;
      call_hook("oob_cost_calculation_script", hooks.oob_cost, y_hat.data() + k, size, y, row, forest_.data, cost);
      sum += cost;
    }
    return vote ? sum / static_cast<double>(y_hat.size()) : sum;
  }
  if (vote) {
    const bool among = std::find(y_hat.begin(), y_hat.end(), y) != y_hat.end();
    return among ? static_cast<double>(y_hat.size() - 1) / static_cast<double>(y_hat.size()) : 1;
  }
  if (y_hat.size() > 1) {
    throw std::invalid_argument("the error of predictions with several numbers is unknown. An oob_cost_calculation_script can define it.");
  }
  return forest_.data.is_a_regression ? (y_hat[0] - y) * (y_hat[0] - y) : (y_hat[0] == y ? 0 : 1);
}

// The position of the leaf of x in tree t. visit(j) is called for each feature on the way, perhaps more than once
template <class Visit>
std::uint32_t ForestModel::walk(int t, const double* x, const Hooks& hooks, Visit visit) const {
  const std::vector<FlatNode>& nodes = flat_[t].nodes;
  if (nodes.empty()) {  // custom splits
    const Node* node = forest_.trees[t]->root;
    while (!node->is_leaf) {
      for (int j : features_of(*node)) {
        visit(j);
      }
      node = next_node(*node, x, p(), hooks);
    }
    return static_cast<std::uint32_t>(node->id);
  }
  std::uint32_t at = 0;
  while (nodes[at].left != at) {
    const FlatNode& node = nodes[at];
    const std::uint32_t j = node.attribute_and_missing >> 1;
    visit(static_cast<int>(j));
    const bool right = flat_[t].goes_right(at, x[j]);
    at = node.left + (right ? 1 : 0);
  }
  return at;
}

// The usual forests take a short cut: another value of a feature changes nothing in a tree that does not split on it on the way of the observation. So the time does not grow with the number
// of features. Custom aggregations and predictions of leaves may look at all features.
ForestModel::ValuesOfGroups ForestModel::permuted_losses(const std::vector<std::vector<int>>& groups, const std::vector<std::vector<int>>& permutations,
                                                         int num_threads, const Poll& poll) {
  std::vector<int> trees;  // fixed now: an asynchronous build may go on
  for (int t = 0; t < forest_.num_trees; t++) {
    if (completed(t)) {
      trees.push_back(t);
    }
  }
  const Hooks hooks = this->hooks();
  const int num_values = trees.empty() ? 1 : num_outputs();
  const bool short_cut = hooks.aggregation == nullptr && hooks.leaf_predict == nullptr && num_values == 1;
  const std::size_t G = groups.size(), R = permutations.size(), width = static_cast<std::size_t>(p());
  std::vector<std::vector<int>> groups_of(p());  // of each feature
  for (std::size_t g = 0; g < G; g++) {
    for (int j : groups[g]) {
      groups_of[j].push_back(static_cast<int>(g));
    }
  }
  // Sums over parts of the rows, whose number does not depend on the threads
  const int num_parts = std::min(n(), 256), AT_A_TIME = 32;
  struct Part {
    Sum loss, weight;
    std::vector<Sum> increases;
  };
  std::vector<Part> parts(num_parts);
  parallel_for(num_parts, num_threads, poll, [&](int part) {
    Part& sums = parts[part];
    sums.increases.resize(G);
    const int part_begin = static_cast<int>(static_cast<std::int64_t>(n()) * part / num_parts);
    const int part_end = static_cast<int>(static_cast<std::int64_t>(n()) * (part + 1) / num_parts);
    // A prediction of a tree that changes: in the permutation key % R of the group key / R
    struct Change {
      std::size_t key;
      int position;  // in TreesOfRow
      double y_hat;
    };
    std::vector<double> rows, y_hat(num_values), result;
    std::vector<int> last_seen(G, -1), on_way;
    int walks = 0;
    for (int begin = part_begin; begin < part_end; begin += AT_A_TIME) {
      const int size = std::min(part_end, begin + AT_A_TIME) - begin;
      rows.resize(static_cast<std::size_t>(size) * width);
      for (std::size_t j = 0; j < width; j++) {
        for (int i = 0; i < size; i++) {
          rows[static_cast<std::size_t>(i) * width + j] = forest_.data.X(begin + i, static_cast<Eigen::Index>(j));
        }
      }
      // gives row i the features of a group from another row
      const auto take_from = [&](int i, std::size_t g, int donor) {
        for (int j : groups[g]) {
          rows[static_cast<std::size_t>(i) * width + static_cast<std::size_t>(j)] = forest_.data.X(donor, j);
        }
      };
      std::vector<TreesOfRow> of_rows(size);
      std::vector<std::vector<Change>> changes(size);
      const auto predicted_by = [&](int t, const double* x, std::uint32_t leaf, TreesOfRow& of_row) {
        const Node& node = *forest_.trees[t]->nodes[leaf];
        outputs_of(node, x, hooks, num_values, y_hat.data());
        of_row.y_hats.insert(of_row.y_hats.end(), y_hat.begin(), y_hat.end());
        of_row.trees.push_back(t);
        of_row.leaves.push_back(&node);
      };
      for (int t : trees) {
        const std::vector<char>& is_oob = forest_.trees[t]->is_oob;
        if (!short_cut) {
          restore_nodes(t);
        }
        for (int i = 0; i < size; i++) {
          if (!is_oob[begin + i]) {
            continue;
          }
          const double* x = rows.data() + static_cast<std::size_t>(i) * width;
          TreesOfRow& of_row = of_rows[i];
          if (!short_cut) {
            predicted_by(t, x, walk(t, x, hooks, [](int) {}), of_row);
            continue;
          }
          walks++;
          on_way.clear();
          const std::uint32_t leaf = walk(t, x, hooks, [&](int j) {
            for (int g : groups_of[j]) {
              if (last_seen[g] != walks) {
                last_seen[g] = walks;
                on_way.push_back(g);
              }
            }
          });
          const std::vector<double>& y_preds = flat_[t].y_preds;
          const int position = static_cast<int>(of_row.y_hats.size());
          of_row.y_hats.push_back(y_preds[leaf]);
          for (int g : on_way) {
            for (std::size_t r = 0; r < R; r++) {
              const int donor = permutations[r][begin + i];
              if (donor == begin + i) {
                continue;
              }
              take_from(i, g, donor);
              const double other = y_preds[walk(t, x, hooks, [](int) {})];
              if (!(other == y_preds[leaf])) {
                changes[i].push_back(Change{static_cast<std::size_t>(g) * R + r, position, other});
              }
            }
            take_from(i, g, begin + i);
          }
        }
      }
      for (int i = 0; i < size; i++) {
        const int row = begin + i;
        TreesOfRow& of_row = of_rows[i];
        const double weight = hooks.oob_cost != nullptr ? 1 : forest_.data.weights.empty() ? 1 : forest_.data.weights[row];
        if (of_row.y_hats.empty() || (hooks.oob_cost == nullptr && (is_missing(forest_.data.y[row]) || !(weight > 0)))) {
          continue;
        }
        const double* x = rows.data() + static_cast<std::size_t>(i) * width;
        const auto loss = [&](const TreesOfRow& of) { return loss_of(of, num_values, x, row, hooks, result); };
        const double as_it_is = loss(of_row);
        sums.loss.add(weight * as_it_is);
        sums.weight.add(weight);
        if (!short_cut) {
          for (std::size_t g = 0; g < G; g++) {
            for (std::size_t r = 0; r < R; r++) {
              const int donor = permutations[r][row];
              if (donor == row) {
                continue;
              }
              take_from(i, g, donor);
              TreesOfRow permuted;
              for (int t : of_row.trees) {
                predicted_by(t, x, walk(t, x, hooks, [](int) {}), permuted);
              }
              sums.increases[g].add(weight * (loss(permuted) - as_it_is) / static_cast<double>(R));
            }
            take_from(i, g, row);
          }
          continue;
        }
        std::vector<Change>& of_all = changes[i];
        std::sort(of_all.begin(), of_all.end(), [](const Change& a, const Change& b) { return a.key < b.key || (a.key == b.key && a.position < b.position); });
        const std::vector<double> original = of_row.y_hats;
        for (std::size_t k = 0; k < of_all.size();) {
          std::size_t end = k;
          for (; end < of_all.size() && of_all[end].key == of_all[k].key; end++) {
            of_row.y_hats[of_all[end].position] = of_all[end].y_hat;
          }
          const double permuted = loss(of_row);
          sums.increases[of_all[k].key / R].add(weight * (permuted - as_it_is) / static_cast<double>(R));
          for (; k < end; k++) {
            of_row.y_hats[of_all[k].position] = original[of_all[k].position];
          }
        }
      }
    }
  });
  Sum loss, weight;
  std::vector<Sum> increases(G);
  for (const Part& part : parts) {
    loss.add(part.loss.value());
    weight.add(part.weight.value());
    for (std::size_t g = 0; g < G; g++) {
      increases[g].add(part.increases[g].value());
    }
  }
  if (!(weight.value() > 0)) {
    throw std::invalid_argument("no observation with a response is out of bag, so there is no loss");
  }
  ValuesOfGroups result;
  result.loss = loss.value() / weight.value();
  for (const Sum& increase : increases) {
    result.values.push_back(increase.value() / weight.value());
  }
  return result;
}

// The observations go down each tree together, those of its sample and those that are out of bag. One pass, so it takes about as long as predicting them.
ForestModel::ValuesOfGroups ForestModel::impurity_decreases(const std::vector<std::vector<int>>& groups, bool out_of_bag, int num_threads, const Poll& poll) {
  const Hooks hooks = this->hooks();
  const std::size_t G = groups.size();
  std::vector<std::vector<int>> groups_of(p());  // of each feature
  for (std::size_t g = 0; g < G; g++) {
    for (int j : groups[g]) {
      groups_of[j].push_back(static_cast<int>(g));
    }
  }
  std::vector<std::vector<double>> of_trees(forest_.num_trees);  // empty: the tree tells nothing
  parallel_for(forest_.num_trees, num_threads, poll, [&](int t) {
    if (!completed(t)) {
      return;
    }
    const Tree& tree = *forest_.trees[t];
    const double* y = tree.responses();
    const std::vector<double>* weights = tree.row_weights();
    // Classes have a number for each, 1 or 0, and other responses one: less their mean, so that a large one costs no digits
    std::size_t K = 1;
    for (int i = 0; !tree.is_a_regression && i < n(); i++) {
      K = is_missing(y[i]) ? K : std::max(K, static_cast<std::size_t>(y[i]));
    }
    double center = 0;
    const auto add = [&](int row, std::vector<Sum>& sums) {  // the sums of the K numbers and of the weights
      const double weight = weights == nullptr ? 1 : (*weights)[row];
      if (!is_missing(y[row]) && weight > 0) {
        if (tree.is_a_regression) {
          sums[0].add(weight * (y[row] - center));
        } else {
          sums[static_cast<std::size_t>(y[row]) - 1].add(weight);
        }
        sums[K].add(weight);
      }
    };
    const auto sums_of = [&](const std::vector<int>& rows) {
      std::vector<Sum> sums(K + 1);
      for (int row : rows) {
        add(row, sums);
      }
      std::vector<double> result;
      for (const Sum& sum : sums) {
        result.push_back(sum.value());
      }
      return result;
    };
    struct Step {
      const Node* node;
      std::vector<int> sample, judges;  // of the node
      std::vector<double> sums, judged;  // of both. Without `out_of_bag`, the sample is the judge
    };
    Step start;
    start.sample = tree.bootstrap_indices;
    for (int i = 0; out_of_bag && i < n(); i++) {
      if (tree.is_oob[i]) {
        start.judges.push_back(i);
      }
    }
    if (tree.is_a_regression) {
      const std::vector<double> sums = sums_of(start.sample);
      center = sums[1] > 0 ? sums[0] / sums[1] : 0;
    }
    start.sums = sums_of(start.sample);
    start.judged = out_of_bag ? sums_of(start.judges) : start.sums;
    const double total = start.judged[K];
    if (!(total > 0)) {
      return;
    }
    std::vector<Sum> values(G);
    with_nodes(t, [&](Node& root) {
      start.node = &root;
      std::vector<Step> todo;
      todo.push_back(std::move(start));
      std::vector<double> x(static_cast<std::size_t>(p()));
      const auto divide = [&](const Node& node, const std::vector<int>& rows, std::vector<int>& left, std::vector<int>& right) {
        for (int row : rows) {
          bool to_right;
          if (node.custom_split) {
            for (int j = 0; j < p(); j++) {
              x[static_cast<std::size_t>(j)] = forest_.data.X(row, j);
            }
            to_right = next_node(node, x.data(), p(), hooks) == node.right;
          } else {
            to_right = goes_right(node, forest_.data.X(row, node.split_attribute));
          }
          (to_right ? right : left).push_back(row);
        }
      };
      std::vector<int> of_split;
      while (!todo.empty()) {
        const Step step = std::move(todo.back());
        todo.pop_back();
        if (step.node->is_leaf || !(step.judged[K] > 0)) {
          continue;
        }
        Step left, right;
        left.node = step.node->left;
        right.node = step.node->right;
        divide(*step.node, step.sample, left.sample, right.sample);
        divide(*step.node, step.judges, left.judges, right.judges);
        Sum decrease;
        for (Step* side : {&left, &right}) {
          side->sums = sums_of(side->sample);
          side->judged = out_of_bag ? sums_of(side->judges) : side->sums;
          for (std::size_t k = 0; k < K && side->sums[K] > 0 && step.sums[K] > 0; k++) {  // otherwise there is no mean to move to
            const double from = step.sums[k] / step.sums[K], to = side->sums[k] / side->sums[K];
            decrease.add((to - from) * (side->judged[k] - side->judged[K] * (step.judged[k] / step.judged[K])));
          }
        }
        of_split.clear();
        for (int j : features_of(*step.node)) {
          of_split.insert(of_split.end(), groups_of[j].begin(), groups_of[j].end());
        }
        std::sort(of_split.begin(), of_split.end());
        of_split.erase(std::unique(of_split.begin(), of_split.end()), of_split.end());
        for (int g : of_split) {
          values[g].add(decrease.value());
        }
        todo.push_back(std::move(right));
        todo.push_back(std::move(left));
      }
    });
    for (const Sum& value : values) {
      of_trees[t].push_back(value.value() / total);
    }
  });
  ValuesOfGroups result;
  for (std::size_t g = 0; g < G; g++) {
    std::vector<double> values;
    for (const std::vector<double>& of_tree : of_trees) {
      if (!of_tree.empty()) {
        values.push_back(of_tree[g]);
      }
    }
    if (values.empty()) {
      throw std::invalid_argument("no observation with a response is out of bag, so there is no decrease in impurity there");
    }
    result.values.push_back(mean_of(values));
  }
  return result;
}

// the squared error of the forest as it is, out of bag: of the numbers or of the class probabilities
double ForestModel::squared_error_out_of_bag(int num_threads, const Poll& poll) {
  const TrainingData& data = forest_.data;
  if (!data.is_a_regression) {
    int num_classes = 1;
    for (int i = 0; i < n(); i++) {
      num_classes = is_missing(data.y[i]) ? num_classes : std::max(num_classes, static_cast<int>(data.y[i]));
    }
    return oob_probabilities(*this, num_classes, nullptr, num_threads, poll).brier_score;
  }
  int num_outputs = 1;
  const std::vector<double> y_hat = predict_out_of_bag(num_threads, poll, &num_outputs);
  Sum errors, weights;
  for (int i = 0; num_outputs == 1 && i < n(); i++) {
    if (!is_missing(y_hat[i]) && !is_missing(data.y[i])) {
      const double weight = data.weights.empty() ? 1 : data.weights[i];
      errors.add(weight * (y_hat[i] - data.y[i]) * (y_hat[i] - data.y[i]));
      weights.add(weight);
    }
  }
  return weights.value() > 0 ? errors.value() / weights.value() : MISSING;
}

// The rows keep their order. The trees have samples of these rows, as large in proportion as before, also of each stratum.
std::unique_ptr<ForestModel> ForestModel::on_rows(const std::vector<int>& rows, int num_trees, std::int64_t seed) const {
  const bool any_other = std::any_of(forest_.trees.begin(), forest_.trees.end(), [](const std::unique_ptr<Tree>& tree) { return !tree->other_indices.empty(); });
  if (settings_.sample_size <= 0 || (any_other && hooks().prepare_tree == nullptr)) {
    throw std::invalid_argument("the samples or other indices of the trees were given, so no forest can be built on a part of the observations");
  }
  const TrainingData& all = forest_.data;
  TrainingData data;
  data.n = static_cast<int>(rows.size());
  data.p = all.p;
  data.is_a_regression = all.is_a_regression;
  data.X.resize(data.n, all.X.cols());
  data.Xother.resize(data.n, all.Xother.cols());
  data.y.resize(data.n);
  for (int i = 0; i < data.n; i++) {
    data.X.row(i) = all.X.row(rows[i]);
    data.Xother.row(i) = all.Xother.row(rows[i]);
    data.y[i] = all.y[rows[i]];
    if (!all.weights.empty()) {
      data.weights.push_back(all.weights[rows[i]]);
    }
  }
  data.class_weights = all.class_weights;
  data.feature_names = all.feature_names;
  data.other_data_names = all.other_data_names;
  data.feature_groups = all.feature_groups;
  data.feature_group_names = all.feature_group_names;
  Settings settings = settings_;
  settings.stop_at_convergence = false;
  settings.max_seconds = 0;  // as many trees as asked for
  // The strata and clusters of these rows get new numbers without gaps, in the order of the old ones
  const auto renumber = [&](const std::vector<int>& groups) {
    std::vector<int> new_number(num_groups(groups), -1), old_number, of_rows;
    for (int row : rows) {
      new_number[groups[row]] = 0;
    }
    for (std::size_t g = 0; g < new_number.size(); g++) {
      if (new_number[g] == 0) {
        new_number[g] = static_cast<int>(old_number.size());
        old_number.push_back(static_cast<int>(g));
      }
    }
    for (int row : rows) {
      of_rows.push_back(new_number[groups[row]]);
    }
    return std::make_pair(of_rows, old_number);
  };
  if (!settings_.clusters.empty()) {
    settings.clusters = renumber(settings_.clusters).first;
  }
  std::vector<int> kept(settings_.stratum_sizes.size());  // the strata whose sizes are needed
  std::iota(kept.begin(), kept.end(), 0);
  if (!settings_.strata.empty()) {
    std::tie(settings.strata, kept) = renumber(settings_.strata);
  }
  if (!settings_.stratum_sizes.empty()) {
    const auto stratum_of = [&](int row) { return settings_.stratify_by_class ? static_cast<int>(all.y[row]) - 1 : settings_.strata[row]; };
    std::vector<int> before(settings_.stratum_sizes.size(), 0), now = before;  // the rows of each
    for (int i = 0; i < all.n; i++) {
      before[stratum_of(i)]++;
    }
    for (int row : rows) {
      now[stratum_of(row)]++;
    }
    settings.stratum_sizes.clear();
    for (int s : kept) {
      const int size = settings_.stratum_sizes[s];
      settings.stratum_sizes.push_back(size == 0 || now[s] == 0 ? 0 : std::max(1, static_cast<int>(static_cast<double>(size) * now[s] / before[s] + 0.5)));
    }
  }
  settings.sample_size = std::max(1, static_cast<int>(static_cast<double>(settings_.sample_size) * data.n / all.n + 0.5));
  std::unique_ptr<ForestModel> model(new ForestModel(std::move(data), settings, {}, {}, yarf::tree_seeds(seed, num_trees), seed));
  const Hooks same = hooks();
  model->set_hooks([&same](Hooks& own) { own = same; });
  return model;
}

namespace {

// how the rows are permuted, the same for all groups. So the value of a group does not depend on what others are asked for.
std::vector<std::vector<int>> permutations_of(int n, int num, std::int64_t seed) {
  std::vector<std::vector<int>> result;
  for (std::int64_t of_permutation : tree_seeds(seed ^ 0x494D504F5254414ELL, num)) {  // "IMPORTAN": not the seeds of the trees
    std::vector<int> permutation(n);
    std::iota(permutation.begin(), permutation.end(), 0);
    sampling_rng(of_permutation).shuffle(permutation);
    result.push_back(std::move(permutation));
  }
  return result;
}

}  // namespace

// In simulations, the square root of n, which Ishwaran and Lu take, gave standard errors that were about 30% too small for important features. With n / 5 they were about right, and
// with n / 2 too, which takes longer (benchmarking/reference_packages.R standard_errors).
int default_subsample_size(int n) { return std::max(1, n / 5); }

ForestModel::ValuesOfGroups ForestModel::values_of_groups(const ImportanceOptions& options, std::int64_t seed, int num_threads, const Poll& poll) {
  switch (options.type) {
    case ImportanceType::PERMUTATION: return permuted_losses(options.groups, permutations_of(n(), options.num_permutations, seed), num_threads, poll);
    case ImportanceType::IMPURITY: return impurity_decreases(options.groups, false, num_threads, poll);
    case ImportanceType::IMPURITY_OOB: return impurity_decreases(options.groups, true, num_threads, poll);
  }
  throw std::logic_error("no such type of importance");
}

// The standard errors are from subsampling (Ishwaran and Lu 2019, Standard errors and confidence intervals for variable importance in random forest regression, classification,
// and survival, https://doi.org/10.1002/sim.7803): if the variance of the importance falls as 1 / n, that among forests of b of the n observations, drawn without replacement, is
// 1 / b - 1 / n times a constant, so b / (n - b) times it is the variance for n. A bootstrap would not do: observations that are drawn twice are in bag and out of bag at once.
Importance ForestModel::importance_of_groups(const ImportanceOptions& options, int num_threads, const Poll& poll) {
  const bool of_impurity = options.type == ImportanceType::IMPURITY || options.type == ImportanceType::IMPURITY_OOB;
  const std::vector<std::vector<int>>& groups = options.groups;
  const ValuesOfGroups all = values_of_groups(options, options.seed, num_threads, poll);
  Importance result;
  result.loss = of_impurity ? squared_error_out_of_bag(num_threads, poll) : all.loss;
  result.unit = has_oob_cost() && !of_impurity ? "average custom cost" : forest_.data.is_a_regression ? "mean squared error" : of_impurity ? "Brier score" : "misclassification rate";
  for (std::size_t g = 0; g < groups.size(); g++) {
    result.groups.push_back(Importance::Group{static_cast<int>(g), all.values[g], MISSING});
  }
  if (options.num_subsamples == 0) {
    return result;
  }
  std::vector<int> rows;  // those with weight 0 do not matter
  for (int i = 0; i < n(); i++) {
    if (forest_.data.weights.empty() || forest_.data.weights[i] > 0) {
      rows.push_back(i);
    }
  }
  const int num_rows = static_cast<int>(rows.size()), size = options.subsample_size > 0 ? options.subsample_size : default_subsample_size(num_rows);
  if (options.num_subsamples < 2 || size < 2 || size >= num_rows) {
    throw std::invalid_argument("importance: standard errors need at least two subsamples, each of at least 2 observations but not of all");
  }
  if (pruned_by_hand_) {
    throw std::invalid_argument("the trees were pruned by a function of your own, which those of the subsamples would not be. So there are no standard errors");
  }
  // Observations of a cluster are not independent. So the subsamples have whole clusters, and what counts is how many of them.
  std::vector<std::vector<int>> units;
  if (settings_.clusters.empty()) {
    for (int row : rows) {
      units.push_back({row});
    }
  } else {
    units.resize(num_groups(settings_.clusters));
    for (int row : rows) {
      units[settings_.clusters[row]].push_back(row);
    }
    units.erase(std::remove_if(units.begin(), units.end(), [](const std::vector<int>& unit) { return unit.empty(); }), units.end());
  }
  const int num_units = static_cast<int>(units.size());
  const int units_drawn = settings_.clusters.empty() ? size : std::max(2, static_cast<int>(static_cast<double>(size) * num_units / num_rows + 0.5));
  if (units_drawn >= num_units) {
    throw std::invalid_argument("importance: there are too few clusters for standard errors, as each subsample needs at least two of them but not all");
  }
  const int num_trees = progress();
  const std::vector<std::int64_t> seeds = tree_seeds(options.seed ^ 0x53554253414D504CLL, options.num_subsamples);  // "SUBSAMPL"
  std::vector<std::vector<double>> of_subsamples(seeds.size());
  parallel_for(options.num_subsamples, num_threads, poll, [&](int s) {
    std::vector<int> drawn(num_units), part;
    std::iota(drawn.begin(), drawn.end(), 0);
    sampling_rng(seeds[s]).shuffle(drawn);
    for (int k = 0; k < units_drawn; k++) {
      part.insert(part.end(), units[drawn[k]].begin(), units[drawn[k]].end());
    }
    std::sort(part.begin(), part.end());
    const Poll nothing = [] {};
    const std::unique_ptr<ForestModel> model = on_rows(part, num_trees, seeds[s]);
    model->build(1);
    model->wait(nothing);
    of_subsamples[s] = model->values_of_groups(options, seeds[s], 1, nothing).values;
  });
  for (std::size_t g = 0; g < groups.size(); g++) {
    std::vector<double> values;
    for (const std::vector<double>& of_subsample : of_subsamples) {
      values.push_back(of_subsample[g]);
    }
    const double mean = mean_of(values);
    const double variance = sum_of(values, [mean](double value) { return (value - mean) * (value - mean); }) / static_cast<double>(values.size() - 1);
    result.groups[g].standard_error = std::sqrt(variance * units_drawn / (num_units - units_drawn));
  }
  return result;
}

Importance importance(ForestModel& model, const ImportanceOptions& options, int num_threads, const Poll& poll) {
  ImportanceOptions complete = options;
  const TrainingData& data = model.data();
  if (complete.groups.empty()) {
    complete.groups = data.feature_groups;
    for (int j = 0; data.feature_groups.empty() && j < data.p; j++) {
      complete.groups.push_back({j});
    }
  }
  for (const std::vector<int>& group : complete.groups) {
    for (int j : group) {
      if (j < 0 || j >= data.p) {
        throw std::out_of_range("importance: there is no feature " + std::to_string(j + 1));
      }
    }
  }
  if (options.num_permutations < 0 || (options.num_permutations > 0 && !permutes(options.type))) {
    throw std::invalid_argument("importance: this type has no permutations, so num_permutations has no effect");
  }
  if (options.num_permutations == 0 && permutes(options.type)) {
    complete.num_permutations = 5;
  }
  Importance result = model.importance_of_groups(complete, num_threads, poll);
  std::stable_sort(result.groups.begin(), result.groups.end(), [](const Importance::Group& a, const Importance::Group& b) {
    return a.value > b.value || (is_missing(b.value) && !is_missing(a.value));
  });
  return result;
}

}  // namespace yarf
