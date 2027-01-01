// The importance of features: see yarf_importance.h
#include "yarf_forest.h"

#include "yarf_blocks.h"
#include "yarf_honest.h"
#include "yarf_importance.h"
#include "yarf_linear.h"
#include "yarf_math.h"
#include "yarf_oob.h"
#include "yarf_options.h"

#include <numeric>
#include <tuple>

namespace yarf {

const std::vector<std::string>& importance_types() {
  static const std::vector<std::string> names = {"permutation", "impurity", "impurity_oob", "sobol", "conditional", "mdi_plus"};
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

std::vector<std::vector<int>> original_columns(const TrainingData& data) {
  std::vector<std::vector<int>> result = data.feature_groups;
  for (int j = 0; data.feature_groups.empty() && j < data.p; j++) {
    result.push_back({j});
  }
  return result;
}

bool permutes(ImportanceType type) { return type == ImportanceType::PERMUTATION || type == ImportanceType::CONDITIONAL; }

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

namespace {

// The losses of an observation if some trees predict something else, the same numbers as from ForestModel::loss_of(), for predictions without custom functions. The means of a regression
// are added up for several permutations at a time, and the votes for classes are counted once, so that each change moves one of them.
class PermutedLosses {
 public:
  static const int MAX_CLASS = 255;
  static bool is_class(double value) { return value >= 0 && value <= MAX_CLASS && value == static_cast<int>(value); }

  explicit PermutedLosses(bool is_a_regression) : is_a_regression_(is_a_regression) {}

  // false if these predictions are not of a kind that this is for; then nothing else may be called
  bool set_row(const std::vector<double>& y_hats, double y) {
    y_hats_ = &y_hats;
    y_ = y;
    num_waiting_ = 0;
    if (is_a_regression_) {
      wide_.resize(y_hats.size() * MEANS);
      for (std::size_t k = 0; k < y_hats.size(); k++) {
        std::fill_n(wide_.begin() + static_cast<std::ptrdiff_t>(k * MEANS), MEANS, y_hats[k]);
      }
      return true;
    }
    std::fill(votes_, votes_ + MAX_CLASS + 1, 0);
    last_ = 0;
    for (double y_hat : y_hats) {
      if (!is_class(y_hat)) {
        return false;
      }
      votes_[static_cast<int>(y_hat)]++;
      last_ = std::max(last_, static_cast<int>(y_hat));
    }
    return true;
  }
  void begin(std::size_t key) {
    keys_[num_waiting_] = key;
    changed_.clear();
  }
  void change(int position, double y_hat) {
    changed_.push_back(position);
    if (is_a_regression_) {
      wide_[static_cast<std::size_t>(position) * MEANS + num_waiting_] = y_hat;
      places_.push_back(static_cast<std::size_t>(position) * MEANS + num_waiting_);
    } else {
      votes_[static_cast<int>((*y_hats_)[position])]--;
      votes_[static_cast<int>(y_hat)]++;
      last_ = std::max(last_, static_cast<int>(y_hat));
      moved_to_.push_back(static_cast<int>(y_hat));
    }
  }
  // add(key, loss) is called for each permutation, in their order, now or in flush()
  template <class Add>
  void end(Add add) {
    if (is_a_regression_) {
      if (++num_waiting_ == MEANS) {
        flush(add);
      }
      return;
    }
    const int largest = *std::max_element(votes_, votes_ + last_ + 1);
    const auto num_modes = static_cast<double>(std::count(votes_, votes_ + last_ + 1, largest));
    const bool among = is_class(y_) && votes_[static_cast<int>(y_)] == largest;
    add(keys_[0], among ? (num_modes - 1) / num_modes : 1);
    for (std::size_t k = 0; k < changed_.size(); k++) {
      votes_[moved_to_[k]]--;
      votes_[static_cast<int>((*y_hats_)[changed_[k]])]++;
    }
    moved_to_.clear();
  }
  template <class Add>
  void flush(Add add) {
    if (num_waiting_ == 0) {
      return;
    }
    double means[MEANS];
    kernels().means(wide_.data(), static_cast<int>(y_hats_->size()), means);
    for (std::size_t k = 0; k < num_waiting_; k++) {
      add(keys_[k], (means[k] - y_) * (means[k] - y_));
    }
    for (std::size_t place : places_) {
      wide_[place] = (*y_hats_)[place / MEANS];
    }
    places_.clear();
    num_waiting_ = 0;
  }

 private:
  const bool is_a_regression_;
  const std::vector<double>* y_hats_ = nullptr;
  double y_ = 0;
  std::vector<int> changed_, moved_to_;
  // of a regression: the predictions of each tree for MEANS permutations
  std::vector<double> wide_;
  std::vector<std::size_t> places_;  // in wide_, of what was changed
  std::size_t keys_[MEANS] = {0}, num_waiting_ = 0;
  // of classes
  int votes_[MAX_CLASS + 1] = {0}, last_ = 0;
};

}  // namespace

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
  std::vector<char> may_miss(forest_.num_trees, 0);  // can a tree predict nothing?
  for (int t : trees) {
    const std::vector<FlatNode>& nodes = flat_[t].nodes;
    for (std::size_t k = 0; k < nodes.size(); k++) {
      may_miss[t] |= nodes[k].left == k && is_missing(flat_[t].y_preds[k]) ? 1 : 0;
    }
  }
  // Sums over parts of the rows, whose number does not depend on the threads
  const int num_parts = std::min(n(), 256), AT_A_TIME = 32;
  struct Part {
    Sum loss, weight;
    std::vector<Sum> increases;
  };
  std::vector<Part> parts(num_parts);
  const auto begin_of = [&](int part) { return static_cast<int>(static_cast<std::int64_t>(n()) * part / num_parts); };
  // Each tree has to come into the cache again for every task, so small parts are done together, as long as all threads have enough to do. The sums are the same
  const int enough = num_threads > 1 ? num_parts / (4 * num_threads) : num_parts, at_once = short_cut ? std::max(1, std::min(enough, AT_A_TIME * num_parts / n())) : 1;
  parallel_for((num_parts + at_once - 1) / at_once, num_threads, poll, [&](int task) {
    int part = task * at_once;
    const int end_part = std::min(num_parts, part + at_once), part_begin = begin_of(part), part_end = begin_of(end_part);
    for (int k = part; k < end_part; k++) {
      parts[k].increases.resize(G);
    }
    // A prediction of a tree that changes: in the permutation key % R of the group key / R
    struct Change {
      std::uint32_t key;
      int position;  // in TreesOfRow
      double y_hat;
    };
    std::vector<double> rows, y_hat(num_values), result;
    std::vector<int> last_seen(G, -1), on_way;
    int walks = 0;
    std::vector<Change> sorted;
    std::vector<std::size_t> starts;
    std::vector<int> turned_off(G * R, -1);  // the last walk in which the values of another row led somewhere else
    std::vector<std::uint32_t> way;
    PermutedLosses permuted_loss(forest_.data.is_a_regression);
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
        const FlatTree& flat = flat_[t];
        const bool usual = short_cut && !flat.nodes.empty() && !may_miss[t];  // are the splits the usual ones?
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
          const int position = static_cast<int>(of_row.y_hats.size());
          if (usual) {
            // Only where the value of another row goes another way at a split there is something to do, and only from there on
            way.clear();
            std::uint32_t at = 0;
            while (flat.nodes[at].left != at) {
              way.push_back(at);
              at = flat.nodes[at].left + (flat.goes_right(at, x[flat.nodes[at].attribute_and_missing >> 1]) ? 1 : 0);
            }
            const double y_pred = flat.y_preds[at];
            of_row.y_hats.push_back(y_pred);
            way.push_back(at);
            for (std::size_t k = 0; k + 1 < way.size(); k++) {
              const FlatNode& node = flat.nodes[way[k]];
              const int j = static_cast<int>(node.attribute_and_missing >> 1);
              for (int g : groups_of[j]) {
                for (std::size_t r = 0; r < R; r++) {
                  const std::size_t key = static_cast<std::size_t>(g) * R + r;
                  const int donor = permutations[r][begin + i];
                  std::uint32_t other = node.left + (flat.goes_right(way[k], forest_.data.X(donor, j)) ? 1 : 0);
                  if (other == way[k + 1] || turned_off[key] == walks) {
                    continue;
                  }
                  turned_off[key] = walks;
                  take_from(i, static_cast<std::size_t>(g), donor);
                  while (flat.nodes[other].left != other) {
                    other = flat.nodes[other].left + (flat.goes_right(other, x[flat.nodes[other].attribute_and_missing >> 1]) ? 1 : 0);
                  }
                  take_from(i, static_cast<std::size_t>(g), begin + i);
                  if (!(flat.y_preds[other] == y_pred)) {
                    changes[i].push_back(Change{static_cast<std::uint32_t>(key), position, flat.y_preds[other]});
                  }
                }
              }
            }
            continue;
          }
          on_way.clear();
          const std::uint32_t leaf = walk(t, x, hooks, [&](int j) {
            for (int g : groups_of[j]) {
              if (last_seen[g] != walks) {
                last_seen[g] = walks;
                on_way.push_back(g);
              }
            }
          });
          const std::vector<double>& y_preds = flat.y_preds;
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
                changes[i].push_back(Change{static_cast<std::uint32_t>(static_cast<std::size_t>(g) * R + r), position, other});
              }
            }
            take_from(i, g, begin + i);
          }
        }
      }
      for (int i = 0; i < size; i++) {
        const int row = begin + i;
        while (row >= begin_of(part + 1)) {
          part++;
        }
        Part& sums = parts[part];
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
        // by key, and for each by position. The trees came in order, so those of a key are in order already
        std::vector<Change>& of_all = changes[i];
        if (of_all.size() < G * R / 8) {
          std::stable_sort(of_all.begin(), of_all.end(), [](const Change& a, const Change& b) { return a.key < b.key; });
        } else {
          starts.assign(G * R + 1, 0);
          for (const Change& change : of_all) {
            starts[change.key + 1]++;
          }
          std::partial_sum(starts.begin(), starts.end(), starts.begin());
          sorted.resize(of_all.size());
          for (const Change& change : of_all) {
            sorted[starts[change.key]++] = change;
          }
          of_all.swap(sorted);
        }
        const auto add_loss = [&](std::size_t key, double permuted) { sums.increases[key / R].add(weight * (permuted - as_it_is) / static_cast<double>(R)); };
        const bool known = forest_.data.is_a_regression || std::all_of(of_all.begin(), of_all.end(), [](const Change& change) { return PermutedLosses::is_class(change.y_hat); });
        if (known && hooks.oob_cost == nullptr && permuted_loss.set_row(of_row.y_hats, forest_.data.y[row])) {
          for (std::size_t k = 0; k < of_all.size();) {
            const std::size_t key = of_all[k].key;
            permuted_loss.begin(key);
            for (; k < of_all.size() && of_all[k].key == key; k++) {
              permuted_loss.change(of_all[k].position, of_all[k].y_hat);
            }
            permuted_loss.end(add_loss);
          }
          permuted_loss.flush(add_loss);
          continue;
        }
        const std::vector<double> original = of_row.y_hats;
        for (std::size_t k = 0; k < of_all.size();) {
          std::size_t end = k;
          for (; end < of_all.size() && of_all[end].key == of_all[k].key; end++) {
            of_row.y_hats[of_all[end].position] = of_all[end].y_hat;
          }
          add_loss(of_all[k].key, loss(of_row));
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

namespace {

// for each feature the groups that it is in
std::vector<std::vector<int>> groups_of_features(const std::vector<std::vector<int>>& groups, int p) {
  std::vector<std::vector<int>> result(p);
  for (std::size_t g = 0; g < groups.size(); g++) {
    for (int j : groups[g]) {
      result[j].push_back(static_cast<int>(g));
    }
  }
  return result;
}

// the groups that have one of the features, each once
std::vector<int> groups_with(const std::vector<int>& features, const std::vector<std::vector<int>>& groups_of) {
  std::vector<int> result;
  for (int j : features) {
    result.insert(result.end(), groups_of[j].begin(), groups_of[j].end());
  }
  std::sort(result.begin(), result.end());
  result.erase(std::unique(result.begin(), result.end()), result.end());
  return result;
}

std::vector<int> groups_of_split(const Node& node, const std::vector<std::vector<int>>& groups_of) { return groups_with(features_of(node), groups_of); }

int num_classes_of(const double* y, int n) {
  int result = 1;
  for (int i = 0; i < n; i++) {
    result = is_missing(y[i]) ? result : std::max(result, static_cast<int>(y[i]));
  }
  return result;
}

// Sends observations of the training data down the splits of a tree. For one thread
class Way {
 public:
  Way(const TrainingData& data, const Hooks& hooks) : data_(data), hooks_(hooks), x_(static_cast<std::size_t>(data.p)) {}

  bool right(const Node& node, int row) {
    if (!node.custom_split) {
      return goes_right(node, data_.X(row, node.split_attribute));
    }
    for (int j = 0; j < data_.p; j++) {
      x_[static_cast<std::size_t>(j)] = data_.X(row, j);
    }
    return next_node(node, x_.data(), data_.p, hooks_) == node.right;
  }
  void divide(const Node& node, const std::vector<int>& rows, std::vector<int>& to_left, std::vector<int>& to_right) {
    for (int row : rows) {
      (right(node, row) ? to_right : to_left).push_back(row);
    }
  }

 private:
  const TrainingData& data_;
  const Hooks& hooks_;
  std::vector<double> x_;
};

// The responses of a tree as numbers whose mean says something: one, or for classes a 1 or 0 for each of them. With the weights that the tree was grown with
class Responses {
 public:
  explicit Responses(const Tree& tree) : y_(tree.responses()), weights_(tree.row_weights()), classes_(!tree.is_a_regression) {
    K = classes_ ? static_cast<std::size_t>(num_classes_of(y_, tree.data->n)) : 1;
  }
  std::size_t K = 1;
  double center = 0;  // is subtracted from numbers, so that large ones cost no digits

  double weight(int row) const { return weights_ == nullptr ? 1 : (*weights_)[row]; }
  bool counts(int row) const { return !is_missing(y_[row]) && weight(row) > 0; }
  bool differ(const std::vector<int>& rows) const {
    const auto first = std::find_if(rows.begin(), rows.end(), [this](int row) { return counts(row); });
    return std::any_of(first, rows.end(), [&](int row) { return counts(row) && y_[row] != y_[*first]; });
  }
  // the weighted sums of the K numbers and the sum of the weights
  std::vector<double> sums(const std::vector<int>& rows) const {
    std::vector<Sum> sums(K + 1);
    for (int row : rows) {
      if (counts(row)) {
        if (classes_) {
          sums[static_cast<std::size_t>(y_[row]) - 1].add(weight(row));
        } else {
          sums[0].add(weight(row) * (y_[row] - center));
        }
        sums[K].add(weight(row));
      }
    }
    std::vector<double> result;
    for (const Sum& sum : sums) {
      result.push_back(sum.value());
    }
    return result;
  }
  std::vector<double> means(const std::vector<int>& rows) const {
    std::vector<double> result = sums(rows);
    const double weight = result.back();
    result.pop_back();
    for (double& value : result) {
      value /= weight;
    }
    return result;
  }
  double median(const std::vector<int>& rows) const {
    std::vector<double> values, weights;
    for (int row : rows) {
      values.push_back(y_[row]);
      weights.push_back(weight(row));
    }
    return weighted_median(values, weights);
  }

 private:
  const double* y_;
  const std::vector<double>* weights_;
  bool classes_;
};

}  // namespace

// The observations go down each tree together, those of its sample and those that are out of bag. One pass, so it takes about as long as predicting them.
// Honest trees also split where the observations that choose have equal responses: see cut_off_lowest() in yarf_builder.cpp. Such a split is made on any feature, and lowers the impurity of the others only by chance, but never
// raises it, so without `out_of_bag` it would count for features that explain nothing. It does not count then. Out of bag, chance adds up to about 0.
ForestModel::ValuesOfGroups ForestModel::impurity_decreases(const std::vector<std::vector<int>>& groups, bool out_of_bag, int num_threads, const Poll& poll) {
  const Hooks hooks = this->hooks();
  const std::size_t G = groups.size();
  const std::vector<std::vector<int>> groups_of = groups_of_features(groups, p());
  std::vector<std::vector<double>> of_trees(forest_.num_trees);  // empty: the tree tells nothing
  parallel_for(forest_.num_trees, num_threads, poll, [&](int t) {
    if (!completed(t)) {
      return;
    }
    const Tree& tree = *forest_.trees[t];
    Responses y(tree);
    const std::size_t K = y.K;
    struct Step {
      const Node* node = nullptr;
      std::vector<int> sample, judges;  // of the node
      std::vector<int> choosing;        // the same of an honest tree, without `out_of_bag`: those that choose the splits
      std::vector<double> sums, judged;  // of both. Without `out_of_bag`, the sample is the judge
    };
    Step start;
    start.sample = sample_of_leaves(tree, settings_);
    const bool only_chosen = settings_.honest && !out_of_bag;
    if (only_chosen) {
      start.choosing = tree.bootstrap_indices;
    }
    for (int i = 0; out_of_bag && i < n(); i++) {
      if (tree.is_oob[i]) {
        start.judges.push_back(i);
      }
    }
    if (tree.is_a_regression) {
      const std::vector<double> sums = y.sums(start.sample);
      y.center = sums[1] > 0 ? sums[0] / sums[1] : 0;
    }
    start.sums = y.sums(start.sample);
    start.judged = out_of_bag ? y.sums(start.judges) : start.sums;
    const double total = start.judged[K];
    if (!(total > 0)) {
      return;
    }
    std::vector<Sum> values(G);
    with_nodes(t, [&](Node& root) {
      Way way(forest_.data, hooks);
      start.node = &root;
      std::vector<Step> todo;
      todo.push_back(std::move(start));
      while (!todo.empty()) {
        const Step step = std::move(todo.back());
        todo.pop_back();
        if (step.node->is_leaf || !(step.judged[K] > 0)) {
          continue;
        }
        Step left, right;
        left.node = step.node->left;
        right.node = step.node->right;
        way.divide(*step.node, step.sample, left.sample, right.sample);
        way.divide(*step.node, step.judges, left.judges, right.judges);
        way.divide(*step.node, step.choosing, left.choosing, right.choosing);
        Sum decrease;
        for (Step* side : {&left, &right}) {
          side->sums = y.sums(side->sample);
          side->judged = out_of_bag ? y.sums(side->judges) : side->sums;
          for (std::size_t k = 0; k < K && side->sums[K] > 0 && step.sums[K] > 0; k++) {  // otherwise there is no mean to move to
            const double from = step.sums[k] / step.sums[K], to = side->sums[k] / side->sums[K];
            decrease.add((to - from) * (side->judged[k] - side->judged[K] * (step.judged[k] / step.judged[K])));
          }
        }
        if (!only_chosen || y.differ(step.choosing)) {
          for (int g : groups_of_split(*step.node, groups_of)) {
            values[g].add(decrease.value());
          }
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

// Where the first split on a group is on the way to a node, the observations of that node, of the sample and out of bag, are the first cell of the projected tree. It is divided level by level as in
// algorithm 3 of the paper: all splits of a level that are not on the group divide it, and the observations that go the same way at each of them stay together. So all observations out of bag
// are done at once, and time is spent only on the groups that a tree uses.
ForestModel::ValuesOfGroups ForestModel::projected_losses(const std::vector<std::vector<int>>& groups, int num_threads, const Poll& poll) {
  const Hooks hooks = this->hooks();
  if (hooks.aggregation != nullptr || hooks.leaf_predict != nullptr || hooks.node_assign != nullptr) {
    throw std::invalid_argument("the Sobol-MDA is for forests that predict the mean of their trees, and trees the mean of a leaf. So it does not work with an aggregation_script, a leaf_predict_script or a node_assign_script.");
  }
  const TrainingData& data = forest_.data;
  const std::size_t G = groups.size(), N = static_cast<std::size_t>(n()), K = data.is_a_regression ? 1 : static_cast<std::size_t>(num_classes_of(data.y.data(), n()));
  const std::vector<std::vector<int>> groups_of = groups_of_features(groups, p());
  std::vector<int> trees;
  for (int t = 0; t < forest_.num_trees; t++) {
    if (completed(t)) {
      trees.push_back(t);
    }
  }
  struct Predictions {  // of a tree: K for each of the rows
    std::vector<int> rows;
    std::vector<double> values;
    void add(int row, const std::vector<double>& of_row) {
      rows.push_back(row);
      values.insert(values.end(), of_row.begin(), of_row.end());
    }
  };
  struct OfTree {
    Predictions as_it_is;
    std::vector<Predictions> changes;  // for each group: by how much the prediction of the projected tree differs, of the rows that have a split on it on their way
  };
  const auto of_tree = [&](int t) {
    OfTree result;
    result.changes.resize(G);
    const Tree& tree = *forest_.trees[t];
    if (tree.is_a_regression != data.is_a_regression) {
      throw std::invalid_argument("the Sobol-MDA needs trees for the same kind of response as the forest");
    }
    const Responses y(tree);
    const auto prediction = [&](const std::vector<int>& sample) {
      std::vector<double> value = settings_.split_rule == SplitRule::ABSOLUTE ? std::vector<double>(1, y.median(sample)) : y.means(sample);
      value.resize(K, 0);
      return value;
    };
    struct Step {
      const Node* node = nullptr;
      std::vector<int> sample, judges, seen;  // of the node, and the groups that are split on above it
      std::vector<double> value;              // what it predicts, if it has nothing of the sample: what the last node above did that had
    };
    struct Cell {
      std::vector<const Node*> nodes;
      std::vector<int> sample, judges;
    };
    Step start;
    for (int row : sample_of_leaves(tree, settings_)) {
      if (y.counts(row)) {
        start.sample.push_back(row);
      }
    }
    for (int i = 0; i < n(); i++) {
      if (tree.is_oob[i]) {
        start.judges.push_back(i);
      }
    }
    if (start.sample.empty()) {
      return result;
    }
    with_nodes(t, [&](Node& root) {
      Way way(data, hooks);
      const auto project = [&](const Step& step, int g) {
        std::vector<Cell> cells(1);
        cells[0] = {{step.node->left, step.node->right}, step.sample, step.judges};
        while (!cells.empty()) {
          Cell cell = std::move(cells.back());
          cells.pop_back();
          cell.nodes.erase(std::remove_if(cell.nodes.begin(), cell.nodes.end(), [](const Node* node) { return node->is_leaf; }), cell.nodes.end());
          std::vector<double> value;
          const auto predict_for = [&](const std::vector<int>& judges) {
            if (value.empty()) {
              value = prediction(cell.sample);
            }
            for (int row : judges) {
              result.changes[g].add(row, value);
            }
          };
          const int first = cell.sample[0];
          if (cell.nodes.empty() || std::all_of(cell.sample.begin(), cell.sample.end(), [first](int row) { return row == first; })) {
            predict_for(cell.judges);
            continue;
          }
          std::vector<Cell> parts(1);
          parts[0].sample = cell.sample;
          parts[0].judges = std::move(cell.judges);
          for (const Node* node : cell.nodes) {
            const std::vector<int> of_split = groups_of_split(*node, groups_of);
            if (std::binary_search(of_split.begin(), of_split.end(), g)) {
              for (Cell& part : parts) {
                part.nodes.push_back(node->left);
                part.nodes.push_back(node->right);
              }
              continue;
            }
            std::vector<Cell> divided;
            for (Cell& part : parts) {
              Cell left, right;
              way.divide(*node, part.judges, left.judges, right.judges);
              way.divide(*node, part.sample, left.sample, right.sample);
              left.nodes = part.nodes;
              left.nodes.push_back(node->left);
              right.nodes = std::move(part.nodes);
              right.nodes.push_back(node->right);
              for (Cell* side : {&left, &right}) {
                if (side->judges.empty()) {
                  continue;
                }
                if (side->sample.empty()) {
                  predict_for(side->judges);  // an empty cell: as on the level above
                } else {
                  divided.push_back(std::move(*side));
                }
              }
            }
            parts = std::move(divided);
          }
          for (Cell& part : parts) {
            cells.push_back(std::move(part));
          }
        }
      };
      start.node = &root;
      start.value = prediction(start.sample);
      std::vector<Step> todo;
      todo.push_back(std::move(start));
      while (!todo.empty()) {
        Step step = std::move(todo.back());
        todo.pop_back();
        if (step.judges.empty()) {
          continue;
        }
        if (step.node->is_leaf) {
          for (int row : step.judges) {
            result.as_it_is.add(row, step.value);
          }
          continue;
        }
        for (int g : groups_of_split(*step.node, groups_of)) {
          if (std::find(step.seen.begin(), step.seen.end(), g) == step.seen.end()) {
            step.seen.push_back(g);
            if (!step.sample.empty()) {
              project(step, g);
            }
          }
        }
        for (const bool to_right : {true, false}) {
          Step side;
          side.node = to_right ? step.node->right : step.node->left;
          for (int row : step.sample) {
            if (way.right(*step.node, row) == to_right) {
              side.sample.push_back(row);
            }
          }
          for (int row : step.judges) {
            if (way.right(*step.node, row) == to_right) {
              side.judges.push_back(row);
            }
          }
          side.seen = step.seen;
          side.value = side.sample.empty() ? step.value : prediction(side.sample);
          todo.push_back(std::move(side));
        }
      }
    });
    std::vector<int> place(N, -1);
    for (std::size_t i = 0; i < result.as_it_is.rows.size(); i++) {
      place[result.as_it_is.rows[i]] = static_cast<int>(i);
    }
    for (Predictions& change : result.changes) {
      for (std::size_t i = 0; i < change.values.size(); i++) {
        change.values[i] -= result.as_it_is.values[static_cast<std::size_t>(place[change.rows[i / K]]) * K + i % K];
      }
    }
    return result;
  };
  // The trees are added up in their order, so many at a time, whatever the number of threads
  std::vector<int> counts(N, 0);
  std::vector<Sum> as_it_is(N * K);
  std::vector<std::vector<Sum>> changes(G);  // empty: no change
  const auto add_to = [K](std::vector<Sum>& sums, const Predictions& predictions) {
    for (std::size_t i = 0; i < predictions.values.size(); i++) {
      sums[static_cast<std::size_t>(predictions.rows[i / K]) * K + i % K].add(predictions.values[i]);
    }
  };
  const int num_trees = static_cast<int>(trees.size()), AT_A_TIME = 64;
  for (int begin = 0; begin < num_trees; begin += AT_A_TIME) {
    std::vector<OfTree> some(static_cast<std::size_t>(std::min(num_trees - begin, AT_A_TIME)));
    parallel_for(static_cast<int>(some.size()), num_threads, poll, [&](int k) { some[k] = of_tree(trees[begin + k]); });
    for (const OfTree& one : some) {
      add_to(as_it_is, one.as_it_is);
      for (int row : one.as_it_is.rows) {
        counts[row]++;
      }
    }
    parallel_for(static_cast<int>(G), num_threads, poll, [&](int g) {
      for (const OfTree& one : some) {
        if (!one.changes[g].rows.empty()) {
          changes[g].resize(N * K);
          add_to(changes[g], one.changes[g]);
        }
      }
    });
  }
  const auto counted = [&](std::size_t row) { return counts[row] > 0 && !is_missing(data.y[row]) && (data.weights.empty() || data.weights[row] > 0); };
  // how far the k-th number is from the response
  const auto error = [&](std::size_t row, std::size_t k) {
    return as_it_is[row * K + k].value() / counts[row] - (data.is_a_regression ? data.y[row] : data.y[row] == static_cast<double>(k + 1) ? 1 : 0);
  };
  Sum loss, weights;
  for (std::size_t row = 0; row < N; row++) {
    if (counted(row)) {
      const double weight = data.weights.empty() ? 1 : data.weights[row];
      weights.add(weight);
      for (std::size_t k = 0; k < K; k++) {
        loss.add(weight * error(row, k) * error(row, k));
      }
    }
  }
  if (!(weights.value() > 0)) {
    throw std::invalid_argument("no observation with a response is out of bag, so there is no loss");
  }
  ValuesOfGroups result;
  result.loss = loss.value() / weights.value();
  result.values.resize(G);
  parallel_for(static_cast<int>(G), num_threads, poll, [&](int g) {
    Sum rise;
    for (std::size_t row = 0; row < N && !changes[g].empty(); row++) {
      if (counted(row)) {
        for (std::size_t k = 0; k < K; k++) {
          const double change = changes[g][row * K + k].value() / counts[row];
          rise.add((data.weights.empty() ? 1 : data.weights[row]) * change * (change + 2 * error(row, k)));
        }
      }
    }
    result.values[g] = rise.value() / weights.value();
  });
  return result;
}

namespace {

// A ridge regression on what one tree has found: one column for each split and one for each feature that it splits on, with the predictions for each observation, or cluster, of the regression without it. With an intercept that is not shrunk
class TreeRegression {
 public:
  struct Entry {
    int column;
    double value;
  };
  std::vector<std::vector<Entry>> rows;  // of the columns; what is 0 is left out
  std::vector<double> weights;           // of the rows, all > 0
  std::vector<double> y;                 // K for each row
  std::vector<std::vector<int>> blocks;  // the rows that are left out together
  std::size_t K = 1, num_columns = 0;

  // What fit() finds out: the weighted means of the columns and of the K numbers
  std::vector<double> means, mean_y;

  // Before decreases() and coefficients(). The penalty is the one with which all columns predict best, each row by the regression without its block.
  void fit() {
    const std::size_t n = rows.size(), m = num_columns;
    Sum sum;
    for (double weight : weights) {
      sum.add(weight);
    }
    W = sum.value();
    means.assign(m, 0);
    mean_y.assign(K, 0);
    for (std::size_t i = 0; i < n; i++) {
      for (const Entry& entry : rows[i]) {
        means[entry.column] += weights[i] * entry.value / W;
      }
      for (std::size_t k = 0; k < K; k++) {
        mean_y[k] += weights[i] * y[i * K + k] / W;
      }
    }
    Square V(m);
    for (std::size_t i = 0; i < n; i++) {
      for (const Entry& a : rows[i]) {
        for (const Entry& b : rows[i]) {
          V(a.column, b.column) += weights[i] * a.value * b.value;
        }
      }
    }
    for (std::size_t a = 0; a < m; a++) {
      for (std::size_t b = 0; b < m; b++) {
        V(a, b) -= W * means[a] * means[b];
      }
    }
    symmetric_eigen(V, d);
    at = Square(m);
    for (std::size_t a = 0; a < m; a++) {
      d[a] = std::max(d[a], 0.0);
      for (std::size_t c = 0; c < m; c++) {
        at(c, a) = V(a, c);
      }
    }
    std::vector<double> center(m, 0);
    for (std::size_t c = 0; c < m; c++) {
      add(center, means[c], at.row(c));
    }
    U.resize(n * m);
    gamma.assign(m * K, 0);
    root.resize(n);
    std::vector<double> u(m);
    for (std::size_t i = 0; i < n; i++) {
      root[i] = std::sqrt(weights[i]);
      u.assign(m, 0);
      for (const Entry& entry : rows[i]) {
        add(u, root[i] * entry.value, at.row(entry.column));
      }
      add(u, -root[i], center.data());
      std::copy(u.begin(), u.end(), U.begin() + static_cast<std::ptrdiff_t>(i * m));
      for (std::size_t k = 0; k < K; k++) {
        const double response = root[i] * (y[i * K + k] - mean_y[k]);
        for (std::size_t a = 0; a < m; a++) {
          gamma[k * m + a] += response * u[a];
        }
      }
    }
    // the residuals, times the root of the weights, of each block without itself. False: not to be had
    const auto residuals_without = [&](double penalty, std::vector<double>& result) {
      result.resize(n * K);
      std::vector<double> scaled(m);
      for (const std::vector<int>& block : blocks) {
        const std::size_t size = block.size();
        Square left(size);
        std::vector<double> residuals(size * K);
        for (std::size_t s = 0; s < size; s++) {
          const std::size_t i = static_cast<std::size_t>(block[s]);
          const double* row = U.data() + i * m;
          for (std::size_t a = 0; a < m; a++) {
            scaled[a] = row[a] / (d[a] + penalty);
          }
          for (std::size_t t = 0; t <= s; t++) {
            const double* other = U.data() + static_cast<std::size_t>(block[t]) * m;
            double leverage = root[i] * root[block[t]] / W;
            for (std::size_t a = 0; a < m; a++) {
              leverage += scaled[a] * other[a];
            }
            left(s, t) = (s == t ? 1 : 0) - leverage;
          }
          for (std::size_t k = 0; k < K; k++) {
            double residual = root[i] * (y[i * K + k] - mean_y[k]);
            for (std::size_t a = 0; a < m; a++) {
              residual -= scaled[a] * gamma[k * m + a];
            }
            residuals[k * size + s] = residual;
          }
        }
        for (std::size_t k = 0; k < K; k++) {
          Square copy = left;
          std::vector<double> b(residuals.begin() + static_cast<std::ptrdiff_t>(k * size), residuals.begin() + static_cast<std::ptrdiff_t>((k + 1) * size));
          if (!solve_positive_definite(copy, b)) {
            return false;
          }
          for (std::size_t s = 0; s < size; s++) {
            result[static_cast<std::size_t>(block[s]) * K + k] = b[s];
          }
        }
      }
      return true;
    };
    double lowest = std::numeric_limits<double>::infinity();
    std::vector<double> residuals;
    for (int power = 20; power >= -6; power -= 2) {  // 2^20, 2^18, ..., 2^-6
      const double candidate = std::ldexp(1, power);
      if (residuals_without(candidate, residuals)) {
        const double error = sum_of(residuals, [](double value) { return value * value; });
        if (error < lowest) {
          lowest = error;
          penalty = candidate;
          best = residuals;
        }
      }
    }
  }

  // For each of the sets of columns, by how much the mean squared error, over all K numbers, is lower than that of the mean alone, if the columns that are not in the set have their mean value. Each prediction is of the regression without
  // the block of the row.
  std::vector<double> decreases(const std::vector<std::vector<int>>& sets) const {
    const std::size_t m = num_columns;
    std::vector<double> result(sets.size(), 0);
    if (best.empty()) {
      return result;
    }
    std::vector<std::vector<double>> centers;
    std::vector<std::vector<char>> in_set;
    for (const std::vector<int>& set : sets) {
      centers.emplace_back(m, 0);
      in_set.emplace_back(m, 0);
      for (int c : set) {
        add(centers.back(), means[c], at.row(c));
        in_set.back()[c] = 1;
      }
    }
    std::vector<Sum> sums(sets.size());
    std::vector<double> coefficients(m), of_entries;
    for (const std::vector<int>& block : blocks) {
      for (std::size_t k = 0; k < K; k++) {
        double intercept = 0;  // less mean_y
        coefficients.assign(gamma.begin() + static_cast<std::ptrdiff_t>(k * m), gamma.begin() + static_cast<std::ptrdiff_t>((k + 1) * m));
        for (int i : block) {
          const double residual = best[static_cast<std::size_t>(i) * K + k];
          add(coefficients, -residual, U.data() + static_cast<std::size_t>(i) * m);
          intercept -= root[i] * residual / W;
        }
        for (std::size_t a = 0; a < m; a++) {
          coefficients[a] /= d[a] + penalty;
        }
        std::vector<double> of_centers;
        for (const std::vector<double>& of_set : centers) {
          of_centers.push_back(dot(of_set.data(), coefficients));
        }
        for (int i : block) {
          of_entries.clear();
          for (const Entry& entry : rows[i]) {
            of_entries.push_back(entry.value * dot(at.row(entry.column), coefficients));
          }
          const double error = y[static_cast<std::size_t>(i) * K + k] - mean_y[k] - intercept;  // of the mean alone
          for (std::size_t s = 0; s < sets.size(); s++) {
            double change = -of_centers[s];
            for (std::size_t e = 0; e < of_entries.size(); e++) {
              change += in_set[s][rows[i][e].column] != 0 ? of_entries[e] : 0;
            }
            sums[s].add(weights[i] * change * (2 * error - change));
          }
        }
      }
    }
    for (std::size_t s = 0; s < sets.size(); s++) {
      result[s] = sums[s].value() / W;
    }
    return result;
  }

  // Those of the regression on all rows, K for each column. All 0 if there is no penalty, as if one block has all rows
  std::vector<double> coefficients() const {
    const std::size_t m = num_columns;
    std::vector<double> result(m * K, 0), shrunk(m);
    for (std::size_t k = 0; k < K && !best.empty(); k++) {
      for (std::size_t a = 0; a < m; a++) {
        shrunk[a] = gamma[k * m + a] / (d[a] + penalty);
      }
      for (std::size_t c = 0; c < m; c++) {
        result[c * K + k] = dot(at.row(c), shrunk);
      }
    }
    return result;
  }

 private:
  double W = 0, penalty = 0;
  std::vector<double> d;       // the eigenvalues of what the columns have in common
  Square at = Square(0);       // the transpose of the eigenvectors: row c has what column c is in their directions
  std::vector<double> root;    // of the weights
  std::vector<double> U;       // the rows in the directions of the eigenvectors, times this root
  std::vector<double> gamma;   // the products of U and the responses
  std::vector<double> best;    // the residuals of each block without itself, times the root; empty: not to be had

  static void add(std::vector<double>& to, double factor, const double* what) {
    for (std::size_t a = 0; a < to.size(); a++) {
      to[a] += factor * what[a];
    }
  }
  static double dot(const double* a, const std::vector<double>& b) {
    double value = 0;
    for (std::size_t j = 0; j < b.size(); j++) {
      value += a[j] * b[j];
    }
    return value;
  }
};

// The regression for a tree, and what its columns are: first the splits, then the features themselves
struct RegressionOfTree {
  struct Column {
    std::vector<int> features;
    const Node* split;       // nullptr: a feature itself. Only as long as the root is there
    double left, right;      // of a split: the values on its sides
    double mean, deviation;  // of a feature: what it is scaled with
  };
  TreeRegression regression;  // not fitted yet
  std::vector<Column> columns;
};

// With all observations, but for an honest tree without those that chose its splits
RegressionOfTree regression_of(const Tree& tree, const Node& root, const TrainingData& data, const Settings& settings, const Hooks& hooks) {
  const std::vector<int> clusters = dependent_groups(settings, data.n);
  std::vector<char> chose(static_cast<std::size_t>(data.n), 0);
  if (settings.honest) {
    std::for_each(tree.bootstrap_indices.begin(), tree.bootstrap_indices.end(), [&chose](int row) { chose[row] = 1; });
  }
  RegressionOfTree result;
  const Responses y(tree);
  TreeRegression& regression = result.regression;
  regression.K = y.K;
  std::vector<int> place(static_cast<std::size_t>(data.n), -1);
  std::vector<int> known;
  Sum total;
  for (int i = 0; i < data.n; i++) {
    if (y.counts(i) && chose[i] == 0) {
      place[i] = static_cast<int>(known.size());
      known.push_back(i);
      total.add(y.weight(i));
    }
  }
  if (known.empty()) {
    return result;
  }
  const double mean_weight = total.value() / static_cast<double>(known.size());  // so that the penalties mean the same whatever the unit of the weights is
  std::vector<std::vector<int>> of_cluster(clusters.empty() ? 0 : num_groups(clusters));
  for (std::size_t i = 0; i < known.size(); i++) {
    const int row = known[i];
    regression.weights.push_back(y.weight(row) / mean_weight);
    if (tree.is_a_regression) {
      regression.y.push_back(tree.responses()[row]);
    } else {
      for (std::size_t k = 0; k < y.K; k++) {
        regression.y.push_back(tree.responses()[row] == static_cast<double>(k + 1) ? 1 : 0);
      }
    }
    if (clusters.empty()) {
      regression.blocks.push_back({static_cast<int>(i)});
    } else {
      of_cluster[clusters[row]].push_back(static_cast<int>(i));
    }
  }
  std::copy_if(of_cluster.begin(), of_cluster.end(), std::back_inserter(regression.blocks), [](const std::vector<int>& block) { return !block.empty(); });
  regression.rows.resize(known.size());
  std::vector<char> is_used(static_cast<std::size_t>(data.p), 0);
  const auto new_column = [&](RegressionOfTree::Column column) {
    result.columns.push_back(std::move(column));
    return static_cast<int>(regression.num_columns++);
  };
  Way way(data, hooks);
  struct Step {
    const Node* node;
    std::vector<int> sample, all;
  };
  std::vector<Step> todo;
  todo.push_back(Step{&root, sample_of_leaves(tree, settings), known});
  while (!todo.empty()) {
    const Step step = std::move(todo.back());
    todo.pop_back();
    if (step.node->is_leaf) {
      continue;
    }
    Step left{step.node->left, {}, {}}, right{step.node->right, {}, {}};
    way.divide(*step.node, step.sample, left.sample, right.sample);
    way.divide(*step.node, step.all, left.all, right.all);
    const double on_left = y.sums(left.sample)[y.K], on_right = y.sums(right.sample)[y.K];
    if (on_left > 0 && on_right > 0) {
      const double value_left = std::sqrt(on_right / on_left), value_right = -std::sqrt(on_left / on_right);
      const int column = new_column({features_of(*step.node), step.node, value_left, value_right, MISSING, MISSING});
      for (int row : left.all) {
        regression.rows[place[row]].push_back({column, value_left});
      }
      for (int row : right.all) {
        regression.rows[place[row]].push_back({column, value_right});
      }
      for (int j : features_of(*step.node)) {
        is_used[j] = 1;
      }
    }
    todo.push_back(std::move(right));
    todo.push_back(std::move(left));
  }
  // the features themselves, with the mean 0 and the variance 1
  for (int j = 0; j < data.p; j++) {
    if (is_used[j] == 0 || data.is_grouped(j)) {
      continue;
    }
    Sum sum, weight, squares;
    for (std::size_t i = 0; i < known.size(); i++) {
      const double x = data.X(known[i], j);
      if (!is_missing(x)) {
        sum.add(regression.weights[i] * x);
        weight.add(regression.weights[i]);
      }
    }
    const double mean = sum.value() / weight.value();
    for (std::size_t i = 0; i < known.size(); i++) {
      const double x = data.X(known[i], j);
      squares.add(is_missing(x) ? 0 : regression.weights[i] * (x - mean) * (x - mean));
    }
    const double deviation = std::sqrt(squares.value() / static_cast<double>(known.size()));
    if (!(deviation > 0) || !std::isfinite(deviation)) {
      continue;
    }
    const int column = new_column({{j}, nullptr, MISSING, MISSING, mean, deviation});
    for (std::size_t i = 0; i < known.size(); i++) {
      const double x = data.X(known[i], j);
      if (!is_missing(x)) {  // a missing value counts as the mean
        regression.rows[i].push_back({column, (x - mean) / deviation});
      }
    }
  }
  return result;
}

}  // namespace

ForestModel::ValuesOfGroups ForestModel::regression_decreases(const std::vector<std::vector<int>>& groups, int num_threads, const Poll& poll) {
  const Hooks hooks = this->hooks();
  const std::size_t G = groups.size();
  const std::vector<std::vector<int>> groups_of = groups_of_features(groups, p());
  std::vector<std::vector<double>> of_trees(forest_.num_trees);  // empty: not completed
  parallel_for(forest_.num_trees, num_threads, poll, [&](int t) {
    if (!completed(t)) {
      return;
    }
    std::vector<std::vector<int>> sets(G);
    TreeRegression regression;
    with_nodes(t, [&](Node& root) {
      RegressionOfTree of_tree = regression_of(*forest_.trees[t], root, forest_.data, settings_, hooks);
      for (std::size_t c = 0; c < of_tree.columns.size(); c++) {
        for (int g : groups_with(of_tree.columns[c].features, groups_of)) {
          sets[g].push_back(static_cast<int>(c));
        }
      }
      regression = std::move(of_tree.regression);
    });
    of_trees[t].assign(G, 0);
    if (regression.num_columns > 0) {
      regression.fit();
      of_trees[t] = regression.decreases(sets);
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
    result.values.push_back(mean_of(values));
  }
  return result;
}

namespace {

// The regression for a tree, ready for new rows
struct LocalTree {
  const Node* root = nullptr;
  std::vector<int> column_of;       // of each node by its id, -1: none
  std::vector<int> player_of;       // of each column
  std::vector<double> left, right;  // of each column and output, what an observation on this side of the split gets. For a feature itself, `right` is the coefficient
  std::vector<int> features;        // that are columns themselves, the last ones
  std::vector<double> means, deviations;
  std::vector<double> start;  // players x outputs: what an observation gets for which all columns are 0
  std::vector<double> baseline;
};

}  // namespace

// The nodes of the trees stay in memory, as for SHAP values
LocalImportance ForestModel::regression_contributions(const double* X, int n_star, int num_classes, int num_threads, const Poll& poll) {
  const TrainingData& data = forest_.data;
  const Hooks hooks = this->hooks();
  if ((num_classes == 0) != data.is_a_regression) {
    throw std::invalid_argument("Local MDI+: the number of classes must be 0 for a regression, and only then");
  }
  const std::vector<std::vector<int>> players = original_columns(data), players_of = groups_of_features(players, p());
  LocalImportance result;
  result.num_players = static_cast<int>(players.size());
  result.num_outputs = std::max(1, num_classes);
  const std::size_t P = players.size(), K = static_cast<std::size_t>(result.num_outputs), width = P * K, num_features = static_cast<std::size_t>(p());
  std::vector<int> trees;
  for (int t = 0; t < num_trees(); t++) {
    if (completed(t)) {
      trees.push_back(t);
    }
  }
  if (trees.empty()) {
    throw std::invalid_argument("there is no completed tree yet");
  }
  const auto prepare = [&](int t) {
    const Tree& tree = this->tree(t);
    if (tree.is_a_regression != data.is_a_regression) {
      throw std::invalid_argument("Local MDI+: a prepare_tree_script has made regression trees for a classification, or the other way round");
    }
    LocalTree local;
    local.root = tree.root;
    RegressionOfTree of_tree = regression_of(tree, *tree.root, data, settings_, hooks);
    TreeRegression& regression = of_tree.regression;
    if (regression.rows.empty()) {
      throw std::invalid_argument("Local MDI+: a tree has no observation with a known response and a weight");
    }
    if (regression.K > K) {
      throw std::invalid_argument("Local MDI+: the responses have more classes than " + std::to_string(K));
    }
    regression.fit();
    const std::vector<double> coefficients = regression.coefficients();
    local.start.assign(width, 0);
    local.baseline = regression.mean_y;
    local.baseline.resize(K, 0);  // the last classes may not be there
    for (std::size_t c = 0; c < of_tree.columns.size(); c++) {
      const RegressionOfTree::Column& column = of_tree.columns[c];
      const std::vector<int> with = groups_with(column.features, players_of);
      if (with.size() != 1) {
        throw std::invalid_argument("a split on several columns of the data belongs to none of them, so there is no Local MDI+ for forests with such custom splits");
      }
      local.player_of.push_back(with[0]);
      if (column.split != nullptr) {
        const std::size_t id = static_cast<std::size_t>(column.split->id);
        local.column_of.resize(std::max(local.column_of.size(), id + 1), -1);
        local.column_of[id] = static_cast<int>(c);
      } else {
        local.features.push_back(column.features[0]);
        local.means.push_back(column.mean);
        local.deviations.push_back(column.deviation);
      }
      for (std::size_t k = 0; k < K; k++) {
        const double coefficient = k < regression.K ? coefficients[c * regression.K + k] : 0;
        local.left.push_back(column.split != nullptr ? column.left * coefficient : 0);
        local.right.push_back(column.split != nullptr ? column.right * coefficient : coefficient);
        local.start[k * P + with[0]] -= regression.means[c] * coefficient;
      }
    }
    return local;
  };
  const auto explain = [&](const LocalTree& local, const double* x, double* to) {
    const auto add = [&](std::size_t c, const std::vector<double>& values, double factor) {
      for (std::size_t k = 0; k < K; k++) {
        to[k * P + local.player_of[c]] += factor * values[c * K + k];
      }
    };
    for (std::size_t w = 0; w < width; w++) {
      to[w] += local.start[w];
    }
    for (const Node* node = local.root; !node->is_leaf;) {
      const Node* next = next_node(*node, x, data.p, hooks);
      const std::size_t id = static_cast<std::size_t>(node->id);
      if (id < local.column_of.size() && local.column_of[id] >= 0) {
        add(static_cast<std::size_t>(local.column_of[id]), next == node->right ? local.right : local.left, 1);
      }
      node = next;
    }
    const std::size_t num_splits = local.player_of.size() - local.features.size();
    for (std::size_t f = 0; f < local.features.size(); f++) {
      const double value = x[local.features[f]];
      if (std::isinf(value)) {
        throw std::invalid_argument("Local MDI+ has a linear effect of each feature, which is infinite for an infinite value. Take a large number instead, or NA if it is unknown");
      }
      if (!is_missing(value)) {  // a missing value counts as the mean
        add(num_splits + f, local.right, (value - local.means[f]) / local.deviations[f]);
      }
    }
  };
  std::vector<double> sums(width * n_star, 0);  // row by row
  std::vector<Sum> baseline(K);
  // Some trees at a time, always added in the same order
  const std::size_t TOGETHER = 16;
  const int BLOCK_SIZE = 64;
  for (std::size_t first = 0; first < trees.size(); first += TOGETHER) {
    std::vector<LocalTree> prepared(std::min(TOGETHER, trees.size() - first));
    parallel_for(static_cast<int>(prepared.size()), num_threads, poll, [&](int t) { prepared[t] = prepare(trees[first + t]); });
    for (const LocalTree& local : prepared) {
      for (std::size_t k = 0; k < K; k++) {
        baseline[k].add(local.baseline[k]);
      }
    }
    parallel_for((n_star + BLOCK_SIZE - 1) / BLOCK_SIZE, num_threads, poll, [&](int b) {
      std::vector<double> x(num_features);
      for (int i = b * BLOCK_SIZE; i < std::min(n_star, (b + 1) * BLOCK_SIZE); i++) {
        for (std::size_t j = 0; j < num_features; j++) {
          x[j] = X[j * n_star + i];
        }
        for (const LocalTree& local : prepared) {
          explain(local, x.data(), sums.data() + static_cast<std::size_t>(i) * width);
        }
      }
    });
  }
  const double num = static_cast<double>(trees.size());
  for (const Sum& sum : baseline) {
    result.baseline.push_back(sum.value() / num);
  }
  result.values.resize(sums.size());
  for (int i = 0; i < n_star; i++) {
    for (std::size_t w = 0; w < width; w++) {
      result.values[w * n_star + i] = sums[static_cast<std::size_t>(i) * width + w] / num;
    }
  }
  return result;
}

LocalImportance local_mdi_plus(ForestModel& model, const double* X, int n_star, int num_classes, int num_threads, const Poll& poll) {
  return model.regression_contributions(X, n_star, num_classes, num_threads, poll);
}

namespace {

// How much features go together: the largest absolute rank correlation (Spearman) between one of the first and one of the others. A factor whose levels are split in groups counts as a 0 or 1 for each level. An
// observation without one of the two values is left out, and the ranks are those among all observations.
class RankCorrelations {
 public:
  RankCorrelations(const TrainingData& data, int num_threads, const Poll& poll) : columns_(data.p) {
    ForestModel::parallel_for(data.p, num_threads, poll, [&](int j) {
      const double* x = data.X.col(j).data();
      const std::vector<double> values(x, x + data.n);
      if (!data.is_grouped(j)) {
        columns_[j].push_back(ranks(values));
        return;
      }
      for (std::size_t level = 1; level <= data.levels[j].size(); level++) {
        std::vector<double> is_level;
        for (double value : values) {
          is_level.push_back(is_missing(value) ? MISSING : value == static_cast<double>(level) ? 1 : 0);
        }
        columns_[j].push_back(ranks(is_level));
      }
    });
  }
  double largest(int j, int k) const {
    double result = 0;
    for (const std::vector<double>& a : columns_[j]) {
      for (const std::vector<double>& b : columns_[k]) {
        result = std::max(result, std::abs(correlation(a, b)));
      }
    }
    return result;
  }

 private:
  std::vector<std::vector<std::vector<double>>> columns_;  // of each feature, one or one for each level

  static std::vector<double> ranks(const std::vector<double>& values) {
    std::vector<int> order;
    for (std::size_t i = 0; i < values.size(); i++) {
      if (!is_missing(values[i])) {
        order.push_back(static_cast<int>(i));
      }
    }
    std::sort(order.begin(), order.end(), [&](int a, int b) { return values[a] < values[b]; });
    std::vector<double> result(values.size(), MISSING);
    for (std::size_t begin = 0, end; begin < order.size(); begin = end) {
      for (end = begin; end < order.size() && values[order[end]] == values[order[begin]]; end++) {
      }
      for (std::size_t k = begin; k < end; k++) {
        result[order[k]] = static_cast<double>(begin + end) / 2;  // ties share the middle one
      }
    }
    return result;
  }
  static double correlation(const std::vector<double>& a, const std::vector<double>& b) {
    Sum sum_a, sum_b, products, squares_a, squares_b;
    int num = 0;
    const auto both = [&](std::size_t i) { return !is_missing(a[i]) && !is_missing(b[i]); };
    for (std::size_t i = 0; i < a.size(); i++) {
      if (both(i)) {
        sum_a.add(a[i]);
        sum_b.add(b[i]);
        num++;
      }
    }
    const double mean_a = sum_a.value() / std::max(num, 1), mean_b = sum_b.value() / std::max(num, 1);
    for (std::size_t i = 0; i < a.size(); i++) {
      if (both(i)) {
        products.add((a[i] - mean_a) * (b[i] - mean_b));
        squares_a.add((a[i] - mean_a) * (a[i] - mean_a));
        squares_b.add((b[i] - mean_b) * (b[i] - mean_b));
      }
    }
    const double scale = std::sqrt(squares_a.value()) * std::sqrt(squares_b.value());
    return scale > 0 ? products.value() / scale : 0;  // a constant goes with nothing
  }
};

}  // namespace

ForestModel::ValuesOfGroups ForestModel::conditionally_permuted_losses(const ImportanceOptions& options, std::int64_t seed, int num_threads, const Poll& poll) {
  const Hooks hooks = this->hooks();
  const TrainingData& data = forest_.data;
  const std::vector<std::vector<int>>& groups = options.groups;
  const std::size_t G = groups.size(), width = static_cast<std::size_t>(p()), R = static_cast<std::size_t>(options.num_permutations);
  ValuesOfGroups result;
  result.loss = permuted_losses({}, {}, num_threads, poll).loss;  // of the forest as it is
  const int num_values = num_outputs();
  const std::vector<std::vector<int>> groups_of = groups_of_features(groups, p());
  // For each group the features that go with it. All levels of a factor go together.
  std::vector<std::vector<char>> goes_with(G);
  {
    const RankCorrelations correlations(data, num_threads, poll);
    std::vector<std::vector<int>> columns = data.feature_groups;
    for (int j = 0; data.feature_groups.empty() && j < p(); j++) {
      columns.push_back({j});
    }
    parallel_for(static_cast<int>(G), num_threads, poll, [&](int g) {
      goes_with[g].assign(width, 0);
      for (const std::vector<int>& others : columns) {
        double largest = 0;
        for (int j : groups[g]) {
          for (int k : others) {
            largest = std::max(largest, correlations.largest(j, k));
          }
        }
        for (int k : others) {
          goes_with[g][k] = largest >= options.min_correlation ? 1 : 0;
        }
      }
      for (int j : groups[g]) {
        goes_with[g][j] = 0;
      }
    });
  }
  const std::vector<std::int64_t> seeds = yarf::tree_seeds(seed ^ 0x434F4E444954494FLL, forest_.num_trees);  // "CONDITIO"
  std::vector<std::vector<double>> of_trees(forest_.num_trees);                                               // empty: the tree tells nothing
  parallel_for(forest_.num_trees, num_threads, poll, [&](int t) {
    if (!completed(t)) {
      return;
    }
    const std::vector<char>& is_oob = forest_.trees[t]->is_oob;
    std::vector<int> judges;
    Sum weights;
    const auto weight_of = [&](int row) { return hooks.oob_cost != nullptr || data.weights.empty() ? 1 : data.weights[row]; };
    for (int i = 0; i < n(); i++) {
      if (is_oob[i] && (hooks.oob_cost != nullptr || (!is_missing(data.y[i]) && weight_of(i) > 0))) {
        judges.push_back(i);
        weights.add(weight_of(i));
      }
    }
    if (judges.empty()) {
      return;
    }
    // With custom predictions in the leaves any feature can matter, not only those on the way
    const bool any_matters = hooks.leaf_predict != nullptr;
    std::vector<const Node*> level_order;  // the splits, those near the root first
    std::vector<std::vector<int>> of_split;
    std::vector<char> used(G, any_matters ? 1 : 0);
    std::vector<std::vector<int>> donors(G);  // for each group, permutation and judge the observation whose values it gets
    with_nodes(t, [&](Node& root) {
      Way way(data, hooks);
      level_order.push_back(&root);
      for (std::size_t k = 0; k < level_order.size(); k++) {
        const Node* node = level_order[k];
        of_split.push_back(node->is_leaf ? std::vector<int>() : groups_of_split(*node, groups_of));
        for (int g : of_split.back()) {
          used[g] = 1;
        }
        if (!node->is_leaf) {
          level_order.push_back(node->left);
          level_order.push_back(node->right);
        }
      }
      std::vector<int> place(static_cast<std::size_t>(n()));
      for (std::size_t i = 0; i < judges.size(); i++) {
        place[judges[i]] = static_cast<int>(i);
      }
      for (std::size_t g = 0; g < G; g++) {
        if (!used[g] || groups[g].empty()) {
          continue;
        }
        const std::size_t smallest = static_cast<std::size_t>(options.min_cell_size);
        std::vector<std::vector<int>> open(1, judges), closed, next;  // the cells that can still be divided, and the others
        for (std::size_t k = 0; k < level_order.size() && !open.empty(); k++) {
          const Node& node = *level_order[k];
          if (node.is_leaf || std::binary_search(of_split[k].begin(), of_split[k].end(), static_cast<int>(g))) {
            continue;
          }
          const std::vector<int> features = features_of(node);
          if (std::none_of(features.begin(), features.end(), [&](int j) { return goes_with[g][j] != 0; })) {
            continue;
          }
          next.clear();
          for (std::vector<int>& cell : open) {
            std::vector<int> left, right;
            if (cell.size() >= 2 * smallest) {
              way.divide(node, cell, left, right);
            } else {
              closed.push_back(std::move(cell));
              continue;
            }
            if (left.size() < smallest || right.size() < smallest) {
              next.push_back(std::move(cell));
            } else {
              next.push_back(std::move(left));
              next.push_back(std::move(right));
            }
          }
          open.swap(next);
        }
        closed.insert(closed.end(), std::make_move_iterator(open.begin()), std::make_move_iterator(open.end()));
        Random rng = sampling_rng(seeds[t]);
        donors[g].resize(R * judges.size());
        for (std::size_t r = 0; r < R; r++) {
          for (const std::vector<int>& cell : closed) {
            std::vector<int> permuted = cell;
            rng.shuffle(permuted);
            for (std::size_t i = 0; i < cell.size(); i++) {
              donors[g][r * judges.size() + static_cast<std::size_t>(place[cell[i]])] = permuted[i];
            }
          }
        }
      }
    });
    const bool plain = hooks.aggregation == nullptr && hooks.leaf_predict == nullptr && hooks.oob_cost == nullptr && num_values == 1;
    if (!plain) {
      restore_nodes(t);
    }
    std::vector<double> x(width), y_hat(num_values), of_loss;
    const auto loss = [&](std::uint32_t leaf, int row) {
      if (plain) {
        const double error = flat_[t].y_preds[leaf] - data.y[row];
        return data.is_a_regression ? error * error : error == 0 ? 0 : 1;
      }
      const Node& node = *forest_.trees[t]->nodes[leaf];
      outputs_of(node, x.data(), hooks, num_values, y_hat.data());
      TreesOfRow alone;
      alone.y_hats = y_hat;
      alone.trees.push_back(t);
      alone.leaves.push_back(&node);
      return loss_of(alone, num_values, x.data(), row, hooks, of_loss);
    };
    std::vector<Sum> rises(G);
    std::vector<char> on_way(G);
    for (std::size_t i = 0; i < judges.size(); i++) {
      const int row = judges[i];
      for (std::size_t j = 0; j < width; j++) {
        x[j] = data.X(row, static_cast<Eigen::Index>(j));
      }
      on_way.assign(G, any_matters ? 1 : 0);
      const std::uint32_t leaf = walk(t, x.data(), hooks, [&](int j) {
        for (int g : groups_of[j]) {
          on_way[g] = 1;
        }
      });
      const double as_it_is = loss(leaf, row);
      for (std::size_t g = 0; g < G; g++) {
        if (!on_way[g] || donors[g].empty()) {
          continue;
        }
        for (std::size_t r = 0; r < R; r++) {
          const int donor = donors[g][r * judges.size() + i];
          if (donor == row) {
            continue;
          }
          for (int j : groups[g]) {
            x[static_cast<std::size_t>(j)] = data.X(donor, j);
          }
          const std::uint32_t other = walk(t, x.data(), hooks, [](int) {});
          if (other != leaf || any_matters) {
            rises[g].add(weight_of(row) * (loss(other, row) - as_it_is) / static_cast<double>(R));
          }
        }
        for (int j : groups[g]) {
          x[static_cast<std::size_t>(j)] = data.X(row, j);
        }
      }
    }
    for (const Sum& rise : rises) {
      of_trees[t].push_back(rise.value() / weights.value());
    }
  });
  for (std::size_t g = 0; g < G; g++) {
    std::vector<double> values;
    for (const std::vector<double>& of_tree : of_trees) {
      if (!of_tree.empty()) {
        values.push_back(of_tree[g]);
      }
    }
    result.values.push_back(mean_of(values));
  }
  return result;
}

// the squared error of the forest as it is, out of bag: of the numbers or of the class probabilities
double ForestModel::squared_error_out_of_bag(int num_threads, const Poll& poll) {
  const TrainingData& data = forest_.data;
  if (!data.is_a_regression) {
    return oob_probabilities(*this, num_classes_of(data.y.data(), n()), nullptr, num_threads, poll).brier_score;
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
std::unique_ptr<ForestModel> ForestModel::on_rows(const std::vector<int>& rows, int num_trees, std::int64_t seed, const std::vector<double>& feature_weights) const {
  const bool any_other = std::any_of(forest_.trees.begin(), forest_.trees.end(), [](const std::unique_ptr<Tree>& tree) { return !tree->other_indices.empty(); });
  if (settings_.sample_size <= 0 || (any_other && !settings_.honest && hooks().prepare_tree == nullptr)) {
    throw std::invalid_argument("the samples or other indices of the trees were given, so no forest can be built on a part of the observations");
  }
  if (settings_.block_length > 0 || settings_.oob_gap > 0) {
    throw std::invalid_argument("'blocks' and 'oob_gap' are for observations that follow each other, so no forest can be built on a part of them. With 'clusters' made of blocks, and no 'oob_gap', it can: see the section on time series in ?YARF");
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
  data.levels = all.levels;
  Settings settings = settings_;
  settings.stop_at_convergence = false;
  settings.max_seconds = 0;  // as many trees as asked for
  settings.row_numbers.clear();
  if (!feature_weights.empty()) {
    settings.feature_weights = feature_weights;
    const int num_drawn = static_cast<int>(std::count_if(feature_weights.begin(), feature_weights.end(), [](double weight) { return weight > 0; }));
    settings.mtry = std::min(settings.mtry, std::max(1, num_drawn));
  }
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
  settings.sample_size = std::max(settings_.honest ? 2 : 1, static_cast<int>(static_cast<double>(settings_.sample_size) * data.n / all.n + 0.5));
  std::unique_ptr<ForestModel> model(new ForestModel(std::move(data), settings, {}, {}, yarf::tree_seeds(seed, num_trees), seed));
  const Hooks same = hooks();
  model->set_hooks([&same](Hooks& own) { own = same; });
  return model;
}

std::unique_ptr<ForestModel> ForestModel::prepare_on_rows(const std::vector<int>& rows, const std::vector<double>& feature_weights, int num_trees, std::int64_t seed) const {
  if (pruned_by_hand_) {
    throw std::invalid_argument("the trees were pruned by a function of your own, which new trees would not be. So they cannot be compared");
  }
  return on_rows(rows, num_trees, seed, feature_weights);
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
    case ImportanceType::SOBOL: return projected_losses(options.groups, num_threads, poll);
    case ImportanceType::MDI_PLUS: return regression_decreases(options.groups, num_threads, poll);
    case ImportanceType::CONDITIONAL: return conditionally_permuted_losses(options, seed, num_threads, poll);
  }
  throw std::logic_error("no such type of importance");
}

// The standard errors are from subsampling (Ishwaran and Lu 2019, Standard errors and confidence intervals for variable importance in random forest regression, classification,
// and survival, https://doi.org/10.1002/sim.7803): if the variance of the importance falls as 1 / n, that among forests of b of the n observations, drawn without replacement, is
// 1 / b - 1 / n times a constant, so b / (n - b) times it is the variance for n. A bootstrap would not do: observations that are drawn twice are in bag and out of bag at once.
Importance ForestModel::importance_of_groups(const ImportanceOptions& options, int num_threads, const Poll& poll) {
  const bool of_impurity = options.type == ImportanceType::IMPURITY || options.type == ImportanceType::IMPURITY_OOB || options.type == ImportanceType::MDI_PLUS;
  const bool squared = of_impurity || options.type == ImportanceType::SOBOL;
  const std::vector<std::vector<int>>& groups = options.groups;
  const ValuesOfGroups all = values_of_groups(options, options.seed, num_threads, poll);
  Importance result;
  result.loss = of_impurity ? squared_error_out_of_bag(num_threads, poll) : all.loss;
  result.unit = has_oob_cost() && !squared ? "average custom cost" : forest_.data.is_a_regression ? "mean squared error" : squared ? "Brier score" : "misclassification rate";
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
    complete.groups = original_columns(data);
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
  const bool conditional = options.type == ImportanceType::CONDITIONAL;
  if (!conditional && (!is_missing(options.min_correlation) || options.min_cell_size != 0)) {
    throw std::invalid_argument("importance: min_correlation and min_cell_size have an effect only for the conditional permutation");
  }
  complete.min_correlation = is_missing(options.min_correlation) ? DEFAULT_MIN_CORRELATION : options.min_correlation;
  complete.min_cell_size = options.min_cell_size == 0 ? DEFAULT_MIN_CELL_SIZE : options.min_cell_size;
  if (!(complete.min_correlation >= 0 && complete.min_correlation <= 1) || complete.min_cell_size < 1) {
    throw std::invalid_argument("importance: min_correlation must be between 0 and 1, and min_cell_size at least 1");
  }
  Importance result = model.importance_of_groups(complete, num_threads, poll);
  std::stable_sort(result.groups.begin(), result.groups.end(), [](const Importance::Group& a, const Importance::Group& b) {
    return a.value > b.value || (is_missing(b.value) && !is_missing(a.value));
  });
  return result;
}

}  // namespace yarf
