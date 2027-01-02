// ForestModel: threads, rounds of trees, convergence, predictions, queries and saving. See yarf_forest.h.
#include "yarf_forest.h"

#include "yarf_options.h"

#include "yarf_bytes.h"
#include "yarf_honest.h"
#include "yarf_javascript.h"
#include "yarf_leaves.h"
#include "yarf_oob_gap.h"

#include <array>
#include <chrono>
#include <numeric>

namespace yarf {

namespace {

const int BLOCK = 256;  // rows predicted at a time

const int MIN_TREES_TO_CONVERGE = 30;   // with fewer, the variance between trees is not known well
const int NUM_REPLICATES = 1 + 50;      // the forest and its resamples

double weight_of(const TrainingData& data, int i) { return data.weights.empty() ? 1 : data.weights[i]; }

double now_ms() {
  return static_cast<double>(
      std::chrono::duration_cast<std::chrono::milliseconds>(std::chrono::system_clock::now().time_since_epoch()).count());
}

// all nodes under (and with) a node: parents before daughters, left before right
template <class Visit>
void visit_nodes(Node* root, Visit visit) {
  std::vector<Node*> todo(1, root);
  while (!todo.empty()) {
    Node* node = todo.back();
    todo.pop_back();
    visit(*node);
    if (!node->is_leaf) {
      todo.push_back(node->right);
      todo.push_back(node->left);
    }
  }
}

int num_blocks(int n) { return (n + BLOCK - 1) / BLOCK; }

// the rows of a block of a column-major matrix, one after the other
void copy_rows(const double* X, int n, int p, int begin, int end, std::vector<double>& rows) {
  rows.resize(static_cast<std::size_t>(end - begin) * p);
  for (int j = 0; j < p; j++) {
    const double* column = X + static_cast<std::size_t>(j) * n;
    for (int i = begin; i < end; i++) {
      rows[static_cast<std::size_t>(i - begin) * p + j] = column[i];
    }
  }
}

}  // namespace

ReplicateLimits replicate_limits;

namespace {
const std::uint32_t ON_MISSING = 0x80000000u;  // the highest bit of FlatTree::sizes
}  // namespace

// The mean as Apache Commons Math computes it: with a second pass that corrects the rounding of the first
double commons_mean(const double* values, int n) {
  double sum = 0;
  for (int i = 0; i < n; i++) {
    sum += values[i];
  }
  const double mean = sum / n;
  double correction = 0;
  for (int i = 0; i < n; i++) {
    correction += values[i] - mean;
  }
  return mean + correction / n;
}

ForestModel::ForestModel(TrainingData data, const Settings& settings, std::vector<std::vector<int>> bootstrap_indices,
                         std::vector<std::vector<int>> other_indices, const std::vector<std::int64_t>& tree_seeds,
                         std::int64_t seed)
    : settings_(settings), seed_(seed), tree_seeds_(tree_seeds) {
  forest_.data = std::move(data);
  check_settings();
  const bool given = settings_.sample_size <= 0;
  if (!settings_.clusters.empty()) {
    check_groups(settings_.clusters, forest_.data.n, "a cluster");
  }
  check_oob_gap(settings_, forest_.data.n);
  if (!given) {
    sampler_.reset(new Sampler(forest_.data, settings_));
  }
  forest_.num_trees = static_cast<int>(given ? bootstrap_indices.size() : tree_seeds_.size());
  const TrainingData& d = forest_.data;
  std::vector<double> ys(d.y.data(), d.y.data() + d.y.size());
  if (!d.weights.empty()) {
    check_weights(d.weights, d.n, "the weights");
  }
  set_growing_weights();
  const std::vector<double>& weights = d.class_weights.empty() ? d.weights : d.growing_weights;
  if (weights.empty()) {
    forest_.data.null_model_cost = d.is_a_regression ? sum_sq_err(ys) : gini(ys);
  } else {
    forest_.data.null_model_cost = d.is_a_regression ? weighted_sum_sq_err(ys, weights) : weighted_gini(ys, weights);
  }
  for (int t = 0; t < forest_.num_trees; t++) {
    std::unique_ptr<Tree> tree(new Tree());
    tree->tree_num = t;
    tree->data = &forest_.data;
    tree->rng.set_seed(tree_seeds[t]);
    tree->is_a_regression = d.is_a_regression;
    tree->null_model_cost = d.null_model_cost;
    if (!other_indices.empty()) {
      tree->other_indices = std::move(other_indices[t]);
    }
    if (given) {
      tree->bootstrap_indices = std::move(bootstrap_indices[t]);
      divide_sample(*tree);
      check_samples(*tree);
    }
    forest_.trees.push_back(std::move(tree));
  }
  flat_.resize(forest_.num_trees);
  oob_of_trees_.resize(forest_.num_trees);
  given_.resize(forest_.num_trees);
  dropped_.reset(new std::atomic<bool>[forest_.num_trees]);
  for (int t = 0; t < forest_.num_trees; t++) {
    dropped_[t] = false;
  }
  node_mutexes_.reset(new std::mutex[forest_.num_trees]);
}

void ForestModel::check_settings() const {
  const std::size_t p = static_cast<std::size_t>(this->p());
  if (!forest_.data.levels.empty()) {
    if (forest_.data.levels.size() != static_cast<std::size_t>(forest_.data.p)) {
      throw std::invalid_argument("there must be levels, or none, for each feature");
    }
    for (int j = 0; j < forest_.data.p; j++) {
      const double num = static_cast<double>(forest_.data.levels[j].size());
      for (int i = 0; i < forest_.data.n && num > 0; i++) {
        const double x = forest_.data.X(i, j);
        if (!is_missing(x) && !(x >= 0 && x <= num && x == std::floor(x))) {
          throw std::invalid_argument("feature " + std::to_string(j + 1) + " has a value that is none of its levels");
        }
      }
    }
  }
  if (settings_.honest) {
    check_honest_settings(settings_);
  }
  if (settings_.max_depth < 0 || settings_.min_leaf_size < 1) {
    throw std::invalid_argument("max_depth must not be negative, and min_leaf_size at least 1");
  }
  const std::vector<int>& numbers = settings_.row_numbers;
  if (!numbers.empty() && (numbers.size() != static_cast<std::size_t>(n()) || numbers.front() < 0 || std::adjacent_find(numbers.begin(), numbers.end(), std::greater_equal<int>()) != numbers.end())) {
    throw std::invalid_argument("the numbers of the rows must be ascending and not negative, one for each");
  }
  const std::vector<int>& always = settings_.always_try;
  for (std::size_t k = 0; k < always.size(); k++) {
    if (always[k] < 0 || static_cast<std::size_t>(always[k]) >= p || (k > 0 && always[k] <= always[k - 1])) {
      throw std::invalid_argument("the features that are always tried must exist and be in ascending order");
    }
  }
  const std::vector<double>& weights = settings_.feature_weights;
  if (!weights.empty()) {
    if (weights.size() != p || !std::all_of(weights.begin(), weights.end(), [](double weight) { return std::isfinite(weight) && weight >= 0; })) {
      throw std::invalid_argument("the feature weights must be a finite number for each feature, and not negative");
    }
    if (always.empty() && std::none_of(weights.begin(), weights.end(), [](double weight) { return weight > 0; })) {
      throw std::invalid_argument("the feature weights must not all be 0");
    }
  }
}

double ForestModel::class_weight_of(int row) const {
  const TrainingData& d = forest_.data;
  return is_missing(d.y[row]) ? 1 : d.class_weights[static_cast<std::size_t>(d.y[row]) - 1];
}

double ForestModel::observation_weight(const Tree& tree, int row) const {
  const TrainingData& d = forest_.data;
  if (tree.weights.empty()) {
    return weight_of(d, row);
  }
  return d.class_weights.empty() ? tree.weights[row] : tree.weights[row] / class_weight_of(row);
}

// from the weights of the observations and of the classes
void ForestModel::set_growing_weights() {
  TrainingData& d = forest_.data;
  d.growing_weights.clear();
  if (d.class_weights.empty()) {
    return;
  }
  const double num_classes = static_cast<double>(d.class_weights.size());
  if (d.is_a_regression || !std::all_of(d.class_weights.begin(), d.class_weights.end(), [](double weight) { return std::isfinite(weight) && weight > 0; })) {
    throw std::invalid_argument("class weights are for a classification, and must be finite and positive");
  }
  if (std::any_of(d.y.data(), d.y.data() + d.n, [num_classes](double y) { return !is_missing(y) && !(y >= 1 && y <= num_classes); })) {
    throw std::invalid_argument("there must be a class weight for each class");
  }
  for (int i = 0; i < d.n; i++) {
    d.growing_weights.push_back(weight_of(d, i) * class_weight_of(i));
  }
  check_weights(d.growing_weights, d.n, "the weights of the observations times those of their classes");
}

double ForestModel::null_model_cost(const Tree& tree) const {
  const std::vector<double> ys(tree.responses(), tree.responses() + n());
  const std::vector<double>* weights = tree.row_weights();
  if (weights == nullptr) {
    return tree.is_a_regression ? sum_sq_err(ys) : gini(ys);
  }
  return tree.is_a_regression ? weighted_sum_sq_err(ys, *weights) : weighted_gini(ys, *weights);
}

void ForestModel::draw_sample(Tree& tree) const {
  if (sampler_ != nullptr && tree.bootstrap_indices.empty()) {
    tree.bootstrap_indices = sampler_->draw(tree_seeds_[tree.tree_num]);
    divide_sample(tree);
    check_samples(tree);
  }
}

void ForestModel::divide_sample(Tree& tree) const {
  if (settings_.honest && tree.other_indices.empty() && !tree.bootstrap_indices.empty()) {
    HonestHalves halves = honest_halves(tree.bootstrap_indices, forest_.data, settings_, tree_seeds_[tree.tree_num]);
    tree.bootstrap_indices = std::move(halves.splits);
    tree.other_indices = std::move(halves.estimates);
  }
}

// throws if a row does not exist or the tree has no sample
void ForestModel::check_samples(Tree& tree) const {
  const std::string name = "tree " + std::to_string(tree.tree_num + 1);
  tree.is_oob.assign(n(), 1);
  for (const std::vector<int>* used : {&tree.bootstrap_indices, &tree.other_indices}) {
    for (int row : *used) {
      if (row < 0 || row >= n()) {
        throw std::out_of_range("the indices of " + name + " are not all in 1, ..., n");
      }
      tree.is_oob[row] = 0;
    }
  }
  if (tree.bootstrap_indices.empty()) {
    throw std::invalid_argument(name + " has no observations");
  }
  if (settings_.honest) {
    check_honest_halves(tree, settings_);
  }
  leave_gap(tree.is_oob, settings_.oob_gap);
  const std::vector<int>& clusters = settings_.clusters;
  if (!clusters.empty()) {
    std::vector<char> used(num_groups(clusters), 0);
    for (int i = 0; i < n(); i++) {
      if (!tree.is_oob[i]) {
        used[clusters[i]] = 1;
      }
    }
    for (int i = 0; i < n(); i++) {
      tree.is_oob[i] = !used[clusters[i]];
    }
  }
}

ForestModel::~ForestModel() {
  stop_all();
  join();
}

void ForestModel::change_rows(const OtherRows& rows, TrainingData& data, Settings& settings) const {
  const TrainingData& old = forest_.data;
  const auto fail = [](const std::string& what) { throw std::invalid_argument("refit: " + what); };
  // of an honest tree, the other indices are a half of its sample
  if (settings_.sample_size <= 0 || (!settings_.honest && std::any_of(forest_.trees.begin(), forest_.trees.end(), [](const std::unique_ptr<Tree>& tree) { return !tree->other_indices.empty(); }))) {
    fail("the samples or other indices of the trees were given, so there are none for other observations");
  }
  const std::size_t num_new = static_cast<std::size_t>(std::max(0, rows.num_new));
  if (rows.num_new < 0 || rows.X.size() != num_new * static_cast<std::size_t>(old.X.cols()) || rows.y.size() != num_new || rows.Xother.size() != num_new * static_cast<std::size_t>(old.Xother.cols())) {
    fail("the new observations have another size than those of the training data");
  }
  if (rows.weights.size() != (old.weights.empty() ? 0 : num_new) || rows.strata.size() != (settings_.strata.empty() ? 0 : num_new) || rows.clusters.size() != (settings_.clusters.empty() ? 0 : num_new)) {
    fail("the new observations need a weight, a stratum or a cluster each if the others have one, and only then");
  }
  for (std::size_t k = 0; k < rows.kept.size(); k++) {
    if (rows.kept[k] < 0 || rows.kept[k] >= old.n || (k > 0 && rows.kept[k] <= rows.kept[k - 1])) {
      fail("the observations that are kept must exist and be in ascending order");
    }
  }
  const Eigen::Index num_kept = static_cast<Eigen::Index>(rows.kept.size()), added = static_cast<Eigen::Index>(num_new);
  if (num_kept + added == 0) {
    fail("no observations are left");
  }
  data.n = static_cast<int>(num_kept + added);
  const auto stack = [&](const MatrixXd& from, const std::vector<double>& more, MatrixXd& to) {
    to.resize(num_kept + added, from.cols());
    for (Eigen::Index j = 0; j < from.cols(); j++) {
      for (Eigen::Index i = 0; i < num_kept; i++) {
        to(i, j) = from(rows.kept[static_cast<std::size_t>(i)], j);
      }
      std::copy_n(more.begin() + j * added, added, to.col(j).data() + num_kept);
    }
  };
  stack(old.X, rows.X, data.X);
  stack(old.Xother, rows.Xother, data.Xother);
  data.y.resize(num_kept + added);
  for (Eigen::Index i = 0; i < num_kept; i++) {
    data.y[i] = old.y[rows.kept[static_cast<std::size_t>(i)]];
  }
  std::copy(rows.y.begin(), rows.y.end(), data.y.data() + num_kept);
  const auto join = [&](const auto& from, const auto& more, auto& to) {
    to.clear();
    if (!from.empty()) {
      for (int row : rows.kept) {
        to.push_back(from[static_cast<std::size_t>(row)]);
      }
      to.insert(to.end(), more.begin(), more.end());
    }
  };
  join(old.weights, rows.weights, data.weights);
  join(settings_.strata, rows.strata, settings.strata);
  join(settings_.clusters, rows.clusters, settings.clusters);
  if (settings_.draws_by_node && settings_.poisson_bootstrap) {  // the rows keep their numbers, and those of the new ones go on from the last one
    std::vector<int> numbers;
    for (int row : rows.kept) {
      numbers.push_back(settings_.row_numbers.empty() ? row : settings_.row_numbers[static_cast<std::size_t>(row)]);
    }
    const int next = settings_.row_numbers.empty() ? old.n : settings_.row_numbers.back() + 1;
    if (rows.num_new > std::numeric_limits<int>::max() - next) {
      fail("the numbers of the rows are used up");
    }
    for (int k = 0; k < rows.num_new; k++) {
      numbers.push_back(next + k);
    }
    settings.row_numbers = std::move(numbers);
  }
  // the same share of the rows. In whole numbers, so that it is the same everywhere
  settings.sample_size = static_cast<int>(std::max<std::int64_t>(settings_.honest ? 2 : 1, (2 * static_cast<std::int64_t>(settings_.sample_size) * data.n + old.n) / (2 * static_cast<std::int64_t>(old.n))));
}

// A tree that prepareTree() has changed starts from the sample that was given, since the hook changes it again
std::unique_ptr<ForestModel> ForestModel::prepare_refit(const Refit& change) const {
  TrainingData data = forest_.data;
  Settings settings = settings_;
  if (change.rows) {
    if (!change.X.empty() || !change.y.empty() || !change.bootstrap_indices.empty()) {
      throw std::invalid_argument("refit: with other observations, neither X, y nor the samples can be given for all");
    }
    change_rows(*change.rows, data, settings);
  }
  if (!change.X.empty()) {
    if (change.X.size() != static_cast<std::size_t>(data.X.size())) {
      throw std::invalid_argument("refit: X has another size than the training data");
    }
    std::copy(change.X.begin(), change.X.end(), data.X.data());
  }
  if (!change.y.empty()) {
    if (change.y.size() != static_cast<std::size_t>(data.y.size())) {
      throw std::invalid_argument("refit: y has another size than the training data");
    }
    std::copy(change.y.begin(), change.y.end(), data.y.data());
  }
  if (pruned_by_hand_) {
    throw std::invalid_argument("the trees were pruned by a function of your own, which trees that are built again would not be. So they cannot be compared");
  }
  const std::size_t all = forest_.trees.size();
  std::size_t num_trees = change.num_trees > 0 ? std::min<std::size_t>(change.num_trees, all) : all;
  std::vector<std::int64_t> seeds = change.tree_seeds.empty() ? tree_seeds_ : change.tree_seeds;
  std::vector<std::vector<int>> samples = change.bootstrap_indices, others;
  settings.mtry = change.mtry >= 0 ? change.mtry : settings.mtry;
  settings.nodesize = change.nodesize >= 0 ? change.nodesize : settings.nodesize;
  settings.max_leaves = change.max_leaves >= 0 ? change.max_leaves : settings.max_leaves;
  settings.redraw_constant = change.redraw_constant >= 0 ? change.redraw_constant > 0 : settings.redraw_constant;
  settings.max_depth = change.max_depth >= 0 ? change.max_depth : settings.max_depth;
  settings.min_leaf_size = change.min_leaf_size >= 0 ? change.min_leaf_size : settings.min_leaf_size;
  if (settings.max_seconds > 0) {  // the errors of forests can be compared only if they have equally many trees
    if (progress() == 0) {
      throw std::invalid_argument("refit: a forest with a time limit must be built first");
    }
    settings.max_seconds = 0;
    num_trees = out_of_time_ ? std::min<std::size_t>(num_trees, progress()) : num_trees;
  }
  if (settings.mtry > p()) {
    throw std::invalid_argument("refit: mtry must be at most the number of features");
  }
  if (change.sample_size > 0) {
    if (!change.bootstrap_indices.empty()) {
      throw std::invalid_argument("refit: samples are either given or drawn");
    }
    settings.sample_size = change.sample_size;
  }
  const bool drawn = settings.sample_size > 0 && change.bootstrap_indices.empty();
  if (drawn && !change.tree_seeds.empty()) {  // other seeds would give other samples
    const Sampler sampler(data, settings);
    for (std::int64_t seed : tree_seeds_) {
      samples.push_back(sampler.draw(seed));
      if (settings.honest) {
        HonestHalves halves = honest_halves(samples.back(), data, settings, seed);
        samples.back() = std::move(halves.splits);
        others.push_back(std::move(halves.estimates));
      }
    }
  }
  if (!samples.empty()) {
    settings.sample_size = 0;
  }
  bool any_other = !others.empty();
  const bool divide_again = settings.honest && (drawn || !change.bootstrap_indices.empty());  // the two halves of an honest tree follow from its sample and seed
  for (std::size_t t = 0; t < all; t++) {
    const Tree& tree = *forest_.trees[t];
    if (!drawn && change.bootstrap_indices.empty()) {
      samples.push_back(given_[t] ? given_[t]->bootstrap_indices : tree.bootstrap_indices);
    }
    if (!divide_again) {
      others.push_back(given_[t] ? given_[t]->other_indices : tree.other_indices);
      any_other = any_other || !others.back().empty();
    }
  }
  if ((settings.sample_size <= 0 && samples.size() != forest_.trees.size()) || seeds.size() != forest_.trees.size()) {
    throw std::invalid_argument("refit: there must be a sample and a seed for each tree");
  }
  if (!any_other) {
    others.clear();
  }
  seeds.resize(num_trees);
  for (std::vector<std::vector<int>>* rows : {&samples, &others}) {
    rows->resize(std::min(rows->size(), num_trees));
  }
  std::unique_ptr<ForestModel> model(
      new ForestModel(std::move(data), settings, std::move(samples), std::move(others), seeds, seed_));
  const Hooks same = hooks();
  model->set_hooks([&same](Hooks& own) { own = same; });
  return model;
}

void ForestModel::check_drawn_and_unpruned() const {
  if (settings_.sample_size <= 0 || hooks().prepare_tree != nullptr) {
    throw std::invalid_argument("the samples of the trees were given, or a prepare_tree_script makes them, so YARF cannot draw others");
  }
  if (pruned_by_hand_) {
    throw std::invalid_argument("the trees were pruned by a function of your own, which new trees would not be. So they cannot be compared");
  }
}

std::unique_ptr<ForestModel> ForestModel::with_samples(TrainingData data, std::vector<std::vector<int>> samples, std::vector<std::vector<int>> others,
                                                       const std::vector<std::int64_t>& seeds, std::int64_t seed) const {
  Settings settings = settings_;
  settings.sample_size = 0;  // they are given
  settings.stop_at_convergence = false;
  settings.max_seconds = 0;
  std::unique_ptr<ForestModel> model(new ForestModel(std::move(data), settings, std::move(samples), std::move(others), seeds, seed));
  const Hooks same = hooks();
  model->set_hooks([&same](Hooks& own) { own = same; });
  return model;
}

std::unique_ptr<ForestModel> ForestModel::prepare_with_part(const std::vector<int>& rows, int num_trees, std::int64_t seed) const {
  check_drawn_and_unpruned();
  const std::unique_ptr<ForestModel> part = on_rows(rows, num_trees, seed);  // only for its samples
  std::vector<std::vector<int>> samples;
  for (std::int64_t of_tree : part->tree_seeds_) {
    samples.push_back(part->sampler_->draw(of_tree));
    for (int& row : samples.back()) {
      row = rows[row];
    }
  }
  if (!settings_.honest) {
    return with_samples(forest_.data, std::move(samples), std::vector<std::vector<int>>(num_trees, rows), part->tree_seeds_, seed);
  }
  std::vector<std::vector<int>> others;  // of honest trees, these are the observations that estimate, so the rows that the trees have seen are marked here
  for (int t = 0; t < num_trees; t++) {
    HonestHalves halves = honest_halves(part->sampler_->draw(part->tree_seeds_[t]), part->forest_.data, part->settings_, part->tree_seeds_[t]);
    for (std::vector<int>* of_part : {&halves.splits, &halves.estimates}) {
      std::for_each(of_part->begin(), of_part->end(), [&rows](int& row) { row = rows[row]; });
    }
    samples[t] = std::move(halves.splits);
    others.push_back(std::move(halves.estimates));
  }
  std::unique_ptr<ForestModel> model = with_samples(forest_.data, std::move(samples), std::move(others), part->tree_seeds_, seed);
  for (const std::unique_ptr<Tree>& tree : model->forest_.trees) {
    std::for_each(rows.begin(), rows.end(), [&tree](int row) { tree->is_oob[row] = 0; });
  }
  return model;
}

std::unique_ptr<ForestModel> ForestModel::prepare_with_features(const std::vector<double>& X, const std::vector<int>& from, const std::vector<std::vector<int>>& groups, int num_trees, std::int64_t seed,
                                                                int max_depth) const {
  Hooks same;
  same.oob_cost = hooks().oob_cost;
  same.aggregation = hooks().aggregation;
  Hooks others_of_this = hooks();
  others_of_this.oob_cost = nullptr;
  others_of_this.aggregation = nullptr;
  if (pruned_by_hand_ || any_hook(others_of_this)) {
    throw std::invalid_argument("the model has custom functions, which may ask for features by their numbers, or was pruned by one. So there can be no forest with other features");
  }
  const TrainingData& old = forest_.data;
  const std::size_t width = from.size();
  if (X.size() != width * static_cast<std::size_t>(old.n) || width == 0) {
    throw std::invalid_argument("prepare_with_features: X has another size than there are features");
  }
  TrainingData data;
  data.n = old.n;
  data.p = static_cast<int>(width);
  data.is_a_regression = old.is_a_regression;
  data.X.resize(old.n, static_cast<Eigen::Index>(width));
  std::copy(X.begin(), X.end(), data.X.data());
  data.y = old.y;
  data.Xother = old.Xother;
  data.other_data_names = old.other_data_names;
  data.weights = old.weights;
  data.class_weights = old.class_weights;
  Settings settings = settings_;
  settings.feature_weights.clear();
  settings.feature_penalties.clear();
  settings.monotone.clear();
  settings.always_try.clear();
  settings.interaction_groups.assign(settings_.interaction_groups.size(), {});
  for (std::size_t j = 0; j < width; j++) {
    const int k = from[j];
    data.feature_names.push_back(old.feature_names[k]);
    if (!old.levels.empty()) {
      data.levels.push_back(old.levels[k]);
    }
    if (!settings_.feature_weights.empty()) {
      settings.feature_weights.push_back(settings_.feature_weights[k]);
    }
    if (!settings_.feature_penalties.empty()) {
      settings.feature_penalties.push_back(settings_.feature_penalties[k]);
    }
    if (!settings_.monotone.empty()) {
      settings.monotone.push_back(settings_.monotone[k]);
    }
    if (std::find(settings_.always_try.begin(), settings_.always_try.end(), k) != settings_.always_try.end()) {
      settings.always_try.push_back(static_cast<int>(j));
    }
    for (std::size_t g = 0; g < settings_.interaction_groups.size(); g++) {
      const std::vector<int>& group = settings_.interaction_groups[g];
      if (std::find(group.begin(), group.end(), k) != group.end()) {
        settings.interaction_groups[g].push_back(static_cast<int>(j));
      }
    }
  }
  settings.interaction_groups.erase(
      std::remove_if(settings.interaction_groups.begin(), settings.interaction_groups.end(), [](const std::vector<int>& group) { return group.empty(); }), settings.interaction_groups.end());
  if (settings.interaction_groups.empty() && !settings_.interaction_groups.empty()) {
    settings.interaction_groups.push_back({0});  // none of the features is left that may interact
  }
  data.feature_groups = groups;
  for (const std::vector<int>& group : groups) {
    std::string name;
    for (std::size_t g = 0; g < old.feature_groups.size(); g++) {
      // a column may have no features, such as a factor with nothing but missing values
      if (!group.empty() && std::find(old.feature_groups[g].begin(), old.feature_groups[g].end(), from[group[0]]) != old.feature_groups[g].end() && g < old.feature_group_names.size()) {
        name = old.feature_group_names[g];
      }
    }
    data.feature_group_names.push_back(name);
  }
  settings.mtry = settings_.mtry == default_mtry(p(), old.is_a_regression)
                      ? default_mtry(data.p, old.is_a_regression)
                      : std::max(1, static_cast<int>(static_cast<double>(settings_.mtry) * data.p / p() + 0.5));
  settings.mtry = std::min(settings.mtry, data.p);
  if (!settings.feature_weights.empty()) {  // no more than can be drawn
    settings.mtry = std::min(settings.mtry, std::max(1, static_cast<int>(std::count_if(settings.feature_weights.begin(), settings.feature_weights.end(), [](double w) { return w > 0; }))));
  }
  settings.max_depth = max_depth > 0 ? max_depth : settings.max_depth;
  settings.stop_at_convergence = false;
  settings.max_seconds = 0;
  std::vector<std::vector<int>> samples, others;
  if (settings.sample_size <= 0) {
    num_trees = std::min(num_trees, forest_.num_trees);
    for (int t = 0; t < num_trees; t++) {
      samples.push_back(forest_.trees[t]->bootstrap_indices);
      if (!forest_.trees[t]->other_indices.empty()) {
        others.push_back(forest_.trees[t]->other_indices);
      }
    }
  }
  std::unique_ptr<ForestModel> model(new ForestModel(std::move(data), settings, std::move(samples), std::move(others), yarf::tree_seeds(seed, num_trees), seed));
  model->set_hooks([&same](Hooks& own) { own = same; });
  return model;
}

std::unique_ptr<ForestModel> ForestModel::prepare_with_small_samples(const std::vector<double>& X, const std::vector<double>& y, int sample_size, int num_trees, std::int64_t seed) const {
  check_drawn_and_unpruned();
  TrainingData data = forest_.data;
  if ((!X.empty() && X.size() != static_cast<std::size_t>(data.X.size())) || (!y.empty() && y.size() != static_cast<std::size_t>(data.y.size())) || sample_size < 1) {
    throw std::invalid_argument("prepare_with_small_samples: the data have another size than the training data, or the samples have none");
  }
  std::copy(X.begin(), X.end(), data.X.data());
  std::copy(y.begin(), y.end(), data.y.data());
  Settings settings = settings_;
  double all = 0;
  for (int size : settings.stratum_sizes) {
    all += size;
  }
  for (int& size : settings.stratum_sizes) {
    size = size == 0 ? 0 : std::max(1, static_cast<int>(static_cast<double>(size) * sample_size / all + 0.5));
  }
  settings.sample_size = sample_size;
  const Sampler sampler(data, settings);
  const std::vector<std::int64_t> seeds = yarf::tree_seeds(seed, num_trees);
  std::vector<std::vector<int>> samples, others;
  for (std::int64_t of_tree : seeds) {
    samples.push_back(sampler.draw(of_tree));
    if (settings.honest) {
      HonestHalves halves = honest_halves(samples.back(), data, settings, of_tree);
      samples.back() = std::move(halves.splits);
      others.push_back(std::move(halves.estimates));
    }
  }
  return with_samples(std::move(data), std::move(samples), std::move(others), seeds, seed);
}

std::unique_ptr<ForestModel> ForestModel::refit(const Refit& change, int num_threads, const Poll& poll) const {
  std::unique_ptr<ForestModel> model = prepare_refit(change);
  model->build(num_threads);
  model->wait(poll);
  return model;
}

bool ForestModel::has_custom_functions() const { return any_hook(hooks()); }

bool ForestModel::samples_were_changed() const {
  for (int t = 0; t < forest_.num_trees; t++) {
    if (completed(t) && given_[t] && given_[t]->bootstrap_indices != forest_.trees[t]->bootstrap_indices) {
      return true;
    }
  }
  return false;
}

void ForestModel::set_hooks(const std::function<void(Hooks&)>& change) {
  std::unique_lock<std::mutex> lock(mutex_);
  Hooks changed = hooks_;
  change(changed);
  check_constraints(changed);
  hooks_ = std::move(changed);
  keep_nodes_ = keep_nodes_ || any_hook(hooks_);
  const bool any = any_hook(hooks_);
  lock.unlock();
  if (any) {
    forget_for_updates();
  }
  if (keep_nodes_) {
    for (int t = 0; t < forest_.num_trees; t++) {
      { std::lock_guard<std::mutex> wait_for_drop_nodes(node_mutexes_[t]); }
      restore_nodes(t);
    }
  }
}

Hooks ForestModel::hooks() const {
  std::lock_guard<std::mutex> lock(mutex_);
  return hooks_;
}

std::string ForestModel::error() const {
  std::lock_guard<std::mutex> lock(mutex_);
  return error_;
}

Tree& ForestModel::tree(int t) {
  if (t < 0 || t >= forest_.num_trees) {
    throw std::out_of_range("there is no tree " + std::to_string(t + 1));
  }
  if (!completed(t)) {
    throw std::runtime_error("tree " + std::to_string(t + 1) + " is not completed");
  }
  restore_nodes(t);
  return *forest_.trees[t];
}

int ForestModel::progress() const {
  int num_completed = 0;
  for (int t = 0; t < forest_.num_trees; t++) {
    num_completed += completed(t) ? 1 : 0;
  }
  return num_completed;
}

// --- Building ---

void ForestModel::build(int num_threads, int num_trees) {
  if ((hooks_.split_candidates == nullptr) != (hooks_.split_direction == nullptr)) {
    throw std::invalid_argument("split_candidates_script and split_direction_script are needed together");
  }
  if (hooks_.mtry != nullptr && !(settings_.feature_weights.empty() && settings_.always_try.empty())) {
    throw std::invalid_argument("an mtry_script chooses all features that are tried, so feature weights and features that are always tried have no effect");
  }
  if (hooks_.mtry != nullptr && settings_.redraw_constant) {
    throw std::invalid_argument("an mtry_script chooses all features that are tried, so no others are drawn if these are constant");
  }
  check_split_rule(hooks_);
  check_responses(hooks_);
  check_constraints(hooks_);
  if (!threads_.empty()) {
    if (is_building() || stop_ || limit_ >= forest_.num_trees) {
      throw std::logic_error("the forest was built already");
    }
    // go on after the first trees
    join();
    threads_.clear();
    next_tree_ = limit_;
  }
  if (threads_.empty() && hooks_.prepare_tree != nullptr && progress() > 0) {  // go on after the rounds of trees that were copied
    const int size = std::max(1, settings_.trees_per_round), num = progress();
    if (num < forest_.num_trees && (num % size != 0 || !completed(num - 1))) {
      throw std::invalid_argument("trees that a prepare_tree_script prepares can only be added after complete rounds");
    }
    num_trees_done_ = num;
    num_rounds_prepared_ = num / size;
  }
  if (settings_.max_seconds > 0) {
    const double most = 1e9;  // some 30 years: more might not fit into the clock
    deadline_ = std::chrono::steady_clock::now() +
                std::chrono::duration_cast<std::chrono::steady_clock::duration>(std::chrono::duration<double>(std::min(settings_.max_seconds, most)));
  }
  limit_ = num_trees > 0 ? std::max(limit_, std::min(num_trees, forest_.num_trees)) : forest_.num_trees;
  if (ranks_.empty() && needs_ranks(settings_, hooks_)) {
    if (old_ != nullptr && !old_->ranks_.empty() && !old_->ranks_.any_missing() && !new_rows_missing_) {
      ranks_.compute_from(old_->ranks_, old_->forest_.data, new_rows_, forest_.data, num_threads);
    } else {
      ranks_.compute(forest_.data, num_threads);
    }
  }
  for (int j = 0; old_ != nullptr && j < p(); j++) {
    if (ranks_.has_missing(j) || ranks_.has_touching_values(j)) {  // only now it is known
      old_ = nullptr;
    }
  }
  if (!is_plain() || ranks_.any_missing() || ranks_.any_touching()) {
    keeps_ranks_ = false;
  } else if (!keeps_ranks_) {  // or they were counted when the first trees were built
    keeps_ranks_ = may_keep(ranks_.bytes());
  }
  num_threads = std::max(1, std::min(num_threads, forest_.num_trees));
  num_running_ = num_threads;
  // all threads grow trees with the custom functions of now, for which the ranks are there, also if others are set before a thread begins
  const Hooks hooks = this->hooks();
  if (any_hook(hooks)) {  // set after update_from()
    old_ = nullptr;
  }
  for (int i = 0; i < num_threads; i++) {
    try {
      threads_.emplace_back([this, hooks] {
        const CloseJavascript at_the_end;
        run_worker(hooks);
      });
    } catch (const std::system_error&) {  // no more threads: go on with those there are
      num_running_ -= num_threads - i;
      if (i == 0) {
        throw;
      }
      break;
    }
  }
}

void ForestModel::check_split_rule(const Hooks& hooks) const {
  if (settings_.num_random_splits < 1) {
    throw std::invalid_argument("num_random_splits must be at least 1");
  }
  if (has_own_cost(settings_.split_rule)) {
    if (is_for_regressions(settings_.split_rule) != forest_.data.is_a_regression) {
      throw std::invalid_argument(forest_.data.is_a_regression ? "this split rule is for a classification" : "this split rule is for a regression");
    }
    if (hooks.cost_single_node != nullptr || hooks.cost_both_children != nullptr) {
      throw std::invalid_argument("the costs of nodes are either those of the split rule or those of a custom function");
    }
    if (settings_.split_rule == SplitRule::POISSON && hooks.prepare_tree == nullptr && std::any_of(forest_.data.y.begin(), forest_.data.y.end(), [](double y) { return y < 0; })) {
      throw std::invalid_argument("the Poisson deviance is for counts, so no response may be negative");
    }
  }
  if (hooks.split_vals != nullptr && std::any_of(forest_.data.levels.begin(), forest_.data.levels.end(), [](const std::vector<std::string>& levels) { return !levels.empty(); })) {
    throw std::invalid_argument("a split_vals_script returns numbers, which factors whose levels are split in groups do not have");
  }
  if (settings_.split_rule == SplitRule::EXTRATREES && hooks.split_vals != nullptr) {
    throw std::invalid_argument("the split values are either random, as the split rule says, or those of a split_vals_script");
  }
}

// Squared errors of very large or small responses are infinite or 0, so no split would be better than another
void ForestModel::check_responses(const Hooks& hooks) const {
  const TrainingData& d = forest_.data;
  if (!d.is_a_regression) {
    return;
  }
  double lowest = std::numeric_limits<double>::infinity(), highest = -lowest, largest_weight = 0, largest_product = 0;
  for (int i = 0; i < d.n; i++) {
    const double y = d.y[i];
    if (is_missing(y)) {
      continue;
    }
    if (std::isinf(y)) {
      throw std::invalid_argument("the responses must be finite, but that of observation " + std::to_string(i + 1) + " is not");
    }
    const double weight = weight_of(d, i);
    if (weight > 0) {
      lowest = std::min(lowest, y);
      highest = std::max(highest, y);
      largest_weight = std::max(largest_weight, weight);
      largest_product = std::max(largest_product, std::max(weight, 1.0) * std::abs(y));
    }
  }
  if (has_own_cost(settings_.split_rule) || hooks.cost_single_node != nullptr || hooks.cost_both_children != nullptr || hooks.prepare_tree != nullptr || !(lowest < highest)) {
    return;
  }
  const double sum = largest_product * std::max(d.n, settings_.sample_size), range = highest - lowest;
  const bool too_large = !std::isfinite(sum * sum) || !std::isfinite(range * range * largest_weight * d.n);
  if (too_large || range * range * std::min(largest_weight, 1.0) < 1e-290) {
    throw std::invalid_argument(std::string("the responses are too ") + (too_large ? "large" : "close to each other") +
                                " for squared errors, which the computer cannot tell from " + (too_large ? "infinity" : "0") + ". Please " + (too_large ? "divide" : "multiply") +
                                " them by a number, such as 1e100, or take the split rule \"absolute\" or \"rank\"");
  }
}

void ForestModel::check_constraints(const Hooks& hooks) const {
  for (const std::vector<int>& group : settings_.interaction_groups) {
    std::vector<int> sorted = group;
    std::sort(sorted.begin(), sorted.end());
    if (group.empty() || sorted.front() < 0 || sorted.back() >= p() || std::adjacent_find(sorted.begin(), sorted.end()) != sorted.end()) {
      throw std::invalid_argument("the groups of features that may be split below one another must have features, and each of them once");
    }
  }
  const std::vector<double>& penalties = settings_.feature_penalties;
  if (!penalties.empty()) {
    if (settings_.honest) {
      throw std::invalid_argument("with penalties for features that are not used yet, the splits of a tree depend on the trees before it, which were grown with the observations that estimate its leaves. So it is not honest");
    }
    if (penalties.size() != static_cast<std::size_t>(p()) || !std::all_of(penalties.begin(), penalties.end(), [](double penalty) { return penalty >= 0 && penalty < 1; })) {
      throw std::invalid_argument("there must be a penalty for each feature, which is at least 0 and below 1");
    }
    if (hooks.choose_split != nullptr) {
      throw std::invalid_argument("a choose_split_script chooses the splits, so penalties for features that are not used yet have no effect");
    }
  }
  const std::vector<int>& monotone = settings_.monotone;
  if (monotone.empty()) {
    return;
  }
  const TrainingData& d = forest_.data;
  if (monotone.size() != static_cast<std::size_t>(d.p) || std::any_of(monotone.begin(), monotone.end(), [](int sign) { return sign < -1 || sign > 1; })) {
    throw std::invalid_argument("there must be a number for each feature that says whether predictions are monotone in it: 1, -1 or 0");
  }
  for (std::size_t j = 0; j < d.levels.size(); j++) {
    if (monotone[j] != 0 && !d.levels[j].empty()) {
      throw std::invalid_argument("the levels of a factor have no order, so predictions cannot be monotone in it");
    }
  }
  if (hooks.prepare_tree == nullptr && std::any_of(d.y.data(), d.y.data() + d.n, [](double y) { return is_missing(y); })) {
    throw std::invalid_argument("monotone predictions need all responses, but there are missing ones");
  }
  if (!d.is_a_regression && std::any_of(d.y.data(), d.y.data() + d.n, [](double y) { return y > 2; })) {
    throw std::invalid_argument("predictions can only be monotone for numbers and for two classes");
  }
  if (hooks.node_assign != nullptr || hooks.leaf_predict != nullptr || hooks.aggregation != nullptr || hooks.split_candidates != nullptr) {
    throw std::invalid_argument("a custom function for splits, for the predictions of leaves or for their aggregation can do anything, so the forest would not be monotone");
  }
}

void ForestModel::stop_at_convergence(bool stop, double tolerance) {
  if (is_building()) {
    throw std::logic_error("the rule for the number of trees cannot change while the forest is being built");
  }
  settings_.stop_at_convergence = stop;
  settings_.tolerance = tolerance;
}

// The time is looked at before a tree is taken, and each tree that is taken is built. So the trees that there are in the end are the first ones.
int ForestModel::take_tree() {
  if (settings_.max_seconds > 0 && next_tree_ > 0 && next_tree_ < limit_ && std::chrono::steady_clock::now() >= deadline_) {
    out_of_time_ = true;
    return limit_;
  }
  return next_tree_++;
}

// Takes the next tree until there are none, so the threads need not wait for each other. The first error stops them all.
void ForestModel::run_worker(const Hooks& hooks) {
  try {
    const bool in_rounds = hooks.prepare_tree != nullptr;
    const bool penalized = !settings_.feature_penalties.empty();
    std::vector<char> used;
    BuildMemory memory;
    for (int t = take_tree(); t < limit_ && !stop_; t = take_tree()) {
      if (completed(t)) {  // by copy_tree()
        continue;
      }
      if (in_rounds && !wait_for_round(t, hooks)) {
        break;
      }
      if (penalized && !wait_for_known_trees(t, used)) {
        break;
      }
      draw_sample(*forest_.trees[t]);
      const bool updates = can_update(t);
      bool is_completed = updates ? update(t, hooks, memory) && tree_completed(t) : build_tree(*forest_.trees[t], ranks_, settings_, hooks, stop_, memory, used);
      if (is_completed && !updates) {
        if (settings_.honest) {
          estimate_leaves(*forest_.trees[t], settings_, hooks);
        }
        change_leaves(*forest_.trees[t], LeafSettings{settings_.trim_alpha, settings_.shrink_lambda}, settings_.monotone);
        flatten(t);
        if (in_rounds) {
          compute_fitted(t, hooks);
        }
        drop_nodes(t, &memory);
        is_completed = tree_completed(t);
      }
      if (!is_completed) {  // stopped, or not needed any more. Nobody has seen it.
        std::lock_guard<std::mutex> lock(node_mutexes_[t]);  // set_hooks() may be making its nodes again
        std::vector<std::unique_ptr<Node>>().swap(forest_.trees[t]->nodes);
        forest_.trees[t]->root = nullptr;
        flat_[t] = FlatTree();
        dropped_[t] = false;
      }
      if (in_rounds || penalized) {
        tree_done();
      }
    }
  } catch (const std::exception& e) {
    stop_all();
    std::lock_guard<std::mutex> lock(mutex_);
    if (error_.empty()) {
      error_ = e.what();
    }
  } catch (...) {
    stop_all();
    std::lock_guard<std::mutex> lock(mutex_);
    if (error_.empty()) {
      error_ = "unknown exception";
    }
  }
  std::lock_guard<std::mutex> lock(mutex_);
  if (num_running_ == 1) {
    completion_time_ms_ = now_ms();
    // not if another thread has taken the last tree just in time, if the forest has converged or if somebody has stopped it
    out_of_time_ = out_of_time_ && next_tree_ < limit_ && !stop_;
    if (out_of_time_) {
      stop_ = true;
    }
    if ((limit_ >= forest_.num_trees || stop_) && !keeps_ranks_) {
      ranks_ = FeatureRanks();  // only needed to build trees
    }
    std::vector<std::unique_ptr<OobOfTree>>(oob_of_trees_.size()).swap(oob_of_trees_);  // of trees after the last one that counts
  }
  num_running_--;
  finished_.notify_all();
}

// --- Updates from another forest: see update_tree() ---

namespace {

std::size_t bytes_of(const TreeBlocks& blocks) {
  std::size_t bytes = 0;
  for (const auto& of_node : blocks) {
    bytes += 64 + sizeof(NodeBlocks);
    for (const std::vector<SplitBlock>& of_feature : of_node.second->of_features) {
      bytes += sizeof(of_feature) + of_feature.capacity() * sizeof(SplitBlock);
    }
  }
  return bytes;
}

std::size_t bytes_of(const std::vector<std::uint32_t>& leaves) { return sizeof(leaves) + leaves.capacity() * sizeof(std::uint32_t); }

}  // namespace

bool ForestModel::is_plain() const {
  const Settings& s = settings_;
  const TrainingData& d = forest_.data;
  return d.is_a_regression && s.draws_by_node && s.poisson_bootstrap && !s.honest && s.sample_size > 0 && s.split_rule == SplitRule::USUAL && s.mtry > 0 && !s.missing_by_quantile && s.max_leaves == 0 && s.min_leaf_size <= 1 &&
         s.feature_weights.empty() && s.always_try.empty() && s.monotone.empty() && s.interaction_groups.empty() && s.feature_penalties.empty() && s.trim_alpha <= 0 && s.shrink_lambda <= 0 &&
         d.weights.empty() && d.class_weights.empty() && d.levels.empty() && !pruned_by_hand_ && !any_hook(hooks()) &&
         std::all_of(forest_.trees.begin(), forest_.trees.end(), [](const std::unique_ptr<Tree>& tree) { return tree->other_indices.empty() && tree->y.empty() && tree->weights.empty(); });
}

bool ForestModel::update_from(const ForestModel& from, const std::vector<int>& kept) {
  if (is_building() || progress() > 0 || from.is_building()) {
    throw std::logic_error("only a forest without trees can be updated from another one that is complete");
  }
  const TrainingData &now = forest_.data, &before = from.forest_.data;
  if (kept.size() > static_cast<std::size_t>(now.n) || before.p != now.p) {
    return false;
  }
  const Settings &a = settings_, &b = from.settings_;
  if (!is_plain() || !from.is_plain() || a.mtry != b.mtry || a.nodesize != b.nodesize || a.max_depth != b.max_depth || a.redraw_constant != b.redraw_constant) {
    return false;
  }
  std::vector<int> new_rows(static_cast<std::size_t>(before.n), -1);
  for (std::size_t k = 0; k < kept.size(); k++) {
    if (kept[k] < 0 || kept[k] >= before.n || (k > 0 && kept[k] <= kept[k - 1])) {
      throw std::invalid_argument("the rows that are kept must exist and be in ascending order");
    }
    new_rows[static_cast<std::size_t>(kept[k])] = static_cast<int>(k);
  }
  const auto is_finite = [](double value) { return std::isfinite(value); };
  if (!std::all_of(now.y.data(), now.y.data() + now.n, is_finite) || !std::all_of(before.y.data(), before.y.data() + before.n, is_finite)) {
    return false;
  }
  for (std::size_t k = 0; k < kept.size(); k++) {
    if (now.y[static_cast<Eigen::Index>(k)] != before.y[kept[k]]) {
      return false;
    }
  }
  for (Eigen::Index j = 0; j < now.p; j++) {
    for (std::size_t k = 0; k < kept.size(); k++) {
      if (now.X(static_cast<Eigen::Index>(k), j) != before.X(kept[k], j)) {  // also if one is missing
        return false;
      }
    }
    for (int i = 0; i < before.n; i++) {
      if (is_missing(before.X(i, j))) {
        return false;
      }
    }
  }
  old_ = &from;
  new_rows_ = std::move(new_rows);
  new_rows_missing_ = now.X.bottomRows(now.n - static_cast<Eigen::Index>(kept.size())).array().isNaN().any();
  blocks_.assign(static_cast<std::size_t>(forest_.num_trees), nullptr);
  oob_leaves_.assign(static_cast<std::size_t>(forest_.num_trees), {});
  return true;
}

bool ForestModel::can_update(int t) const {
  return old_ != nullptr && t < old_->forest_.num_trees && old_->completed(t) && old_->tree_seeds_[static_cast<std::size_t>(t)] == tree_seeds_[static_cast<std::size_t>(t)] && old_->given_[t] == nullptr;
}

bool ForestModel::update(int t, const Hooks& hooks, BuildMemory& memory) {
  TreeArrays arrays;
  std::shared_ptr<TreeBlocks> blocks(new TreeBlocks());
  TakenOver taken_over;
  const bool has_leaves = !old_->oob_leaves_.empty() && !old_->oob_leaves_[static_cast<std::size_t>(t)].empty();
  Tree& tree = *forest_.trees[t];
  {
    const FlatTree& flat = old_->flat_[t];
    std::lock_guard<std::mutex> lock(old_->node_mutexes_[t]);
    OldTree old;
    old.nodes = &flat.nodes;
    old.y_preds = &flat.y_preds;
    old.costs = &flat.costs;
    old.sizes = &flat.sizes;
    old.rows = &flat.rows;
    TreeArrays gathered;
    if (!old_->dropped_[t]) {  // the tree has its nodes as objects, and these arrays are empty
      gathered.costs.resize(flat.nodes.size());
      gathered.sizes.resize(flat.nodes.size());
      visit_nodes(old_->forest_.trees[t]->root, [&](Node& node) {
        gathered.costs[static_cast<std::size_t>(node.id)] = node.node_cost;
        gathered.sizes[static_cast<std::size_t>(node.id)] = static_cast<std::uint32_t>(node.nodeSize());
        if (node.is_leaf) {
          gathered.rows.insert(gathered.rows.end(), node.own_indices.begin(), node.own_indices.end());
        }
      });
      old.costs = &gathered.costs;
      old.sizes = &gathered.sizes;
      old.rows = &gathered.rows;
    }
    old.sample = &old_->forest_.trees[t]->bootstrap_indices;
    old.data = &old_->forest_.data;
    old.new_rows = &new_rows_;
    const std::shared_ptr<const TreeBlocks> known = old_->blocks_.empty() ? nullptr : old_->blocks_[static_cast<std::size_t>(t)];
    old.blocks = known.get();
    if (!update_tree(tree, old, ranks_, settings_, hooks, stop_, memory, arrays, *blocks, update_counts_, has_leaves ? &taken_over : nullptr)) {
      return false;
    }
  }
  int known = 0;
  num_leaf_values_.compare_exchange_strong(known, 1);  // as in flatten()
  {
    std::lock_guard<std::mutex> lock(node_mutexes_[t]);
    FlatTree flat;
    flat.nodes = std::move(arrays.nodes);
    flat.y_preds = std::move(arrays.y_preds);
    flat.costs = std::move(arrays.costs);
    flat.sizes = std::move(arrays.sizes);
    flat.rows = std::move(arrays.rows);
    flat_[t] = std::move(flat);
    dropped_[t] = true;
  }
  if (has_leaves) {
    std::vector<std::uint32_t> leaves = updated_oob_leaves(t, taken_over);
    if (keeps_ranks_ && may_keep(bytes_of(leaves))) {
      oob_leaves_[static_cast<std::size_t>(t)] = std::move(leaves);
    }
  }
  if (keeps_ranks_ && may_keep(bytes_of(*blocks))) {  // after the leaves, which are smaller
    blocks_[static_cast<std::size_t>(t)] = blocks;
  }
  if (keep_nodes_) {  // a custom function was set in the meantime
    restore_nodes(t);
  }
  return true;
}

std::size_t ForestModel::bytes_of_blocks() const {
  std::size_t bytes = 0;
  for (const std::shared_ptr<const TreeBlocks>& of_tree : blocks_) {
    if (of_tree != nullptr) {
      bytes += bytes_of(*of_tree);
    }
  }
  return bytes;
}

bool ForestModel::may_keep(std::size_t bytes) {
  std::size_t before = bytes_for_updates_;
  do {
    if (static_cast<double>(before) + static_cast<double>(bytes) > settings_.max_bytes_for_updates) {
      return false;
    }
  } while (!bytes_for_updates_.compare_exchange_weak(before, before + bytes));
  return true;
}

// An observation goes down from the root only until it comes to a subtree that was taken over and has the leaf in which it was before. It must have come through the highest node of this subtree in the old tree too, and all
// below it is the same, so it is in this leaf again. This needs no knowledge of which splits have changed, or how.
std::vector<std::uint32_t> ForestModel::updated_oob_leaves(int t, const TakenOver& taken_over) {
  const std::vector<FlatNode>& nodes = flat_[t].nodes;
  const std::vector<char> &was_oob = old_->forest_.trees[t]->is_oob, &is_oob = forest_.trees[t]->is_oob;
  const std::vector<std::uint32_t>& before = old_->oob_leaves_[static_cast<std::size_t>(t)];
  std::vector<std::uint32_t> subtree_at(nodes.size(), 0);  // 1 + its place in taken_over.subtrees, for the highest node of each
  for (std::size_t s = 0; s < taken_over.subtrees.size(); s++) {
    subtree_at[taken_over.subtrees[s].top] = static_cast<std::uint32_t>(s) + 1;
  }
  const double* X = forest_.data.X.data();
  const std::size_t rows = static_cast<std::size_t>(n());
  std::vector<std::uint32_t> leaves;
  leaves.reserve(static_cast<std::size_t>(std::count(is_oob.begin(), is_oob.end(), 1)) + 1);
  long long walked = 0;
  const auto find = [&](std::size_t row, std::uint32_t known) {
    std::uint32_t at = 0;
    while (nodes[at].left != at) {
      if (known != TakenOver::NONE && subtree_at[at] != 0) {
        if (taken_over.subtrees[subtree_at[at] - 1].has(known)) {
          leaves.push_back(known);
          return;
        }
        known = TakenOver::NONE;  // it is below no other one that comes later
      }
      const FlatNode& node = nodes[at];
      at = node.left + (X[(node.attribute_and_missing >> 1) * rows + row] <= node.split_value ? 0 : 1);
    }
    walked++;
    leaves.push_back(at);
  };
  std::size_t k = 0, num_kept = 0;
  for (std::size_t i = 0; i < was_oob.size(); i++) {
    const std::uint32_t leaf = was_oob[i] ? taken_over.new_ids[before[k++]] : TakenOver::NONE;
    if (new_rows_[i] >= 0) {
      const std::size_t row = static_cast<std::size_t>(new_rows_[i]);  // ascending, like i
      num_kept = row + 1;
      if (is_oob[row]) {
        find(row, leaf);
      }
    }
  }
  for (std::size_t row = num_kept; row < rows; row++) {
    if (is_oob[row]) {
      find(row, TakenOver::NONE);
    }
  }
  leaves.push_back(0);
  update_counts_.walked += walked;
  return leaves;
}

// What predict_rows() gives for the training data out of bag, for a forest that is_plain() and complete: for each row the mean of the predictions of the trees that have not seen it, added up in the order of the trees. Only
// the leaves need not be looked for if they are known. Those that are looked for are kept, if the forest can be updated.
std::vector<double> ForestModel::predict_plain_out_of_bag(int num_threads, const Poll& poll) {
  const std::size_t B = static_cast<std::size_t>(forest_.num_trees), rows = static_cast<std::size_t>(n()), width = static_cast<std::size_t>(p());
  const std::size_t at_a_time = std::max<std::size_t>(16, std::min<std::size_t>(BLOCK, (std::size_t(1) << 18) / B)), num_parts = (rows + at_a_time - 1) / at_a_time;
  std::vector<std::vector<std::uint32_t>> all_leaves = std::move(oob_leaves_);
  oob_leaves_.clear();
  for (const std::vector<std::uint32_t>& leaves : all_leaves) {  // counted again below, if they are kept
    bytes_for_updates_ -= leaves.empty() ? 0 : bytes_of(leaves);
  }
  all_leaves.resize(B);
  std::vector<char> known(B);
  std::vector<std::size_t> begins(B * num_parts);  // for each tree, how many rows before each part are out of bag
  parallel_for(static_cast<int>(B), num_threads, poll, [&](int t) {
    const std::vector<char>& is_oob = forest_.trees[t]->is_oob;
    std::size_t num = 0;
    for (std::size_t part = 0; part < num_parts; part++) {
      begins[static_cast<std::size_t>(t) * num_parts + part] = num;
      for (std::size_t i = part * at_a_time; i < std::min(rows, (part + 1) * at_a_time); i++) {
        num += is_oob[i] ? 1 : 0;
      }
    }
    std::vector<std::uint32_t>& leaves = all_leaves[static_cast<std::size_t>(t)];
    known[static_cast<std::size_t>(t)] = !leaves.empty();
    if (leaves.empty()) {
      leaves.resize(num + 1, 0);
    }
  });
  std::vector<double> result(rows, MISSING);
  parallel_for(static_cast<int>(num_parts), num_threads, poll, [&](int part) {
    const std::size_t begin = static_cast<std::size_t>(part) * at_a_time, size = std::min(rows, begin + at_a_time) - begin;
    std::vector<double> of_part, some, y_hats(size * B);
    std::vector<std::size_t> num(size, 0);
    std::vector<std::uint32_t> found(size + 1);
    for (std::size_t t = 0; t < B; t++) {
      const char* is_oob = forest_.trees[t]->is_oob.data() + begin;
      std::uint32_t* const own = all_leaves[t].data() + begins[t * num_parts + static_cast<std::size_t>(part)];
      const std::uint32_t* leaves = own;
      if (!known[t]) {
        if (of_part.empty()) {
          copy_rows(forest_.data.X.data(), n(), p(), static_cast<int>(begin), static_cast<int>(begin + size), of_part);
          some.resize(of_part.size());
        }
        int num_oob = 0;
        for (std::size_t i = 0; i < size; i++) {
          if (is_oob[i]) {
            std::copy_n(of_part.begin() + static_cast<std::ptrdiff_t>(i * width), width, some.begin() + static_cast<std::ptrdiff_t>(static_cast<std::size_t>(num_oob++) * width));
          }
        }
        locate(static_cast<int>(t), some.data(), num_oob, found.data());
        found[static_cast<std::size_t>(num_oob)] = 0;
        std::copy_n(found.begin(), num_oob, own);
        leaves = found.data();  // the number after the last one may just be written by another thread there
      }
      const double* y_preds = flat_[t].y_preds.data();
      for (std::size_t i = 0; i < size; i++) {  // without a branch, as nobody can predict it. After the last one, leaves[k] is the number that is there for this
        const std::size_t oob = is_oob[i] ? 1 : 0;
        y_hats[i * B + num[i]] = y_preds[*leaves];
        num[i] += oob;
        leaves += oob;
      }
    }
    for (std::size_t i = 0; i < size; i++) {
      if (num[i] > 0) {
        result[begin + i] = commons_mean(y_hats.data() + i * B, static_cast<int>(num[i]));
      }
    }
  });
  if (keeps_ranks_) {
    for (std::vector<std::uint32_t>& leaves : all_leaves) {
      if (!may_keep(bytes_of(leaves))) {
        std::vector<std::uint32_t>().swap(leaves);
      }
    }
    oob_leaves_ = std::move(all_leaves);
  }
  return result;
}

std::size_t ForestModel::bytes_of_oob_leaves() const {
  std::size_t bytes = 0;
  for (const std::vector<std::uint32_t>& leaves : oob_leaves_) {
    bytes += leaves.empty() ? 0 : bytes_of(leaves);
  }
  return bytes;
}

void ForestModel::forget_for_updates() {
  if (!is_building()) {
    ranks_ = FeatureRanks();
    keeps_ranks_ = false;
    blocks_.clear();
    oob_leaves_.clear();
    bytes_for_updates_ = 0;
  }
}

void ForestModel::stop_all() {
  stop_ = true;
  {
    std::lock_guard<std::mutex> lock(round_mutex_);  // so that no thread is between looking at stop_ and waiting
  }
  round_changed_.notify_all();
}

// --- Rounds: one thread prepares all trees of a round, in order, once all trees before them are done. So what the hook sees does not
// depend on the number of threads. ---

// Returns true once tree t is prepared. The first thread that sees that the round may begin prepares it, without the lock, while the others wait.
bool ForestModel::wait_for_round(int t, const Hooks& hooks) {
  const int size = std::max(1, settings_.trees_per_round), round = t / size, first = round * size;
  std::unique_lock<std::mutex> lock(round_mutex_);
  for (;;) {
    if (stop_) {
      return false;
    }
    if (num_rounds_prepared_ > round) {
      return true;
    }
    if (!preparing_ && num_rounds_prepared_ == round && num_trees_done_ == first) {
      preparing_ = true;
      lock.unlock();
      for (int s = first; s < std::min(first + size, forest_.num_trees) && !stop_; s++) {
        prepare_tree(*forest_.trees[s], hooks);  // if it throws, all threads stop
      }
      lock.lock();
      preparing_ = false;
      num_rounds_prepared_++;
      round_changed_.notify_all();
      continue;
    }
    round_changed_.wait(lock);
  }
}

int num_known_trees(int t) {
  int num = t > 0 ? 1 : 0;
  while (num > 0 && num <= t / 2) {
    num *= 2;
  }
  return num;
}

bool ForestModel::wait_for_known_trees(int t, std::vector<char>& used) {
  const int num = num_known_trees(t);
  std::unique_lock<std::mutex> lock(round_mutex_);
  // All of them have smaller numbers, so this thread or others have taken them before.
  round_changed_.wait(lock, [&] {
    while (num_in_a_row_ < num && completed(num_in_a_row_)) {
      num_in_a_row_++;
    }
    return stop_ || num_in_a_row_ >= num;
  });
  if (stop_) {
    return false;
  }
  // Only now, as other trees that know as many as were looked at so far may begin until these are completed
  if (used_features_.empty() || num < num_trees_looked_at_) {
    used_features_.assign(static_cast<std::size_t>(p()), 0);
    num_trees_looked_at_ = 0;
  }
  for (; num_trees_looked_at_ < num; num_trees_looked_at_++) {
    visit_features(num_trees_looked_at_, [this](int j) { used_features_[static_cast<std::size_t>(j)] = 1; });
  }
  used = used_features_;
  return true;
}

void ForestModel::tree_done() {
  std::lock_guard<std::mutex> lock(round_mutex_);
  num_trees_done_++;
  round_changed_.notify_all();
}

void ForestModel::prepare_tree(Tree& tree, const Hooks& hooks) {
  draw_sample(tree);
  given_[tree.tree_num].reset(new Samples{tree.bootstrap_indices, tree.other_indices});
  call_hook("prepare_tree_script", hooks.prepare_tree, tree, forest_);
  try {
    check_samples(tree);
    const std::string of_tree = " of tree " + std::to_string(tree.tree_num + 1);
    if (!tree.weights.empty()) {
      check_weights(tree.weights, n(), "the weights" + of_tree);
      for (int i = 0; !forest_.data.class_weights.empty() && i < n(); i++) {
        tree.weights[i] *= class_weight_of(i);
      }
    }
    if (!tree.y.empty() && tree.y.size() != static_cast<std::size_t>(n())) {
      throw std::invalid_argument("the responses" + of_tree + " must be a number for each row of the training data");
    }
    const double* y = tree.responses();
    const double MAX_CLASS = 1e5;
    if (!tree.is_a_regression &&
        !std::all_of(y, y + n(), [&](double value) { return is_missing(value) || (value >= 1 && value <= MAX_CLASS && value == std::floor(value)); })) {
      throw std::invalid_argument("the responses" + of_tree + " are not classes 1, 2, ..., so is_a_regression must be true");
    }
    tree.null_model_cost = null_model_cost(tree);
  } catch (const std::exception& e) {
    throw std::runtime_error(std::string("after the custom function of prepare_tree_script: ") + e.what());
  }
}

// the predictions of a tree for all rows of the training data
void ForestModel::compute_fitted(int t, const Hooks& hooks) {
  const int num_outputs = num_outputs_of(t, hooks);
  std::vector<double> rows, y_hat(num_outputs), fitted(static_cast<std::size_t>(n()) * num_outputs);
  std::vector<const Node*> leaves;
  for (int begin = 0; begin < n(); begin += BLOCK) {
    const int end = std::min(n(), begin + BLOCK);
    copy_rows(forest_.data.X.data(), n(), p(), begin, end, rows);
    leaves_of(t, rows.data(), end - begin, hooks, leaves);
    for (int i = begin; i < end; i++) {
      outputs_of(*leaves[i - begin], rows.data() + static_cast<std::size_t>(i - begin) * p(), hooks, num_outputs, y_hat.data());
      for (int l = 0; l < num_outputs; l++) {
        fitted[static_cast<std::size_t>(l) * n() + i] = y_hat[l];
      }
    }
  }
  forest_.trees[t]->fitted_values = std::move(fitted);
}

// If poll() throws, the threads are stopped first
void ForestModel::wait(const Poll& poll) {
  for (;;) {
    {
      std::unique_lock<std::mutex> lock(mutex_);
      if (finished_.wait_for(lock, std::chrono::milliseconds(100), [this] { return num_running_ == 0; })) {
        break;
      }
    }
    try {
      poll();
    } catch (...) {
      stop_building();
      join();
      throw;
    }
  }
  join();
  old_ = nullptr;  // it need not stay
  std::vector<int>().swap(new_rows_);
  if (!error().empty()) {
    throw std::runtime_error(error());
  }
}

void ForestModel::stop_building() {
  if (progress() < forest_.num_trees) {
    stop_all();
  }
}

void ForestModel::join() {
  for (std::thread& thread : threads_) {
    if (thread.joinable()) {
      thread.join();
    }
  }
}

// Makes flat_[t] and counts the leaves; needed after every change of a tree
void ForestModel::flatten(int t) {
  const double INF = std::numeric_limits<double>::infinity();
  Tree& tree = *forest_.trees[t];
  tree.num_leaves = 0;
  // The builder makes the daughters of a node one after the other, so the order of Tree::nodes will do
  FlatTree flat;
  flat.nodes.resize(tree.nodes.size());
  flat.y_preds.resize(tree.nodes.size());
  bool custom_splits = false;
  visit_nodes(tree.root, [&](Node& node) {
    const std::size_t i = static_cast<std::size_t>(node.id);
    FlatNode& f = flat.nodes[i];
    flat.y_preds[i] = node.y_pred;
    if (node.is_leaf) {
      tree.num_leaves++;
      f = FlatNode{INF, static_cast<std::uint32_t>(i), 0};
      const int num = std::max(1, static_cast<int>(node.y_preds.size()));
      int known = 0;
      if (!num_leaf_values_.compare_exchange_strong(known, num) && known != num) {
        throw std::runtime_error("the custom function of node_assign_script must return the same number of values for every leaf, not " +
                                 std::to_string(known) + " and " + std::to_string(num));
      }
    } else {
      custom_splits = custom_splits || node.custom_split != nullptr;
      if (!node.left_levels.empty()) {
        flat.set_of_node.resize(tree.nodes.size(), 0);
        flat.level_sets.push_back(node.left_levels);
        flat.set_of_node[i] = static_cast<std::uint32_t>(flat.level_sets.size());
      }
      f.split_value = node.split_on_missing ? (node.send_missing_data_right ? INF : -INF) : node.split_value;
      f.left = static_cast<std::uint32_t>(node.left->id);
      f.attribute_and_missing = 2 * static_cast<std::uint32_t>(node.split_attribute) + (node.send_missing_data_right ? 1 : 0);
    }
  });
  if (custom_splits) {
    std::vector<FlatNode>().swap(flat.nodes);
  }
  flat_[t] = std::move(flat);
}

namespace {

// calls visit(position, depth) for all nodes, in the order of visit_nodes()
template <class Visit>
void visit_flat(const std::vector<FlatNode>& nodes, Visit visit) {
  std::vector<std::pair<std::uint32_t, int>> todo(1, std::make_pair(0u, 1));
  while (!todo.empty()) {
    const std::uint32_t i = todo.back().first;
    const int depth = todo.back().second;
    todo.pop_back();
    visit(i, depth);
    if (nodes[i].left != i) {
      todo.emplace_back(nodes[i].left + 1, depth + 1);
      todo.emplace_back(nodes[i].left, depth + 1);
    }
  }
}

// Gives the leaves their row numbers, which are here from left to right
void give_rows(Node& root, std::vector<int>& rows) {
  auto next = rows.begin();
  visit_nodes(&root, [&](Node& node) {
    if (node.is_leaf) {
      node.own_indices.assign(next, next + node.size);
      next += node.size;
      node.size = -1;  // as in all leaves that have their row numbers
    }
  });
  rows.clear();
}

}  // namespace

// Keeps a finished tree in a tenth of the memory. Custom functions are to find the forest as they know it, also those that look at other trees or
// keep pointers to nodes. So with any custom function nothing is dropped, and set_hooks() brings back what was.
void ForestModel::drop_nodes(int t, BuildMemory* memory) {
  std::lock_guard<std::mutex> lock(node_mutexes_[t]);
  Tree& tree = *forest_.trees[t];
  FlatTree& flat = flat_[t];
  const bool has_rows = memory != nullptr && !memory->rows.empty();  // the leaves have none then
  if (keep_nodes_ || flat.nodes.empty() || (!tree.other_indices.empty() && !settings_.honest) ||
      std::any_of(tree.nodes.begin(), tree.nodes.end(), [](const std::unique_ptr<Node>& node) { return !node->other_info.empty() || !node->y_preds.empty(); })) {
    if (has_rows) {  // a custom function was set while the tree grew
      give_rows(*tree.root, memory->rows);
    }
    return;
  }
  flat.costs.resize(tree.nodes.size());
  flat.sizes.resize(tree.nodes.size());
  if (has_rows) {
    flat.rows = std::move(memory->rows);
    memory->rows.clear();
  } else {
    flat.rows.reserve(tree.bootstrap_indices.size());
  }
  visit_nodes(tree.root, [&](Node& node) {
    flat.costs[node.id] = node.node_cost;
    flat.sizes[node.id] = static_cast<std::uint32_t>(node.nodeSize()) | (node.split_on_missing ? ON_MISSING : 0);
    if (node.is_leaf && !has_rows) {
      flat.rows.insert(flat.rows.end(), node.own_indices.begin(), node.own_indices.end());
    }
  });
  tree.root = nullptr;
  if (memory != nullptr) {
    memory->nodes.insert(memory->nodes.end(), std::make_move_iterator(tree.nodes.rbegin()), std::make_move_iterator(tree.nodes.rend()));
  }
  std::vector<std::unique_ptr<Node>>().swap(tree.nodes);
  dropped_[t] = true;
}

std::vector<std::unique_ptr<Node>> ForestModel::make_nodes(int t) const {
  const FlatTree& flat = flat_[t];
  std::vector<std::unique_ptr<Node>> nodes(flat.nodes.size());
  for (std::unique_ptr<Node>& node : nodes) {
    node.reset(new Node());
  }
  auto next = flat.rows.begin();
  std::vector<std::uint32_t> todo(1, 0);
  while (!todo.empty()) {
    const std::uint32_t i = todo.back();
    todo.pop_back();
    const FlatNode& f = flat.nodes[i];
    Node& node = *nodes[i];
    node.tree = forest_.trees[t].get();
    node.id = static_cast<int>(i);
    node.y_pred = flat.y_preds[i];
    node.node_cost = flat.costs[i];
    const int size = static_cast<int>(flat.sizes[i] & ~ON_MISSING);
    if (f.left == i) {
      node.is_leaf = true;
      node.own_indices.assign(next, next + size);
      next += size;
      continue;
    }
    node.size = size;
    node.split_on_missing = (flat.sizes[i] & ON_MISSING) != 0;
    node.split_value = node.split_on_missing ? MISSING : f.split_value;
    node.split_attribute = static_cast<int>(f.attribute_and_missing >> 1);
    node.send_missing_data_right = (f.attribute_and_missing & 1) != 0;
    if (!flat.set_of_node.empty() && flat.set_of_node[i] != 0) {
      node.left_levels = flat.level_sets[flat.set_of_node[i] - 1];
    }
    node.left = nodes[f.left].get();
    node.right = nodes[f.left + 1].get();
    node.left->parent = node.right->parent = &node;
    node.left->depth = node.right->depth = node.depth + 1;
    todo.push_back(f.left + 1);
    todo.push_back(f.left);
  }
  if (settings_.honest) {
    show_estimates_twice(nodes);
  }
  return nodes;
}

void ForestModel::restore_nodes(int t) const {
  if (!dropped_[t]) {
    return;
  }
  std::lock_guard<std::mutex> lock(node_mutexes_[t]);
  if (!dropped_[t]) {
    return;  // another thread was faster
  }
  Tree& tree = *forest_.trees[t];
  tree.nodes = make_nodes(t);
  tree.root = tree.nodes[0].get();
  FlatTree& flat = const_cast<FlatTree&>(flat_[t]);
  std::vector<double>().swap(flat.costs);
  std::vector<std::uint32_t>().swap(flat.sizes);
  std::vector<int>().swap(flat.rows);
  dropped_[t] = false;
}

void ForestModel::with_nodes(int t, const std::function<void(Node&)>& f) const {
  std::vector<std::unique_ptr<Node>> nodes;
  {
    std::lock_guard<std::mutex> lock(node_mutexes_[t]);
    if (dropped_[t]) {
      nodes = make_nodes(t);
    }
  }
  f(nodes.empty() ? *forest_.trees[t]->root : *nodes[0]);
}

void ForestModel::locate(int t, const double* rows, int num_rows, std::uint32_t* leaves) const {
  const FlatTree& flat = flat_[t];
  if (!flat.set_of_node.empty()) {
    for (int i = 0; i < num_rows; i++) {
      const double* x = rows + static_cast<std::size_t>(i) * static_cast<std::size_t>(p());
      std::uint32_t at = 0;
      while (flat.nodes[at].left != at) {
        at = flat.nodes[at].left + (flat.goes_right(at, x[flat.nodes[at].attribute_and_missing >> 1]) ? 1 : 0);
      }
      leaves[i] = at;
    }
    return;
  }
  kernels().locate(flat_[t].nodes.data(), rows, static_cast<std::size_t>(p()), num_rows, leaves);
}

void ForestModel::leaves_of(int t, const double* rows, int num_rows, const Hooks& hooks, std::vector<const Node*>& leaves) const {
  leaves.resize(num_rows);
  restore_nodes(t);
  if (flat_[t].nodes.empty()) {
    for (int i = 0; i < num_rows; i++) {
      const Node* node = forest_.trees[t]->root;
      while (!node->is_leaf) {
        node = next_node(*node, rows + static_cast<std::size_t>(i) * p(), p(), hooks);
      }
      leaves[i] = node;
    }
    return;
  }
  std::vector<std::uint32_t> positions(num_rows);
  locate(t, rows, num_rows, positions.data());
  for (int i = 0; i < num_rows; i++) {
    leaves[i] = forest_.trees[t]->nodes[positions[i]].get();
  }
}

void ForestModel::outputs_of(const Node& leaf, const double* x, const Hooks& hooks, int num_outputs, double* out) const {
  std::vector<double> predicted;
  if (hooks.leaf_predict != nullptr) {
    call_hook("leaf_predict_script", hooks.leaf_predict, leaf, x, p(), predicted);
  } else if (num_outputs == 1) {
    out[0] = leaf.y_pred;
    return;
  }
  const std::vector<double>& values = hooks.leaf_predict != nullptr ? predicted : leaf.y_preds;
  if (values.size() != static_cast<std::size_t>(num_outputs)) {
    throw std::runtime_error("the custom function of leaf_predict_script must return the same number of values for every observation, not " +
                             std::to_string(num_outputs) + " and " + std::to_string(values.size()));
  }
  std::copy(values.begin(), values.end(), out);
}

int ForestModel::num_outputs() {
  int t = 0;
  while (t < forest_.num_trees && !completed(t)) {
    t++;
  }
  if (t == forest_.num_trees) {
    return 1;
  }
  return num_outputs_of(t, hooks());
}

// Of tree t. A custom prediction in the leaf is asked for the first row of the training data.
int ForestModel::num_outputs_of(int t, const Hooks& hooks) const {
  if (hooks.leaf_predict == nullptr) {
    return num_leaf_values_;
  }
  const VectorXd x = forest_.data.X.row(0);
  std::vector<const Node*> leaves;
  leaves_of(t, x.data(), 1, hooks, leaves);
  std::vector<double> predicted;
  call_hook("leaf_predict_script", hooks.leaf_predict, *leaves[0], x.data(), p(), predicted);
  if (predicted.empty()) {
    throw std::runtime_error("the custom function of leaf_predict_script returned no number");
  }
  return static_cast<int>(predicted.size());
}

// --- The out-of-bag cost by iteration, and convergence ---

int ForestModel::num_trees_of_last_cost() const {
  std::lock_guard<std::mutex> lock(oob_mutex_);
  return num_trees_of_last_cost_ > 0 ? num_trees_of_last_cost_ : static_cast<int>(oob_costs_by_iteration_.size());
}

std::vector<double> ForestModel::oob_costs_by_iteration() const {
  std::lock_guard<std::mutex> lock(oob_mutex_);
  return oob_costs_by_iteration_;
}

bool ForestModel::complete(int t) {
  std::lock_guard<std::mutex> lock(completion_mutex_);
  if (converged_) {
    return false;
  }
  forest_.trees[t]->completed.store(true, std::memory_order_release);
  return true;
}

// Called by the worker that has built this tree, which is completed then, unless the forest has converged without it. Each tree adds one cost, except that those
// completed while nobody tracked the cost are taken in together with the next one. With several threads the trees come in any order, but are counted in that of
// their numbers: a tree waits until all before it are completed.
bool ForestModel::tree_completed(int completed_tree) {
  if (!settings_.stop_at_convergence && !track_oob_costs_) {
    int missed = num_missed_;
    while (missed <= completed_tree && !num_missed_.compare_exchange_weak(missed, completed_tree + 1)) {
    }
    forest_.trees[completed_tree]->completed.store(true, std::memory_order_release);
    return true;
  }
  const Hooks hooks = this->hooks();
  oob_of_trees_[completed_tree] = oob_of_tree(completed_tree, hooks);
  if (any_hook(hooks)) {
    // Custom functions may be called here. They expect that no other is called at the same time that is not called in parallel anyway, and that all trees before a
    // round are counted when it is prepared. So wait.
    std::lock_guard<std::mutex> lock(oob_mutex_);
    if (!complete(completed_tree)) {
      return false;
    }
    if (!stop_) {
      count_trees(hooks);
    }
    return true;
  }
  if (!complete(completed_tree)) {
    return false;
  }
  // Trees that are completed while the forest is halted are counted too, as they are a part of it. If it has converged, complete() has given up the others.
  // Only the thread that finds no other waiting tree counts, also for those that come in the meantime. The others go on building, unless too much waits.
  const int MOST_WAITING = 64;
  const int num_waiting = num_waiting_.fetch_add(1);
  if (num_waiting >= MOST_WAITING) {
    std::lock_guard<std::mutex> lock(oob_mutex_);  // until who counts has caught up
  }
  if (num_waiting > 0) {
    return true;
  }
  int seen;
  do {
    seen = num_waiting_;
    std::lock_guard<std::mutex> lock(oob_mutex_);
    if (!converged_) {
      count_trees(hooks);
    }
  } while (num_waiting_.fetch_sub(seen) != seen);  // if something is thrown before, the forest is stopped and nobody needs to count any more
  return true;
}

std::unique_ptr<ForestModel::OobOfTree> ForestModel::oob_of_tree(int t, const Hooks& hooks) const {
  if (flat_[t].nodes.empty() || hooks.leaf_predict != nullptr || hooks.aggregation != nullptr || num_leaf_values_ > 1) {
    return nullptr;
  }
  std::unique_ptr<OobOfTree> oob(new OobOfTree());
  std::vector<int>& oob_rows = oob->rows;
  for (int i = 0; i < n(); i++) {
    if (forest_.trees[t]->is_oob[i]) {
      oob_rows.push_back(i);
    }
  }
  const std::vector<double> rows = oob_features(oob_rows);
  std::vector<std::uint32_t> positions(oob_rows.size());
  locate(t, rows.data(), static_cast<int>(oob_rows.size()), positions.data());
  oob->y_hats.resize(oob_rows.size());
  for (std::size_t k = 0; k < oob_rows.size(); k++) {
    oob->y_hats[k] = flat_[t].y_preds[positions[k]];
  }
  if (settings_.stop_at_convergence && hooks.converged == nullptr && needs_resamples(hooks)) {
    oob->weights = replicate_weights(t);
  }
  return oob;
}

// these rows of the training data, one after the other
std::vector<double> ForestModel::oob_features(const std::vector<int>& oob_rows) const {
  const std::size_t width = static_cast<std::size_t>(p());
  std::vector<double> rows(oob_rows.size() * width);
  for (int j = 0; j < p(); j++) {
    for (std::size_t k = 0; k < oob_rows.size(); k++) {
      rows[k * width + static_cast<std::size_t>(j)] = forest_.data.X(oob_rows[k], j);
    }
  }
  return rows;
}

// Counts all trees whose turn it is
void ForestModel::count_trees(const Hooks& hooks) {
  const int missed = num_missed_.exchange(0);
  if (missed > 0) {  // not up to the last completed tree, which depends on the threads
    num_oob_together_ = std::max(num_oob_together_, std::min(missed + 1, limit_));
  }
  const bool keep_all = hooks.aggregation != nullptr;
  const bool replicate = settings_.stop_at_convergence && hooks.converged == nullptr && !keep_all && needs_resamples(hooks);
  if (oob_counts_.empty() || (keep_all && oob_trees_.empty()) || (replicate && replicate_counts_.empty())) {
    // begin (again, if there are other custom functions now)
    num_oob_together_ = std::max(num_oob_together_, num_oob_seen_);
    num_oob_seen_ = 0;
    oob_counts_.assign(n(), 0);
    oob_num_outputs_ = num_outputs();
    oob_sums_.assign(static_cast<std::size_t>(n()) * oob_num_outputs_, 0);
    oob_votes_.assign(forest_.data.is_a_regression || oob_num_outputs_ > 1 ? 0 : n(), std::vector<int>());
    oob_trees_.assign(keep_all ? n() : 0, TreesOfRow());
    oob_sum_sq_.assign(n(), 0);
    double sum_weights = 0, sum = 0, sum_sq = 0;
    for (int pass = 0; pass < 2; pass++) {
      for (int i = 0; i < n(); i++) {
        const double y = forest_.data.y[i], weight = weight_of(forest_.data, i);
        if (is_missing(y)) {
          continue;
        }
        if (pass == 0) {
          sum_weights += weight;
          sum += weight * y;
        } else {
          sum_sq += weight * (y - sum / sum_weights) * (y - sum / sum_weights);
        }
      }
    }
    y_variance_ = sum_weights > 0 ? sum_sq / sum_weights : 0;
    if (replicate) {
      num_classes_ = 0;
      if (!oob_votes_.empty()) {
        num_classes_ = 1;
        for (double y : forest_.data.y) {
          num_classes_ = is_missing(y) ? num_classes_ : std::max(num_classes_, 1 + static_cast<int>(y));
        }
      }
      const std::size_t cells = choose_replicate_rows() * NUM_REPLICATES;
      replicate_sums_.assign(oob_votes_.empty() ? cells * oob_num_outputs_ : 0, 0);
      replicate_counts_.assign(cells * std::max(1, num_classes_), 0);
    }
  }
  std::vector<double> rows, y_hats(oob_num_outputs_);
  std::vector<const Node*> leaves;
  while (num_oob_seen_ < forest_.num_trees && completed(num_oob_seen_)) {
    const int t = num_oob_seen_++;
    std::unique_ptr<OobOfTree> oob = std::move(oob_of_trees_[t]);
    const bool one_number = hooks.leaf_predict == nullptr && oob_num_outputs_ == 1 && oob_trees_.empty();
    if (oob == nullptr && one_number) {
      oob = oob_of_tree(t, hooks);  // completed while nobody tracked the cost, or while there were other custom functions
    }
    const bool is_ready = one_number && oob != nullptr;
    if (!is_ready) {
      oob.reset(new OobOfTree());
      for (int i = 0; i < n(); i++) {
        if (forest_.trees[t]->is_oob[i]) {
          oob->rows.push_back(i);
        }
      }
      rows = oob_features(oob->rows);
      leaves_of(t, rows.data(), static_cast<int>(oob->rows.size()), hooks, leaves);
    }
    if (replicate && oob->weights.empty()) {
      oob->weights = replicate_weights(t);
    }
    const std::vector<int>&oob_rows = oob->rows, &weights = oob->weights;
    for (std::size_t k = 0; k < oob_rows.size(); k++) {
      const int i = oob_rows[k];
      if (is_ready) {
        y_hats[0] = oob->y_hats[k];
      } else {
        outputs_of(*leaves[k], rows.data() + k * static_cast<std::size_t>(p()), hooks, oob_num_outputs_, y_hats.data());
      }
      // the sum of squared deviations from the running mean (Welford 1962, Note on a method for calculating corrected sums of squares and products,
      // https://doi.org/10.1080/00401706.1962.10490022)
      if (oob_counts_[i] > 0) {
        const double deviation = y_hats[0] - oob_sums_[static_cast<std::size_t>(i) * oob_num_outputs_] / oob_counts_[i];
        oob_sum_sq_[i] += deviation * deviation * oob_counts_[i] / (oob_counts_[i] + 1);
      }
      if (replicate) {
        add_to_replicates(i, y_hats, weights);
      }
      oob_counts_[i]++;
      for (int l = 0; l < oob_num_outputs_; l++) {
        oob_sums_[static_cast<std::size_t>(i) * oob_num_outputs_ + l] += y_hats[l];
      }
      if (!oob_trees_.empty()) {
        oob_trees_[i].y_hats.insert(oob_trees_[i].y_hats.end(), y_hats.begin(), y_hats.end());
        oob_trees_[i].trees.push_back(t);
        oob_trees_[i].leaves.push_back(leaves[k]);
      }
      const double y_hat = y_hats[0];
      if (!oob_votes_.empty() && y_hat >= 0 && y_hat < 1e6) {
        std::vector<int>& votes = oob_votes_[i];
        const std::size_t k_class = static_cast<std::size_t>(y_hat);
        votes.resize(std::max(votes.size(), k_class + 1), 0);
        votes[k_class]++;
      }
    }
    if (num_oob_seen_ >= num_oob_together_ && cost_of_trees_so_far(hooks)) {
      std::lock_guard<std::mutex> lock(completion_mutex_);
      converged_ = true;
      // Trees that other threads have completed in the meantime are not a part of the forest. Their memory stays, as somebody may be looking at them.
      for (int later = num_oob_seen_; later < std::min<int>(next_tree_, forest_.num_trees); later++) {
        forest_.trees[later]->completed.store(false, std::memory_order_release);
      }
      stop_all();
      return;
    }
  }
}

// Notes the cost of the trees that are counted so far, if somebody wants it. Returns whether the forest has converged.
bool ForestModel::cost_of_trees_so_far(const Hooks& hooks) {
  // A custom aggregation is called for every row and gets the predictions of all trees so far. So unless somebody wants the cost after each tree, it is
  // not computed: the gap to infinitely many trees does not need it.
  if (hooks.aggregation == nullptr || track_oob_costs_ || hooks.converged != nullptr) {
    oob_costs_by_iteration_.push_back(current_oob_cost(hooks));
    num_trees_of_last_cost_ = num_oob_seen_;
  } else {
    check_that_cost_is_known(hooks);
  }
  if (!settings_.stop_at_convergence) {
    return false;
  }
  if (hooks.converged != nullptr) {
    bool converged = false;
    call_hook("convergence_script", hooks.converged, oob_costs_by_iteration_.data(), static_cast<int>(oob_costs_by_iteration_.size()), forest_,
              converged);
    return converged;
  }
  update_convergence(hooks, num_oob_seen_);
  return convergence_.gap <= settings_.tolerance;  // not if it is NaN
}

void ForestModel::oob_aggregate(int i, const Hooks& hooks, Random& rng, std::vector<double>& y_hat) {
  if (hooks.aggregation != nullptr) {
    const VectorXd x = forest_.data.X.row(i);
    aggregate(oob_trees_[i], oob_num_outputs_, x.data(), i, hooks, y_hat);
    return;
  }
  if (oob_votes_.empty()) {
    y_hat.resize(oob_num_outputs_);
    for (int l = 0; l < oob_num_outputs_; l++) {
      y_hat[l] = oob_sums_[static_cast<std::size_t>(i) * oob_num_outputs_ + l] / oob_counts_[i];
    }
    return;
  }
  y_hat.assign(1, MISSING);
  // one of the classes with the most votes, at random
  const std::vector<int>& votes = oob_votes_[i];
  const int most = votes.empty() ? 0 : *std::max_element(votes.begin(), votes.end());
  int num_modes = static_cast<int>(std::count(votes.begin(), votes.end(), most));
  if (most == 0) {
    return;
  }
  int chosen = rng.rand_int(num_modes);
  for (std::size_t k = 0;; k++) {
    if (votes[k] == most && chosen-- == 0) {
      y_hat[0] = static_cast<double>(k);
      return;
    }
  }
}

namespace {

[[noreturn]] void throw_unknown_cost(std::size_t num_outputs) {
  throw std::runtime_error("the cost of predictions with " + std::to_string(num_outputs) +
                           " numbers is unknown, so there is no convergence. An oob_cost_calculation_script or a convergence_script is needed.");
}

}  // namespace

// As current_oob_cost() does, but it looks at one row: how many numbers the aggregation gives does not depend on the row
void ForestModel::check_that_cost_is_known(const Hooks& hooks) {
  if (hooks.oob_cost != nullptr) {
    return;
  }
  const auto row = std::find_if(oob_counts_.begin(), oob_counts_.end(), [](int count) { return count > 0; });
  if (row != oob_counts_.end()) {
    Random rng(0);
    std::vector<double> predicted;
    oob_aggregate(static_cast<int>(row - oob_counts_.begin()), hooks, rng, predicted);
    if (predicted.size() > 1) {
      throw_unknown_cost(predicted.size());
    }
  }
}

// Of all trees so far, as oob_summary() does in the end: rows without an out-of-bag prediction add nothing, nor do those without a response, except that a custom cost
// is asked what it makes of these. MISSING if no row is left, or if predictions have several numbers and there is no custom cost.
double ForestModel::current_oob_cost(const Hooks& hooks) {
  Random rng(num_oob_seen_ - 1);  // for ties between classes. From the number of trees, so that it does not matter whether the cost was tracked all the time
  double cost = 0;
  // of the responses with a prediction: their weight, mean and squared distances from it (Welford 1962)
  double sum_weights = 0, mean = 0, around_mean = 0;
  bool left_out = false;
  std::vector<double> predicted;
  for (int i = 0; i < n(); i++) {
    if (oob_counts_[i] == 0) {
      continue;
    }
    const double y = forest_.data.y[i];
    if (is_missing(y) && hooks.oob_cost == nullptr) {
      left_out = true;
      continue;
    }
    const double weight = weight_of(forest_.data, i);
    if (weight > 0) {
      sum_weights += weight;
      const double distance = y - mean;
      mean += distance * weight / sum_weights;
      around_mean += weight * distance * (y - mean);
    }
    oob_aggregate(i, hooks, rng, predicted);
    const double y_hat = predicted[0];
    if (hooks.oob_cost != nullptr) {
      double c = 0;
      call_hook("oob_cost_calculation_script", hooks.oob_cost, predicted.data(), static_cast<int>(predicted.size()), y, i, forest_.data, c);
      cost += c;
    } else if (predicted.size() > 1) {
      if (settings_.stop_at_convergence && hooks.converged == nullptr) {
        throw_unknown_cost(predicted.size());
      }
      return MISSING;
    } else if (forest_.data.is_a_regression) {
      cost += weight * ((y - y_hat) * (y - y_hat));
    } else {
      cost += y == y_hat ? 0 : weight;
    }
  }
  if (hooks.oob_cost != nullptr) {
    return cost;
  }
  if (left_out && sum_weights == 0) {
    return MISSING;
  }
  if (forest_.data.is_a_regression && around_mean == 0) {
    // All responses are equal, as far as they have a prediction. A forest that is right up to the rounding of averages has no cost.
    const double rounding = 1e-12 * std::abs(mean);
    if (cost <= sum_weights * rounding * rounding) {
      return 0;
    }
  }
  return cost / (forest_.data.is_a_regression ? around_mean : sum_weights);
}

Convergence ForestModel::convergence() const {
  std::lock_guard<std::mutex> lock(oob_mutex_);
  return convergence_;
}

// The trees are independent draws given the data. So the expected squared error of an average of B trees is that of infinitely many
// plus V / B, where V is the variance between the trees at a row, averaged over the rows. For other forests there is no such formula: how
// much the error changes if the trees are drawn again from those there are tells how far it is from its limit: a bootstrap of trees (Lopes 2019,
// Estimating the algorithmic variance of randomized ensembles via the bootstrap, https://doi.org/10.1214/18-AOS1707), here with the out-of-bag error.
bool ForestModel::needs_resamples(const Hooks& hooks) const {
  return !forest_.data.is_a_regression || hooks.aggregation != nullptr || hooks.oob_cost != nullptr;
}

void ForestModel::update_convergence(const Hooks& hooks, int num_seen) {
  if (num_seen < MIN_TREES_TO_CONVERGE) {
    return;
  }
  const bool resample = needs_resamples(hooks);
  if (resample && num_seen < next_resampling_) {
    return;
  }
  convergence_.gap = resample ? gap_of_resamples(hooks) : gap_of_average(num_seen);
  // not after every tree: that takes time, and each look at a random number is another chance to stop too early
  next_resampling_ = num_seen + std::max(1, num_seen / 10);
  // the gap falls as 1 / B, that of the resamples (a standard deviation) as 1 / sqrt(B)
  const double ratio = convergence_.gap / settings_.tolerance;
  const double needed = std::ceil(num_seen * (resample ? ratio * ratio : ratio));
  convergence_.num_trees_needed = is_missing(needed) ? 0 : static_cast<int>(std::min(needed, 2e9));
}

// V / B in units of R^2: divided by the variance of the responses. Only rows with two predictions or more have a variance, and only those with a response an error.
double ForestModel::gap_of_average(int num_seen) const {
  double sum = 0, sum_weights = 0;
  for (int i = 0; i < n(); i++) {
    if (oob_counts_[i] >= 2 && !is_missing(forest_.data.y[i])) {
      sum += weight_of(forest_.data, i) * oob_sum_sq_[i] / (oob_counts_[i] - 1);
      sum_weights += weight_of(forest_.data, i);
    }
  }
  if (sum_weights == 0) {
    return MISSING;
  }
  return sum == 0 ? 0 : sum / sum_weights / num_seen / y_variance_;
}

// The numbers of times that a tree is in a bootstrap sample of the trees are nearly independent Poisson(1) numbers (Hanley and MacGibbon 2006, Creating
// non-parametric bootstrap samples using Poisson frequencies, https://doi.org/10.1016/j.cmpb.2006.04.006). So no sample needs to be drawn again when a tree is
// added. Such a number is how many uniform numbers can be multiplied before the product is at most exp(-1).
std::vector<int> ForestModel::replicate_weights(int t) const {
  const double exp_minus_1 = 0.36787944117144233;
  Random rng(tree_seeds_[t] ^ 0x5DEECE66DLL);  // not the numbers that made the tree
  std::vector<int> weights(NUM_REPLICATES, 1);
  for (int r = 1; r < NUM_REPLICATES; r++) {
    int k = 0;
    for (double product = rng.rand(); product > exp_minus_1; product *= rng.rand()) {
      k++;
    }
    weights[r] = k;
  }
  return weights;
}

// Decides which rows have replicates, and returns how many. All rows, unless that would take too much memory. Then it is a random sample, which is
// the same for the same seed: the gap is an average over the rows, which a large sample tells nearly as well.
std::size_t ForestModel::choose_replicate_rows() {
  const std::size_t num = static_cast<std::size_t>(n());
  // a sum is a double, as large as two numbers
  const std::size_t cells = static_cast<std::size_t>(NUM_REPLICATES) * (num_classes_ > 0 ? num_classes_ : 1 + 2 * static_cast<std::size_t>(oob_num_outputs_));
  const std::size_t size = std::min(num, std::max(replicate_limits.min_rows, replicate_limits.max_cells / cells));
  replicate_positions_.clear();
  if (size == num) {
    return num;
  }
  replicate_positions_.assign(num, -1);
  Random rng(tree_seeds_[0] ^ 0x2545F4914F6CDD1DLL);  // not the numbers that made the tree or its replicates
  std::size_t chosen = 0;
  for (std::size_t i = 0; i < num && chosen < size; i++) {
    // so that each set of `size` rows is as likely (selection sampling)
    if (rng.rand() * static_cast<double>(num - i) < static_cast<double>(size - chosen)) {
      replicate_positions_[i] = static_cast<int>(chosen++);
    }
  }
  return size;
}

namespace {

// The loops over the replicates of a row do four at a time, which compilers turn into vector instructions, and then the last three.
const int REPLICATES_BY_4 = NUM_REPLICATES / 4 * 4;

void add_numbers(const int* __restrict from, int* __restrict to) {
  for (int r = 0; r < REPLICATES_BY_4; r++) {
    to[r] += from[r];
  }
  for (int r = REPLICATES_BY_4; r < NUM_REPLICATES; r++) {
    to[r] += from[r];
  }
}

void largest(const int* __restrict numbers, int* __restrict most) {
  for (int r = 0; r < REPLICATES_BY_4; r++) {
    most[r] = numbers[r] > most[r] ? numbers[r] : most[r];
  }
  for (int r = REPLICATES_BY_4; r < NUM_REPLICATES; r++) {
    most[r] = numbers[r] > most[r] ? numbers[r] : most[r];
  }
}

void count_equal(const int* __restrict a, const int* __restrict b, int* __restrict count) {
  for (int r = 0; r < REPLICATES_BY_4; r++) {
    count[r] += a[r] == b[r] ? 1 : 0;
  }
  for (int r = REPLICATES_BY_4; r < NUM_REPLICATES; r++) {
    count[r] += a[r] == b[r] ? 1 : 0;
  }
}

// Adds the misclassification of a row in each replicate, as gap_of_resamples() defines it. votes: for each class those of all replicates
void add_misclassification(const int* votes, int num_classes, double y, double weight, std::vector<double>& costs, std::vector<double>& sum_weights) {
  int most[NUM_REPLICATES] = {0}, num_modes[NUM_REPLICATES] = {0}, right[NUM_REPLICATES] = {0};  // right: is y one of the modes?
  for (int k = 0; k < num_classes; k++) {
    largest(votes + static_cast<std::size_t>(k) * NUM_REPLICATES, most);
  }
  for (int k = 0; k < num_classes; k++) {
    count_equal(votes + static_cast<std::size_t>(k) * NUM_REPLICATES, most, num_modes);
    if (y == k) {
      count_equal(votes + static_cast<std::size_t>(k) * NUM_REPLICATES, most, right);
    }
  }
  for (int r = 0; r < NUM_REPLICATES; r++) {
    if (most[r] > 0) {
      costs[r] += weight * (static_cast<double>(num_modes[r] - right[r]) / num_modes[r]);
      sum_weights[r] += weight;
    }
  }
}

}  // namespace

// adds what a tree predicts for row i to every replicate, as often as the tree is in it
void ForestModel::add_to_replicates(int i, const std::vector<double>& y_hat, const std::vector<int>& weights) {
  const int position = replicate_position(i);
  if (position < 0 || std::any_of(y_hat.begin(), y_hat.end(), is_missing)) {
    return;
  }
  const std::size_t row = static_cast<std::size_t>(position) * NUM_REPLICATES;
  if (num_classes_ == 0) {
    for (int r = 0; r < NUM_REPLICATES; r++) {
      for (std::size_t l = 0; l < y_hat.size(); l++) {
        replicate_sums_[(row + r) * y_hat.size() + l] += weights[r] * y_hat[l];
      }
      replicate_counts_[row + r] += weights[r];
    }
    return;
  }
  const int k = y_hat[0] >= 1 && y_hat[0] < num_classes_ ? static_cast<int>(y_hat[0]) : 0;
  add_numbers(weights.data(), replicate_counts_.data() + row * num_classes_ + static_cast<std::size_t>(k) * NUM_REPLICATES);
}

// for row i, in units of 1 - R^2, of the misclassification rate, or of the custom cost
double ForestModel::cost_of(const std::vector<double>& y_hat, int i, const Hooks& hooks) const {
  const double y = forest_.data.y[i];
  if (hooks.oob_cost != nullptr) {
    double cost = 0;
    call_hook("oob_cost_calculation_script", hooks.oob_cost, y_hat.data(), static_cast<int>(y_hat.size()), y, i, forest_.data, cost);
    return cost;
  }
  if (forest_.data.is_a_regression) {
    return y_hat[0] == y ? 0 : (y_hat[0] - y) * (y_hat[0] - y) / y_variance_;
  }
  return y_hat[0] != y ? 1 : 0;
}

namespace {

// The positions 0, 1, ... of the trees, each times[tree] times. How often is a random number, which the processor cannot guess. So up to 4 times are
// written without looking, and those too many are overwritten.
void choose_trees(const std::vector<int>& trees, const int* times, std::vector<std::size_t>& chosen) {
  std::size_t size = 0;
  for (int t : trees) {
    size += static_cast<std::size_t>(times[t]);
  }
  chosen.resize(size + 4);
  std::size_t at = 0;
  for (std::size_t k = 0; k < trees.size(); k++) {
    const int time = times[trees[k]];
    std::size_t* to = chosen.data() + at;
    to[0] = to[1] = to[2] = to[3] = k;
    for (int more = 4; more < time; more++) {
      to[more] = k;
    }
    at += static_cast<std::size_t>(time);
  }
  chosen.resize(size);
}

}  // namespace

// the typical distance (root mean square) of the error of the resampled forests from that of the forest
double ForestModel::gap_of_resamples(const Hooks& hooks) {
  std::vector<double> costs(NUM_REPLICATES, 0), sum_weights(NUM_REPLICATES, 0);
  // for each replicate, how often each tree is in it
  const std::size_t num_trees = static_cast<std::size_t>(forest_.num_trees);
  std::vector<int> times;
  if (hooks.aggregation != nullptr) {
    times.resize(num_trees * NUM_REPLICATES);
    for (int t = 0; t < num_oob_seen_; t++) {
      const std::vector<int> weights = replicate_weights(t);
      for (std::size_t r = 0; r < weights.size(); r++) {
        times[r * num_trees + static_cast<std::size_t>(t)] = weights[r];
      }
    }
  }
  const std::size_t num_outputs = static_cast<std::size_t>(oob_num_outputs_);
  std::vector<double> y_hat;
  TreesOfRow resample;
  std::vector<std::size_t> chosen;  // positions in oob_trees_[i], each as often as its tree is in the replicate
  for (int i = 0; i < n(); i++) {
    const int position = hooks.aggregation != nullptr ? 0 : replicate_position(i);
    if (is_missing(forest_.data.y[i]) || position < 0) {
      continue;
    }
    // a custom cost takes the weight of the observation into account itself, if it wants to
    const double weight = hooks.oob_cost != nullptr ? 1 : weight_of(forest_.data, i);
    const std::size_t row = static_cast<std::size_t>(position) * NUM_REPLICATES;
    if (hooks.aggregation == nullptr && hooks.oob_cost == nullptr && num_classes_ > 0) {
      add_misclassification(replicate_counts_.data() + row * num_classes_, num_classes_, forest_.data.y[i], weight, costs, sum_weights);
      continue;
    }
    const VectorXd x = hooks.aggregation != nullptr ? VectorXd(forest_.data.X.row(i)) : VectorXd();
    for (int r = 0; r < NUM_REPLICATES; r++) {
      double cost = 0;
      if (hooks.aggregation != nullptr) {
        const TreesOfRow& all = oob_trees_[i];
        choose_trees(all.trees, times.data() + static_cast<std::size_t>(r) * num_trees, chosen);
        if (chosen.empty()) {
          continue;
        }
        resample.y_hats.resize(chosen.size() * num_outputs);
        resample.trees.resize(chosen.size());
        resample.leaves.resize(chosen.size());
        for (std::size_t k = 0; k < chosen.size(); k++) {
          resample.trees[k] = all.trees[chosen[k]];
          resample.leaves[k] = all.leaves[chosen[k]];
        }
        for (std::size_t k = 0; k < chosen.size(); k++) {
          for (std::size_t l = 0; l < num_outputs; l++) {
            resample.y_hats[k * num_outputs + l] = all.y_hats[chosen[k] * num_outputs + l];
          }
        }
        aggregate(resample, oob_num_outputs_, x.data(), i, hooks, y_hat);
        cost = cost_of(y_hat, i, hooks);
      } else if (num_classes_ == 0) {
        if (replicate_counts_[row + r] == 0) {
          continue;
        }
        y_hat.resize(num_outputs);
        for (std::size_t l = 0; l < num_outputs; l++) {
          y_hat[l] = replicate_sums_[(row + r) * num_outputs + l] / replicate_counts_[row + r];
        }
        cost = cost_of(y_hat, i, hooks);
      } else {
        // the average cost of the classes with the most votes: a tie is broken at random, which is not what is measured here
        const int* votes = replicate_counts_.data() + row * num_classes_ + r;
        int most = 0;
        for (int k = 0; k < num_classes_; k++) {
          most = std::max(most, votes[k * NUM_REPLICATES]);
        }
        if (most == 0) {
          continue;
        }
        int num_modes = 0;
        for (int k = 0; k < num_classes_; k++) {
          if (votes[k * NUM_REPLICATES] == most) {
            y_hat.assign(1, k);
            cost += cost_of(y_hat, i, hooks);
            num_modes++;
          }
        }
        cost /= num_modes;
      }
      costs[r] += weight * cost;
      sum_weights[r] += weight;
    }
  }
  double sum_sq = 0;
  int num_known = 0;
  for (int r = 1; r < NUM_REPLICATES; r++) {
    if (sum_weights[0] > 0 && sum_weights[r] > 0) {
      const double change = costs[r] / sum_weights[r] - costs[0] / sum_weights[0];
      sum_sq += change * change;
      num_known++;
    }
  }
  return num_known == 0 ? MISSING : std::sqrt(sum_sq / num_known);
}

// --- Prediction ---

void ForestModel::parallel_for(int n, int num_threads, const Poll& poll, const std::function<void(int)>& f) {
  num_threads = std::max(1, std::min(num_threads, n));
  if (num_threads == 1) {
    auto last_poll = std::chrono::steady_clock::now();
    for (int i = 0; i < n; i++) {
      f(i);
      const auto now = std::chrono::steady_clock::now();
      if (now - last_poll > std::chrono::milliseconds(100)) {
        poll();
        last_poll = now;
      }
    }
    return;
  }
  std::atomic<int> next{0};
  std::atomic<bool> stop{false};
  std::mutex mutex;
  std::condition_variable finished;
  std::exception_ptr error;
  int num_running = 0;
  const auto work = [&] {
    try {
      for (int i = next++; i < n && !stop; i = next++) {
        f(i);
      }
    } catch (...) {
      stop = true;
      std::lock_guard<std::mutex> lock(mutex);
      if (!error) {
        error = std::current_exception();
      }
    }
    std::lock_guard<std::mutex> lock(mutex);
    num_running--;
    finished.notify_all();
  };
  std::vector<std::thread> threads;
  for (int i = 0; i < num_threads; i++) {
    {
      std::lock_guard<std::mutex> lock(mutex);
      num_running++;
    }
    try {
      threads.emplace_back([&work] {
        const CloseJavascript at_the_end;
        work();
      });
    } catch (const std::system_error&) {  // no more threads: this one does the work of the missing ones
      work();
      break;
    }
  }
  std::unique_lock<std::mutex> lock(mutex);
  while (!finished.wait_for(lock, std::chrono::milliseconds(100), [&] { return num_running == 0; })) {
    lock.unlock();
    try {
      poll();
    } catch (...) {
      stop = true;
      std::lock_guard<std::mutex> relock(mutex);
      if (!error) {
        error = std::current_exception();
      }
    }
    lock.lock();
  }
  lock.unlock();
  for (std::thread& thread : threads) {
    thread.join();
  }
  if (error) {
    std::rethrow_exception(error);
  }
}

// of_row must have at least one tree
void ForestModel::aggregate(const TreesOfRow& of_row, int num_outputs, const double* x, int row, const Hooks& hooks, std::vector<double>& result) {
  const int num = static_cast<int>(of_row.trees.size());
  // a column for each number
  std::vector<double> columns(of_row.y_hats.size());
  for (int k = 0; k < num; k++) {
    for (int l = 0; l < num_outputs; l++) {
      columns[static_cast<std::size_t>(l) * num + k] = of_row.y_hats[static_cast<std::size_t>(k) * num_outputs + l];
    }
  }
  result.clear();
  if (hooks.aggregation != nullptr) {
    call_hook("aggregation_script", hooks.aggregation, columns.data(), num, num_outputs, x, p(), row, of_row.trees.data(), of_row.leaves.data(),
              forest_, result);
    if (result.empty()) {
      throw std::runtime_error("the custom function of aggregation_script returned no number");
    }
    return;
  }
  for (int l = 0; l < num_outputs; l++) {
    result.push_back(commons_mean(columns.data() + static_cast<std::size_t>(l) * num, num));
  }
}

// Aggregates block by block, so that the predictions of all trees are only kept for the rows of the current blocks
std::vector<double> ForestModel::predict_rows(const double* X, int num_rows, bool only_oob, int num_threads, const Poll& poll,
                                              int* num_outputs, const Passes* passes) {
  std::vector<int> trees;  // fixed now: an asynchronous build may go on
  bool custom_splits = false;
  for (int t = 0; t < forest_.num_trees; t++) {
    if (passes == nullptr ? completed(t) : !(*passes)[t].empty()) {
      trees.push_back(t);
      custom_splits = custom_splits || flat_[t].nodes.empty();
    }
  }
  const Hooks hooks = this->hooks();
  if (custom_splits || hooks.aggregation != nullptr || hooks.leaf_predict != nullptr || num_leaf_values_ > 1) {
    return predict_rows_from_leaves(X, num_rows, only_oob, trees, num_threads, poll, num_outputs, passes);
  }
  if (num_outputs != nullptr) {
    *num_outputs = 1;
  }
  std::vector<double> result(num_rows, MISSING);
  const bool vote = !forest_.data.is_a_regression;
  std::vector<std::vector<double>> modes(vote ? num_rows : 0);
  parallel_for(num_blocks(num_rows), num_threads, poll, [&](int b) {
    const int begin = b * BLOCK, size = std::min(num_rows, begin + BLOCK) - begin;
    std::vector<double> rows;
    copy_rows(X, num_rows, p(), begin, begin + size, rows);
    std::vector<std::vector<double>> y_hats(size);
    for (std::vector<double>& of_row : y_hats) {
      of_row.reserve(trees.size());
    }
    std::vector<std::uint32_t> leaves(size);
    for (int t : trees) {
      locate(t, rows.data(), size, leaves.data());
      const double* y_preds = flat_[t].y_preds.data();
      for (int i = 0; i < size; i++) {
        if ((!only_oob || forest_.trees[t]->is_oob[begin + i]) && (passes == nullptr || (*passes)[t][leaves[i]])) {
          y_hats[i].push_back(y_preds[leaves[i]]);
        }
      }
    }
    for (int i = 0; i < size; i++) {
      if (vote) {
        modes[begin + i] = modes_of(y_hats[i]);
      } else if (!y_hats[i].empty()) {
        result[begin + i] = commons_mean(y_hats[i].data(), static_cast<int>(y_hats[i].size()));
      }
    }
  });
  // Ties are broken at random, in the order of the rows, but the same way in every call
  Random rng(seed_);
  const std::size_t always = settings_.monotone.empty() ? 0 : static_cast<std::size_t>(rng.rand_int(2));  // for all rows, as in vote_of_share()
  for (int i = 0; vote && i < num_rows; i++) {
    if (!settings_.monotone.empty() && !modes[i].empty()) {
      result[i] = modes[i][std::min(always, modes[i].size() - 1)];
    } else if (!modes[i].empty()) {
      result[i] = modes[i][rng.rand_int(static_cast<int>(modes[i].size()))];
    }
  }
  return result;
}

// The same for custom functions that need the leaves or give several numbers
std::vector<double> ForestModel::predict_rows_from_leaves(const double* X, int num_rows, bool only_oob, const std::vector<int>& trees,
                                                          int num_threads, const Poll& poll, int* num_outputs, const Passes* passes) {
  const Hooks hooks = this->hooks();
  const int num_values = trees.empty() ? 1 : this->num_outputs();
  const bool vote = hooks.aggregation == nullptr && !forest_.data.is_a_regression && num_values == 1;
  std::vector<std::vector<double>> results(num_rows);  // the prediction, or the classes with the most votes
  parallel_for(num_blocks(num_rows), num_threads, poll, [&](int b) {
    const int begin = b * BLOCK, size = std::min(num_rows, begin + BLOCK) - begin;
    std::vector<double> rows, y_hat(num_values);
    copy_rows(X, num_rows, p(), begin, begin + size, rows);
    std::vector<TreesOfRow> of_rows(size);
    std::vector<const Node*> leaves;
    for (int t : trees) {
      leaves_of(t, rows.data(), size, hooks, leaves);
      for (int i = 0; i < size; i++) {
        if ((!only_oob || forest_.trees[t]->is_oob[begin + i]) && (passes == nullptr || (*passes)[t][leaves[i]->id])) {
          outputs_of(*leaves[i], rows.data() + static_cast<std::size_t>(i) * p(), hooks, num_values, y_hat.data());
          of_rows[i].y_hats.insert(of_rows[i].y_hats.end(), y_hat.begin(), y_hat.end());
          of_rows[i].trees.push_back(t);
          of_rows[i].leaves.push_back(leaves[i]);
        }
      }
    }
    for (int i = 0; i < size; i++) {
      if (vote) {
        results[begin + i] = modes_of(of_rows[i].y_hats);
      } else if (!of_rows[i].trees.empty()) {
        aggregate(of_rows[i], num_values, rows.data() + static_cast<std::size_t>(i) * p(), only_oob ? begin + i : -1, hooks, results[begin + i]);
      }
    }
  });
  std::size_t width = 0;
  for (std::vector<double>& result : results) {
    if (vote || result.empty()) {
      continue;
    }
    if (width != 0 && result.size() != width) {
      throw std::runtime_error("the custom function of aggregation_script must return the same number of values for every observation, not " +
                               std::to_string(width) + " and " + std::to_string(result.size()));
    }
    width = result.size();
  }
  if (width == 0) {
    width = num_values;
  }
  if (num_outputs != nullptr) {
    *num_outputs = static_cast<int>(width);
  }
  std::vector<double> matrix(width * num_rows, MISSING);
  Random rng(seed_);  // for ties, as in predict_rows()
  for (int i = 0; i < num_rows; i++) {
    const std::vector<double>& result = results[i];
    if (vote && !result.empty()) {
      matrix[i] = result[rng.rand_int(static_cast<int>(result.size()))];
    } else {
      for (std::size_t l = 0; l < result.size(); l++) {
        matrix[l * num_rows + i] = result[l];
      }
    }
  }
  return matrix;
}

std::vector<double> ForestModel::predict_with_parts(const double* x, const std::vector<int>& trees, const std::vector<std::vector<int>>& parts) {
  const Hooks hooks = this->hooks();
  const std::size_t num_values = static_cast<std::size_t>(num_outputs());
  std::vector<double> y_hats(trees.size() * num_values);
  std::vector<const Node*> leaves, of_tree;
  for (std::size_t b = 0; b < trees.size(); b++) {
    leaves_of(trees[b], x, 1, hooks, of_tree);
    leaves.push_back(of_tree[0]);
    outputs_of(*of_tree[0], x, hooks, static_cast<int>(num_values), y_hats.data() + b * num_values);
  }
  std::vector<double> result, of_part;
  TreesOfRow of_row;
  for (const std::vector<int>& part : parts) {
    if (part.empty()) {
      result.push_back(MISSING);
      continue;
    }
    of_row.y_hats.clear();
    of_row.trees.clear();
    of_row.leaves.clear();
    for (int b : part) {
      const double* from = y_hats.data() + static_cast<std::size_t>(b) * num_values;
      of_row.y_hats.insert(of_row.y_hats.end(), from, from + num_values);
      of_row.trees.push_back(trees[b]);
      of_row.leaves.push_back(leaves[b]);
    }
    aggregate(of_row, static_cast<int>(num_values), x, -1, hooks, of_part);
    if (of_part.size() != 1) {
      throw std::invalid_argument("the custom function of aggregation_script returned " + std::to_string(of_part.size()) + " numbers, and one is needed here");
    }
    result.push_back(of_part[0]);
  }
  return result;
}

// The test depends on the leaf only, so it is done once for each leaf that a row reaches, and by one thread for each tree
ForestModel::Passes ForestModel::passes_of(const double* X, int n_star, int num_threads, const Poll& poll) {
  const Hooks hooks = this->hooks();
  if (hooks.predict_if == nullptr) {
    throw std::logic_error("there is no custom function that chooses trees");
  }
  Passes passes(forest_.num_trees);
  parallel_for(forest_.num_trees, num_threads, poll, [&](int t) {
    if (!completed(t)) {
      return;
    }
    restore_nodes(t);
    const std::vector<std::unique_ptr<Node>>& nodes = forest_.trees[t]->nodes;
    std::vector<char> reached(nodes.size(), 0);
    std::vector<double> rows;
    std::vector<const Node*> leaves;
    for (int begin = 0; begin < n_star; begin += BLOCK) {
      const int end = std::min(n_star, begin + BLOCK);
      copy_rows(X, n_star, p(), begin, end, rows);
      leaves_of(t, rows.data(), end - begin, hooks, leaves);
      for (const Node* leaf : leaves) {
        reached[leaf->id] = 1;
      }
    }
    for (std::size_t id = 0; id < reached.size(); id++) {
      if (reached[id]) {
        bool pass = false;
        call_hook("predict_if_script", hooks.predict_if, *nodes[id], pass);
        reached[id] = pass;
      }
    }
    passes[t] = std::move(reached);
  });
  return passes;
}

std::vector<double> ForestModel::predict_if(const double* X, int n_star, int num_threads, const Poll& poll, int* num_outputs) {
  const Passes passes = passes_of(X, n_star, num_threads, poll);
  return predict_rows(X, n_star, false, num_threads, poll, num_outputs, &passes);
}

// --- Class probabilities ---

// Of each node of tree t, num_classes numbers: the shares of the classes in a leaf, NaN if none of its responses is known. They are not kept with the tree,
// as they follow from its observations, which it has in any case. Class weights do not count: they move the predictions towards a class on purpose, and would make its probability wrong. A leaf whose weights are all 0 counts its observations, as its prediction does.
std::vector<double> ForestModel::class_shares(int t, int num_classes) const {
  const Tree& tree = *forest_.trees[t];
  const double* y = tree.responses();
  const std::vector<double>* weights = !tree.weights.empty() ? &tree.weights : !forest_.data.weights.empty() ? &forest_.data.weights : nullptr;
  const bool has_class_weights = !tree.weights.empty() && !forest_.data.class_weights.empty();  // those of the tree have them as a factor
  const std::size_t K = static_cast<std::size_t>(num_classes);
  std::vector<double> shares(flat_[t].y_preds.size() * K, 0);
  const auto add_leaf = [&](std::size_t id, const int* begin, const int* end) {
    double* of_leaf = shares.data() + id * K;
    double total = 0;
    for (const bool weighted : {true, false}) {
      if (weighted && weights == nullptr) {
        continue;
      }
      for (const int* row = begin; row != end; row++) {
        if (!is_missing(y[*row])) {
          const double weight = !weighted ? 1 : has_class_weights ? (*weights)[*row] / class_weight_of(*row) : (*weights)[*row];
          of_leaf[static_cast<std::size_t>(y[*row]) - 1] += weight;
          total += weight;
        }
      }
      if (total > 0) {
        break;
      }
    }
    for (std::size_t k = 0; k < K; k++) {
      of_leaf[k] = total > 0 ? of_leaf[k] / total : MISSING;
    }
  };
  if (!settings_.monotone.empty() && K == 2) {
    // the same within the bounds of the leaves, which are for shares with the weights of the classes
    with_nodes(t, [&](Node& root) {
      const std::vector<double> bounded = bounded_values(root, flat_[t].y_preds.size(), settings_.monotone, settings_.split_rule);
      const std::vector<double>& of_classes = forest_.data.class_weights;
      const double first = of_classes.empty() ? 1 : of_classes[0], second = of_classes.empty() ? 1 : of_classes[1];
      visit_nodes(&root, [&](Node& node) {
        if (node.is_leaf) {
          const double share = bounded[static_cast<std::size_t>(node.id)], x = share / second, y = (1 - share) / first;
          shares[static_cast<std::size_t>(node.id) * K] = y / (x + y);
          shares[static_cast<std::size_t>(node.id) * K + 1] = x / (x + y);
        }
      });
    });
    return shares;
  }
  std::lock_guard<std::mutex> lock(node_mutexes_[t]);
  if (dropped_[t]) {
    const FlatTree& flat = flat_[t];
    const int* next = flat.rows.data();
    visit_flat(flat.nodes, [&](std::uint32_t i, int) {
      if (flat.nodes[i].left == i) {
        const int size = static_cast<int>(flat.sizes[i] & ~ON_MISSING);
        add_leaf(i, next, next + size);
        next += size;
      }
    });
  } else {
    visit_nodes(tree.root, [&](Node& node) {
      if (node.is_leaf) {
        add_leaf(static_cast<std::size_t>(node.id), node.own_indices.data(), node.own_indices.data() + node.own_indices.size());
      }
    });
  }
  return shares;
}

std::vector<double> ForestModel::probabilities_of_rows(const double* X, int num_rows, bool only_oob, int num_classes, int num_threads, const Poll& poll,
                                                       const Passes* passes) {
  std::vector<int> trees;  // fixed now: an asynchronous build may go on
  for (int t = 0; t < forest_.num_trees; t++) {
    if (passes == nullptr ? !completed(t) : (*passes)[t].empty()) {
      continue;
    }
    const Tree& tree = *forest_.trees[t];
    const double* y = tree.responses();
    if (tree.is_a_regression) {
      throw std::invalid_argument("only a classification has class probabilities");
    }
    if ((trees.empty() || !tree.y.empty()) && std::any_of(y, y + n(), [num_classes](double value) { return !is_missing(value) && !(value >= 1 && value <= num_classes); })) {
      throw std::invalid_argument("the responses are not all in the classes 1, ..., " + std::to_string(num_classes));
    }
    trees.push_back(t);
  }
  const Hooks hooks = this->hooks();
  const std::size_t K = static_cast<std::size_t>(num_classes);
  std::vector<double> sums(static_cast<std::size_t>(num_rows) * K, 0);  // row by row
  std::vector<int> counts(num_rows, 0);
  // Some trees at a time, so that the shares of all leaves of the forest need not be in memory together. Each row adds the trees in their order.
  const std::size_t MOST_NUMBERS = std::size_t(1) << 24;
  for (std::size_t first = 0, last = 0; first < trees.size(); first = last) {
    for (std::size_t size = 0; last < trees.size() && (last == first || size < MOST_NUMBERS); last++) {
      size += flat_[trees[last]].y_preds.size() * K;
    }
    std::vector<std::vector<double>> shares(last - first);
    parallel_for(static_cast<int>(shares.size()), num_threads, poll, [&](int s) { shares[s] = class_shares(trees[first + s], num_classes); });
    parallel_for(num_blocks(num_rows), num_threads, poll, [&](int b) {
      const int begin = b * BLOCK, size = std::min(num_rows, begin + BLOCK) - begin;
      std::vector<double> rows;
      copy_rows(X, num_rows, p(), begin, begin + size, rows);
      std::vector<std::uint32_t> positions(size);
      std::vector<const Node*> leaves;
      for (std::size_t s = 0; s < shares.size(); s++) {
        const int t = trees[first + s];
        if (!flat_[t].nodes.empty()) {
          locate(t, rows.data(), size, positions.data());
        } else {
          leaves_of(t, rows.data(), size, hooks, leaves);
          std::transform(leaves.begin(), leaves.end(), positions.begin(), [](const Node* leaf) { return static_cast<std::uint32_t>(leaf->id); });
        }
        for (int i = 0; i < size; i++) {
          const double* of_leaf = shares[s].data() + positions[i] * K;
          if ((only_oob && !forest_.trees[t]->is_oob[begin + i]) || (passes != nullptr && !(*passes)[t][positions[i]]) || is_missing(of_leaf[0])) {
            continue;
          }
          double* sum = sums.data() + static_cast<std::size_t>(begin + i) * K;
          for (std::size_t k = 0; k < K; k++) {
            sum[k] += of_leaf[k];
          }
          counts[begin + i]++;
        }
      }
    });
  }
  std::vector<double> result(sums.size(), MISSING);
  for (std::size_t i = 0; i < counts.size(); i++) {
    for (std::size_t k = 0; k < K && counts[i] > 0; k++) {
      result[k * counts.size() + i] = sums[i * K + k] / counts[i];
    }
  }
  return result;
}

std::vector<double> ForestModel::class_probabilities(const double* X, int n_star, int num_classes, int num_threads, const Poll& poll) {
  return probabilities_of_rows(X, n_star, false, num_classes, num_threads, poll);
}

std::vector<double> ForestModel::class_probabilities_if(const double* X, int n_star, int num_classes, int num_threads, const Poll& poll) {
  const Passes passes = passes_of(X, n_star, num_threads, poll);
  return probabilities_of_rows(X, n_star, false, num_classes, num_threads, poll, &passes);
}

std::vector<double> ForestModel::class_probabilities_out_of_bag(int num_classes, int num_threads, const Poll& poll) {
  return probabilities_of_rows(forest_.data.X.data(), n(), true, num_classes, num_threads, poll);
}

std::vector<double> ForestModel::predict(const double* X, int n_star, int num_threads, const Poll& poll, int* num_outputs) {
  return predict_rows(X, n_star, false, num_threads, poll, num_outputs);
}

std::vector<double> ForestModel::predict_out_of_bag(int num_threads, const Poll& poll, int* num_outputs) {
  if (!is_building() && progress() == forest_.num_trees && is_plain()) {
    if (num_outputs != nullptr) {
      *num_outputs = 1;
    }
    return predict_plain_out_of_bag(num_threads, poll);
  }
  return predict_rows(forest_.data.X.data(), n(), true, num_threads, poll, num_outputs);
}

// `out` belongs to the caller
void ForestModel::predict_all_trees(const double* X, int n_star, bool only_oob, double* out, int num_threads, const Poll& poll,
                                    int num_outputs) {
  const Hooks hooks = this->hooks();
  std::vector<char> use(forest_.num_trees);  // fixed now: an asynchronous build may go on
  for (int t = 0; t < forest_.num_trees; t++) {
    use[t] = completed(t);
  }
  if (this->num_outputs() != num_outputs) {  // the first tree was completed after the caller asked
    std::fill(use.begin(), use.end(), 0);
  }
  bool from_leaves = hooks.leaf_predict != nullptr || num_outputs > 1;
  for (int t = 0; t < forest_.num_trees; t++) {
    from_leaves = from_leaves || (use[t] && flat_[t].nodes.empty());
  }
  parallel_for(num_blocks(n_star), num_threads, poll, [&](int b) {
    const int begin = b * BLOCK, end = std::min(n_star, begin + BLOCK);
    std::vector<double> rows, y_hat(num_outputs);
    copy_rows(X, n_star, p(), begin, end, rows);
    std::vector<std::uint32_t> positions(end - begin);
    std::vector<const Node*> leaves;
    for (int t = 0; t < forest_.num_trees; t++) {
      if (use[t] && from_leaves) {
        leaves_of(t, rows.data(), end - begin, hooks, leaves);
      } else if (use[t]) {
        locate(t, rows.data(), end - begin, positions.data());
      }
      for (int i = begin; i < end; i++) {
        const bool known = use[t] && (!only_oob || forest_.trees[t]->is_oob[i]);
        if (!known) {
          std::fill(y_hat.begin(), y_hat.end(), MISSING);
        } else if (from_leaves) {
          outputs_of(*leaves[i - begin], rows.data() + static_cast<std::size_t>(i - begin) * p(), hooks, num_outputs, y_hat.data());
        } else {
          y_hat[0] = flat_[t].y_preds[positions[i - begin]];
        }
        for (int l = 0; l < num_outputs; l++) {
          out[(static_cast<std::size_t>(l) * forest_.num_trees + t) * n_star + i] = y_hat[l];
        }
      }
    }
  });
}

void ForestModel::predict_node_ids(const double* X, int n_star, bool only_oob, int* out, int num_threads,
                                   const Poll& poll) {
  if (only_oob && n_star != n()) {
    throw std::invalid_argument("only the training data can be out of bag");
  }
  const Hooks hooks = this->hooks();
  parallel_for(num_blocks(n_star), num_threads, poll, [&](int b) {
    const int begin = b * BLOCK, end = std::min(n_star, begin + BLOCK);
    std::vector<double> rows;
    copy_rows(X, n_star, p(), begin, end, rows);
    std::vector<const Node*> leaves;
    std::vector<std::uint32_t> positions(end - begin);
    for (int t = 0; t < forest_.num_trees; t++) {
      const bool use = completed(t), flat = use && !flat_[t].nodes.empty();
      if (flat) {
        locate(t, rows.data(), end - begin, positions.data());
      } else if (use) {
        leaves_of(t, rows.data(), end - begin, hooks, leaves);
      }
      for (int i = begin; i < end; i++) {
        const bool known = use && (!only_oob || forest_.trees[t]->is_oob[i]);
        out[static_cast<std::size_t>(t) * n_star + i] = !known ? -1 : flat ? static_cast<int>(positions[i - begin]) : leaves[i - begin]->id;
      }
    }
  });
}

std::vector<double> ForestModel::oob_costs(const std::vector<double>& y_hats, int num_outputs, const std::vector<int>* rows) {
  const Hooks hooks = this->hooks();
  if (hooks.oob_cost == nullptr) {
    throw std::logic_error("there is no custom function for the out-of-bag cost");
  }
  const std::size_t num_rows = y_hats.size() / static_cast<std::size_t>(num_outputs);
  std::vector<double> costs(num_rows, 0), y_hat(num_outputs);
  for (std::size_t i = 0; i < num_rows; i++) {
    for (int l = 0; l < num_outputs; l++) {
      y_hat[l] = y_hats[l * num_rows + i];
    }
    if (!std::all_of(y_hat.begin(), y_hat.end(), is_missing)) {
      const int row = rows == nullptr ? static_cast<int>(i) : (*rows)[i];
      call_hook("oob_cost_calculation_script", hooks.oob_cost, y_hat.data(), num_outputs, forest_.data.y[row], row, forest_.data, costs[i]);
    }
  }
  return costs;
}

void ForestModel::proximity(const double* X, int n_star, std::vector<std::string>& paths,
                            std::vector<std::vector<double>>& costs, int num_threads, const Poll& poll) {
  const Hooks hooks = this->hooks();
  const std::size_t total = static_cast<std::size_t>(n_star) * forest_.num_trees;
  paths.assign(total, "");
  costs.assign(total, std::vector<double>());
  std::vector<double> rows;
  copy_rows(X, n_star, p(), 0, n_star, rows);
  parallel_for(forest_.num_trees, num_threads, poll, [&](int t) {
    if (!completed(t)) {
      return;
    }
    // the cost of each node once: a custom function can be slow
    std::map<int, double> cost_of;
    with_nodes(t, [&](Node& root) {
      for (int i = 0; i < n_star; i++) {
        const std::size_t k = static_cast<std::size_t>(t) * n_star + i;
        Node* node = &root;
        for (;;) {
          auto known = cost_of.find(node->id);
          if (known == cost_of.end()) {
            double cost = node->node_cost;
            if (hooks.prox_single_node != nullptr) {
              call_hook("prox_single_node_calc_script", hooks.prox_single_node, *node, cost);
            }
            known = cost_of.emplace(node->id, cost).first;
          }
          costs[k].push_back(known->second);
          if (node->is_leaf) {
            paths[k].push_back('T');
            break;
          }
          Node* next = next_node(*node, rows.data() + static_cast<std::size_t>(i) * p(), p(), hooks);
          paths[k].push_back(next == node->right ? 'R' : 'L');
          node = next;
        }
      }
    });
  });
}

// --- Queries and changes ---

// The nodes below a pruned one stay in Tree::nodes, so that the ids of the others and pointers to them stay as they are
void ForestModel::prune(int t) {
  const Hooks hooks = this->hooks();
  if (hooks.prune_if == nullptr) {
    throw std::logic_error("there is no custom function for pruning");
  }
  if (is_building()) {
    throw std::runtime_error("the forest cannot be pruned while it is being built");
  }
  if (settings_.shrink_lambda > 0) {
    throw std::invalid_argument("prune before you shrink: undo the shrinkage first, with lambda = 0");
  }
  Tree& tree = this->tree(t);
  // What pruned nodes were before. If a custom function fails, all of them become that again: the tree must stay the one that predicts.
  struct Before {
    Node* node;
    Node *left, *right;
    std::unique_ptr<CustomSplit> custom_split;
    std::vector<int> own_indices, own_other_indices;
    double y_pred;
    std::vector<double> y_preds;
    std::map<std::string, std::vector<double>> other_info;
  };
  std::vector<Before> pruned;
  const std::vector<double> fitted_values = tree.fitted_values;
  try {
    prune_nodes(tree, hooks, [&](Node& node) {
      pruned.push_back(Before{&node, node.left, node.right, std::move(node.custom_split), node.own_indices, node.own_other_indices, node.y_pred,
                              node.y_preds, node.other_info});
    });
    flatten(t);
    if (!tree.fitted_values.empty()) {
      compute_fitted(t, hooks);
    }
    pruned_by_hand_ = true;
  } catch (...) {
    for (Before& before : pruned) {
      Node& node = *before.node;
      node.left = before.left;
      node.right = before.right;
      node.custom_split = std::move(before.custom_split);
      node.own_indices = std::move(before.own_indices);
      node.own_other_indices = std::move(before.own_other_indices);
      node.is_leaf = false;
      node.y_pred = before.y_pred;
      node.y_preds = std::move(before.y_preds);
      node.other_info = std::move(before.other_info);
    }
    tree.fitted_values = fitted_values;
    flatten(t);
    throw;
  }
}

void ForestModel::set_leaf_predictions(int t, const std::vector<double>& y_preds) {
  std::lock_guard<std::mutex> lock(node_mutexes_[t]);
  flat_[t].y_preds = y_preds;
  for (const std::unique_ptr<Node>& node : forest_.trees[t]->nodes) {
    node->y_pred = y_preds.at(static_cast<std::size_t>(node->id));
  }
}

void ForestModel::change_all_leaves(double alpha, double lambda, int num_threads) {
  if (!(alpha >= 0 && std::isfinite(alpha) && lambda >= 0 && std::isfinite(lambda))) {
    throw std::invalid_argument("alpha and lambda must be finite and not negative");
  }
  if (is_building()) {
    throw std::runtime_error("the leaves cannot change while the forest is being built");
  }
  if (alpha > 0 || lambda > 0) {
    check_leaves_can_change(forest_.data, hooks(), settings_.split_rule, alpha > 0);
  }
  if (alpha > 0 && (settings_.trim_alpha > 0 || settings_.shrink_lambda > 0)) {
    throw std::invalid_argument(settings_.trim_alpha > 0 ? "the trees were trimmed already" : "trim before you shrink: undo the shrinkage first, with lambda = 0");
  }
  const bool undo = settings_.shrink_lambda > 0 && !(lambda > 0);
  if (!(alpha > 0) && !(lambda > 0) && !undo) {
    return;
  }
  // Nobody may interrupt this: some trees would be changed and others not
  parallel_for(forest_.num_trees, num_threads, Poll([] {}), [&](int t) {
    if (!completed(t)) {
      return;
    }
    restore_nodes(t);
    Tree& tree = *forest_.trees[t];
    if (undo) {
      set_leaf_predictions(t, GrownTree(*tree.root, tree.nodes.size(), settings_.monotone).leaves(LeafSettings()).y_pred);
    } else {
      change_leaves(tree, LeafSettings{alpha, lambda}, settings_.monotone);
    }
    flatten(t);
    drop_nodes(t);
  });
  settings_.trim_alpha = alpha > 0 ? alpha : settings_.trim_alpha;
  settings_.shrink_lambda = lambda;
  forget_for_updates();
}

// Turns the nodes into leaves for which the custom function says so. about_to_prune(node) is called before a node is changed.
void ForestModel::prune_nodes(Tree& tree, const Hooks& hooks, const std::function<void(Node&)>& about_to_prune) {
  const std::vector<double> bounded = settings_.monotone.empty() ? std::vector<double>() : bounded_values(*tree.root, tree.nodes.size(), settings_.monotone, settings_.split_rule);
  std::vector<Node*> todo(1, tree.root);
  while (!todo.empty()) {
    Node& node = *todo.back();
    todo.pop_back();
    if (node.is_leaf) {
      continue;
    }
    bool prune = false;
    call_hook("prune_if_script", hooks.prune_if, node, prune);
    if (!prune) {
      todo.push_back(node.right);
      todo.push_back(node.left);
      continue;
    }
    about_to_prune(node);
    node.make_leaf();
    node.y_preds.clear();
    if (hooks.node_assign != nullptr) {
      assign_custom_prediction(hooks, node);
    } else if (!settings_.monotone.empty() && !tree.is_a_regression) {
      node.y_pred = vote_of_share(tree, bounded[static_cast<std::size_t>(node.id)]);
    } else if (!settings_.monotone.empty()) {
      node.y_pred = bounded[static_cast<std::size_t>(node.id)];
    } else if (tree.row_weights() != nullptr) {
      const VectorXd ys = node.node_ys(), w = node.weights();
      const std::vector<double> values(ys.data(), ys.data() + ys.size()), weights(w.data(), w.data() + w.size());
      if (tree.is_a_regression) {
        node.y_pred = settings_.split_rule == SplitRule::ABSOLUTE ? weighted_median(values, weights) : weighted_mean(values, weights);
      } else {
        const std::vector<double> modes = weighted_modes_of(values, weights);
        node.y_pred = modes[tree.rng.rand_int(static_cast<int>(modes.size()))];
      }
    } else {
      const VectorXd ys = node.node_ys();
      node.y_pred = tree.is_a_regression
                        ? settings_.split_rule == SplitRule::ABSOLUTE ? weighted_median({ys.data(), ys.data() + ys.size()}, {}) : node.y_mean()
                        : random_mode(std::vector<double>(ys.data(), ys.data() + ys.size()), tree.rng);
    }
  }
}

void ForestModel::visit_features(int t, const std::function<void(int)>& visit) const {
  std::lock_guard<std::mutex> lock(node_mutexes_[t]);
  if (dropped_[t]) {
    const std::vector<FlatNode>& nodes = flat_[t].nodes;
    for (std::size_t i = 0; i < nodes.size(); i++) {
      if (nodes[i].left != i) {
        visit(static_cast<int>(nodes[i].attribute_and_missing >> 1));
      }
    }
    return;
  }
  visit_nodes(forest_.trees[t]->root, [&](Node& node) {
    if (!node.is_leaf) {
      const std::vector<int> features = features_of(node);
      std::for_each(features.begin(), features.end(), visit);
    }
  });
}

std::vector<int> ForestModel::attribute_counts(bool by_tree) const {
  std::vector<int> counts(p(), 0);
  for (int t = 0; t < forest_.num_trees; t++) {
    if (!completed(t)) {
      continue;
    }
    std::vector<char> used(p(), 0);
    visit_features(t, [&](int j) {
      counts[j] += by_tree && used[j] ? 0 : 1;
      used[j] = 1;
    });
  }
  return counts;
}

namespace {

// Goes down a tree and calls visit(a, b) for the features of every split and the different features of all splits above it, a pair perhaps more than
// once. daughters(node, left, right): false for a leaf; features(node): those of a split. Work: nodes times different features above them, not times depth.
template <class Item, class Daughters, class Features, class Visit>
void visit_pairs(const Item& root, int p, Daughters daughters, Features features, Visit visit) {
  struct Step {
    Item node;
    std::size_t num_above;  // how many of `above` are above this node
  };
  std::vector<Step> todo(1, Step{root, 0});
  std::vector<int> above;         // the different features on the way to the node
  std::vector<char> is_above(p, 0);
  Item left, right;
  while (!todo.empty()) {
    const Step step = todo.back();
    todo.pop_back();
    while (above.size() > step.num_above) {
      is_above[above.back()] = 0;
      above.pop_back();
    }
    if (!daughters(step.node, left, right)) {
      continue;
    }
    const auto& of_node = features(step.node);
    for (int b : of_node) {
      for (int a : above) {
        visit(a, b);
      }
    }
    for (int b : of_node) {
      if (is_above[b] == 0) {
        is_above[b] = 1;
        above.push_back(b);
      }
    }
    todo.push_back(Step{right, above.size()});
    todo.push_back(Step{left, above.size()});
  }
}

}  // namespace

// The number of trees in which one feature of the pair is split on somewhere below the other. The pair may be the same feature twice.
std::vector<int> ForestModel::interaction_counts() const {
  const std::size_t num = static_cast<std::size_t>(p());
  std::vector<int> counts(num * num, 0), last_tree(num * num, -1);  // the last tree that was counted for each pair
  for (int t = 0; t < forest_.num_trees; t++) {
    if (!completed(t)) {
      continue;
    }
    const auto count = [&](int a, int b) {
      const std::size_t pair = static_cast<std::size_t>(std::max(a, b)) * num + static_cast<std::size_t>(std::min(a, b));
      if (last_tree[pair] != t) {
        last_tree[pair] = t;
        counts[pair]++;
      }
    };
    const std::vector<FlatNode>& nodes = flat_[t].nodes;
    if (!nodes.empty()) {
      visit_pairs(
          std::uint32_t(0), p(),
          [&](std::uint32_t i, std::uint32_t& left, std::uint32_t& right) {
            left = nodes[i].left;
            right = left + 1;
            return left != i;
          },
          [&](std::uint32_t i) { return std::array<int, 1>{{static_cast<int>(nodes[i].attribute_and_missing >> 1)}}; }, count);
      continue;
    }
    with_nodes(t, [&](Node& root) {  // custom splits
      visit_pairs(
          static_cast<const Node*>(&root), p(),
          [](const Node* node, const Node*& left, const Node*& right) {
            left = node->left;
            right = node->right;
            return !node->is_leaf;
          },
          [](const Node* node) { return features_of(*node); }, count);
    });
  }
  return counts;
}

std::string ForestModel::print_at(const Node& node) {
  const Hooks hooks = this->hooks();
  std::string text;
  if (node.is_leaf && hooks.print_at_leaf != nullptr) {
    call_hook("print_at_leaf_script", hooks.print_at_leaf, const_cast<Node&>(node), text);
  }
  if (!node.is_leaf && hooks.print_at_split_node != nullptr) {
    call_hook("print_at_split_node_script", hooks.print_at_split_node, const_cast<Node&>(node), text);
  }
  return text;
}

// --- Saving: the trees only. The training data, indices and settings are kept elsewhere: in the R object or a ModelFile. ---

namespace {

// the last four are the version of the format
const char MAGIC[8] = {'Y', 'A', 'R', 'F', '0', '0', '0', '2'};

}  // namespace

// what serialize() writes for the nodes of a tree without Node objects; false: it has them
bool ForestModel::write_flat(int t, Writer& out) const {
  std::lock_guard<std::mutex> lock(node_mutexes_[t]);
  if (!dropped_[t]) {
    return false;
  }
  const FlatTree& flat = flat_[t];
  out.put<std::uint32_t>(static_cast<std::uint32_t>(flat.nodes.size()));
  auto next = flat.rows.begin();
  visit_flat(flat.nodes, [&](std::uint32_t i, int) {
    const FlatNode& f = flat.nodes[i];
    const bool leaf = f.left == i, on_missing = (flat.sizes[i] & ON_MISSING) != 0, right = !leaf && (f.attribute_and_missing & 1) != 0;
    const std::int32_t size = static_cast<std::int32_t>(flat.sizes[i] & ~ON_MISSING);
    const LevelSet* levels = !leaf && !flat.set_of_node.empty() && flat.set_of_node[i] != 0 ? &flat.level_sets[flat.set_of_node[i] - 1] : nullptr;
    out.put<std::uint8_t>((leaf ? 1 : 0) | (on_missing ? 2 : 0) | (right ? 4 : 0) | (levels != nullptr ? 32 : 0));
    out.put<std::int32_t>(leaf ? -1 : static_cast<std::int32_t>(f.attribute_and_missing >> 1));
    out.put<double>(leaf || on_missing ? MISSING : f.split_value);
    if (levels != nullptr) {
      out.put_all(levels->bits);
    }
    out.put<double>(flat.y_preds[i]);
    out.put<double>(flat.costs[i]);
    out.put<std::int32_t>(size);
    if (leaf) {
      out.put_all(std::vector<int>(next, next + size));
      out.put_all(std::vector<int>());  // no other observations
      next += size;
    }
    out.put<std::uint32_t>(0);  // no other_info
  });
  return true;
}

ForestModel::TreeShape ForestModel::shape_of(int t) const {
  TreeShape shape;
  const auto count = [&shape](bool leaf, int depth) {
    shape.num_nodes++;
    shape.num_leaves += leaf ? 1 : 0;
    shape.max_depth = std::max(shape.max_depth, depth);
  };
  std::lock_guard<std::mutex> lock(node_mutexes_[t]);
  if (dropped_[t]) {
    const std::vector<FlatNode>& nodes = flat_[t].nodes;
    visit_flat(nodes, [&](std::uint32_t i, int depth) { count(nodes[i].left == i, depth); });
  } else {
    visit_nodes(forest_.trees[t]->root, [&](Node& node) { count(node.is_leaf, node.depth); });
  }
  return shape;
}

void ForestModel::write_tree(int t, Writer& out) const {
  // what a hook may have changed
  const Tree& tree = *forest_.trees[t];
  out.put<std::uint8_t>(given_[t] ? 1 : 0);
  if (given_[t]) {
    out.put<std::uint8_t>(tree.is_a_regression ? 1 : 0);
    out.put_all(tree.y);
    out.put_all(tree.weights);
    out.put_all(tree.bootstrap_indices);
    out.put_all(tree.other_indices);
  }
  // the nodes with parents first, left before right, so the structure follows from which are leaves
  std::uint32_t num_nodes = 0;
  if (write_flat(t, out)) {
    return;
  }
  visit_nodes(tree.root, [&](Node&) { num_nodes++; });
  out.put(num_nodes);
  visit_nodes(tree.root, [&](Node& node) {
    out.put<std::uint8_t>((node.is_leaf ? 1 : 0) | (node.split_on_missing ? 2 : 0) |
                          (node.send_missing_data_right ? 4 : 0) | (node.y_preds.empty() ? 0 : 8) | (node.custom_split && !node.is_leaf ? 16 : 0) | (!node.left_levels.empty() && !node.is_leaf ? 32 : 0));
    out.put<std::int32_t>(node.split_attribute);
    out.put<double>(node.split_value);
    if (!node.left_levels.empty() && !node.is_leaf) {
      out.put_all(node.left_levels.bits);
    }
    if (node.custom_split && !node.is_leaf) {
      out.put_all(node.custom_split->features);
      out.put_all(node.custom_split->values);
    }
    out.put<double>(node.y_pred);
    if (!node.y_preds.empty()) {
      out.put_all(node.y_preds);
    }
    out.put<double>(node.node_cost);
    out.put<std::int32_t>(node.nodeSize());
    if (node.is_leaf) {
      out.put_all(node.own_indices);
      out.put_all(node.own_other_indices);
    }
    out.put<std::uint32_t>(static_cast<std::uint32_t>(node.other_info.size()));
    for (const auto& info : node.other_info) {
      out.put_all(std::vector<char>(info.first.begin(), info.first.end()));
      out.put_all(info.second);
    }
  });
}

std::vector<unsigned char> ForestModel::serialize() const {
  if (is_building()) {
    throw std::runtime_error("the forest cannot be saved while it is being built");
  }
  Writer out;
  for (char c : MAGIC) {
    out.put(c);
  }
  out.put<std::int32_t>(forest_.num_trees);
  out.put<std::uint8_t>((stop_ ? 1 : 0) | (out_of_time_ ? 2 : 0) | (pruned_by_hand_ ? 4 : 0));
  out.put<std::uint8_t>(converged_);
  out.put<double>(completion_time_ms_);
  {
    std::lock_guard<std::mutex> lock(oob_mutex_);
    out.put_all(oob_costs_by_iteration_);
  }
  for (int t = 0; t < forest_.num_trees; t++) {
    out.put<std::uint8_t>(completed(t));
    if (completed(t)) {
      write_tree(t, out);
    }
  }
  return std::move(out.bytes);
}

// Checks whatever is used as an index or as a pointer. The sizes of nodes and the costs are taken as they are.
void ForestModel::read_tree(int t, Reader& in, const Hooks& hooks) {
  Tree& tree = *forest_.trees[t];
  draw_sample(tree);
  if (in.get<std::uint8_t>() != 0) {
    if (!given_[t]) {
      given_[t].reset(new Samples{tree.bootstrap_indices, tree.other_indices});
    }
    tree.is_a_regression = in.get<std::uint8_t>() != 0;
    tree.y = in.get_all<double>();
    tree.weights = in.get_all<double>();
    tree.bootstrap_indices = in.get_all<int>();
    tree.other_indices = in.get_all<int>();
    const std::size_t num = static_cast<std::size_t>(n());
    if ((!tree.y.empty() && tree.y.size() != num) || (!tree.weights.empty() && tree.weights.size() != num)) {
      throw std::runtime_error("the saved forest is damaged: a tree has not one response or weight for each observation");
    }
    try {
      check_samples(tree);
      tree.null_model_cost = null_model_cost(tree);
    } catch (const std::exception& e) {
      throw std::runtime_error(std::string("the saved forest is damaged: ") + e.what());
    }
  }
  tree.nodes.clear();
  const std::uint32_t num_nodes = in.get<std::uint32_t>();
  std::vector<Node*> open;  // split nodes that wait for a daughter
  for (std::uint32_t i = 0; i < num_nodes; i++) {
    tree.nodes.push_back(std::unique_ptr<Node>(new Node()));
    Node& node = *tree.nodes.back();
    node.id = static_cast<int>(i);
    node.tree = &tree;
    if (i == 0) {
      tree.root = &node;
    } else {
      if (open.empty()) {
        throw std::runtime_error("the saved forest is damaged: a node has no parent");
      }
      node.parent = open.back();
      node.depth = node.parent->depth + 1;
      if (node.parent->left == nullptr) {
        node.parent->left = &node;
      } else {
        node.parent->right = &node;
        open.pop_back();
      }
    }
    const std::uint8_t flags = in.get<std::uint8_t>();
    node.is_leaf = (flags & 1) != 0;
    node.split_on_missing = (flags & 2) != 0;
    node.send_missing_data_right = (flags & 4) != 0;
    node.split_attribute = in.get<std::int32_t>();
    node.split_value = in.get<double>();
    if ((flags & 32) != 0) {
      node.left_levels.bits = in.get_all<std::uint64_t>();
      const int j = node.split_attribute;
      if (node.is_leaf || j < 0 || j >= p() || !forest_.data.is_grouped(j) || node.left_levels.bits.size() != LevelSet::num_words(forest_.data.levels[static_cast<std::size_t>(j)].size())) {
        throw std::runtime_error("the saved forest is damaged: it splits levels that the model has not");
      }
    }
    if ((flags & 16) != 0) {
      node.custom_split.reset(new CustomSplit());
      node.custom_split->features = in.get_all<int>();
      node.custom_split->values = in.get_all<double>();
    }
    node.y_pred = in.get<double>();
    if ((flags & 8) != 0) {
      node.y_preds = in.get_all<double>();
    }
    node.node_cost = in.get<double>();
    node.size = in.get<std::int32_t>();
    if (node.is_leaf) {
      for (std::vector<int>* rows : {&node.own_indices, &node.own_other_indices}) {
        *rows = in.get_all<int>();
        for (int row : *rows) {
          if (row < 0 || row >= n()) {
            throw std::runtime_error("the saved forest is damaged: it has observations that the model has not");
          }
        }
      }
    } else {
      const std::vector<int> features = features_of(node);
      if (std::any_of(features.begin(), features.end(), [this](int j) { return j < 0 || j >= p(); })) {
        throw std::runtime_error("the saved forest is damaged: it splits on a feature that the model has not");
      }
      open.push_back(&node);
    }
    for (std::uint32_t k = in.get<std::uint32_t>(); k > 0; k--) {
      const std::vector<char> name = in.get_all<char>();
      node.other_info[std::string(name.begin(), name.end())] = in.get_all<double>();
    }
  }
  if (num_nodes == 0 || !open.empty()) {
    throw std::runtime_error("the saved forest is damaged: a tree is incomplete");
  }
  // a custom function reads as many responses, weights etc. as the size of the node says
  for (const std::unique_ptr<Node>& node : tree.nodes) {
    const std::size_t size = node->is_leaf ? node->own_indices.size()
                                           : static_cast<std::size_t>(std::max(0, node->left->size)) + static_cast<std::size_t>(std::max(0, node->right->size));
    if (node->size < 0 || static_cast<std::size_t>(node->size) != size) {
      throw std::runtime_error("the saved forest is damaged: the size of a node is not the number of its observations");
    }
  }
  // daughters side by side, as the builder has them
  std::vector<int> order(1, 0);
  for (std::size_t i = 0; i < order.size(); i++) {
    const Node& node = *tree.nodes[order[i]];
    if (!node.is_leaf) {
      order.push_back(node.left->id);
      order.push_back(node.right->id);
    }
  }
  std::vector<std::unique_ptr<Node>> in_order;
  in_order.reserve(order.size());
  for (int id : order) {
    in_order.push_back(std::move(tree.nodes[id]));
    in_order.back()->id = static_cast<int>(in_order.size()) - 1;
  }
  tree.nodes = std::move(in_order);
  if (settings_.honest) {
    show_estimates_twice(tree.nodes);
  }
  flatten(t);
  if (hooks.prepare_tree != nullptr) {  // other custom functions may ask for the fitted values
    compute_fitted(t, hooks);
  }
  drop_nodes(t);
  tree.completed.store(true, std::memory_order_release);
}

void ForestModel::deserialize(const unsigned char* bytes, std::size_t size) {
  Reader in(bytes, size, "saved forest");
  const Hooks hooks = this->hooks();
  for (char c : MAGIC) {
    if (in.get<char>() != c) {
      throw std::runtime_error("this is not a saved forest of this version of YARF");
    }
  }
  if (in.get<std::int32_t>() != forest_.num_trees) {
    throw std::runtime_error("the saved forest does not belong to this model");
  }
  const std::uint8_t flags = in.get<std::uint8_t>();
  stop_ = (flags & 1) != 0;
  out_of_time_ = (flags & 2) != 0;
  pruned_by_hand_ = (flags & 4) != 0;
  converged_ = in.get<std::uint8_t>() != 0;
  completion_time_ms_ = in.get<double>();
  oob_costs_by_iteration_ = in.get_all<double>();
  for (int t = 0; t < forest_.num_trees; t++) {
    if (in.get<std::uint8_t>() != 0) {
      read_tree(t, in, hooks);
    }
  }
}

void ForestModel::copy_tree(const ForestModel& from, int t, int to) {
  if (!from.completed(t) || completed(to) || is_building() || from.n() != n() || from.p() != p()) {
    throw std::invalid_argument("a tree can only be copied if it is completed, to a place without a tree in a forest for the same data");
  }
  Writer out;
  from.write_tree(t, out);
  Reader in(out.bytes.data(), out.bytes.size(), "copy of a tree");
  read_tree(to, in, hooks());
  pruned_by_hand_ = pruned_by_hand_ || from.pruned_by_hand_;
  num_missed_ = std::max<int>(num_missed_, to + 1);  // nobody has tracked the cost of these trees
}

}  // namespace yarf
