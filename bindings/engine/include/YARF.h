// The types that custom functions of YARF see. This header is compiled into the YARF package and into every custom
// function (see ?YARF_custom_functions), so it holds everything inline and needs no linking.
//
// Custom functions run on worker threads: they must not call R (no Rcpp types, no Rprintf, no R random numbers).
//
// Conventions: rows, features and trees are counted from 0, classes from 1. A missing number is NaN. Trees own their nodes and the forest owns its
// trees, so every pointer here is borrowed: do not delete it, and do not keep it after the call.
#ifndef YARF_H
#define YARF_H

#include "YARF_eigen.h"

#include <algorithm>
#include <atomic>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <map>
#include <memory>
#include <stdexcept>
#include <string>
#include <type_traits>
#include <utility>
#include <vector>

namespace yarf {

using Eigen::MatrixXd;
using Eigen::VectorXd;

const double MISSING = std::numeric_limits<double>::quiet_NaN();

// NaN, which R's NA is too
inline bool is_missing(double x) { return std::isnan(x); }

// SplitMix64: a well mixed number for each state, used to make seeds. Changes the state. (Steele, Lea and Flood 2014, Fast splittable
// pseudorandom number generators, https://doi.org/10.1145/2714064.2660195)
inline std::uint64_t split_mix(std::uint64_t& state) {
  state += 0x9E3779B97F4A7C15ULL;
  std::uint64_t z = state;
  z = (z ^ (z >> 30)) * 0xBF58476D1CE4E5B9ULL;
  z = (z ^ (z >> 27)) * 0x94D049BB133111EBULL;
  return z ^ (z >> 31);
}

// The xoshiro256++ generator (Blackman and Vigna 2021, Scrambled linear pseudorandom number generators, https://doi.org/10.1145/3460772;
// https://prng.di.unimi.it). A seed gives the same numbers on every platform. Not safe for several threads at once: every tree has its own.
class Random {
 public:
  explicit Random(std::int64_t seed = 0) { set_seed(seed); }

  void set_seed(std::int64_t seed) {
    std::uint64_t state = static_cast<std::uint64_t>(seed);
    for (std::uint64_t& s : state_) {
      s = split_mix(state);
    }
  }

  // 64 random bits
  std::uint64_t next() {
    const std::uint64_t result = rotate(state_[0] + state_[3], 23) + state_[0];
    const std::uint64_t t = state_[1] << 17;
    state_[2] ^= state_[0];
    state_[3] ^= state_[1];
    state_[1] ^= state_[2];
    state_[0] ^= state_[3];
    state_[2] ^= t;
    state_[3] = rotate(state_[3], 45);
    return result;
  }

  // uniform on [0, 1)
  double rand() { return static_cast<double>(next() >> 11) * 0x1.0p-53; }

  // uniform on 0, ..., bound - 1, without bias (Lemire 2019, Fast random integer generation in an interval, https://doi.org/10.1145/3230636).
  // Throws std::invalid_argument unless bound > 0.
  int rand_int(int bound) {
    if (bound <= 0) {
      throw std::invalid_argument("rand_int: the bound must be positive");
    }
    const std::uint32_t range = static_cast<std::uint32_t>(bound);
    std::uint64_t product = (next() >> 32) * range;
    if (static_cast<std::uint32_t>(product) < range) {
      const std::uint32_t threshold = (0u - range) % range;
      while (static_cast<std::uint32_t>(product) < threshold) {
        product = (next() >> 32) * range;
      }
    }
    return static_cast<int>(product >> 32);
  }

  // All orders are equally likely: the Fisher-Yates shuffle (Durstenfeld 1964, Algorithm 235: Random permutation, https://doi.org/10.1145/364520.364540)
  template <class Container>
  void shuffle(Container& values) {
    for (int i = static_cast<int>(values.size()) - 1; i > 0; i--) {
      std::swap(values[rand_int(i + 1)], values[i]);
    }
  }

 private:
  std::uint64_t state_[4];

  static std::uint64_t rotate(std::uint64_t x, int k) { return (x << k) | (x >> (64 - k)); }
};

// The percentile p in (0, 100] of the values, with the interpolation of Apache Commons Math (position p (n + 1) / 100). MISSING if there are no
// values; std::invalid_argument for another p. Take out missing values first: with a NaN among them the result means nothing.
inline double percentile(VectorXd values, double p) {
  const int n = static_cast<int>(values.size());
  if (n == 0) {
    return MISSING;
  }
  if (!(p > 0 && p <= 100)) {
    throw std::invalid_argument("percentile: p must be in (0, 100]");
  }
  const double position = p * (n + 1) / 100;
  double* begin = values.data();
  double* end = begin + n;
  if (position < 1) {
    return *std::min_element(begin, end);
  }
  if (position >= n) {
    return *std::max_element(begin, end);
  }
  // the k-th smallest value and the next one, without sorting them all
  const double below = std::floor(position);
  double* at = begin + (static_cast<int>(below) - 1);
  std::nth_element(begin, at, end);
  const double next = *std::min_element(at + 1, end);
  return *at + (position - below) * (next - *at);
}

// the middle value, or the mean of the two in the middle; as percentile(), not for missing values
inline double median(const VectorXd& values) { return percentile(values, 50); }

// What the trees are built from. The matrices are column-major, n rows. Class k of a classification has y = k (1, 2, ...). It does not change
// once the forest is made, so all threads may read it.
struct TrainingData {
  int n = 0;  // observations
  int p = 0;  // features: the columns of X, where a factor has one for each level
  bool is_a_regression = true;
  MatrixXd X;  // n x p
  VectorXd y;
  MatrixXd Xother;  // n x 0 if no Xother was given
  std::vector<std::string> feature_names;
  std::vector<std::string> other_data_names;
  // for each column of the original X its columns in the matrix X: more than one for a factor, whose levels are dummies
  std::vector<std::vector<int>> feature_groups;
  std::vector<std::string> feature_group_names;
  // The levels of each feature that is a factor whose levels are split in groups. In X it has the numbers of the levels, 1, 2, ..., and 0 for a level of new data that is not among them.
  // Empty for all others, and altogether if there is none.
  std::vector<std::vector<std::string>> levels;
  bool is_grouped(int j) const { return !levels.empty() && !levels[static_cast<std::size_t>(j)].empty(); }
  std::vector<double> weights;  // of the observations; empty: all count the same
  // Of the classes 1, 2, ...; empty: all count the same. The trees are grown with the product of both weights, but the out-of-bag errors have only the first.
  std::vector<double> class_weights;
  std::vector<double> growing_weights;  // of the observations: this product; empty without class_weights
  double null_model_cost = 0;   // the default cost of a node with all observations
};

// A split of a form of your own. features: the features it uses (from 0); values: anything that it needs besides, such as
// coefficients, levels or a threshold.
struct CustomSplit {
  std::vector<int> features;
  std::vector<double> values;
};

// Some of the levels of a factor: bit l is for level l, and bit 0 for a level that the training data do not have
struct LevelSet {
  std::vector<std::uint64_t> bits;

  static std::size_t num_words(std::size_t num_levels) { return num_levels / 64 + 1; }
  bool empty() const { return bits.empty(); }  // is this no set at all?
  bool has(double level) const {
    const std::size_t l = level >= 1 && level < 64.0 * static_cast<double>(bits.size()) ? static_cast<std::size_t>(level) : 0;
    return ((bits[l / 64] >> (l % 64)) & 1) != 0;
  }
  void set(std::size_t l, bool in) { bits[l / 64] = in ? bits[l / 64] | (std::uint64_t(1) << (l % 64)) : bits[l / 64] & ~(std::uint64_t(1) << (l % 64)); }
  // their numbers, without 0
  std::vector<int> levels() const {
    std::vector<int> result;
    for (std::size_t l = 1; l < 64 * bits.size(); l++) {
      if (((bits[l / 64] >> (l % 64)) & 1) != 0) {
        result.push_back(static_cast<int>(l));
      }
    }
    return result;
  }
};

struct Node;

// One tree. Until it is completed only the thread that builds it may use it, except that prepareTree() may change it before. After that it is
// only read, unless it is pruned.
struct Tree {
  int tree_num = 0;  // 0, 1, ...
  const TrainingData* data = nullptr;
  std::vector<int> bootstrap_indices;  // rows of the training data, from 0
  std::vector<int> other_indices;      // the user's other_indices; empty if there are none
  std::vector<char> is_oob;            // for each row: out of bag, which is in neither of the two above?
  std::vector<double> y;               // the responses of all rows of the training data in this tree; empty: those of the training data
  bool is_a_regression = true;         // are the responses numbers, not classes 1, 2, ...? As in the training data unless changed
  // Of all rows of the training data in this tree; empty: those of the training data. If there are class weights, they are multiplied by them once prepareTree() has set them.
  std::vector<double> weights;
  Random rng;                          // the tree's own generator: use this one for random custom functions
  Node* root = nullptr;
  int num_leaves = 0;  // so far, while the tree grows: nodes that are not split yet count
  std::atomic<bool> completed{false};        // set last. Other threads may look at the tree only once they have seen it.
  std::vector<std::unique_ptr<Node>> nodes;  // owns the nodes, each at the position Node::id. Pruning leaves nodes here that are in no tree any more.

  // is there a split that uses feature j (from 0), or whether it is missing? std::out_of_range if there is no such feature. While the tree grows,
  // the splits so far count.
  bool splits_on(int j) const;

  // --- internal ---
  double null_model_cost = 0;         // as that of the training data, for the responses and weights of the tree
  std::vector<double> fitted_values;  // see Forest::fitted()
  // n numbers: those of the tree, or else of the training data
  const double* responses() const { return y.empty() ? data->y.data() : y.data(); }
  // the weights of all rows of the training data in this tree; nullptr if all count the same
  const std::vector<double>* row_weights() const {
    return !weights.empty() ? &weights : !data->growing_weights.empty() ? &data->growing_weights : !data->weights.empty() ? &data->weights : nullptr;
  }
};

// A node of a tree. While costs are compared, it can also be a daughter on trial: its parent points to a node that has no daughters yet, and it is
// not in Tree::nodes.
struct Node {
  Tree* tree = nullptr;
  Node* parent = nullptr;  // nullptr at the root
  Node* left = nullptr;    // nullptr at leaves
  Node* right = nullptr;
  int depth = 1;  // the root has depth 1
  bool is_leaf = false;  // while the tree grows, false for nodes that are not split yet, too

  // The rule of a split node: X[, split_attribute] <= split_value goes left. If split_on_missing, the rule is instead
  // whether the value is missing (there is no split_value then).
  int split_attribute = -1;
  double split_value = MISSING;
  bool split_on_missing = false;
  bool send_missing_data_right = false;
  // If split_attribute is a factor whose levels are split in groups (see TrainingData::levels): those that go left. There is no split_value then. Levels that are
  // not in the sample of the tree are on the side with more observations. Empty for all other splits.
  LevelSet left_levels;
  std::unique_ptr<CustomSplit> custom_split;  // a rule of your own instead; split_attribute is -1 then

  double y_pred = MISSING;     // the prediction; may be set by a custom cost function
  std::vector<double> y_preds;  // all numbers that assignYhatToNode() returned for this leaf; y_pred is the first
  double node_cost = MISSING;  // set by YARF. By default the sum of squared errors of a regression, or the Gini impurity (a mean) of a classification
  std::map<std::string, std::vector<double>> other_info;  // free for custom functions

  // --- the observations in the node ---

  // the number of observations, also of a node that is split
  int nodeSize() const { return size >= 0 ? size : static_cast<int>(own_indices.size()); }

  // the rows of the training data, from 0; rows drawn twice by the bootstrap are there twice
  std::vector<int> indices() const {
    if (!own_indices.empty() || left == nullptr) {
      return own_indices;
    }
    std::vector<int> all;
    all.reserve(nodeSize());
    std::vector<const Node*> todo(1, this);
    while (!todo.empty()) {
      const Node* node = todo.back();
      todo.pop_back();
      if (!node->own_indices.empty() || node->left == nullptr) {
        all.insert(all.end(), node->own_indices.begin(), node->own_indices.end());
      } else {
        todo.push_back(node->right);
        todo.push_back(node->left);
      }
    }
    return all;
  }

  // turns a split node into a leaf, whose prediction is still to be set. Its daughters stay in Tree::nodes.
  void make_leaf() {
    own_indices = indices();
    own_other_indices = other_node_indices();
    left = right = nullptr;
    custom_split.reset();
    is_leaf = true;
  }

  VectorXd node_ys() const {  // those of the tree, if prepareTree() has changed them
    std::vector<int> gathered;
    return take(tree->responses(), rows(gathered));
  }
  // the weights of the observations, times those of their classes, in the order of node_ys(); 1 if there are none
  VectorXd weights() const {
    const std::vector<double>* of_rows = tree->row_weights();
    if (of_rows == nullptr) {
      return VectorXd::Ones(nodeSize());
    }
    std::vector<int> gathered;
    return take(of_rows->data(), rows(gathered));
  }
  // both without the weights
  double y_mean() const {  // not Eigen's mean(), whose order of adding depends on the processor
    const VectorXd ys = node_ys();
    double sum = 0;
    for (Eigen::Index i = 0; i < ys.size(); i++) {
      sum += ys[i];
    }
    return sum / static_cast<double>(ys.size());
  }
  double y_quantile(double p) const { return percentile(node_ys(), p); }  // p in (0, 100]

  // feature j (from 0) of the observations in the node; std::out_of_range if there is no such feature
  VectorXd node_Xs_by_feature(int j) const {
    if (j < 0 || j >= tree->data->p) {
      throw std::out_of_range("node_Xs_by_feature: there is no feature " + std::to_string(j));
    }
    std::vector<int> gathered;
    return take(tree->data->X.col(j).data(), rows(gathered));
  }

  MatrixXd node_Xs() const { return take_rows(tree->data->X); }             // nodeSize() x p
  MatrixXd node_X_others() const { return take_rows(tree->data->Xother); }  // nodeSize() x ncol(Xother)

  // the sorted distinct values of feature j in the node, without missings
  VectorXd uniqueXvals(int j) const {
    VectorXd x = node_Xs_by_feature(j);
    double* end = std::remove_if(x.data(), x.data() + x.size(), is_missing);
    std::sort(x.data(), end);
    end = std::unique(x.data(), end);
    const Eigen::Index n_unique = end - x.data();
    return x.head(n_unique);
  }

  // --- the other observations in the node: the other_indices of the tree that the rules send here ---
  // They play no role in the default costs, predictions and stopping rule. There can be none.

  std::vector<int> other_node_indices() const {  // rows of the training data, from 0
    if (left == nullptr) {
      return own_other_indices;
    }
    std::vector<int> all;
    std::vector<const Node*> todo(1, this);
    while (!todo.empty()) {
      const Node* node = todo.back();
      todo.pop_back();
      if (node->left == nullptr) {
        all.insert(all.end(), node->own_other_indices.begin(), node->own_other_indices.end());
      } else {
        todo.push_back(node->right);
        todo.push_back(node->left);
      }
    }
    return all;
  }
  int otherSize() const {
    return static_cast<int>(left == nullptr ? own_other_indices.size() : other_node_indices().size());
  }
  VectorXd other_ys() const { return take(tree->responses(), other_node_indices()); }
  MatrixXd other_Xs() const { return take_rows(tree->data->X, other_node_indices()); }             // otherSize() x p
  MatrixXd other_X_others() const { return take_rows(tree->data->Xother, other_node_indices()); }  // otherSize() x ncol(Xother)

  // --- the node in its tree ---

  double cost() const { return node_cost; }
  // of the root: the cost of a node with all rows of the training data
  double parentCost() const { return parent == nullptr ? tree->null_model_cost : parent->node_cost; }
  const TrainingData& data() const { return *tree->data; }
  // only for the thread that builds the tree
  Random& rng() const { return tree->rng; }

  // "P" for the root, otherwise the way from the root, e.g. "LRL"
  std::string stringLocation() const {
    if (parent == nullptr) {
      return "P";
    }
    std::string location;
    for (const Node* node = this; node->parent != nullptr; node = node->parent) {
      location.push_back(node->parent->right == node ? 'R' : 'L');
    }
    std::reverse(location.begin(), location.end());
    return location;
  }

  // --- internal ---
  std::vector<int> own_indices;  // released once the node is split: use indices()
  std::vector<int> own_other_indices;  // the same for the other observations
  int size = -1;                 // the number of observations, set when own_indices is released
  int id = -1;                   // position in tree->nodes

 private:
  // like indices(), but without a copy while the node still has its own
  const std::vector<int>& rows(std::vector<int>& gathered) const {
    if (!own_indices.empty() || left == nullptr) {
      return own_indices;
    }
    gathered = indices();
    return gathered;
  }

  // the values of a column in these rows
  static VectorXd take(const double* column, const std::vector<int>& rows) {
    VectorXd values(static_cast<Eigen::Index>(rows.size()));
    for (std::size_t i = 0; i < rows.size(); i++) {
      values[static_cast<Eigen::Index>(i)] = column[rows[i]];
    }
    return values;
  }

  MatrixXd take_rows(const MatrixXd& M) const {
    std::vector<int> gathered;
    return take_rows(M, rows(gathered));
  }

  static MatrixXd take_rows(const MatrixXd& M, const std::vector<int>& in_node) {
    MatrixXd values(static_cast<Eigen::Index>(in_node.size()), M.cols());
    for (Eigen::Index j = 0; j < M.cols(); j++) {
      for (std::size_t i = 0; i < in_node.size(); i++) {
        values(static_cast<Eigen::Index>(i), j) = M(in_node[i], j);
      }
    }
    return values;
  }
};

inline bool Tree::splits_on(int j) const {
  if (j < 0 || j >= data->p) {
    throw std::out_of_range("splits_on: there is no feature " + std::to_string(j));
  }
  std::vector<const Node*> todo(1, root);  // not `nodes`: it still has those that were pruned
  while (!todo.empty()) {
    const Node* node = todo.back();
    todo.pop_back();
    // no root in prepareTree(), and no daughters where the node is not split yet
    if (node == nullptr || node->is_leaf || node->left == nullptr) {
      continue;
    }
    if (node->split_attribute == j) {
      return true;
    }
    if (node->custom_split != nullptr) {
      const std::vector<int>& features = node->custom_split->features;
      if (std::find(features.begin(), features.end(), j) != features.end()) {
        return true;
      }
    }
    todo.push_back(node->right);
    todo.push_back(node->left);
  }
  return false;
}

// A split that could be made. X[, feature] <= value goes left; if on_missing, the rule is whether the value is missing.
struct Candidate {
  int feature = -1;  // -1 for a custom split
  double value = MISSING;
  bool on_missing = false;
  bool missing_right = false;           // do missing values go right?
  const CustomSplit* custom = nullptr;  // nullptr for the usual splits
  const LevelSet* left_levels = nullptr;  // of a factor whose levels are split in groups: see Node. `value` is MISSING then.
  double cost = MISSING, left_cost = MISSING, right_cost = MISSING;
  int num_left = 0, num_right = 0;  // all observations, those with a missing value too
};

// What chooseSplit() gets: all splits of a node that have observations on both sides. Valid during the call only.
class Candidates {
 public:
  int size() const { return size_; }
  // not checked: k must be in 0, ..., size() - 1
  const Candidate& operator[](int k) const { return first_[k]; }

  // the rows of the training data on each side, from 0; made when asked for. std::out_of_range if there is no candidate k
  std::vector<int> left_indices(int k) const { return rows(k, false, false); }
  std::vector<int> right_indices(int k) const { return rows(k, true, false); }
  // those of the other observations of the node
  std::vector<int> left_other_indices(int k) const { return rows(k, false, true); }
  std::vector<int> right_other_indices(int k) const { return rows(k, true, true); }

  // --- internal ---
  // of the engine; false: it failed. No exception may cross from one shared library into another.
  typedef bool (*ListRows)(const void* engine, int k, bool right, bool other, std::vector<int>& rows);
  Candidates(const Candidate* first, int size, const void* engine, ListRows list_rows)
      : first_(first), size_(size), engine_(engine), list_rows_(list_rows) {}

 private:
  const Candidate* first_;  // the engine owns them
  int size_;
  const void* engine_;
  ListRows list_rows_;

  std::vector<int> rows(int k, bool right, bool other) const {
    if (k < 0 || k >= size_) {
      throw std::out_of_range("there is no candidate " + std::to_string(k));
    }
    std::vector<int> result;
    if (!list_rows_(engine_, k, right, other, result)) {
      throw std::runtime_error("the rows of a candidate could not be listed");
    }
    return result;
  }
};

// The whole forest, as prepareTree(), hasConverged() and aggregateYhatsIntoOneYhat() get it. Skip trees that are not completed: other threads may
// be building them.
struct Forest {
  TrainingData data;
  int num_trees = 0;
  std::vector<std::unique_ptr<Tree>> trees;  // num_trees of them, from the start

  // What tree t (from 0) predicts for all rows of the training data: the k-th number of its predictions. Computed once for each tree,
  // but only if there is a prepareTree(). The tree must be completed.
  VectorXd fitted(int t, int k = 0) const {
    if (t < 0 || t >= num_trees || !trees[t]->completed.load(std::memory_order_acquire)) {
      throw std::out_of_range("fitted: there is no completed tree " + std::to_string(t));
    }
    const std::vector<double>& values = trees[t]->fitted_values;
    const std::size_t n = static_cast<std::size_t>(data.n);
    if (values.empty()) {
      throw std::logic_error("fitted: this needs a prepare_tree_script");
    }
    if (k < 0 || static_cast<std::size_t>(k) >= values.size() / n) {
      throw std::out_of_range("fitted: the trees do not predict a number " + std::to_string(k));
    }
    return Eigen::Map<const VectorXd>(values.data() + static_cast<std::size_t>(k) * n, data.n);
  }
};

// The observation that is predicted, for aggregateYhatsIntoOneYhat()
struct Query {
  VectorXd x;                       // its features
  int row = -1;                     // its row in the training data (from 0) for an out-of-bag prediction; -1: new data
  std::vector<int> trees;           // the trees that predict it (from 0)
  std::vector<const Node*> leaves;  // its leaf in each of them
  int n = 0;                        // the number of rows of the training data

  // The weight of each row of the training data: the mean over the trees of its share of the observations in the leaf. The average
  // of y with these weights is the prediction of a regression forest.
  VectorXd weights() const { return shares(false); }
  // The same with the other observations in the leaves. The mean is over the leaves that have some; all are 0 if none has.
  VectorXd other_weights() const { return shares(true); }

 private:
  // the mean over the leaves (that have any) of 1 / (the number of observations in the leaf), for each time that the row is there
  VectorXd shares(bool other) const {
    VectorXd sums = VectorXd::Zero(n);
    int num_leaves = 0;
    for (const Node* leaf : leaves) {
      const std::vector<int> rows = other ? leaf->other_node_indices() : leaf->indices();
      for (int row : rows) {
        sums[row] += 1.0 / static_cast<double>(rows.size());
      }
      num_leaves += rows.empty() ? 0 : 1;
    }
    return num_leaves == 0 ? sums : VectorXd(sums / num_leaves);
  }
};

// --- The interface between the engine and compiled custom functions (written by YARF, not by users) ---
//
// Failures come back as text in `error`: no exception may cross from one shared library into a thread of another. No
// Eigen object crosses either, because its memory layout depends on compiler flags such as -march=native.

// A custom function that the engine calls: a function and a context, a pointer that it gets back as its first argument. With it, one function
// can stand for many: for each script of an interpreter, or each closure of another language. The context must stay valid as long as a forest
// has the hook, and is used by several threads at once. What goes wrong is written to `error`; no exception may leave the function.
template <class... Args>
struct Hook {
  typedef void (*Function)(void* context, Args..., std::string& error);
  typedef void (*Plain)(Args..., std::string& error);
  Function function = nullptr;
  void* context = nullptr;

  Hook() = default;
  Hook(std::nullptr_t) {}
  Hook(Function f, void* c) : function(f), context(c) {}
  // a function without a context
  Hook(Plain f) : function(f == nullptr ? nullptr : &call_plain), context(reinterpret_cast<void*>(f)) {}

  void operator()(Args... args, std::string& error) const { function(context, static_cast<Args>(args)..., error); }
  friend bool operator==(const Hook& hook, std::nullptr_t) { return hook.function == nullptr; }
  friend bool operator!=(const Hook& hook, std::nullptr_t) { return hook.function != nullptr; }

 private:
  static void call_plain(void* context, Args... args, std::string& error) {
    reinterpret_cast<Plain>(context)(static_cast<Args>(args)..., error);
  }
};

// All custom functions of a forest; nullptr: YARF's own way. The last parameter that can be changed is the result. ?YARF_custom_functions says what each
// does, and custom_function_specs() which function of the user it calls. A new member changes the memory layout of what compiled functions fill in,
// which is safe because the contents of this file are a part of the key of the compiled files.
struct Hooks {
  Hook<Tree&, Forest&> prepare_tree;
  Hook<Node&, std::vector<int>&> mtry;
  Hook<Node&, int, std::vector<double>&> split_vals;
  Hook<Node&, bool&> make_node_to_leaf;
  Hook<Node&, double&> cost_single_node;
  Hook<Node&, Node&, double&> cost_both_children;
  Hook<Node&, std::vector<double>&> node_assign;
  Hook<const Node&, const double*, int, std::vector<double>&> leaf_predict;
  Hook<Node&> after_node_birth;
  Hook<Node&, int, double, int&> missing_direction;
  Hook<Node&, std::vector<CustomSplit>&> split_candidates;
  // rows: num_rows times p numbers, one row after the other; then p, num_rows, the split; right: for each row, does it go right?
  Hook<const double*, int, int, const CustomSplit&, char*> split_direction;
  Hook<Node&, const Candidates&, int&> choose_split;
  Hook<Node&, const Candidate&, double&> split_priority;
  Hook<const double*, int, Forest&, bool&> converged;  // the out-of-bag costs and how many there are
  // y_hats: num_used x num_outputs, column-major; then both numbers, x, p, the row (-1: new data); trees and leaves: num_used
  Hook<const double*, int, int, const double*, int, int, const int*, const Node* const*, Forest&, std::vector<double>&> aggregation;
  Hook<const double*, int, double, int, const TrainingData&, double&> oob_cost;  // y_hat and how many numbers it has, y, the row
  Hook<Node&, bool&> prune_if;
  Hook<Node&, double&> prox_single_node;
  Hook<Node&, std::string&> print_at_split_node;
  Hook<Node&, std::string&> print_at_leaf;
  Hook<Node&, bool&> predict_if;
};

// for the static_assert of an adapter whose user function has none of the signatures that it may have
template <class>
inline constexpr bool no_valid_signature = false;

// Runs f() and turns an exception into its text in `error`, which stays empty if all is well
template <class Function>
void guard(std::string& error, Function f) noexcept {
  try {
    f();
  } catch (const std::exception& e) {
    error = e.what();
    if (error.empty()) {
      error = "unknown exception";
    }
  } catch (...) {
    error = "unknown exception";
  }
}

// accepts what custom functions may return: std::vector, Eigen::VectorXd, Eigen::VectorXi, ..., or a single number
template <class T, class Result>
void copy_result(const Result& from, std::vector<T>& to) {
  if constexpr (std::is_arithmetic_v<Result>) {
    to.assign(1, static_cast<T>(from));
  } else {
    to.resize(static_cast<std::size_t>(from.size()));
    for (std::size_t i = 0; i < to.size(); i++) {
      to[i] = static_cast<T>(from[i]);
    }
  }
}

// throws for a function that takes a single number if predictions have several; signature: what it must be instead
inline void need_one_number(int num_outputs, const char* signature) {
  if (num_outputs != 1) {
    throw std::invalid_argument("each prediction has " + std::to_string(num_outputs) + " numbers, so the function must be " + signature);
  }
}

// Adapters for functions with several signatures. f: the function of the user, with any arguments
template <class F>
void call_aggregation(F f, const double* y_hats, int num_used, int num_outputs, const double* x, int p, int row, const int* trees,
                      const Node* const* leaves, Forest& forest, std::vector<double>& result) {
  if constexpr (std::is_invocable_v<F, MatrixXd&, Query&, Forest&>) {
    MatrixXd values = Eigen::Map<const MatrixXd>(y_hats, num_used, num_outputs);
    Query query;
    query.x = Eigen::Map<const VectorXd>(x, p);
    query.row = row;
    query.trees.assign(trees, trees + num_used);
    query.leaves.assign(leaves, leaves + num_used);
    query.n = forest.data.n;
    copy_result(f(values, query, forest), result);
  } else if constexpr (std::is_invocable_v<F, VectorXd&, Forest&>) {
    need_one_number(num_outputs, "aggregateYhatsIntoOneYhat(MatrixXd& y_hats, const Query& query, Forest& yarf)");
    VectorXd values = Eigen::Map<const VectorXd>(y_hats, num_used);
    copy_result(f(values, forest), result);
  } else {
    static_assert(no_valid_signature<F>,
                  "aggregateYhatsIntoOneYhat() must have the arguments (VectorXd& y_hats, Forest& yarf) or "
                  "(MatrixXd& y_hats, const Query& query, Forest& yarf)");
  }
}

template <class F>
double call_oob_cost(F f, const double* y_hat, int num_outputs, double y, int row, const TrainingData& data) {
  if constexpr (std::is_invocable_v<F, VectorXd&, int&, const TrainingData&>) {
    VectorXd values = Eigen::Map<const VectorXd>(y_hat, num_outputs);
    return f(values, row, data);
  } else if constexpr (std::is_invocable_v<F, double&, double&>) {
    need_one_number(num_outputs, "oobCost(const VectorXd& y_hat, double y) or oobCost(const VectorXd& y_hat, int row, const TrainingData& data)");
    double value = y_hat[0];
    return f(value, y);
  } else if constexpr (std::is_invocable_v<F, VectorXd&, double&>) {
    VectorXd values = Eigen::Map<const VectorXd>(y_hat, num_outputs);
    return f(values, y);
  } else {
    static_assert(no_valid_signature<F>,
                  "oobCost() must have the arguments (double y_hat, double y), (const VectorXd& y_hat, double y) or "
                  "(const VectorXd& y_hat, int row, const TrainingData& data)");
  }
}

}  // namespace yarf

#endif
