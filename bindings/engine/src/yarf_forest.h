#ifndef YARF_FOREST_H
#define YARF_FOREST_H

// A seed must give the same forest whatever the compiler and its flags, so no multiply-add may be fused behind our back (GCC
// does it with -march=native). This must come before all other includes. It is not a flag in Makevars because R CMD check
// reports -ffp-contract=off as non-portable.
#if defined(__clang__)
#pragma clang fp contract(off)
#elif defined(__GNUC__)
#pragma GCC optimize("fp-contract=off")
#endif

#include "YARF.h"
#include "yarf_kernels.h"

#include <condition_variable>
#include <functional>
#include <mutex>
#include <thread>

// The engine. Nothing here or in the .cpp files other than rcpp_yarf.cpp may use R: this code runs on worker threads.
namespace yarf {

class Writer;  // yarf_bytes.h

// called regularly on the thread of the caller; throws to stop the work (R: user interrupts)
typedef std::function<void()> Poll;

struct Settings {
  int mtry = 1;
  int nodesize = 1;
  bool stop_at_convergence = false;
  double tolerance = 0.001;  // converged: the gap is at most this, see Convergence
  // the side for missing values of a feature that has none in the node: left with the share of the observations that go left, not 1/2
  bool missing_by_quantile = false;
  int max_leaves = 0;  // of a tree; 0: no limit
  // > 0: no samples are given. The bootstrap sample of a tree, of this size, is drawn from its seed when the tree is built.
  int sample_size = 0;
  int trees_per_round = 1;  // with a hook prepare_tree: the trees that are prepared together, when all before them are completed
};

// The place of each value among the distinct values of its feature. Sorting the observations of a node is then sorting small
// integers, and equal values are equal integers.
class FeatureRanks {
 public:
  static constexpr std::uint32_t MISSING_RANK = 0xFFFFFFFFu;

  void compute(const TrainingData& data);
  bool empty() const { return features_.empty(); }
  const std::uint32_t* ranks(int j) const { return features_[j].ranks.data(); }
  int num_values(int j) const { return features_[j].num_values; }
  bool has_missing(int j) const { return features_[j].missing; }
  // are there neighbors so close that their midpoint is rounded to the larger one?
  bool has_touching_values(int j) const { return features_[j].touching; }

 private:
  struct Feature {
    std::vector<std::uint32_t> ranks;  // for each row
    int num_values = 0;                // distinct ones
    bool missing = false;
    bool touching = false;
  };
  std::vector<Feature> features_;
};

// builds one tree; returns false if it was stopped before the end
bool build_tree(Tree& tree, const FeatureRanks& ranks, const Settings& settings, const Hooks& hooks,
                const std::atomic<bool>& stop);

// the default costs, predictions and aggregations
double sum_sq_err(const std::vector<double>& ys);
double gini(const std::vector<double>& ys);
// the same with a weight for each value
double weighted_sum_sq_err(const std::vector<double>& ys, const std::vector<double>& weights);
double weighted_gini(const std::vector<double>& ys, const std::vector<double>& weights);
double weighted_mean(const std::vector<double>& ys, const std::vector<double>& weights);
std::vector<double> weighted_modes_of(const std::vector<double>& values, const std::vector<double>& weights);
// throws unless they are finite, not negative and not all 0, one for each of n rows. `whose`: for the message
void check_weights(const std::vector<double>& weights, int n, const std::string& whose);
double commons_mean(const double* values, int n);
std::vector<double> modes_of(const std::vector<double>& values);  // the most frequent values, ascending
double random_mode(const std::vector<double>& values, Random& rng);

// calls a custom function and throws what went wrong there
template <class... Params, class... Args>
void call_hook(const char* name, const Hook<Params...>& hook, Args&&... args) {
  std::string error;
  hook(std::forward<Args>(args)..., error);
  if (!error.empty()) {
    throw std::runtime_error(std::string("error in the custom function of ") + name + ": " + error);
  }
}

// the prediction of a leaf by the custom function
inline void assign_custom_prediction(const Hooks& hooks, Node& leaf) {
  std::vector<double> y_preds;
  call_hook("node_assign_script", hooks.node_assign, leaf, y_preds);
  if (y_preds.empty()) {
    throw std::runtime_error("the custom function of node_assign_script returned no number");
  }
  leaf.y_pred = y_preds[0];
  leaf.y_preds = std::move(y_preds);
}

// the child of a split node for a value of its split attribute
inline bool goes_right(const Node& node, double x) {
  if (is_missing(x)) {
    return node.send_missing_data_right;
  }
  if (node.split_on_missing) {
    return !node.send_missing_data_right;
  }
  return !(x <= node.split_value);
}

// The daughter of a split node for an observation with the p features x
inline Node* next_node(const Node& node, const double* x, int p, const Hooks& hooks) {
  if (!node.custom_split) {
    return goes_right(node, x[node.split_attribute]) ? node.right : node.left;
  }
  if (hooks.split_direction == nullptr) {
    throw std::logic_error("the custom function of split_direction_script is missing");
  }
  char right = 0;
  call_hook("split_direction_script", hooks.split_direction, x, p, 1, *node.custom_split, &right);
  return right != 0 ? node.right : node.left;
}

// the features that a split node uses, each once
inline std::vector<int> features_of(const Node& node) {
  if (!node.custom_split) {
    return std::vector<int>(1, node.split_attribute);
  }
  std::vector<int> features = node.custom_split->features;
  std::sort(features.begin(), features.end());
  features.erase(std::unique(features.begin(), features.end()), features.end());
  return features;
}

// What is different when a model is fitted again. What is empty stays as it is.
struct Refit {
  std::vector<double> X;  // n x p, column-major
  std::vector<double> y;
  std::vector<std::vector<int>> bootstrap_indices;  // for each tree
  std::vector<std::int64_t> tree_seeds;             // for each tree
};

// How far the error of a forest that stops at convergence is from that of infinitely many trees on the same data: for an average
// the expected error for new data, otherwise the out-of-bag error
struct Convergence {
  double gap = MISSING;      // NaN if it is not known (yet)
  int num_trees_needed = 0;  // an estimate for the tolerance; 0: not known
};

class ForestModel {
 public:
  ForestModel(TrainingData data, const Settings& settings, std::vector<std::vector<int>> bootstrap_indices,
              std::vector<std::vector<int>> other_indices, const std::vector<std::int64_t>& tree_seeds, std::int64_t seed);
  ~ForestModel();
  ForestModel(const ForestModel&) = delete;
  ForestModel& operator=(const ForestModel&) = delete;

  void set_hooks(const std::function<void(Hooks&)>& change);

  // A new forest with all settings and custom functions of this one, built. This one need not be built.
  std::unique_ptr<ForestModel> refit(const Refit& change, int num_threads, const Poll& poll) const;

  void build(int num_threads);            // starts the threads and returns
  void wait(const Poll& poll);            // until they are done; throws what a tree threw
  void stop_building();
  bool is_building() const { return num_running_ > 0; }
  std::string error() const;
  int progress() const;
  bool stopped() const { return stop_; }
  bool converged() const { return converged_; }
  Convergence convergence() const;
  double completion_time_ms() const { return completion_time_ms_; }

  void track_oob_costs(bool on) { track_oob_costs_ = on; }
  // The cost after each tree. With a custom aggregation it begins with the first tree that is completed after track_oob_costs(true), unless a hook decides
  // about convergence.
  std::vector<double> oob_costs_by_iteration() const;
  int num_trees_of_last_cost() const;  // how many trees the last of them is for

  int n() const { return forest_.data.n; }
  int p() const { return forest_.data.p; }
  int num_trees() const { return forest_.num_trees; }
  const TrainingData& data() const { return forest_.data; }
  Tree& tree(int t);  // throws unless t is a completed tree
  struct TreeShape {
    int num_nodes = 0, num_leaves = 0, max_depth = 0;
  };
  TreeShape shape_of(int t) const;  // of a completed tree
  bool has_nodes(int t) const { return !dropped_[t]; }  // or only their compact form
  // calls f(root of tree t) without keeping the nodes in memory if they are not there
  void with_nodes(int t, const std::function<void(Node&)>& f) const;
  bool completed(int t) const { return forest_.trees[t]->completed.load(std::memory_order_acquire); }

  // How many numbers a tree predicts for an observation: those of the first completed tree, 1 if there is none
  int num_outputs();

  // X: column-major, n_star x p. The result has a column for each number of a prediction (num_outputs of them, which an aggregation
  // function decides); NaN where no tree predicts the row.
  std::vector<double> predict(const double* X, int n_star, int num_threads, const Poll& poll, int* num_outputs = nullptr);
  // only with the trees where the leaf of the row passes hooks.predict_if; NaN if there are none
  std::vector<double> predict_if(const double* X, int n_star, int num_threads, const Poll& poll, int* num_outputs = nullptr);
  std::vector<double> predict_out_of_bag(int num_threads, const Poll& poll, int* num_outputs = nullptr);
  // n_star x num_trees x num_outputs, column-major. NaN for trees that are not completed and, if only_oob, where a row is not out of bag
  void predict_all_trees(const double* X, int n_star, bool only_oob, double* out, int num_threads, const Poll& poll, int num_outputs = 1);
  // -1 for trees that are not completed and, if only_oob, where a row is not out of bag
  void predict_node_ids(const double* X, int n_star, bool only_oob, int* out, int num_threads, const Poll& poll);
  // The custom costs of the out-of-bag predictions y_hats (a column for each number) of these rows, or of all (nullptr). 0 where there is none.
  std::vector<double> oob_costs(const std::vector<double>& y_hats, int num_outputs, const std::vector<int>* rows);

  // for every row and tree the way to the leaf and the cost of each node on it
  void proximity(const double* X, int n_star, std::vector<std::string>& paths, std::vector<std::vector<double>>& costs,
                 int num_threads, const Poll& poll);

  void prune(int t);
  std::vector<int> attribute_counts(bool by_tree) const;
  std::vector<int> interaction_counts() const;  // p x p, column-major, upper triangle
  std::string print_at(const Node& node);       // the custom text of a node; "" if there is none

  std::vector<unsigned char> serialize() const;
  void deserialize(const unsigned char* bytes, std::size_t size);

  // f(i) for i = 0, ..., n - 1
  static void parallel_for(int n, int num_threads, const Poll& poll, const std::function<void(int)>& f);

 private:
  struct FlatTree {
    std::vector<FlatNode> nodes;  // in the order of Tree::nodes. Empty if the tree has custom splits: it must be walked node by node.
    std::vector<double> y_preds;  // Node::y_pred of each
    // The rest of what is known of the nodes, while the tree has no Node objects: see drop_nodes()
    std::vector<double> costs;
    std::vector<std::uint32_t> sizes;  // the highest bit: Node::split_on_missing
    std::vector<int> rows;             // the observations, leaf by leaf from left to right
  };
  // the trees that predict an observation
  struct TreesOfRow {
    std::vector<double> y_hats;  // num_outputs for each tree, one tree after the other
    std::vector<int> trees;
    std::vector<const Node*> leaves;
  };

  Forest forest_;
  Settings settings_;
  FeatureRanks ranks_;
  std::vector<FlatTree> flat_;
  // Does the tree have no Node objects now? They are made again for whoever asks for them. A mutex for each tree.
  std::unique_ptr<std::atomic<bool>[]> dropped_;
  std::unique_ptr<std::mutex[]> node_mutexes_;
  std::atomic<bool> keep_nodes_{false};  // there is, or was, a custom function
  Hooks hooks_;
  const std::int64_t seed_;
  const std::vector<std::int64_t> tree_seeds_;
  // the samples as they were given, of the trees that a hook has prepared, for refits
  struct Samples {
    std::vector<int> bootstrap_indices, other_indices;
  };
  std::vector<std::unique_ptr<Samples>> given_;  // for each tree; nullptr: not prepared

  // the rounds of trees, if a hook prepares them
  std::mutex round_mutex_;
  std::condition_variable round_changed_;
  int num_rounds_prepared_ = 0;
  int num_trees_done_ = 0;
  bool preparing_ = false;

  mutable std::mutex mutex_;  // for hooks_, error_ and the threads' last steps
  std::condition_variable finished_;
  std::vector<std::thread> threads_;
  std::atomic<int> num_running_{0};
  std::atomic<int> next_tree_{0};
  std::atomic<bool> stop_{false};
  std::atomic<bool> converged_{false};
  std::atomic<double> completion_time_ms_{0};
  std::string error_;
  std::atomic<int> num_leaf_values_{0};  // how many numbers assignYhatToNode() gives; 0: not known yet

  // the out-of-bag cost after each tree
  std::atomic<bool> track_oob_costs_{false};
  mutable std::mutex oob_mutex_;
  std::vector<char> oob_seen_;                     // for each tree
  int num_oob_seen_ = 0;
  std::atomic<bool> oob_missed_{false};            // are there trees that were completed while nobody tracked the cost?
  // the out-of-bag predictions so far of each row: all of them for a custom aggregation, otherwise their number and sums or
  // how many there are of each class
  std::vector<TreesOfRow> oob_trees_;
  std::vector<int> oob_counts_;
  std::vector<double> oob_sums_;  // oob_num_outputs_ for each row
  int oob_num_outputs_ = 1;
  std::vector<std::vector<int>> oob_votes_;
  std::vector<double> oob_costs_by_iteration_;
  int num_trees_of_last_cost_ = 0;  // 0: not known, in a forest from a file
  // for the gap. A forest that is not a plain average gets resamples of its trees. Replicate 0 is the forest itself.
  double y_variance_ = 0;                        // with the weights of the observations
  std::vector<double> oob_sum_sq_;               // for each row: the squared deviations of its predictions from their mean
  std::vector<double> replicate_sums_;           // rows x replicates x oob_num_outputs_
  std::vector<int> replicate_counts_;            // rows x replicates or, for classes, rows x classes x replicates
  int num_classes_ = 0;                          // with 0 for predictions that are no class
  Convergence convergence_;
  int next_resampling_ = 0;

  Hooks hooks() const;
  void run_worker();
  void stop_all();                                 // the threads stop as soon as they notice
  bool wait_for_round(int t, const Hooks& hooks);  // false: stopped
  void prepare_tree(Tree& tree, const Hooks& hooks);
  void tree_done();
  void draw_sample(Tree& tree) const;  // if it has none yet
  void check_samples(Tree& tree) const;  // and set is_oob
  double null_model_cost(const Tree& tree) const;
  void compute_fitted(int t, const Hooks& hooks);
  int num_outputs_of(int t, const Hooks& hooks) const;
  void tree_completed(int completed_tree);
  double current_oob_cost(const Hooks& hooks);
  void check_that_cost_is_known(const Hooks& hooks);
  void oob_aggregate(int i, const Hooks& hooks, Random& rng, std::vector<double>& y_hat);
  bool needs_resamples(const Hooks& hooks) const;
  std::vector<int> replicate_weights(int t) const;  // how often tree t is in each replicate
  void add_to_replicates(int i, const std::vector<double>& y_hat, const std::vector<int>& weights);
  void update_convergence(const Hooks& hooks, int num_seen);
  double gap_of_average(int num_seen) const;
  double gap_of_resamples(const Hooks& hooks);
  double cost_of(const std::vector<double>& y_hat, int i, const Hooks& hooks) const;
  void join();
  void flatten(int t);
  void drop_nodes(int t);  // unless they have something that flat_ has not, or there is a custom function
  bool write_flat(int t, Writer& out) const;
  std::vector<std::unique_ptr<Node>> make_nodes(int t) const;
  void restore_nodes(int t) const;  // for good
  // the leaves (positions in flat_[t]) of num_rows rows of p() values each
  void locate(int t, const double* rows, int num_rows, std::uint32_t* leaves) const;
  void leaves_of(int t, const double* rows, int num_rows, const Hooks& hooks, std::vector<const Node*>& leaves) const;
  // what a leaf predicts for x: num_outputs numbers
  void outputs_of(const Node& leaf, const double* x, const Hooks& hooks, int num_outputs, double* out) const;
  // the numbers of the custom aggregation, or the mean of each number (unless the trees vote). row: of the training data, or -1
  void aggregate(const TreesOfRow& of_row, int num_outputs, const double* x, int row, const Hooks& hooks, std::vector<double>& result);
  // passes: for each tree whether each of its nodes (by id) may predict; empty: the tree is not used. nullptr: all may.
  typedef std::vector<std::vector<char>> Passes;
  std::vector<double> predict_rows(const double* X, int num_rows, bool only_oob, int num_threads, const Poll& poll, int* num_outputs,
                                   const Passes* passes = nullptr);
  std::vector<double> predict_rows_from_leaves(const double* X, int num_rows, bool only_oob, const std::vector<int>& trees, int num_threads,
                                               const Poll& poll, int* num_outputs, const Passes* passes);
};

}  // namespace yarf

#endif
