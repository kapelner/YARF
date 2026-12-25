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

// called regularly on the thread of the caller; throws to stop the work (R: user interrupts)
typedef std::function<void()> Poll;

struct Settings {
  int mtry = 1;
  int nodesize = 1;
  bool stop_at_convergence = false;
  double tolerance = 0.001;  // converged: the gap is at most this, see Convergence
};

// The place of each value among the distinct values of its feature. Sorting the observations of a node is then sorting small
// integers, and equal values are equal integers.
class FeatureRanks {
 public:
  static constexpr std::uint32_t MISSING_RANK = 0xFFFFFFFFu;

  void compute(const TrainingData& data);
  bool empty() const { return features_.empty(); }
  const std::uint32_t* ranks(int j) const { return features_[j].ranks.data(); }
  double value(int j, std::uint32_t rank) const { return features_[j].values[rank]; }
  int num_values(int j) const { return static_cast<int>(features_[j].values.size()); }
  bool has_missing(int j) const { return features_[j].missing; }
  // are there neighbors so close that their midpoint is rounded to the larger one?
  bool has_touching_values(int j) const { return features_[j].touching; }

 private:
  struct Feature {
    std::vector<std::uint32_t> ranks;  // for each row
    std::vector<double> values;        // sorted and distinct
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
double commons_mean(const double* values, int n);
std::vector<double> modes_of(const std::vector<double>& values);  // the most frequent values, ascending
double random_mode(const std::vector<double>& values, Random& rng);

// calls a custom function and throws what went wrong there
template <class... Params, class... Args>
void call_hook(const char* name, void (*hook)(Params...), Args&&... args) {
  std::string error;
  hook(std::forward<Args>(args)..., error);
  if (!error.empty()) {
    throw std::runtime_error(std::string("error in the custom function of ") + name + ": " + error);
  }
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
  std::vector<double> oob_costs_by_iteration() const;

  int n() const { return forest_.data.n; }
  int p() const { return forest_.data.p; }
  int num_trees() const { return forest_.num_trees; }
  const TrainingData& data() const { return forest_.data; }
  Tree& tree(int t);  // throws unless t is a completed tree
  bool completed(int t) const { return forest_.trees[t]->completed.load(std::memory_order_acquire); }

  // X: column-major, n_star x p
  std::vector<double> predict(const double* X, int n_star, int num_threads, const Poll& poll);
  // only with the trees where the leaf of the row passes hooks.predict_if; NaN if there are none
  std::vector<double> predict_if(const double* X, int n_star, int num_threads, const Poll& poll);
  std::vector<double> predict_out_of_bag(int num_threads, const Poll& poll);
  // n_star x num_trees, column-major. NaN for trees that are not completed and, if only_oob, where a row is not out of bag
  void predict_all_trees(const double* X, int n_star, bool only_oob, double* out, int num_threads, const Poll& poll);
  // -1 for trees that are not completed and, if only_oob, where a row is not out of bag
  void predict_node_ids(const double* X, int n_star, bool only_oob, int* out, int num_threads, const Poll& poll);
  std::vector<double> oob_costs(const std::vector<double>& y, const std::vector<double>& y_hats);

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
    std::vector<FlatNode> nodes;  // the root is first
    std::vector<double> y_preds;  // for each node; only used at leaves
    std::vector<int> ids;         // Node::id of each
  };

  Forest forest_;
  Settings settings_;
  FeatureRanks ranks_;
  std::vector<FlatTree> flat_;
  Hooks hooks_;
  const std::int64_t seed_;
  const std::vector<std::int64_t> tree_seeds_;

  mutable std::mutex mutex_;  // for hooks_, error_ and the threads' last steps
  std::condition_variable finished_;
  std::vector<std::thread> threads_;
  std::atomic<int> num_running_{0};
  std::atomic<int> next_tree_{0};
  std::atomic<bool> stop_{false};
  std::atomic<bool> converged_{false};
  std::atomic<double> completion_time_ms_{0};
  std::string error_;

  // the out-of-bag cost after each tree
  std::atomic<bool> track_oob_costs_{false};
  mutable std::mutex oob_mutex_;
  std::vector<char> oob_seen_;                     // for each tree
  // the out-of-bag predictions so far of each row: all of them for a custom aggregation, otherwise their number and sum or
  // how many there are of each class
  std::vector<std::vector<double>> oob_y_hats_;
  std::vector<int> oob_counts_;
  std::vector<double> oob_sums_;
  std::vector<std::vector<int>> oob_votes_;
  std::vector<double> oob_costs_by_iteration_;
  // for the gap. A forest that is not a plain average gets resamples of its trees. Replicate 0 is the forest itself.
  double y_variance_ = 0;
  std::vector<double> oob_sum_sq_;               // for each row: the squared deviations of its predictions from their mean
  std::vector<std::vector<int>> oob_trees_;      // for each row: the trees of oob_y_hats_
  std::vector<double> replicate_sums_;           // rows x replicates
  std::vector<int> replicate_counts_;            // rows x replicates or, for classes, rows x classes x replicates
  int num_classes_ = 0;                          // with 0 for predictions that are no class
  Convergence convergence_;
  int next_resampling_ = 0;

  Hooks hooks() const;
  void run_worker();
  void tree_completed();
  double current_oob_cost(const Hooks& hooks);
  double oob_aggregate(int i, const Hooks& hooks, Random& rng);
  bool needs_resamples(const Hooks& hooks) const;
  std::vector<int> replicate_weights(int t) const;  // how often tree t is in each replicate
  void add_to_replicates(int i, double y_hat, const std::vector<int>& weights);
  void update_convergence(const Hooks& hooks, int num_seen);
  double gap_of_average(int num_seen) const;
  double gap_of_resamples(const Hooks& hooks);
  double cost_of(double y_hat, double y, const Hooks& hooks) const;
  void join();
  void flatten(int t);
  // the leaves (positions in flat_[t]) of num_rows rows of p() values each
  void locate(int t, const double* rows, int num_rows, std::uint32_t* leaves) const;
  double aggregate(const std::vector<double>& y_hats, const Hooks& hooks);  // unless the trees vote
  // passes: for each tree whether each position in flat_[t] may predict (empty: the tree is not used). nullptr: all may.
  std::vector<double> predict_rows(const double* X, int num_rows, bool only_oob, int num_threads, const Poll& poll,
                                   const std::vector<std::vector<char>>* passes = nullptr);
};

}  // namespace yarf

#endif
