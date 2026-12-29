// Changes of the leaves of a regression tree that has been grown: trimming and shrinking
#ifndef YARF_LEAVES_H
#define YARF_LEAVES_H

#include "yarf_forest.h"

namespace yarf {

// Alpha-trimming (Surjanovic, Henrey and Loughin 2024, Alpha-trimming: locally adaptive tree pruning for random forests, https://arxiv.org/abs/2408.07151): from the
// leaves up, a split is undone unless it lowers the information criterion -2 log likelihood + alpha times penalty, with the penalties 2 log(n) for a node and 5 log(n) for
// a split one. What the splits below have gained is passed on to the node above. So trees stay deep where there is signal.
// One addition: the variance of the residuals, which is 0 in many small nodes of a bootstrap sample and would make their splits infinitely good, is taken to be at least that
// of the whole tree before trimming.
//
// Hierarchical shrinkage (Agarwal, Tan, Ronen, Singh and Yu 2022, https://arxiv.org/abs/2202.00858): the prediction of a leaf is that of the root plus the steps
// from node to node on the way, each divided by 1 + lambda / (observations in the upper node).
//
// With weights of the observations, means and squared errors are weighted. The criterion counts an observation by its weight, divided by the mean weight in the sample of the tree. lambda
// is compared with the number of observations, as nodesize is.
struct LeafSettings {
  double alpha = 0;   // 0: no trimming
  double lambda = 0;  // 0: no shrinking
};

// What is needed of the nodes of a tree. The numbers of the nodes are their ids.
class GrownTree {
 public:
  // num_ids: the ids of the nodes are below it
  // monotone: as in Settings. The predictions are then within the bounds of the nodes.
  GrownTree(const Node& root, std::size_t num_ids, const std::vector<int>& monotone);
  struct Leaves {
    std::vector<char> is_leaf;  // after trimming, for each node that is still in the tree
    std::vector<double> y_pred;  // of all nodes that were leaves or are now: the prediction for observations that get there in the tree as it was
  };
  Leaves leaves(const LeafSettings& settings) const;

 private:
  struct Known {
    int id = 0, left = -1, right = -1, parent = -1;  // the last three are places in nodes_
    int size = 0;
    double weight = 0, mean = 0, squares = 0;  // squares: the sum of squared errors around `mean`
  };
  std::vector<Known> nodes_;  // parents first
  std::size_t num_ids_ = 0;
  std::vector<char> trimmed(double alpha) const;
};

// Changes the Node objects of the tree. It must have been grown by the default rules for predictions.
void change_leaves(Tree& tree, const LeafSettings& settings, const std::vector<int>& monotone);

// throws std::invalid_argument if the leaves of this kind of forest cannot be trimmed or shrunk
void check_leaves_can_change(const TrainingData& data, const Hooks& hooks, SplitRule rule, bool trims);

// The out-of-bag error of the forest for each of these settings: the average custom cost, or else the root mean squared error. The forest does not change in the end.
std::vector<double> errors_of_leaves(ForestModel& model, const std::vector<LeafSettings>& settings, int num_threads, const Poll& poll);

}  // namespace yarf

#endif
