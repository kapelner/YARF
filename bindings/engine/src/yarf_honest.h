// Honest trees: one half of the sample of a tree chooses its splits, the other one estimates its leaves
#ifndef YARF_HONEST_H
#define YARF_HONEST_H

#include "yarf_forest.h"

namespace yarf {

// Double-sample trees (Wager and Athey 2018, Estimation and inference of heterogeneous treatment effects using random forests, https://doi.org/10.1080/01621459.2017.1319839, procedure 1; Athey, Tibshirani
// and Wager 2019, Generalized random forests, https://doi.org/10.1214/18-AOS1709, algorithm 1), with Settings::honest:
// 1. The sample of a tree, drawn without replacement, is divided at random into two halves: honest_halves(). Tree::bootstrap_indices is the one that chooses the splits (J in the first paper, J1 in the
//    second) and Tree::other_indices the one that estimates (I and J2). An observation in either is not out of bag.
// 2. build_tree() grows the tree. What a custom function sees then is as in any tree with other_indices: node_ys() etc. are the observations that choose, other_ys() etc. those that estimate.
//    A node is split until nodesize even if no split has a gain, as the observations that estimate can differ where those that choose do not: cut_off_lowest() in yarf_builder.cpp.
// 3. estimate_leaves() removes the leaves that have too few of the latter, puts them into the nodes in place of the others, and computes the costs and predictions from them.
// So after 3, everything that looks at the nodes of a tree finds the observations that estimate it, and nothing in the nodes comes from the others but the splits and what custom functions have noted in
// Node::other_info: Node::own_indices, indices(), nodeSize(), node_ys(), weights() and Query::weights(), which are the forest weights alpha of the second paper (equation 3). other_ys() etc. and
// Query::other_weights() are the same then. So custom functions for leaves are honest whether they were written for ordinary trees or for other_indices.
// Who starts from the sample of a tree, and not from its nodes, needs sample_of_leaves(). These are the place to build generalized random forests on.

// The rows of the training data that the leaves of a tree are estimated from, as often as they count: the sample, or of an honest tree the half for this
inline const std::vector<int>& sample_of_leaves(const Tree& tree, const Settings& settings) { return settings.honest ? tree.other_indices : tree.bootstrap_indices; }

struct HonestHalves {
  std::vector<int> splits, estimates;
};
// Divides a sample at random, by random numbers from the seed of the tree that nothing else uses. Of s observations, floor(s / 2) estimate. All copies of an observation go to the same half, and so do all
// observations of a cluster: half of the clusters estimate. A sample that was drawn from strata is divided within each stratum, where a coin decides about one that is left over. (If settings.sample_size is 0, the
// samples were given, and strata have no effect.) The rows stay in their order. Throws std::invalid_argument if there is nothing to divide.
HonestHalves honest_halves(const std::vector<int>& sample, const TrainingData& data, const Settings& settings, std::int64_t tree_seed);

// Throws std::invalid_argument if the two halves of a tree are not honest: one is empty, or they have an observation or a cluster in common
void check_honest_halves(const Tree& tree, const Settings& settings);
// the same if the other settings do not fit honest trees
void check_honest_settings(const Settings& settings);

// Step 3 above, for a tree that has just been grown. A leaf with fewer than min_leaf_size estimating observations (not weights), or without one that has a weight, is removed: its sibling, with all that is
// below it, takes the place of the node above, as if that had not been split, and gets the observations of the leaf. With min_leaf_size = 1, grf does it in this way (honesty.prune.leaves). Which leaves these are
// depends on the features of the estimating observations, not on their responses, so the tree stays honest.
void estimate_leaves(Tree& tree, const Settings& settings, const Hooks& hooks);

// For the nodes of an honest tree that were made from what is known of its leaves: other_ys() etc. are node_ys() etc.
void show_estimates_twice(const std::vector<std::unique_ptr<Node>>& nodes);

// In yarf_builder.cpp: the costs of all nodes and the predictions of the leaves, from the observations that the leaves have now
void estimate_nodes(Tree& tree, const Settings& settings, const Hooks& hooks);

}  // namespace yarf

#endif
