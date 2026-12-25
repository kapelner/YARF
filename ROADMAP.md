# YARF Roadmap

## FINISHED

| Part | How | What it allows |
|---|---|---|
| **Choosing trees for a prediction** ([#2](https://github.com/kapelner/YARF/issues/2)) | `predict_if()` with a C++ function `predictIf` | Predicting with only the trees that pass a test, such as those where the row lands in a large leaf, or that never split on a feature |
| **Principled convergence** ([#3](https://github.com/kapelner/YARF/issues/3)) | `fit_until_convergence`, `tolerance` | Stopping when the estimated gap to infinitely many trees is at most `tolerance`, instead of when the average change per tree is small |

## Built on the branch `roadmap-hooks`, not merged into `master` yet

Parts of the forest that are still hard-coded on `master`. Move them to FINISHED once the branch is merged.

| Part | Now on `master` | On the branch | What it allows |
|---|---|---|---|
| **Leaf prediction** | One number per leaf, regardless of the new `x` | `leaf_predict_script` | Linear models in leaves, local smoothing |
| **Leaf output** | A single double | `node_assign_script` returns several numbers; `output_names` | Class probabilities, full distributions, survival curves, multiple outcomes |
| **Aggregation** | The script gets the tree predictions and the forest, but not the new `x` | `aggregation_script` with a `Query` | Weighting trees or neighbors by `x`, as in generalized random forests |
| **Honest estimation** | Custom functions can read `other_indices` as `node.tree->other_indices`, but must find out themselves which of them fall into a node | `other_indices`, with `node.other_ys()` etc. | Choosing splits on one sample and estimating leaves on another, which is useful for causal inference |
| **Split shape** | Only `x_j <= value`, with factors turned into dummies | `split_candidates_script`, `split_direction_script` | Splits on combinations of features or groups of categories |
| **Accepting a split** | Always takes the lowest cost, if it beats the parent | `choose_split_script` | Minimum gain, significance tests, penalties for new features, random choice among the best few |
| **Missing values** | Tries both directions and a missing/non-missing split. Without missing values in the node, the side is random: `no_missing_data_split_rule = "CONDITIONAL_ON_QUANTILE"` is accepted and documented, but ignored | `missing_direction_script`, `no_missing_data_split_rule` | Your own routing rule, and `CONDITIONAL_ON_QUANTILE` as documented |
| **Observation weights** | Only indirectly, by repeating bootstrap indices | `weights`, or `tree.weights` in `prepare_tree_script` | Survey weights, class imbalance, causal weights |
| **Growth order** | Depth-first | `split_priority_script`, `max_leaves` | Best-first growth with a limit on leaves |
| **When to stop adding trees** | Built-in rule: the estimated gap to infinitely many trees is at most `tolerance` (see FINISHED) | `convergence_script` | Your own convergence rule |
| **Dependence between trees** | Each tree is built independently | `prepare_tree_script`, `trees_per_round` | Boosting or adaptive sampling, though this is a much bigger redesign |
