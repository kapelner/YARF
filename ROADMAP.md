# YARF Roadmap

All parts of the forest listed here used to be hard-coded. Each can now be replaced by C++ code of your own, or be set by an argument of `YARF()`.
`?YARF_custom_functions` describes the functions, and the vignette "Getting started with YARF" has examples.

| Part | How | What it allows |
|---|---|---|
| **Leaf prediction** | `leaf_predict_script` | Linear models in leaves, local smoothing |
| **Leaf output** | `node_assign_script` returns several numbers; `output_names` | Class probabilities, full distributions, survival curves, multiple outcomes |
| **Aggregation** | `aggregation_script` with a `Query` | Weighting trees or neighbors by `x`, as in generalized random forests |
| **Honest estimation** | `other_indices`, with `node.other_ys()` etc. in all custom functions | Choosing splits on one sample and estimating leaves on another, which is useful for causal inference |
| **Split shape** | `split_candidates_script` and `split_direction_script` | Splits on combinations of features or groups of categories |
| **Accepting a split** | `choose_split_script` | Minimum gain, significance tests, penalties for new features, random choice among the best few |
| **Missing values** | `missing_direction_script`, `no_missing_data_split_rule` | Your own routing rule, and `CONDITIONAL_ON_QUANTILE` as documented |
| **Observation weights** | `weights`, or `tree.weights` in `prepare_tree_script` | Survey weights, class imbalance, causal weights |
| **Growth order** | `split_priority_script`, `max_leaves` | Best-first growth with a limit on leaves |
| **When to stop adding trees** | `convergence_script` | Your own convergence rule |
| **Dependence between trees** | `prepare_tree_script`, `trees_per_round` | Boosting or adaptive sampling |

What these do not do: custom functions cannot be written in R, `Xother` is not available for new observations, and there are no built-in versions of the methods
in the last column.
