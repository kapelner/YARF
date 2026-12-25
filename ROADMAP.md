# YARF Roadmap

## OPEN

Built-in versions of methods that now need C++ code of your own. They should run without a compiler. The names of the arguments are only suggestions.

| Method | Possible today with | What a built-in version would add |
|---|---|---|
| **Honest estimation** | `other_indices` and `node.other_ys()` in `node_assign_script` | `honest = TRUE`: draws the two samples for each tree, and has a rule for leaves without estimation observations |
| **Linear leaves** | `node_assign_script` and `leaf_predict_script` | `leaf_model = "linear"`: a ridge regression in each leaf, with a choice of features and penalty, and a rule for small leaves and missing values |
| **Generalized random forests** | Honest estimation, custom costs, and `query.other_weights()` in `aggregation_script` | Splits on gradients and estimates from forest weights, for example for quantiles and treatment effects, with standard errors. Builds on honest estimation |
| **Boosting** | `prepare_tree_script`, `aggregation_script`, `max_leaves` | A function such as `YARFBOOST()` with a learning rate, losses for regression and classification, and early stopping |

## FINISHED

Each of these can be replaced by C++ code of your own, or be set by an argument. `?YARF_custom_functions` describes the functions, and the vignette
"Getting started with YARF" has examples.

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
| **Choosing trees for a prediction** ([#2](https://github.com/kapelner/YARF/issues/2)) | `predict_if()` with a C++ function `predictIf` | Predicting with only the trees that pass a test, such as those where the row lands in a large leaf, or that never split on a feature |
| **Principled convergence** ([#3](https://github.com/kapelner/YARF/issues/3)) | `fit_until_convergence`, `tolerance` | Stopping when the estimated gap to infinitely many trees is at most `tolerance`, instead of when the average change per tree is small |

What these do not do: custom functions cannot be written in R, `Xother` is not available for new observations, and there are no built-in versions of the methods
in the last column. Four of those are planned: see OPEN.
