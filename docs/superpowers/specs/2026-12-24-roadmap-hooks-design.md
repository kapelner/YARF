# Opening up the rest of the forest: design

Status: built. What differs is in the section "Refinements of the spec" of `docs/superpowers/plans/2026-12-24-roadmap-hooks.md`.

## Intent

Implement all 11 rows of `ROADMAP.md`. Adam's instruction: "make the implementation as general as possible like the other
custom scripts". So each part becomes a C++ function given through a `_script` argument (code or a file), compiled and
called the way `?YARF_custom_functions` describes. YARF provides the mechanism and not a menu of built-in methods.

### Goals

- Every row of the roadmap can be replaced by user code.
- Hooks combine: for example honest estimation + vector leaves + weights from `x` is a generalized random forest.
- Scripts written for the current 2.0.0 signatures keep working unchanged.
- With no new argument set, forests are bit-identical to today's and use the same SIMD kernels.
- For a fixed seed, results do not depend on the number of cores (except when stopping at convergence, as today).

### Non-goals

- Built-in versions of the methods (honest forests, linear leaves, gradient boosting, survival). They appear as tests and examples.
- Hooks written in R. Hooks run on worker threads and cannot call R.
- `Xother` for new rows at prediction time.
- Reading serialized forests made by earlier uncommitted builds of 2.0.0.

### Anti-goals

- Slowing the default path, or an argument that is accepted and silently ignored.

## Approaches

1. **One `_script` argument per decision, with richer types passed in (chosen).** It is what the package already does, so
   there is one thing to learn. The cost is more arguments.
2. **A C++ class that the user subclasses, given as one script.** Tidy for large extensions, but a second style next to the first, and
   virtual calls across separately compiled libraries are fragile.
3. **Ready-made options** (`honest = TRUE`, `leaf_model = "linear"`). Easy to use, but not general.

Adam's instruction selects 1.

## The scripts

New arguments of `YARF()`, `YARFBAG()` and `YARFCART()`:

| Roadmap row | Argument | C++ function |
|---|---|---|
| Leaf prediction | `leaf_predict_script` | `R predictAtLeaf(const Node& leaf, const VectorXd& x)` |
| Leaf output | `node_assign_script` (extended) | `R assignYhatToNode(Node& node)` |
| Aggregation | `aggregation_script` (extended) | `R aggregateYhatsIntoOneYhat(MatrixXd& y_hats, const Query& query, Forest& yarf)` |
| Honest estimation | no script: new members of `Node` | `node.other_ys()` etc. |
| Split shape | `split_candidates_script` and `split_direction_script` | `std::vector<CustomSplit> trySplits(Node& node)` and `bool goesRight(const VectorXd& x, const CustomSplit& split)` |
| Accepting a split | `choose_split_script` | `int chooseSplit(Node& node, const Candidates& candidates)` |
| Missing values | `missing_direction_script` | `int missingDirection(Node& node, int j, double split_value)` |
| Observation weights | `weights` (a numeric vector), or `tree.weights` in `prepareTree` | |
| Growth order | `split_priority_script`, and `max_leaves` | `double splitPriority(Node& node, const Candidate& split)` |
| When to stop adding trees | `convergence_script` | `bool hasConverged(const VectorXd& oob_costs, Forest& yarf)` |
| Dependence between trees | `prepare_tree_script`, and `trees_per_round` | `void prepareTree(Tree& tree, Forest& yarf)` |

`R` is `double`, `std::vector<double>` or `VectorXd`.

### Old and new signatures

The generated adapter detects at compile time which signature the user's function has (C++17 `if constexpr` with
`std::is_invocable` on a generic lambda). The current signatures of `aggregateYhatsIntoOneYhat` and `oobCost` stay valid.
A function with neither signature gives a compile error that lists the valid ones.

## Semantics

### Leaves

- `assignYhatToNode` may return K numbers: class probabilities, a curve on a grid, several outcomes. K must be the same for every leaf
  of the forest, otherwise the model stops with an error. `output_names` (an optional character vector) names them.
- `node.y_pred` stays the first number; all of them are in `node.y_preds`.
- `predictAtLeaf` runs for each new row in its leaf and replaces the stored prediction. The leaf is `const` because many
  threads read it. Fit the leaf model once in `assignYhatToNode`, keep it in `node.other_info` (already saved with the
  model) and read it with `leaf.other_info.at("beta")`.
- With K > 1, `predict()` returns an n x K numeric matrix, for classification too, `YARF_predict_all_trees()` an n x trees x K array,
  and `y_oob` is a matrix. The default aggregation is the mean of each column.
- The default out-of-bag cost does not exist for K > 1. `oobCost` may also have the signatures
  `(const VectorXd& y_hat, double y)` and `(const VectorXd& y_hat, int row, const TrainingData& data)`. The last one
  reaches `Xother`, where further outcomes or censoring times are. Without one the cost is `NA`, with a message.
- `YARFROC()` and other functions that need one number per row stop with a clear error when K > 1.

### Aggregation with `x`

- `y_hats` has a row per tree used and K columns.
- `query.x` is the row in the columns of the model matrix, `query.row` its row in the training data (-1 for new data),
  `query.trees` the tree numbers and `query.leaves` the leaves (`const Node*`) that belong to the rows of `y_hats`.
- `query.weights()` returns the forest weights of the n training rows, computed only if asked for: the mean over the trees of
  (count of the row in the leaf) / (size of the leaf). `query.other_weights()` does the same with the other indices.

### Honest estimation

- The `other_indices` of a tree are sent down it by the same rules. Nodes offer `other_node_indices()`, `other_ys()`, `other_Xs()`,
  `other_X_others()` and `otherSize()`, in the finished tree and for daughters being tried, so costs and `chooseSplit` can
  demand enough of them.
- They never affect the default costs, predictions or stopping rule. A leaf without any is the script's decision.
- They stay out of the out-of-bag rows, as documented now.

### Split shape

- `CustomSplit` has `std::vector<int> features` (from 0, for variable counts, interactions and printing) and
  `std::vector<double> values` (free: coefficients, levels, a threshold).
- `goesRight` decides for whole rows, in training and prediction, so any shape is possible, and so is routing missing values
  by other features (surrogate splits). `x` has NaN where values are missing.
- Both arguments are required together. The custom splits compete with the ordinary ones. `mtry = 0` switches those off.
- Categories stay dummies in the matrix, so nothing changes for present models. `data().feature_groups` lists the columns of
  each original variable, from which a script makes groups of categories.

### Accepting a split

- `candidates[k]` has `feature`, `value`, `on_missing`, `missing_right`, `custom` (a pointer, or `nullptr`), `cost`, `left_cost`,
  `right_cost`, `num_left` and `num_right`. `candidates.left_indices(k)` and `right_indices(k)` make the rows on demand, for tests
  that need the responses.
- It gets all valid candidates, also those that do not beat the parent. It returns the position of the one to use, or -1 to make a
  leaf. The ancestors and the tree so far can be reached from `node`, so new features can be penalized.
- With default costs, all candidates are computed with running sums, linear in the size of the node per feature.

### Missing values

- `missingDirection` returns -1 (left), 1 (right) or 0 (the usual behavior: try both, or a random side if the node has
  no missing values). It is called for each ordinary candidate. The missing/non-missing split still competes.
- **Bug fix:** `no_missing_data_split_rule` is now stored and ignored. `"CONDITIONAL_ON_QUANTILE"` will do what its
  documentation says. The default, `"RANDOM"`, does not change.

### Weights

- `weights` has one finite, non-negative number for each training row, not all zero. Bootstrap sampling does not use them.
- Default costs, leaf means, votes for the class of a leaf and the out-of-bag cost are weighted. Trees still count equally in
  the aggregation. `nodesize` counts observations.
- A daughter whose total weight is zero is not a valid split. Custom functions use `node.weights()`, in the order of `node_ys()`.
- Weighted scores use a separate scalar loop. The unweighted kernels are untouched.

### Growth order

- With `split_priority_script` or `max_leaves`, the best split of each open node is found when the node is born, and the one with the
  highest priority is carried out next (ties: the older node). Priority `-INFINITY` or NaN makes the node a leaf.
- With `max_leaves` alone, the priority is the decrease in cost. `nodeAfterNodeBirth` runs when a split is carried out.
- With neither, growth is depth-first with the same random numbers as now.

### When to stop adding trees

- `hasConverged` is called after each tree, one call at a time, if `fit_until_convergence = TRUE`. It gets the out-of-bag costs so far
  and the forest, of which it may read completed trees only. Without it, the present confidence interval rule applies.
- `convergence_script` without `fit_until_convergence = TRUE` is an error, not ignored.

### Dependence between trees

- Trees are built in rounds of `trees_per_round`, default 1 when `prepare_tree_script` is given. Trees of a round run in parallel.
  `prepareTree` sees only the trees of earlier rounds, so results do not depend on the number of cores.
- `prepareTree` may set `tree.y`, `tree.weights`, `tree.bootstrap_indices` and `tree.other_indices`. Out-of-bag rows follow from
  the indices. `yarf.fitted(t)` gives the predictions of an earlier tree for all training rows, computed once.
- `trees_per_round = num_trees` keeps full parallelism for scripts that only need weights or samples of their own per tree.
- Boosting is then residuals in `tree.y` and a sum in `aggregation_script`. K-class boosting uses K trees per round.

## Engine and package

- **Prediction:** forests with neither custom splits nor `predictAtLeaf` keep `FlatNode` and the `locate` kernel. Others walk the nodes.
- **Saving:** the format changes to `YARF0002` and adds K-vectors, custom splits, other indices, and what `prepareTree` changed.
- **Compiled code:** the generated source contains an interface version. Without it, functions kept by
  `options(rcpp.cache.dir)` would be reused with an old memory layout and could crash R.
- **Every place that lists the hooks** is updated together: `custom_function_specs`, `Hooks`, `cpp_forest_set_hooks`, the three
  builders and `yarf_duplicate()`. The last one now drops `aggregation_script`, `fit_until_convergence`, `tolerance` and
  `no_missing_data_split_rule`; that is fixed too.
- Pruning, proximity, node printing, variable counts and `illustrate_trees()` must work with custom splits.

## Tests

- The existing fixtures pass unchanged: this is the proof that the default path is bit-identical.
- For each hook, a script that does what YARF does gives the same forest, with 1 and 4 cores, with and without missing values.
- For each hook, a script that does something else is compared with a direct calculation in R. Examples: linear leaves
  against `lm()`, integer weights against repeated rows, `query.weights()` against `prediction_nodes()`.
- Combined: honest vector leaves with forest weights; boosting lowers the training error in each round.
- Save and load, `yarf_duplicate()`, and an error thrown in every hook.
- Timing of the default path before and after.

## Order of work

1. Choosing a split, missing values, growth order, convergence
2. Weights, honest estimation
3. Vector leaves, prediction from `x`, aggregation with `x`
4. Split shapes
5. Rounds of trees
6. Documentation, vignette, `NEWS.md`, `ROADMAP.md`

Each step ends with all tests passing.

## Constraint: the other session

Another session is editing `YARF/src/*`, `YARF/configure*` and `YARF/R/YARF_node_info.R`. Building starts when it says it is done, after
reading its changes again. The C++ port is not committed, so Adam should commit it before step 1.

## Left to the builder

Names of internal types, the layout of candidates in memory, the weighted scoring loop, and how K-vectors are stored.
