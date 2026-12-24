# Roadmap Hooks Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Let users replace every part of the forest listed in `ROADMAP.md` with their own C++ code.

**Architecture:** Each new hook is a function pointer in `yarf::Hooks`, filled from a `_script` argument by the present compile step
(`custom_function_specs` in R). The present SIMD path runs whenever no new feature is in use. A second, scalar path
that lists all candidate splits serves the new hooks and weights. Forests with custom splits or leaf functions predict by walking nodes.

**Tech Stack:** C++17, Eigen (RcppEigen), Rcpp, R, testthat 3.

**Spec:** `docs/superpowers/specs/2026-12-24-roadmap-hooks-design.md`

## Global Constraints

- With no new argument set, forests are bit-identical: `test-forest.R` and both fixtures pass **unchanged**.
- Scripts with the current 2.0.0 signatures keep working unchanged.
- For a fixed seed, results do not depend on the number of cores (except when stopping at convergence).
- No R API in `YARF/src` outside `rcpp_*.cpp`. No exception and no Eigen object crosses a hook: pass pointers and sizes.
- An argument that would have no effect is an error, never silently ignored.
- C++17. No new package dependencies except base R's `tools`.
- Names and signatures are those of the spec's table, verbatim.
- Do not start before the other session has released `YARF/src/*`, `YARF/configure*` and `YARF/R/YARF_node_info.R`, and Adam has
  committed the C++ port. Then work on the branch `roadmap-hooks`. Stage files by name, never `git add -A`.

**Running tests** (called `TEST <filter>` below). Custom functions compile against the *installed* `YARF.h`, so `load_all()` is not enough:

```bash
# LIB: a folder of this session only; $TMPDIR is shared between sessions
mkdir -p "$LIB" && R CMD INSTALL --library="$LIB" YARF && \
R_LIBS="$LIB" Rscript -e 'testthat::test_local("YARF", load_package = "installed", filter = "<filter>")'
```

After changing `// [[Rcpp::export]]` functions, first run `Rscript -e 'Rcpp::compileAttributes("YARF")'`.

## Refinements of the spec

- `aggregation_script` also becomes an argument of `YARF()`.
- `missingDirection` runs for each candidate only where the node has missing values in that feature; elsewhere once, for the chosen split.
- `node.y_preds` is filled only when `node_assign_script` is given, so that default forests use no extra memory.
- **Order (Adam, 2026-12-24):** the R-to-C++ move (`thin-r-layer`) goes first. Start Task 1 from master once it is merged there.
- `YARF/configure` now finds new source and header files itself.
- (Task 2) `test-forest.R` must not change, so the brute force `lowest_cost` stays there and `helper-yarf.R` has a copy, `lowest_split_cost`.
- (Task 2) `test-r-layer.R` compares the whole generated source of all hooks with a fixture made before there were new ones. It now leaves out the parts of
  the hooks that were added since; the fixture and all other comparisons are as they were.
- (Task 2, 3) Without `choose_split`, candidates whose default regression costs are within rounding of the lowest are computed again exactly before the first
  lowest is taken, as `choose()` does in the default path. So hooks that change nothing give the same trees also where splits tie.
- (Task 3) The format of model files changes a little with each task that adds a setting; the magic `YARFMOD2` stands for the format after Task 9.
- (Task 4) With `max_leaves` alone, the priority is the decrease in the cost of the tree. The costs of a classification are means over the observations of a
  node, so its decrease is multiplied by their number; otherwise tiny impure nodes would come first.
- (Task 5) Split values are midpoints between observations with positive weights, so that rows with weight 0 change no prediction. A tree whose sample
  has no positive weight is an error, as is a tree without observations.
- (Task 5) A custom out-of-bag cost is not weighted: the function decides (from Task 7 on it can read `data.weights[row]`). The errors of the single classes
  next to the confusion matrix belong to its counts; the overall one in the corner is the weighted `misclassification_error`.
- (Task 6) If only the other observations of a node have a missing value in a feature, their side is decided for each candidate before the choice, not once
  after it. Otherwise a script that demands other observations on both sides could get a split without them.
- (Task 7) There is no `cpp_forest_oob_costs()`: `cpp_forest_oob_summary()` gives the costs since the R-to-C++ move, and `ForestModel::oob_costs()` takes the rows.
- (Task 7) `output_names` name the numbers of a tree. An aggregation that returns another number of values gives a matrix without names.
- (Task 7) `cov_importance_test()` and `YARFROC()` stop if the *forest* predicts several numbers for a row. An aggregation that makes one of several is fine.
- (Task 7) The adapters of `node_assign`, `aggregation` and `oob_cost` changed, so `test-r-layer.R` leaves out their text too. C++ tests with such hooks have the new
  signatures.
- (Task 8) Nodes in R (`YARFNode`) have the components `custom_features` and `custom_values` only if they have a custom split, so other nodes are as before.
- (Task 9) `node.parentCost()` of the root of a tree with other responses or weights is the cost for those, so that such trees equal those of a model that has them.
- (Task 10) Timings are of user and system CPU time as well as elapsed time, since other work loaded the machine: 120 runs each, alternating, besides the 10 (times 2) runs.

## Where a hook or setting must be known (after the R-to-C++ move)

A new **hook**: `Hooks` in `YARF.h`; `custom_function_specs()` in `yarf_custom_functions.cpp` (hook, argument, function, parameters, body; `%s` may
occur several times); `YARF_SET_HOOK` in `rcpp_yarf.cpp`; `using yarf::...` lines in `custom_functions_source()` for new public types; the arguments of `YARF()`
(also its preparing function), `YARFBAG()`, `YARFCART()` and `yarf_duplicate()`; `?YARF_custom_functions`.

A new **setting or data** (`max_leaves`, `trees_per_round`, `weights`, `missing_by_quantile`, `output_names`): also `cpp_forest_new`, `new_forest_pointer()`,
`ForestModel::refit()` (used by the permutation tests and ROC), and the model file: `ModelFile`, `write_model`, `read_model`, `YARF_export()`, `YARF_import()`,
`inst/model_file_format.md` with the magic `YARFMOD2`. The trees inside have their own magic, `YARF0002`.

`refit()` must start from the samples that the user gave, not from those that `prepareTree` changed (Task 9). With permuted `y`, weights stay with their rows.
`oob_summary()` in `yarf_oob.cpp` now computes the out-of-bag errors: weights (Task 5) and K > 1 (Task 7) go there, not into R.
`permutation_test()` and `roc_search()` stop with a clear error when K > 1.

`cpp_tests/` (Catch2) tests the engine without R, where hooks are plain function pointers. Each task adds its engine tests there too: no compiler is needed at run time.

## Review Focus

- One script file passed to several arguments, with helpers of the same name: works as now (Task 1).
- A model refitted by `cov_importance_test()` with any new hook or setting: the refits use it too (each task tests its own).
- New data with missing values where training had none, with a custom split or `predictAtLeaf`: the script sees NaN, no crash (Tasks 7, 8).
- A forest stopped early or asynchronous, then predicted: only completed trees count, no deadlock between rounds (Task 9).
- A node where a hook leaves nothing usable (no candidates, all weights zero on one side, no other indices): becomes a leaf (Tasks 2, 5, 6).

## Files

| File | Responsibility |
|---|---|
| `YARF/inst/include/YARF.h` | public types: `CustomSplit`, `Candidate`, `Candidates`, `Query`, new members of `Node`, `Tree`, `Forest`, `TrainingData`, and `Hooks` |
| `YARF/src/yarf_builder.cpp` | choosing and carrying out splits, growth order |
| `YARF/src/yarf_forest.{h,cpp}` | rounds, convergence, prediction, out-of-bag costs, saving |
| `YARF/src/rcpp_yarf.cpp`, `rcpp_proximity.cpp` | bindings, and the proximity walk of the other session; regenerate `RcppExports.*` |
| `YARF/src/yarf_custom_functions.cpp`, `YARF/R/YARF_custom_functions.R` | specs and adapters; documentation of the hooks |
| `YARF/src/yarf_oob.cpp`, `yarf_studies.cpp`, `yarf_model_file.cpp`, `YARF/R/YARF_model_file.R` | weights and K values in errors; refits; the model file |
| `cpp_tests/` | engine tests without R |
| `YARF/R/YARF_builders.R`, `YARFBAG.R`, `YARFCART.R`, `YARF_hypothesis_tests.R` | arguments; `yarf_duplicate()` |
| `YARF/R/YARF_predicts.R`, `YARF_oob_and_validation.R`, `YARF_prints.R`, `YARF_node_info.R`, `YARF_imaging.R` | matrices of predictions, custom splits |
| `YARF/tests/testthat/test-hooks-*.R` | one new file per task |

**In every task that adds an argument**, add it to `YARF()`, `YARFBAG()`, `YARFCART()`, `yarf_duplicate()`, the model list, the roxygen
block, and everywhere named in "Where a hook or setting must be known". Task 1's `test-hooks-plumbing.R` enforces this.

---

### Task 1: Plumbing

The R-to-C++ move did most of this task: the hash of `YARF.h` in the generated source, several uses of the namespace in an adapter, and a complete `yarf_duplicate()`.

**Files:** Modify `YARF.h`, `YARF_builders.R`, `YARFBAG.R`, `YARFCART.R`, `YARF_hypothesis_tests.R`, `YARF_model_file.R`. Test: `test-hooks-plumbing.R`.

**Interfaces:**
- Produces, in `YARF.h`: `template <class> inline constexpr bool no_valid_signature = false;` for `static_assert` in adapters.
- Produces: `aggregation_script` (default `NULL`) as an argument of `YARF()` and the wrappers. Until now it could only be set after the build, too late for the
  out-of-bag costs of boosting with a convergence rule. The wrappers also get `no_missing_data_split_rule`.
- Adapters choose between signatures with
  `auto f = [&](auto&&... a) -> decltype(%s::fun(a...)) { return %s::fun(a...); }; if constexpr (std::is_invocable_v<decltype(f), ...>)`.

- [x] **Step 1: Write the failing tests**

```r
test_that("every argument reaches the wrappers", {
	args = setdiff(names(formals(YARF)), c("Xy", "mtry"))
	expect_true("aggregation_script" %in% args)
	expect_setequal(setdiff(args, names(formals(YARFBAG))), character())
	expect_setequal(setdiff(args, names(formals(YARFCART))), c("num_trees", "n_max_per_tree", "wait", "fit_until_convergence", "tolerance"))
})
test_that("an aggregation given at the start is used and copied", {
	skip_if_no_compiler()
	largest = "double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { return y_hats.maxCoeff(); }"
	mod = fit(X_reg, y_reg, num_trees = 5, aggregation_script = largest)
	expect_equal(predict(mod, X_reg), apply(YARF_predict_all_trees(mod, X_reg), 1, max))
	dup = quiet(yarf_duplicate(mod))
	expect_equal(predict(dup, X_reg), apply(YARF_predict_all_trees(dup, X_reg), 1, max))
})
```

  `YARFCART()` builds one tree, so it lacks these, and later `convergence_script`, `prepare_tree_script` and `trees_per_round`: add them there. Add a test that one file with a helper `double h()`, given to
  `node_assign_script` and `make_node_to_leaf_script`, compiles.

- [x] **Step 2:** `TEST hooks-plumbing`. Expected: FAIL, no `aggregation_script`.
- [x] **Step 3:** Implement. `yarf_duplicate()` passes it to `YARF()` instead of setting it afterwards.
- [x] **Step 4:** `TEST .` and `scripts/test.sh`. Expected: all pass.
- [x] **Step 5:** Commit: `feat: aggregation_script is an argument of YARF()`.

### Task 2: The candidate path and `choose_split_script`

**Files:** Modify `YARF.h`, `yarf_builder.cpp`, `rcpp_yarf.cpp`, R plumbing. Test: `test-hooks-choose.R`.

**Interfaces:**
- Produces in `YARF.h`:

```cpp
struct CustomSplit { std::vector<int> features; std::vector<double> values; };
struct Candidate {
  int feature = -1;  double value = MISSING;  bool on_missing = false, missing_right = false;
  const CustomSplit* custom = nullptr;
  double cost, left_cost, right_cost;
  int num_left, num_right;               // all observations, those with a missing value too
};
class Candidates {                       // a view; valid during the call only
 public:
  int size() const;  const Candidate& operator[](int k) const;
  std::vector<int> left_indices(int k) const;   std::vector<int> right_indices(int k) const;
};
// Hooks
void (*choose_split)(Node&, const Candidates&, int& result, std::string& error);
```

- `Candidates` holds pointers and a function pointer into the engine that lists the rows of side `k`.
- Produces in `TreeBuilder`: `void list_candidates(Node&, int j, bool first_direction)`, `bool uses_candidates() const` (true if any of
  `choose_split`, `missing_direction`, custom splits or weights is in use), `bool find_split(Node&, FoundSplit&)` and `void carry_out(Node&, FoundSplit&)`, split out of `split()`.

Order of candidates: features in the order tried; in each, values ascending, each with `first_direction` then the other; then missing or
not; last, custom splits. Default costs come from running sums over `node_centered_ys_` or class counts. Custom costs come from daughters
made for the trial. After the choice the daughters are made again and `compute_cost` runs on both, so `node_cost` is exact and
what a cost function writes to its node is kept. The parent's cost is not a filter when `choose_split` is given; without it, the first
candidate with the lowest cost below the parent's wins.

- [x] **Step 1: Write the failing tests**

```r
first_lowest = "int chooseSplit(Node& node, const Candidates& c) {
	int best = -1; double cost = node.cost();
	for (int k = 0; k < c.size(); k++) if (c[k].cost < cost) { cost = c[k].cost; best = k; }
	return best;
}"
test_that("choosing what YARF chooses gives the same forest", {
	skip_if_no_compiler()
	for (X in list(X_reg, X_miss)) for (cores in c(1, 4)) {
		usual = with_cores(cores, fit(X, y_reg, num_trees = 5, bootstrap_indices = same, cost_single_node_calc_script = sse_cost))
		chosen = with_cores(cores, fit(X, y_reg, num_trees = 5, bootstrap_indices = same, cost_single_node_calc_script = sse_cost, choose_split_script = first_lowest))
		expect_identical(all_trees(chosen), all_trees(usual))
	}
})
```

  Define `same = rep(list(1 : n), 5)`; move `sse_cost`, `skip_if_no_compiler`, `has_compiler` to `helper-yarf.R`, along with
  `lowest_cost` and its `costs` from `test-forest.R`. Further tests:
  - default costs + `first_lowest`: every split's cost equals `lowest_cost()` for `y_reg` and `y_cls` on `X_miss`;
  - a script returning -1 gives one-node trees; a script returning `c.size()` gives an error matching `"choose_split_script.*candidate"`;
  - minimum size through `left_indices`: reject candidates where either side has fewer than 10 rows; all leaves have size >= 10;
  - an all-constant feature (no candidates): the script is not called and the node is a leaf.
- [x] **Step 2:** `TEST hooks-choose`. Expected: FAIL, unused argument `choose_split_script`.
- [x] **Step 3:** Implement. `by_scores` becomes `default_costs_ && split_vals == nullptr && !uses_candidates()`. The all-equal shortcut
  for regression stays only when `choose_split` is absent.
- [x] **Step 4:** `TEST "hooks|forest|custom-functions|nodes"`. Expected: all pass, fixtures included.
- [x] **Step 5:** Commit: `feat: choose_split_script`.

### Task 3: Missing values

**Files:** Modify `YARF.h`, `yarf_builder.cpp`, `yarf_forest.h` (`Settings`), `rcpp_yarf.cpp`, R plumbing. Test: `test-hooks-missing.R`.

**Interfaces:**
- Produces: `Hooks::missing_direction = void (*)(Node&, int j, double split_value, int& result, std::string& error)`;
  `Settings::missing_by_quantile` (bool); a new argument of `cpp_forest_new` after `tolerance`.

If the node has missing values in `j`, the hook runs for each value and limits the directions tried; 0 tries both. Otherwise it runs once, for the
split that was chosen, and sets `send_missing_data_right`. The hook goes before `no_missing_data_split_rule`. With `CONDITIONAL_ON_QUANTILE`
and no missing values in the node, missing goes left with probability `num_left / (num_left + num_right)`, drawn from `tree.rng` once the
split is chosen. `RANDOM` draws nothing new. The quantile rule alone must not leave the SIMD path.

- [x] **Step 1: Write the failing tests**
  - a hook returning 1: `send_missing_data_right` is `TRUE` at every split node, on `X_reg` and `X_miss`; returning -1: `FALSE` at every split not on missingness;
  - a hook returning 0: identical forest to one with `choose_split_script = first_lowest` alone, both with `sse_cost`;
  - a hook returning 7: error matching `"missing_direction_script"`;
  - quantile rule: one feature `x = 1 : 100`, `y = as.numeric(x > 75)`, 2,000 trees, `nodesize = 99`, all rows in every tree:
    `mean(!right)` at the root is within 0.03 of 0.75; with `"RANDOM"` within 0.04 of 0.5.
- [x] **Step 2:** `TEST hooks-missing`. Expected: FAIL; the quantile test gives about 0.5.
- [x] **Step 3:** Implement.
- [x] **Step 4:** `TEST "hooks|forest"`. Expected: all pass.
- [x] **Step 5:** Commit: `feat: missing_direction_script; fix: no_missing_data_split_rule is no longer ignored`.

### Task 4: Growth order and convergence

**Files:** Modify `YARF.h`, `yarf_builder.cpp`, `yarf_forest.{h,cpp}`, `rcpp_yarf.cpp`, R plumbing. Test: `test-hooks-growth.R`.

**Interfaces:**
- Consumes: `find_split`, `carry_out`, `Candidate` (Task 2).
- Produces: `Hooks::split_priority = void (*)(Node&, const Candidate&, double& result, std::string& error)`;
  `Hooks::converged = void (*)(const double* costs, int num, Forest&, bool& result, std::string& error)`; `Settings::max_leaves` (0: no limit);
  `Tree::num_leaves` (int, kept up to date while growing; open nodes count).

Best-first growth runs if `split_priority` is set or `max_leaves > 0`. It holds found splits as rows and a rule in a priority queue ordered by
(priority descending, node id ascending). `max_leaves` is an R argument (positive count). `convergence_script` without
`fit_until_convergence = TRUE` stops in R with a message naming both.

- [x] **Step 1: Write the failing tests**
  - `max_leaves = 4`: no tree has more than 4 leaves; `max_leaves = 1`: one node;
  - `max_leaves = n` with one feature and no missing values: the set of (location, size, y_pred) of the leaves equals that of a default fit;
  - best-first against a calculation in R: with one feature and `max_leaves = 3`, the second split is in the root's daughter whose
    best split lowers the cost more;
  - priority `-node.depth` with `max_leaves = 4` on data that can be split everywhere: all leaves have depth 3; priority `-INFINITY`: one node;
  - `hasConverged` returning `oob_costs.size() >= 7`, one core, `num_trees = 1000`: `converged` and exactly 7 trees completed;
  - `convergence_script` alone: error matching `"fit_until_convergence"`.
- [x] **Step 2:** `TEST hooks-growth`. Expected: FAIL, unused arguments.
- [x] **Step 3:** Implement. The present depth-first loop stays as it is for the default.
- [x] **Step 4:** `TEST "hooks|forest"`. Expected: all pass.
- [x] **Step 5:** Commit: `feat: split_priority_script, max_leaves and convergence_script`.

### Task 5: Weights

**Files:** Modify `YARF.h`, `yarf_builder.cpp`, `yarf_forest.{h,cpp}`, `rcpp_yarf.cpp`, `yarf_oob.cpp`, R plumbing, `YARF_oob_and_validation.R`. Test: `test-hooks-weights.R`.

**Interfaces:**
- Produces: `TrainingData::weights` and `Tree::weights` (`std::vector<double>` of length n; empty: none; the tree's go first);
  `VectorXd Node::weights() const` (ones if none; order of `node_ys()`); helper `const std::vector<double>* Tree::row_weights() const`.

Weighted SSE is around the weighted mean. Gini uses sums of weights in place of counts, and the two daughters are combined by their
total weight. A leaf's class is the one with the largest total weight. `null_model_cost`, the default out-of-bag cost, and in R `L1/L2_err_oob`,
`pseudo_rsq_oob`, `rmse_oob`, `mae_oob` and `misclassification_error` are weighted; the confusion matrix stays in counts.

- [x] **Step 1: Write the failing tests**
  - integer weights equal repeated rows: `w = rep(1 : 3, length.out = n)`, `mtry = "all"`, `nodesize = 1`, one feature. The tree on
    rows `1 : n` with `weights = w` has the same split values and predictions (`expect_equal`) as the tree on `rep(1 : n, w)`; for `y_reg` and `y_cls`;
  - `weights = rep(1, n)`: same splits and predictions as none (one feature, `expect_equal`);
  - rows with weight 0 do not change predictions: compare with leaving them out of `bootstrap_indices`; no leaf has total weight 0;
  - `node.weights()` in `assignYhatToNode` gives `weighted.mean(y_reg[idx], w[idx])`;
  - `weights` with an `NA`, a negative number, the wrong length, or all zero: an error naming `weights`.
- [x] **Step 2:** `TEST hooks-weights`. Expected: FAIL, unused argument `weights`.
- [x] **Step 3:** Implement on the candidate path. The kernels do not change.
- [x] **Step 4:** `TEST "hooks|forest"`. Expected: all pass.
- [x] **Step 5:** Commit: `feat: observation weights`.

### Task 6: Honest estimation

**Files:** Modify `YARF.h`, `yarf_builder.cpp`, `yarf_forest.cpp` (saving, pruning), `rcpp_yarf.cpp`. Test: `test-hooks-honest.R`.

**Interfaces:**
- Produces on `Node`: `std::vector<int> other_node_indices() const`, `VectorXd other_ys() const`, `MatrixXd other_Xs() const`,
  `MatrixXd other_X_others() const`, `int otherSize() const`; internal `own_other_indices`, released and collected like `own_indices`.
- Produces on `Candidates`: `left_other_indices(int k)`, `right_other_indices(int k)`.
- Produces: `cpp_node_other_indices(forest, t, id)`; the saved format `YARF0002` with the other indices of each leaf.

- [x] **Step 1: Write the failing tests**
  - with `other_indices` a random half: at every node the rows of `cpp_node_other_indices` are those that the rules send there from the root,
    computed in R; for `X_reg` and `X_miss`;
  - `other_indices` alone leaves `all_trees()` identical to a fit without it (same bootstrap indices);
  - `assignYhatToNode` returning `node.other_ys().mean()`, or `node.y_mean()` when `otherSize() == 0`: leaves equal the means in R;
  - `chooseSplit` that refuses sides with fewer than 5 other rows: all leaves have `otherSize() >= 5`;
  - after `saveRDS`/`readRDS` and after pruning, the node's other rows are still right.
- [x] **Step 2:** `TEST hooks-honest`. Expected: FAIL, no `cpp_node_other_indices`.
- [x] **Step 3:** Implement. Rows are sent on when a split is carried out, and for daughters on trial.
- [x] **Step 4:** `TEST "hooks|forest|nodes"`. Expected: all pass.
- [x] **Step 5:** Commit: `feat: other_indices are sent down the trees`.

### Task 7: Leaves with vectors and functions, aggregation with `x`

**Files:** Modify `YARF.h`, `yarf_builder.cpp`, `yarf_forest.{h,cpp}`, `yarf_oob.cpp`, `yarf_studies.cpp`, `rcpp_yarf.cpp`, `yarf_custom_functions.cpp`, `YARF_predicts.R`,
`YARF_oob_and_validation.R`, `YARF_prints.R`, `YARF_ROC.R`, R plumbing. Test: `test-hooks-leaves.R`.

**Interfaces:**
- Produces in `YARF.h`: overload `copy_result(double, std::vector<double>&)`; `std::vector<double> Node::y_preds` (filled when
  `node_assign_script` is given); and

```cpp
struct Query {
  VectorXd x;  int row = -1;  std::vector<int> trees;  std::vector<const Node*> leaves;  int n;
  VectorXd weights() const;  VectorXd other_weights() const;   // length n
};
// Hooks (the changed ones)
void (*node_assign)(Node&, std::vector<double>& result, std::string& error);
void (*leaf_predict)(const Node&, const double* x, int p, std::vector<double>& result, std::string& error);
void (*aggregation)(const double* y_hats, int num_used, int num_outputs, const double* x, int p, int row, const int* trees,
                    const Node* const* leaves, Forest&, std::vector<double>& result, std::string& error);
void (*oob_cost)(const double* y_hat, int num_outputs, double y, int row, const TrainingData&, double& result, std::string& error);
```

- The aggregation adapter accepts `(VectorXd&, Forest&)` and `(MatrixXd&, const Query&, Forest&)`; `oobCost` accepts `(double, double)`,
  `(const VectorXd&, double)` and `(const VectorXd&, int, const TrainingData&)`. A one-number signature with K > 1 sets an error saying so.
- `other_weights()` divides by the leaves that have other rows; it is all zero if none has.
- Produces in the engine: `int ForestModel::num_outputs()`: K of the first completed tree, found by evaluating row 0 if `leaf_predict` is set.
  An aggregation may return another number of values than K. All rows must agree.
- `cpp_forest_predict`, `_predict_oob`: n x K matrix; `_predict_all_trees`: array n x trees x K. R drops the K dimension when K = 1.
  `cpp_forest_oob_costs(forest, y, y_hats, rows)`.
- R argument `output_names`: character, unique, length K; a wrong length is an error after the build.

- [x] **Step 1: Write the failing tests**
  - class probabilities from `assignYhatToNode`: `predict()` is a matrix with `output_names` as column names, rows sum to 1, and equals the mean over
    trees of leaf proportions computed in R; `dim(YARF_predict_all_trees())` is `c(n, 20, 3)`;
  - linear leaves: slope and intercept in `other_info["beta"]`, `predictAtLeaf` returns `b[0] + b[1] * x[0]`; with `num_trees = 1`, `nodesize = 40`
    it equals `lm()` in each leaf; the same after saving and loading;
  - `x` with `NA` in new data: `predictAtLeaf` can test `is_missing(x[0])`;
  - forest weights: an aggregation returning `query.weights().dot(yarf.data.y)` equals the default prediction (`expect_equal`) for a regression forest;
    `query.row` is the training row out of bag and -1 in `predict()`;
  - `oobCost(const VectorXd&, int, const TrainingData&)` reading `Xother`: `y_oob_costs` equals the value computed in R; without it `y_oob_costs` is `NA` with
    a message, and `print(mod)` works;
  - leaves returning 2 numbers in some nodes and 3 in others: error matching `"same number"`; `YARFROC()` with K > 1: error matching `"one prediction"`;
  - results are equal with 1 and 4 cores.
- [x] **Step 2:** `TEST hooks-leaves`. Expected: FAIL to compile `std::vector<double> assignYhatToNode`.
- [x] **Step 3:** Implement. `FlatTree::y_preds` gets K values per node, and an array of `Node*` replaces `ids` where leaves are needed. `locate` and the
  default aggregation loop stay as they are for K = 1. Save K and the vectors.
- [x] **Step 4:** `TEST .`. Expected: all pass, old scalar scripts included.
- [x] **Step 5:** Commit: `feat: vector leaves, leaf_predict_script and aggregation with x`.

### Task 8: Split shapes

**Files:** Modify `YARF.h`, `yarf_builder.cpp`, `yarf_forest.{h,cpp}`, `rcpp_yarf.cpp`, `rcpp_proximity.cpp`, `yarf_data.cpp`, `YARF_node_info.R`, `YARF_imaging.R`, R plumbing. Test: `test-hooks-shapes.R`.

**Interfaces:**
- Consumes: `CustomSplit`, `Candidate::custom` (Task 2).
- Produces: `Node::custom_split` (`std::unique_ptr<CustomSplit>`; then `split_attribute` is -1);
  `TrainingData::feature_groups` (`std::vector<std::vector<int>>`, one for each column of the original `X`, in its order) and `feature_group_names`;
  `Hooks::split_candidates = void (*)(Node&, std::vector<CustomSplit>&, std::string&)`;
  `Hooks::split_direction = void (*)(const double* rows, int p, int num_rows, const CustomSplit&, char* right, std::string&)`, rows one after the other;
  `Node* next_node(const Node&, const double* x, int p, const Hooks&)`, which replaces `goes_right` wherever a tree is walked.
- The adapter gives the user's `goesRight` an `Eigen::Map`, so `const VectorXd&` works and `const Eigen::Ref<const VectorXd>&` avoids a copy.
- `cpp_tree_nodes` gains `custom_features` and `custom_values` (lists); `split_attribute` is `NA` for custom splits.

- [x] **Step 1: Write the failing tests**
  - an ordinary threshold as a custom split with `mtry = 0`: `trySplits` returns the midpoints of feature 0. Same leaves and predictions as `X_reg["a"]`
    alone with `mtry = "all"`;
  - oblique split on `y = as.numeric(X$a + X$b > 0.5)` with candidates `a + b <= t`: the root's daughters have cost 0;
  - groups of categories: a factor with levels `u, v, w, z` whose mean response is high for `u, w`. Subsets built from `feature_groups` give one split
    with cost 0; `feature_groups` agrees with the column names;
  - new rows with `NA` go where `goesRight` sends NaN;
  - `query_variable_counts()` counts all `features` of a custom split; `first_order_interaction_investigator()`, `proximity_info()`, `prediction_nodes()`,
    `illustrate_trees()` and pruning run; saving and loading gives equal predictions;
  - only one of the two arguments, or `mtry = 0` without them: an error naming them; a feature number outside 0, ..., p - 1: error matching `"split_candidates_script"`;
  - results are equal with 1 and 4 cores.
- [x] **Step 2:** `TEST hooks-shapes`. Expected: FAIL, unused argument.
- [x] **Step 3:** Implement. Default costs of custom candidates are computed directly from the rows of each side. Without them, forests keep `locate`.
- [x] **Step 4:** `TEST .`. Expected: all pass.
- [x] **Step 5:** Commit: `feat: custom split shapes`.

### Task 9: Rounds of trees

**Files:** Modify `YARF.h`, `yarf_forest.{h,cpp}`, `yarf_builder.cpp`, `rcpp_yarf.cpp`, `YARF_node_info.R`, R plumbing. Test: `test-hooks-rounds.R`.

**Interfaces:**
- Produces: `Hooks::prepare_tree = void (*)(Tree&, Forest&, std::string&)`; `Tree::y` (`std::vector<double>`, empty: the training responses),
  `Tree::is_a_regression` (starts as that of the data), `VectorXd Forest::fitted(int t, int k = 0) const`; `Settings::trees_per_round`; `cpp_forest_is_oob(forest, t)`.
- `node_ys()`, `other_ys()`, default costs and predictions read the tree's `y`. The out-of-bag cost reads the training `y`.

One thread calls `prepareTree` for all trees of a round, in order, after the round before is complete and its `fitted` values are computed.
The others wait on a condition variable that `stop_` and errors also wake. Afterwards indices are checked as in the constructor, and
`is_oob` is computed again. `yarf_mod$bootstrap_indices` stays what the user gave; R code that needs out-of-bag rows asks `cpp_forest_is_oob`.

- [x] **Step 1: Write the failing tests**
  - boosting: `tree.y` is `y` minus 0.1 times the sum of `fitted(s)` over the trees before, and the aggregation is 0.1 times the sum. With all rows in every tree,
    one feature and 30 trees, predictions equal a loop in R over `fit(X, residuals, num_trees = 1)` (`expect_equal`), and the training error falls each round;
  - 1 and 4 cores: identical trees with `trees_per_round` 1 and 5;
  - with `trees_per_round = 5`, `prepareTree` throws if a tree of its own round is `completed`: no error;
  - `prepareTree` setting `bootstrap_indices` to the first 50 rows: `prediction_nodes()` and `y_oob` treat rows 51, ..., n as out of bag; setting row -1: an error;
  - `prepareTree` setting `weights`, `trees_per_round = num_trees`: equals `weights =` the same numbers;
  - saving and loading keeps `node_ys()` of the changed responses (through `print_at_leaf_script`);
  - `YARF_stop()` in the middle of a round, 4 cores, 100,000 trees: `building` becomes `FALSE` within 5 seconds and `predict()` works;
    an error thrown in `prepareTree` reaches R;
  - `trees_per_round` without `prepare_tree_script`: an error naming both.
- [x] **Step 2:** `TEST hooks-rounds`. Expected: FAIL, unused argument.
- [x] **Step 3:** Implement.
- [x] **Step 4:** `TEST .`. Expected: all pass.
- [x] **Step 5:** Commit: `feat: prepare_tree_script for trees that depend on earlier ones`.

### Task 10: Together, speed and documentation

**Files:** Modify `YARF_custom_functions.R` (roxygen), `YARF/vignettes/getting-started.Rmd`, `YARF/NEWS.md`, `ROADMAP.md`, `YARF/README.md`; regenerate `man/`. Test: `test-hooks-together.R`.

- [x] **Step 1: Write the tests**
  - a small generalized random forest: honest `other_indices`, `weights`, `chooseSplit` with a minimum of other rows, and an aggregation solving a
    weighted regression with `query.other_weights()`. It equals the same calculation in R from `cpp_node_other_indices`;
  - boosting with custom splits, `max_leaves` and `convergence_script` runs and is saved and loaded with equal predictions;
  - for each new hook, a script that throws `"boom"` gives an R error with the argument's name and `boom`, with 4 cores.
- [x] **Step 2:** `TEST .`. Fix what fails. Expected: all pass.
- [x] **Step 3:** Time 500 default trees on `MASS::Boston` and 20 trees with n = 5,000, p = 10, one core, 10 runs each, on the commit before Task 1 and now.
  Expected: medians within 3%. Report both numbers.
- [x] **Step 4:** Document: all signatures, members and `Query` in `?YARF_custom_functions`; examples of honest leaves, linear leaves, oblique splits and
  boosting in the vignette; the bug fixes and features in `NEWS.md` under 2.0.0. In `ROADMAP.md`, replace the "Now" column by the argument that does it.
  Run `Rscript -e 'roxygen2::roxygenise("YARF")'`.
- [x] **Step 5:** `R CMD build YARF && R CMD check --no-manual YARF_2.0.0.tar.gz` in `$TMPDIR`. Expected: no errors or warnings that were not there before Task 1.
- [x] **Step 6:** Commit: `docs: the new custom functions`.
