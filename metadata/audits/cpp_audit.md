# Audit of the C++ code: defects and documentation

Date: 2026-12-25. Scope: the hand-written C++ in `bindings/engine`, `R/src/rcpp_*` and `cpp_tests` (not QuickJS, Catch2 or `RcppExports.cpp`), at commit
8270630. The audit changed no behavior. All 13 defects were fixed on 2026-12-26, with tests. What differs from the suggested fix:

- 9: stopping at neighboring numbers would leave a search of astronomical length, so below the default tolerance it also stops if both samples have equally many positives.
- 10: 0.1 averaged is not exactly 0.1, so a cost of the size of rounding errors is 0 too.
- 13: a random sample of the rows above 200 MB, never fewer than 20,000 rows. In three simulations with 30,000 rows, the gap from 20,000 of them was within 4% of that from all.

The table describes the code as it was. Line numbers are those of that commit; the comments added since move them.

CONFIRMED: reproduced. PLAUSIBLE: found by reading only.

## Defects, most severe first

| # | Severity | Where | What goes wrong, and with which input | Status | Suggested fix |
|---|---|---|---|---|---|
| 1 | High: crashes R | `bindings/engine/include/YARF.h:353` `Tree::splits_on()` | It skips nodes with `is_leaf`, but a node that is not split yet has `is_leaf == false` and no daughters, so the null pointers are followed. Any script that calls `node.tree->splits_on(j)` while the tree grows, as `?YARF_custom_functions` offers and as is natural for penalizing new features, crashes, in C++ and in JavaScript. In `prepareTree()` the root itself is null. `YARF(X, y, split_priority_script = js("function splitPriority(node, split) { return node.tree.splits_on(split.feature) ? 2 : 1; }"))` ends R with a segmentation fault | CONFIRMED in R and under UBSan (`split_priority`, `after_node_birth`, `prepare_tree`) | Skip a node if it is null or `left == nullptr`, instead of asking for `is_leaf` |
| 2 | Medium: false error | `bindings/engine/src/yarf_javascript.cpp:571` | QuickJS measures its stack from where the interpreter was made (`JS_NewRuntime()`), and `JS_UpdateStackTop()` is never called. The interpreter of R's main thread is kept, so a script that runs about 250 KB of stack deeper than the first one fails with "Maximum call stack size exceeded". `prune_YARF_model()` with `js("function pruneIf(node) { return false; }")` works at top level and then fails inside 25 nested `tryCatch(eval(do.call()))`, a depth that knitr, shiny or testthat can reach | CONFIRMED in R and in C++ (240 KB deeper works, 260 KB fails) | Call `JS_UpdateStackTop(runtime)` at the start of `run_script()` and before `load()` in `set_javascript_hook()` |
| 3 | Medium: wrong statistic | `bindings/engine/src/yarf_oob.cpp:34-40` and `51-54` | The squared errors of the pseudo R^2 are summed over the rows with an out-of-bag prediction, but the total sum of squares over all rows. With few trees R^2 is far too high. 300 rows of pure noise and `num_trees = 1`: YARF says 0.15, over the rows that are predicted it is -1.20. `oob_costs_by_iteration()` (`yarf_forest.cpp:696`, `698`) has the same mismatch for early trees. No effect once every row has been out of bag | CONFIRMED in R and in C++ | Take the mean and the total sum of squares over the rows with a prediction |
| 4 | Medium: wrong predictions | `bindings/engine/src/yarf_builder.cpp:1259` `midpoint()` | Between the neighbors `-Inf` and `Inf` the split value is NaN. Training sends the rows to both sides, but every prediction goes right. `x = rep(c(-Inf, Inf), 50)`, `y = 0` or `10`: both are predicted as 10. Neither R nor the engine refuses infinite features, and `log(0)` makes them | CONFIRMED in R and in C++ | Refuse infinite features, or use a finite value such as 0 for this pair |
| 5 | Low | `bindings/engine/src/yarf_oob.cpp:61-79` | Predictions that are no class (an `aggregation_script` for a classification that returns 1.5, say) are left out of the confusion matrix and are not counted as errors, but are in the denominator: if all are 1.5, the misclassification rate is 0. With `weights`, even all 1, it is 1 | CONFIRMED in C++ | Count every known prediction that differs from `y` as wrong, as the weighted code does |
| 6 | Low | `bindings/engine/src/yarf_forest.cpp:1272` `prune()` | If `pruneIf()` or `assignYhatToNode()` throws halfway, the nodes pruned so far stay pruned, but the flat tree that `predict()` uses is still the old one. The model then shows one tree and predicts with another | CONFIRMED in C++ | Decide and compute first and change the tree last, or call `flatten()` on the way out too |
| 7 | Low | `bindings/engine/src/yarf_data.cpp:29` `most_frequent_level()`, called by `impute()` | If a column is a factor in `data` and numeric in `reference`, `counts` is empty and is written out of bounds. R passes the same data twice, so only other callers of the engine can reach it | CONFIRMED in C++ (AddressSanitizer) | Check that both columns have the same type and levels |
| 8 | Low | `bindings/engine/src/yarf_data.cpp:36` | A factor with levels but only missing values gets its first level, while the header promised that columns without any value are left out | CONFIRMED in C++ | Return `MISSING` if all counts are 0 (the comment now says what the code does) |
| 9 | Low | `bindings/engine/src/yarf_studies.cpp:105` `refine()` | With a tiny `tolerance`, which `YARFROC()` allows from `.Machine$double.xmin` on, halving stops changing the proportion, and the recursion never ends | CONFIRMED in C++ (`tolerance = 1e-300`, `desired_interval = 0`: 5,000 steps with 55 proportions) | Stop if the middle equals `a` or `b` |
| 10 | Low | `bindings/engine/src/yarf_forest.cpp:696` | If all responses are equal, the out-of-bag cost by iteration is 0 / 0 = NaN for a perfect forest, which is also what a `convergence_script` gets | CONFIRMED in C++ | Define it as 0 if both are 0 |
| 11 | Low | `bindings/engine/src/yarf_forest.cpp:1536` | The size of a node in a saved forest is not compared with its observations. A damaged size makes `node.weights()` of a leaf ask for up to 16 GB, or custom code read past the end of `node_ys()` | CONFIRMED in C++ (accepted: `nodeSize()` 1003 with 3 responses) | Require `size == own_indices.size()` for leaves and the sum of the daughters for the others |
| 12 | Low | `bindings/engine/src/yarf_builder.cpp:272` | `tree->num_leaves` is 0 when the cost and `nodeAfterNodeBirth()` of the root run, though the documentation counts nodes that are not split yet, so it should be 1 | PLAUSIBLE (reading) | Set it before the root's cost is computed |
| 13 | Low | `bindings/engine/src/yarf_forest.cpp:549-560` | Memory of the resampled votes with `fit_until_convergence`: 51 x n x (classes + 1) integers, 2.2 GB for a million rows and 10 classes, without a warning | PLAUSIBLE | Fewer replicates, or a sample of the rows, for large n |

Checked without a finding: the threads (rounds, stopping, errors, the interpreters of JavaScript), the kernels, radix sort, weights, the bounds in the reader of model
files, the exceptions between libraries, and the memory protection in `rcpp_proximity.cpp`.

## Differences between the documentation of the custom functions and the code

- `missing_direction_script`: `?YARF` says that it is called once, for the split that is made, if the node has no missing values. If some of the `other_indices` in the
  node have a missing value, it is called for every candidate (`yarf_builder.cpp:767`).
- `convergence_script`: with several cores, one call can cover several trees that were completed at the same time, so `oob_costs` can be shorter than the number of trees.
- `percentile()` and `median()` give a wrong number, without an error, if the values have a NaN, as `node.node_Xs_by_feature(j)` can.
- `bindings/README.md` lists `quickjs.{c,h}`; the files are `quickjs.h`, `quickjs-amalgam.h` and `yarf_quickjs.c`.

## Documentation

Every file of `bindings/engine` that is ours now says at its top what it is for (most `.cpp` files and half of the headers did not), and types, functions and members say
who owns memory, which thread may use what, whether numbers begin at 0 or 1, what a NaN means and what is thrown.

Files done: all of `R/src/rcpp_*`; in `cpp_tests/`, `example.h`, `engine_test.cpp`, `bench.cpp` and the first line of the `test_*.cpp` that had none; `include/YARF.h` and, in `src/`, `yarf_forest`, `yarf_builder`, `yarf_kernels`, `yarf_options`, `yarf_data`, `yarf_bytes`, `yarf_math`,
`yarf_custom_functions`, `yarf_toolchain`, `yarf_model_file`, `yarf_oob`, `yarf_studies`, `yarf_javascript`. No change needed: `YARF_eigen.h`, `yarf_quickjs.c`.

Comments that were wrong: `yarf_forest.h` (only `rcpp_yarf.cpp` may use R: all `rcpp_*.cpp`), `yarf_kernels.h` (kernels are chosen at the first use, not when the package
is loaded), `YARF.h` (three functions get the `Forest`, not one; `node.node_cost`), `yarf_data.h` (which columns `impute()` leaves out), `yarf_oob.h` (all numbers leave out
rows without a prediction: `pseudo_rsq` does not), `yarf_model_file.h` (the path of the format; everything it returns is consistent: `mtry` is not checked),
`yarf_custom_functions.h` (a new hook also needs a function in JavaScript).

Citations added (checked with Crossref on 2026-12-25, except Liaw and Wiener, which has no DOI and was checked with CRAN):

| Work | Where |
|---|---|
| Steele, Lea and Flood (2014), Fast splittable pseudorandom number generators, ACM SIGPLAN Notices 49(10), 453-472, https://doi.org/10.1145/2714064.2660195 | `YARF.h` |
| Blackman and Vigna (2021), Scrambled linear pseudorandom number generators, ACM Trans. Math. Softw. 47(4), 1-32, https://doi.org/10.1145/3460772 | `YARF.h` |
| Lemire (2019), Fast random integer generation in an interval, ACM Trans. Model. Comput. Simul. 29(1), 1-12, https://doi.org/10.1145/3230636 (was there, now with its title) | `YARF.h` |
| Durstenfeld (1964), Algorithm 235: Random permutation, Commun. ACM 7(7), 420, https://doi.org/10.1145/364520.364540 | `YARF.h` |
| Breiman, Friedman, Olshen and Stone (1984), Classification and regression trees, https://doi.org/10.1201/9781315139470 | `yarf_forest.h`, `yarf_builder.cpp` |
| Breiman (2001), Random forests, Machine Learning 45(1), 5-32, https://doi.org/10.1023/A:1010933404324 | `yarf_options.h`, `yarf_builder.cpp` |
| Twala, Jones and Hand (2008), Good methods for coping with missing data in decision trees, Pattern Recognit. Lett. 29(7), 950-956, https://doi.org/10.1016/j.patrec.2008.01.010 | `yarf_builder.cpp` |
| Liaw and Wiener (2002), Classification and regression by randomForest, R News 2(3), 18-22 | `yarf_options.h` |
| Welford (1962), Note on a method for calculating corrected sums of squares and products, Technometrics 4(3), 419-420, https://doi.org/10.1080/00401706.1962.10490022 | `yarf_forest.cpp` |
| Lopes (2019), Estimating the algorithmic variance of randomized ensembles via the bootstrap, Ann. Statist. 47(2), 1088-1112, https://doi.org/10.1214/18-AOS1707 (was there by name only) | `yarf_forest.cpp` |
| Hanley and MacGibbon (2006), Creating non-parametric bootstrap samples using Poisson frequencies, Comput. Methods Programs Biomed. 83(1), 57-62, https://doi.org/10.1016/j.cmpb.2006.04.006 | `yarf_forest.cpp` |
| Phipson and Smyth (2010), Permutation p-values should never be zero, Stat. Appl. Genet. Mol. Biol. 9(1), https://doi.org/10.2202/1544-6115.1585 | `yarf_studies.h` |
| NIST (2015), Secure hash standard, FIPS 180-4, https://doi.org/10.6028/NIST.FIPS.180-4 | `yarf_toolchain.h` |

## Checks

- Only comments changed, in 41 files: `g++ -fpreprocessed -dD -E -P` and a comment stripper in Python give the same code for each as at 8270630.
- After the changes: the 10 CTest programs of `cpp_tests` pass, and so does `cpp_tests/run.sh`, plain and under ThreadSanitizer.
  `check_core_no_r.py`, `check_unity.sh` and `link_engine.sh --check` are ok.
- Not finished: random damage to saved forests under AddressSanitizer, which was cut off. `test_model_file` and `engine_test` have smaller versions of it.
- `YARF.h` is part of the key of compiled custom functions, so each will be compiled once more.
