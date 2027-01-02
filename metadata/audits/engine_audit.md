# Engine audit: compiled code and algorithms

Date: 2026-12-24. Procedures: EDI's compiled-code audit (`.github/prompts/audit_compiled_code.md`) and algorithm choice audit
(`algorithm_choice_audit.md`), carried out by hand on the C++ engine in `bindings/engine/src`.

**Rule for a change.** Portable build (`-O2`, no `-march`), one thread. The checksum of all nodes (rules, costs, predictions,
observations) and of all predictions must be identical, and the upper end of the 95% interval of the ratio of user cycles, new to old,
in interleaved ABBA blocks must be below 0.98.

## Result

| Workload | New / old cycles (95% interval) | Speedup |
|---|---|---|
| regression, n = 5,000, p = 10, 12 trees | 0.179 (0.177 to 0.182) | 5.6 |
| regression, n = 500, p = 13, many ties, 300 trees | 0.508 (0.501 to 0.514) | 2.0 |
| classification, 3 classes, n = 5,000, 12 trees | 0.448 (0.432 to 0.465) | 2.2 |
| regression, 10% missing, n = 3,000, 12 trees | 0.290 (0.284 to 0.295) | 3.5 |
| regression, n = 50,000, 1 tree | 0.044 (0.030 to 0.063) | 22.9 |
| 100 trees with n = 2,000, then 40,000 predictions | 0.409 (0.396 to 0.422) | 2.4 |

"Old" is the first version of the C++ engine, which was already 12 to 30 times as fast as the Java engine.

The last change, the random numbers and the drawing of features, gives other forests, so only its time was compared: new / old cycles
0.95 (regression, n = 500 and n = 5,000), 1.00 (classification) and 0.59 (p = 2,000, n = 300).

After this audit, the regression split rule was changed to the sum of the squared errors of the daughters (see `NEWS.md`), so the forests
differ from those compared here. That criterion needs two divisions for every split: 40 trees with n = 5,000 and p = 10 took about 10 to
20% longer.

## Algorithms

m: observations in a node; n, p: training data; T: trees.

| Problem | Before | Now | Verdict |
|---|---|---|---|
| Choosing among splits, regression | Running sums, and a recomputation from scratch of every split that beat the best so far: O(m^2) if the cost falls along the feature | One pass with running sums, then only the splits within rounding error of the lowest are recomputed: O(m) | **Adopted**; it was 69% of the time at n = 50,000 |
| Sorting a node on a feature | Comparison sort of doubles, O(m log m) | Values ranked once per forest; radix sort of the ranks, O(m), from 64 observations on | **Adopted** |
| The same, by sorting once per tree and partitioning (SLIQ, CART) | | O(p m) per node for all p features instead of O(mtry m), and p n more memory per tree and thread | Rejected: loses if mtry < p, and changes the order of ties |
| The same, with histograms (LightGBM) | | O(m) with small constants | Rejected: only approximate splits |
| Finding the leaf | One row at a time, with branches, 32-byte nodes | 8 rows in step, no branches, 16-byte nodes | **Adopted** |
| The same, with bitvectors (QuickScorer) | | Fastest for trees with up to 64 leaves | Rejected: forests have hundreds to thousands of leaves per tree |
| Aggregating predictions | All n x T predictions kept in memory | Block by block | **Adopted** |
| Mode of the votes | Sort, O(T log T) | Count, O(T) | **Adopted** |
| Percentiles in custom functions | Sort, O(m log m) | Selection, O(m) | **Adopted** |
| Out-of-bag cost after each tree (convergence) | All predictions aggregated again: O(n T) per tree | Running sums and vote counts: O(n) per tree (a custom aggregation still needs O(n T)) | **Adopted** |
| Mean imputation (R) | Mean of the column computed again for each missing cell | Once per column | **Adopted** |
| Drawing mtry features | Shuffled all p features, then the mtry chosen again: O(p) per node | The first mtry steps of a Fisher-Yates shuffle: O(mtry) | **Adopted** after the rest, because it changes the forest of a seed |
| Random numbers | `java.util.Random` (48-bit LCG) | xoshiro256++, seeded with SplitMix64 | **Adopted** together with the above, for its quality: it is not faster (2.8 against 2.6 ns per draw) |
| `compute_raw_proximity_info()` and `tree_average_proximity_info()` | Loops in R over all pairs and trees | In C++. Observations in the same leaf share their objects, so what is computed depends on the pairs of leaves, not of observations | **Adopted**: 180 pairs and 15 trees took 0.14 instead of 7.8 seconds, with the same result |

## Compiled code

| Finding (`perf annotate`, `objdump`) | Change |
|---|---|
| Sorting moved 16-byte entries (value, position, row) | 8-byte keys: rank and position |
| `y` was read through the row numbers for every feature | Gathered once per node |
| The list of candidate splits was reallocated in the scan (4%) | Emptied as soon as a clearly better split is found |
| A division for every split | The pass compared costs times the number of observations; undone later, see below |
| A test for a missing value for every observation | Only for features with missing values |
| Costs of the daughters computed again after the choice | Kept from the choice |

The sums from scratch stay serial: vectorizing them would change the order of the additions and so the results.

## Second round: SIMD, build flags and the remaining functions

Compared with the engine after the first round and the change of the regression split criterion; same rule, identical results.

| Workload | New / old cycles (95% interval) |
|---|---|
| regression, n = 5,000 | 0.882 (0.859 to 0.907) |
| regression, n = 500, many ties | 0.929 (0.901 to 0.957) |
| classification, n = 5,000 | 0.832 (0.824 to 0.841) |
| regression, 10% missing | 0.899 (0.849 to 0.951) |
| regression, p = 2,000 | 0.874 (0.864 to 0.883) |
| predictions | 0.995 (0.869 to 1.139): no change |

| Change | Verdict |
|---|---|
| Scores of all splits with SIMD (`yarf_kernels.cpp`): two doubles at a time everywhere, four with AVX2, chosen when the package is loaded | **Adopted** |
| Running sums over four parts of the sample at a time, which breaks the serial chain. Only the scores depend on their rounding, not the choice | **Adopted** |
| The splits within rounding of the lowest are computed from scratch once per node, not once per feature; both daughters at a time | **Adopted** |
| Classification: two divisions per split instead of five | **Adopted** |
| Row numbers of the daughters: memory of the right size at once, no copy | **Adopted** |
| Custom functions: `node_ys()` and the like no longer copy the row numbers (about 4%); the rest is the custom function itself | **Adopted** |
| Finding leaves with the gather instructions of AVX2 | Rejected: slower than the portable version on the i7-9750H |
| Tuned build, `YARF_PORTABLE=0`: `-O3 -march=native` and link-time optimization | Available, not the default: such a package can crash on other computers. Single runs gave 12% fewer cycles for classification, 6% for regression with n = 5,000 and up to 5% more for two other workloads |
| Profile-guided optimization, `YARF_PGO` | Available, not measured |
| Merged sources (`YARF_UNITY`, as `EDI_UNITY`) | **Adopted** later, for the compile time: about 48 instead of 74 seconds of compiler time. The forests and the speed are the same |
| Link-time optimization in the tuned build | Off by default, as in EDI: over five workloads its cycles were within 3% of the build without it, in both directions |

Detectors on the innermost loops (`sort_on_ranks`, the two score functions, `locate`): no allocations, calls to R or the C library,
or virtual calls. On Windows there is no AVX2 version, because GCC does not align the stack for it there (GCC bug 54412).

## Third round: what users call, 2026-12-26

The rounds before looked at building trees. This one timed what users call, at two sizes each, for `3718a1d`: does anything grow faster than its data? The exponent is
log(time ratio) / log(size ratio), with one thread, on a machine with other work, so they are rough. Below 1 a part of the time does not depend on the size.

| Building, 50 trees unless noted | Sizes | Exponent | Expected |
|---|---|---|---|
| Regression, n | 2,000 to 16,000 | 0.5 (the first call was slow) | 1.1 |
| Classification, n | 2,000 to 16,000 | 1.2 | 1.1 |
| Number of classes | 3 to 48 | 0.1 | 0.5 |
| p, with mtry = p / 3 | 30 to 480 | 0.9 | 1 |
| Levels of a factor | 10 to 320 | 0.7 | 1 |
| Trees | 100 to 1,600 | 0.9 | 1 |
| Weights, n | 2,000 to 16,000 | 1.3 | 1.1 |
| `max_leaves` = n / 20, n | 2,000 to 16,000 | 1.1 | 1.1 |
| `other_indices`, n | 2,000 to 16,000 | 0.9 | 1.1 |
| Trees as deep as they get, n | 1,000 to 16,000 | 0.8 | 1.1 |
| Samples given, trees | 200 to 3,200 | 0.9 | 1 |
| Until convergence that never comes, trees: regression, classification | 200 to 3,200 | 1.0, 0.8 | 1 |

| Using a forest | Sizes | Exponent | Expected |
|---|---|---|---|
| `predict()`: rows, trees, levels of a factor | 2,000 to 64,000; 100 to 1,600; 10 to 320 | 1.0, 0.9, 0.3 | 1 |
| Out-of-bag results, `YARF_predict_all_trees()`, trees | 100 to 1,600 | 0.9, 0.9 | 1 |
| `prediction_nodes()`: rows, trees | 30 to 480; 50 to 400 | 0.5, 1.2 | 1 |
| `compute_raw_proximity_info()`, rows | 20 to 80 | 1.0 | 2 |
| Variable counts, interactions, tree sizes, trees | 100 to 1,600 | 0.8, 0.9, 0.7 | 1 |
| Interactions, p | 50 to 400 | 0.4 | 2 |
| `YARF_export()`, `YARF_import()`, `yarf_duplicate()`, trees | 100 to 1,600 | 1.1, 1.0, 0.9 | 1 |
| `cov_importance_test()`, permutations | 5 to 40 | 1.1 | 1 |

Nothing grows faster than it should. Slow for what they do were the following. All are **adopted**, with identical results.

| Problem | Before | Now | New / old (95% interval) |
|---|---|---|---|
| Interactions | Every split went up to the root and put all pairs into a set, for which the trees made their nodes again: nodes times depth | The different features above a node are carried down the flat tree | 128 to 7 ms (n = 1,000, p = 10, 500 trees), 171 to 7 ms (n = 10,000, 50 trees), 20 to 7 ms (n = 300, p = 2,000, 100 trees) |
| Sorting nodes with less than 64 observations | `std::sort`, whose branches depend on random keys | A sorting network for four keys, then merges from both ends without such branches | User cycles of the engine: `reg500` 0.916 (0.887 to 0.945), `converge` 0.943 (0.922 to 0.965), `wide` 0.889 (0.851 to 0.928), `reg5k` 0.955 (0.927 to 0.984), `cls5k` 0.963 (0.955 to 0.971), `miss` 0.969 (0.944 to 0.995), `predict` 0.964 (0.949 to 0.980), `hook` 1.005 (0.983 to 1.027) |
| `YARFNode` objects and pairs of observations in R | A names vector and a class for each object, made in R from a table of all nodes, or with Rcpp | One class in C++, with the same names and class for all objects of a call | CPU time, medians of 5: `prediction_nodes()` 0.43 to 0.07 s for 200 rows and 0.48 to 0.25 s out of bag, 60 x 60 pairs 0.72 to 0.39 s, their averages 0.46 to 0.15 s |
| Convergence on many threads | Each thread waited for its turn to find the leaves of its tree, add its votes and look for convergence | The leaves are found before, and only one thread counts, for all that wait. Votes of the 51 replicates are added and compared four at a time | See below |

| Until convergence, new / old time (95% interval) | 1 thread | 4 threads | 8 threads | 8 threads, new time / that of a plain forest |
|---|---|---|---|---|
| Regression, n = 300, 3,000 trees | 0.930 (0.917 to 0.943) | 0.916 (0.880 to 0.954) | 0.871 (0.855 to 0.887) | 1.02 (before: 1.17) |
| 3 classes, n = 300, 3,000 trees | 0.884 (0.876 to 0.893) | 0.750 (0.728 to 0.773) | 0.469 (0.450 to 0.490) | 1.12 (before: 2.42) |
| Regression, n = 3,000, 400 trees | 0.940 (0.929 to 0.951) | 0.987 (0.966 to 1.008) | 0.968 (0.947 to 0.990) | 1.04 (before: 1.06) |
| 3 classes, n = 3,000, 400 trees | 0.887 (0.877 to 0.896) | 0.790 (0.776 to 0.804) | 0.624 (0.610 to 0.639) | 1.15 (before: 1.84) |

The numbers are those of one thread, whatever the number of threads: trees are still counted in the order of their numbers, and none is completed once the forest has converged.
With any custom function threads still wait, so that functions about convergence, costs and rounds are called one at a time and in the same order as before.

What was left under the lock, before the change, for 3 classes and n = 3,000, one thread, 400 trees (870 ms): the leaves 33, adding 54, the cost after each tree 28 and the gap 78 ms. For a
regression the leaves were most of it.

| Not adopted | Why |
|---|---|
| Other limits than 64 observations for the sort without branches: 32, 48, 100, 160 | None was better in all cases. 32 gave 0.98 and 0.96 for `reg500` and `converge`, but 1.02 for `reg5k` |
| No cost after each tree unless somebody tracks it | It would save about 3% for classes, but `YARF_convergence()` shows the history of a model that converges |
| Approximate splits (histograms; MABSplit, https://neurips.cc/virtual/2022/poster/52925) | As before: YARF's splits are exact |
| A custom aggregation until convergence, which still takes 3 to 10 times as long as a plain forest | Its function is called for 51 resamples of every observation. Fewer of these would change when a forest stops |

## Rejected on 2026-12-27: picking a node out of the sorted order of a node above it

The idea: a node above that was sorted on the same feature has the observations of this node in the right order, so filter that list instead of sorting again. Splits stay exact. A
prototype of about 200 lines gave identical trees in all comparisons below, but **real data get slower**, so nothing of it is in the engine.

How it worked: each observation of the sample has a number, and an array has its place, so that being in the node and the position there take one comparison. For each feature one array of
ranks and numbers was partitioned while the tree grew depth first, at most 16 MB for each thread. Features with ties need another step: YARF adds up equal values in the order of the node, on which the
rounding of the exact costs and the order in the daughters depend, and the list has them in the order of the node above. The rows that the bootstrap draws more than once need no such step.

**What an ideal choice between both would save** (sizes counted on real trees, costs measured: 2 to 3 cycles for each observation of the list above, 26 to 32 for each to sort small nodes and 14 to 20 for large
ones; without moving the numbers, keeping lists and ties):

| mtry | n | p | Sorting, share of the engine | Would save of the engine |
|---|---|---|---|---|
| Default, regression (p / 3) | 500 to 50,000 | 10 to 2,000 | 25 to 55% | 11 to 25% |
| Default, 3 classes (sqrt(p)) | 500 to 50,000 | 10 | 20 to 40% | 8 to 17% |
| Default, 3 classes | 500 and 5,000 | 2,000 | 27 and 6% | 2 and 1% |
| All features (bagging) | 500 to 50,000 | 10 and 100 | 36 to 47% | 21 to 33% |

**What the prototype did**, user cycles of the engine or, with threads, time, new / old (95% interval):

| Forest | 1 thread | 8 threads |
|---|---|---|
| Defaults: `reg5k`, `reg500`, `converge` | 1.017 (0.980 to 1.055), 1.024 (1.003 to 1.046), 0.995 (0.966 to 1.024) | |
| Bagging, simulated without ties, regression, p = 10, n = 500 | 0.782 (0.774 to 0.791) | 0.786 (0.754 to 0.819) |
| n = 10,000 | 0.767 (0.757 to 0.778) | 0.800 (0.784 to 0.817) |
| n = 50,000 | 0.782 (0.772 to 0.793) | 0.846 (0.835 to 0.857) |
| n = 50,000, 3 classes | 0.820 (0.818 to 0.822) | 0.872 (0.839 to 0.907) |
| Bagging, simulated, n = 2,000, half of the features with 2,000, 200, 40 or 2 values | 0.849, 0.866, 0.914, 0.945 | |
| Bagging, real: wine.white, n = 4,898 | **1.266** (1.198 to 1.339) | 1.177 (0.945 to 1.465) |
| wine.red, n = 1,599 | **1.150** (1.061 to 1.247) | 1.026 (0.904 to 1.164) |
| musk, n = 476 | **1.624** (1.520 to 1.735) | **1.725** (1.641 to 1.813) |
| automobile, ionosphere, german_credit | **1.132, 1.189, 1.062** | **1.266, 1.310, 1.202** |
| triazine, breast_cancer, transfusion | 1.046, 1.042, 1.079 (intervals contain 1) | 1.087, 1.106, **1.131** |

Why: measurements are rounded. Of 15 real data sets here, 13 have no feature without ties. Then the ties have to be put in order again, for features with uneven values often long runs of them. A version for
features without ties only would be used for next to no real data. At the defaults the last list is on average three times as long as the node, and moving the numbers and keeping the lists cost what is saved.

What could change this: not depending on the order of equal values, which changes the rounding and so some trees, or lists in the order of the node for ties too. Simulated data without ties must not be
the only test of a change of the sorting: try the data sets of the package.

## Sources

- Wright and Ziegler (2017), ranger, https://doi.org/10.18637/jss.v077.i01
- Lucchese et al., QuickScorer, https://iris.unive.it/bitstream/10278/3661259/7/paper.pdf
- Pre-sorted against repeated sorting for exact splits, https://arxiv.org/abs/1712.06989
- Histogram methods, https://arxiv.org/abs/1706.08359

## 2026-12-27, afterwards: the third round on real data

All timings of the third round were on simulated data. On 16 real data sets (those of the package and of `benchmarking/Data`), with the same results in all pairs, `sort_few` was a loss
where features have few different values, as dummies and coarsely rounded measurements: the keys of a node are then nearly in order, which `std::sort` used and merging does not. CPU
time, new / old: triazine, where no feature has more than 16 values, 1.10 to 1.20.

Now features with up to 16 different values are sorted by counting them (`sort_on_few_ranks`), for nodes of any size. CPU time against the version before the third round, 10 of the data sets, 12 pairs of runs each:

| | Without counting, geometric mean | With counting, geometric mean | With counting, lowest and highest |
|---|---|---|---|
| Default, up to 200 trees | 1.039 | **0.947** | 0.868 (tic) to 1.081 (transfusion, interval 0.993 to 1.176) |
| Bagging | 1.023 | **0.942** | 0.862 (automobile) to 1.065 (haberman, interval 0.921 to 1.230) |
| Until convergence | 0.940 | **0.874** | 0.771 (transfusion) to 1.010 (wine.red, interval 0.957 to 1.066) |

User cycles on simulated data, against the same: `reg500` 0.937 (0.914 to 0.960), `reg5k` 0.975 (0.967 to 0.983), `cls5k` 0.969 (0.961 to 0.977), `miss` 0.985 (0.976 to 0.993), `wide` 0.927 (0.915 to
0.939), `converge` 0.968 (0.959 to 0.977), `predict` 0.999 (0.969 to 1.030).

**From now on a change of the sorting or of the search for splits is timed on real data too.** `scripts/speed/run_bench.R` has triazine, wine.white and german_credit for that.

## 2027-01-01: the permutation importance, for `YARF_select()`

`YARF_select()` took 1.7 times the processor time of Boruta 10.0.0 (geometric mean of 18 pairs of runs, which default to the forests of the package fru, not ranger), and 1.4 times with the same `mtry`. In the first rounds, 54% of the
cycles of the engine were building trees and 44% the importance. Shadows, ranks and the model object were below 1%. With the same `mtry`, the trees of YARF took 0.64 to 0.74 of the cycles of fru and of ranger: the importance was what was slow.

| Problem | Before | Now |
|---|---|---|
| Each permuted value took the observation down the whole tree | From the root, for each feature on its way | Only from the first split where the other value goes another way, if there is one |
| 256 tasks of about two rows for n = 500, each of which went through all trees | The trees came into the cache again and again | Small parts are done together, up to 32 rows. Each has its own sum as before |
| The mean over the trees for each permutation, and the votes | One at a time; all votes counted again | Eight means at a time with SIMD, and each change moves a vote |
| The changed predictions of a row | Sorted | Counted into their places |

The results are the same to the last digit: 454 importances, selections and predictions of 90 combinations of responses, missing values and settings. Cycles of `YARF_importance()`, medians of 5 or 6, one thread, on a
computer with other work, new / old: 0.33 (a first round of the selection, n = 500, p = 40, regression and 2 classes), 0.55 (n = 5,000, p = 10), 0.64 (n = 20,000), 0.52 (n = 5,000, 3 classes), 0.35 (n = 300, p = 2,000), 0.41 (n = 100, p = 5), 0.51
(missing values), 0.28 (triazine), 0.32 (ionosphere). `YARF_select()` as a whole: about 0.6.

Not adopted: taking eight of these ways down a tree in step, as `locate()` does. It took no fewer cycles than the simple loop, and 40% more instructions.
