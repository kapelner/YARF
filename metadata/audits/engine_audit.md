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

## Sources

- Wright and Ziegler (2017), ranger, https://doi.org/10.18637/jss.v077.i01
- Lucchese et al., QuickScorer, https://iris.unive.it/bitstream/10278/3661259/7/paper.pdf
- Pre-sorted against repeated sorting for exact splits, https://arxiv.org/abs/1712.06989
- Histogram methods, https://arxiv.org/abs/1706.08359
