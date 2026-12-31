# What was done about the candidates

`REPORT.md` is written by `scripts/compiled_code_audit.py`, monthly by `.github/workflows/compiled-code-audit.yml`. This file is written by
hand: what was tried, and kept only by the rule at the top of `metadata/audits/engine_audit.md`. Read both before proposing anything.

## 2026-12-24

Kept, and rejected: see `metadata/audits/engine_audit.md`. In short, rejected were AVX2 gathers for `locate` (slower) and vectorizing the
exact sums of squared errors (changes their rounding, and so the forests).

## 2026-12-26

About the report of pull request #12 (51 hot functions, 23 new or changed, on `3fa5cd1`). The callers were found with call graphs (`perf record --call-graph`), which the
report does not have. Ratios are new / old with 95% intervals; the results were identical in all cases.

**The audit itself.** 15 to 25% of most profiles was the benchmark: making data (`main`), checksums (`Node::indices`) and, for these, building dropped nodes again
(`make_nodes`). `hook` and most of `percentile` are the custom function of the case `hook`. Fixed: perf records only while the engine works. 29 functions are left.

Kept:

| Change | Why | Measured |
|---|---|---|
| The nodes of a finished tree, with the memory of their row numbers, are used again by the same thread | Since finished trees drop their nodes, `malloc` and `free` took 8 to 14% of the time of building trees (3% for p = 2,000) | User cycles of the engine: `reg500` 0.930 (0.900 to 0.960), `converge` 0.921 (0.898 to 0.945), `reg5k` 0.969 (0.955 to 0.985), `miss` 0.973 (0.964 to 0.982), `cls5k` 0.983 (0.975 to 0.992), `predict` 0.977 (0.965 to 0.989), `wide` 0.999 (0.980 to 1.019), `hook` 1.006 (0.980 to 1.033). Same peak memory |
| `FeatureRanks::compute` on all threads, from n p = 50,000 on | It was done on one thread before the first tree: 14% of `wide` | Cycles do not get fewer, so the time of `wide` counts: 0.761 (0.734 to 0.789) on 4 threads, 0.651 (0.614 to 0.689) on 8. On one thread the cycles are the same: 1.011 (0.976 to 1.047) |

No action:

| Entry | Why |
|---|---|
| `sort_on_ranks`, `TreeBuilder::score`, `sort_on`, the `score_` functions | The work itself, 20 to 48% and 21 to 36% of building trees. The scalar loops read `y` through sorted positions, which needs gathers; those were slower for `locate` |
| `find_split`, scalar loops in `exact_sses` | Vectorizing changes the rounding, and so the forests: rejected on 2026-12-24 |
| `locate` | Rejected on 2026-12-24 |
| `tree_completed`, `current_oob_cost` | 5% of building trees in `converge`, for the error after each tree |
| Destructors of `Node` in loops of `find_split` (`stl_tree.h`) | Only custom costs and split values get there often |

Not tried: 4 to 5% of building trees is still `malloc` and `free`, mostly the row numbers of nodes that are split. Handing the memory of a split node to a daughter would save some of it, but leaves
would then hold far more memory than they need.

## 2026-12-28

About the report of pull request #13 (24 hot functions, on `3718a1d`): reviewed, and nothing in the engine needed doing.

* It is older than three changes to the functions that it lists: small nodes are sorted without branches (`0f8f73e`), features with few values are sorted by counting (`7169a6c`), and convergence uses
  many threads better (`02a31e7`). The next report shows the engine with them.
* `locate`, `find_split`, `TreeBuilder::score` and the `score_` functions are the entries of 2026-12-26, for which nothing has changed.
* `make_node` and `drop_nodes`, about 2% each, are the use of old nodes that was added on 2026-12-26.
* `std::__insertion_sort<>`, `split_values` and `std::vector<>` are new, but only in the case `hook`, and the first is not of the engine: all of it, and three quarters of the `malloc` of that case, is the
  benchmark's own cost function, which takes a median. The audit left out that function by name, but not what it calls. Fixed: it goes by the call stacks now, and the case runs ten times as long, as three
  quarters of its samples are left out.
* `malloc` and `free`: studied with prototypes on `2ce50af`, by user cycles, new / old, with 95% intervals. The forests were identical in all of them.

| Prototype | Measured | Decision |
|---|---|---|
| The row numbers of a growing tree are in two arrays of the thread, not in a vector for each node. Only without custom functions and `other_indices` | `reg5k` 0.923 (0.915 to 0.932), `miss` 0.927 (0.918 to 0.936), `reg500` 0.937 (0.931 to 0.943), `converge` 0.942 (0.935 to 0.950), `cls5k` 0.945 (0.933 to 0.957), `predict` 0.965 (0.957 to 0.973), `wide` 1.002 (0.991 to 1.013), `hook` 1.002 (0.995 to 1.008). n = 100,000: regression 0.958 (0.950 to 0.967), classification 0.975 (0.965 to 0.986). Same peak memory | Added on 2026-12-31, see below: the gain is smaller now |
| The memory of a split node goes to later nodes, the idea of 2026-12-26 | With custom functions, 1.027 to 1.038 if any buffer will do, and up to 26% more memory after the fit; 1.002 to 1.010 if it may be at most twice too large | Rejected |
| Scratch vectors are kept from tree to tree | 0.98 to 1.02 | Rejected: no gain |

With a custom cost function, most of what is left is the memory of the function itself, which the engine cannot save.

## 2026-12-31

The row numbers of a growing tree are in two arrays of the thread (`TreeBuilder::rows_of()`), written anew for `f4e49d3`. User cycles, new / old, with 95% intervals over all blocks of one to four runs with fixed numbers of
blocks (10 to 82 blocks for each case), two of them on a busy computer:

| Cases | Measured |
|---|---|
| Default forests | `reg5k` 0.957 (0.950 to 0.965), `reg500` 0.959 (0.944 to 0.975), `cls5k` 0.972 (0.961 to 0.983), `miss` 0.951 (0.940 to 0.962), `converge` 0.943 (0.918 to 0.968), `predict` 0.971 (0.955 to 0.987), `wide` 1.003 (0.995 to 1.011), `reg100k` 0.962 (0.950 to 0.975), `cls100k` 0.990 (0.976 to 1.004) |
| Real data | `triazine` 0.978 (0.951 to 1.005), `wine` 0.965 (0.945 to 0.984), `german` 0.944 (0.927 to 0.960) |
| Weights | `reg5kw` 0.967 (0.958 to 0.976), `cls5kw` 0.989 (0.981 to 0.998), `winew` 0.984 (0.965 to 1.004), `germanw` 0.979 (0.960 to 0.998) |
| `factors = "ordered"`, `max_leaves` | `regord` 0.956 (0.944 to 0.968), `clsord` 0.989 (0.976 to 1.003), `germano` 0.970 (0.959 to 0.981), `leaves5k` 0.966 (0.949 to 0.983) |
| Not in this way: a custom function, extremely randomized trees, monotone features | `hook` 0.998 (0.994 to 1.003), `extra5k` 1.001 (0.983 to 1.019), `mono5k` 0.987 (0.973 to 1.001) |

* The prototype saved 5 to 8% where this saves 3 to 5%. Classifications gain least: the interval of `cls5k` was below 0.98 in only one of its four runs, so by itself it does not meet the rule for a change. The instructions executed,
  which do not depend on the load, are 0.954 (`reg5k`), 0.958 (`reg500`), 0.971 (`cls5k`) and 0.941 (`miss`).
* Peak memory is the same within 1 MB for one thread.
* The old way stays for custom functions and `other_indices` (somebody may look at the nodes), trimming and shrinking (they read the rows of all nodes when a tree is finished), monotone features, penalties for new features,
  ranks and extremely randomized trees (they read the rows of daughters that do not belong to the tree yet), and Poisson deviances, absolute errors and entropies with weights (all splits are listed, with rows as vectors).
* Setting only the changed members of a node that is used again, instead of `*node = Node()`, is 10 to 30% of the instructions saved.
