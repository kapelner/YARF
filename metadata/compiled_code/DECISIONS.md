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
