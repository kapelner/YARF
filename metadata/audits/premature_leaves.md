# Audit: nodes that become leaves because the drawn features are constant in them

Date: 2026-12-29, on commit `2b36053`; updated on 2026-12-30.

YARF draws `mtry` features once for each node. If all of them are constant in the node, it becomes a leaf, however many observations it has and although other features could divide it. This is common with factors and 0/1 columns, and
never happens with continuous features.

**What was done.** `redraw_constant = TRUE` (since commit `c7b151b`) draws on until a feature varies. It is **off by default**, and `YARF_tune()` can try both. The benchmark is public: [`benchmarking/factors`](../../benchmarking/factors/README.md), with
[all runs](https://github.com/kapelner/YARF/actions/workflows/factors-benchmark.yaml), the first of them on 2026-12-29 ([run 52600077242](https://github.com/kapelner/YARF/actions/runs/52600077242)).

**In short.** Drawing again is better where the response nearly follows from the features, and worse where it is noisy. Once `mtry` and `nodesize` are tuned, it makes no clear difference.

## The example

Three binary features, 25 rows for each of the 8 combinations, no noise:

```r
X = expand.grid(a = 0:1, b = 0:1, c = 0:1)[rep(1:8, 25), ]
y = with(X, 4*a + 2*b + c)
fit = YARF(X, y, num_trees = 1000, mtry = 1, nodesize = 1, seed = 1)
range(predict(fit, X))   # 1.26 to 5.69, not 0 to 7
```

Every tree should have 8 leaves. They have 4.3 on average, and 78% of the rows are in leaves of this kind. ranger 0.18.0 and randomForest 4.7.1.2 have 4.2 leaves. With `redraw_constant = TRUE` there are 8 and the fit is perfect.

## In the code

`find_split()` in `yarf_builder.cpp` calls `features_to_try()` once. If no split is found, the node is a leaf, in both ways of growing a tree. With the option, `draw_until_one_varies()` goes on in the same random order.

- Forests on continuous features are the same with and without it, as it uses random numbers only in nodes that would be such leaves.
- Features with a weight of 0 are never drawn, and interaction constraints are kept. With an `mtry_script` the option is an error, since the script chooses the features.
- A feature with *some* missing values in the node is not constant: "is it missing?" is a split.
- **Not covered:** a drawn feature varies, but no split has a gain. This was rare: no rows in the regressions tried, and up to 2% in classifications.

## What the others do

Read in their sources on 2026-12-29 (main branches):

| Package | Where | Draws again? |
|---|---|---|
| scikit-learn | `sklearn/tree/_splitter.pyx`, `node_split_best()` | **Yes**, always, until one feature is not constant. Constant ones count towards `max_features` |
| randomForest | `src/regTree.c`, `findBestSplit()`; `src/rfsub.f` for classes | No |
| ranger | `src/Tree.cpp`, `createPossibleSplitVarSubset()` and `splitNode()` | No |
| grf | `core/src/tree/TreeTrainer.cpp`, `create_split_variable_subset()` and `split_node()` | No |

## How often

Share of the rows in such leaves with the default `mtry`, `nodesize` 1, simulated data, n = 1,000:

| Features | Regression | Classification |
|---|---|---|
| 10 binary | 78% | 45% |
| 3 factors with 10 levels, as 0/1 columns | 43% | 39% |
| mixed with continuous ones | 28% | 25% |
| only continuous | 0 | 0 |

With `mtry = 1` it is 94% to 99.6% for all but the continuous ones. The share grows with n. With many features it is nearly 0: if `mtry` is 100 or more, one of them nearly always varies.

## What drawing again does

**Real data with many factors, defaults** (the public run; all 17 cases are in its README). Change of the test error: 6 better, 5 worse, 6 without a clear difference. The effect grows with the number of rows. The largest, with 8,000 rows:

| Data | Change |
|---|---|
| nursery | -12.0% |
| phishing websites | -4.5% |
| adult | +5.4% |
| black friday | +1.0% |

It does harm because these leaves happen to stop trees before they fit noise. On adult, the trees became 2.5 times as large. A larger `nodesize` removes the harm.

**Tuned:** added to the tuning of `mtry` and `nodesize`, it made no clear difference in any of the 17 cases, in twice the time. A larger `mtry` makes such nodes rare, and tuning finds it.

**`mtry = 1`,** which is the default for a regression with up to 5 features and a classification with up to 3: on small real data sets the error fell by 33% (automobile, breast cancer), 16% (Boston housing), 12% (house votes), 6% (DNA) and 5% (Titanic), and there was no clear
change for mtcars.

**Large samples of binary features:** the default forest has an error that more data do not seem to remove. RMSE against the true function, simulated, with standard errors over 5 data sets:

| n | default | `redraw_constant = TRUE` |
|---|---|---|
| 4,000 | 0.252 (0.006) | 0.467 (0.002) |
| 16,000 | 0.192 (0.005) | 0.261 (0.004) |
| 64,000 | 0.183 (0.006) | 0.130 (0.001) |

At a large node there is always the same chance to draw only features that are used up.

## Decision

1. **Off by default.** On real data it is as often worse as better, and the harm grows with n where there is noise.
2. **Tune `mtry` and `nodesize`** rather than this option.
3. **Use it without tuning** if `mtry` is small and there is little noise.

## Not settled

- Whether the floor of the error in large samples also shows for factors and mixed features.
- `factors = "ordered"`, which makes fewer features and should be affected less.
- The version that goes on until a split has a *gain*. In a few trials its errors were much the same.
