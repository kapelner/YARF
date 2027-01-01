# Does the average over all prunings of each tree make a forest better?

**`YARF_aggregate_subtrees()` is not in the package**, because of these results: it makes most forests worse. They are kept so that nobody has to try it again. The function, and the version of YARF with which the scripts run, is commit `e8d9c6d`, branch `archive/subtrees`.

`YARF_aggregate_subtrees()` replaces the prediction of each tree by the average over all of its prunings, weighted by their losses for the observations that are out of bag for the tree: WildWood (Gaïffas, Merad and Yu, 2021, [arXiv:2109.08010](https://arxiv.org/abs/2109.08010)). Here it is compared on the 7 regressions of
`../data_sets.R` (with the same training and test data as in `../settings`), on 5 simulated ones with known truth, on 6 classifications and on 3 simulated ones.

**Mostly not. It raised the RMSE clearly on 9 of 12 regressions, by 1 to 11%, and the log score on 5 of 9 classifications, by 4 to 22%.** It helped where trees should be small: with only noise, for steps in the probabilities of classes, and for one real data set (transfusion). Simpler methods nearly always did the same or better. It is
for very few trees: a single tree is much better with it, see [Few trees](#few-trees).

All forests have 500 trees and the default settings, unless something else is said.

* `forest`: as it is;
* `average`: `YARF_aggregate_subtrees()`, with `eta` chosen out of bag; `average, eta = 1`: with the value of the paper;
* `nodesize tuned`: the forest with the lowest out-of-bag error (RMSE or log score) of those with `nodesize` 1, 5, 10, 20, 40 and 80;
* `shrunk`: `YARF_shrink()`; `trimmed`: `prune_YARF_model(prune = "alpha")`; both with their default values to try, only for regressions;
* `line`: `lm(y ~ y_oob)`, a line through the out-of-bag predictions of `forest`, which stretches them; `average and line`: the same line for the honest out-of-bag predictions of `average`;
* `calibrated`: `YARF_calibrate()`, for classifications what the line is for regressions.

This was fixed before the results were seen, with what should happen in the simulations: the average should not help for `line, little noise`, `curves, some noise` and `classes: a line, no noise`, where deep trees are right, and it should help for `steps`, `curves, much noise`, `only noise` and `classes: steps`. It did not for
`curves, much noise`, nor for the RMSE of `steps`. The Python package of the authors was not there to compare with. The average itself is compared with a sum over each single pruning in the tests of the package.

## What came out

20 repetitions on 2027-01-01, YARF 2.0.0, each with new training data; 53 minutes of processor time. In brackets: standard errors over the repetitions. `better` and `worse` are for p < 0.05 after Holm's correction for all 306 comparisons.

## Regressions

Change of the RMSE for new responses in %; below 0, the first one is better.

| data | n | RMSE of the forest | average against forest | average, eta = 1 against forest | nodesize tuned against forest | shrunk against forest | trimmed against forest | line against forest | average and line against forest | average against nodesize tuned | average against shrunk | average against trimmed | average against line | average and line against line |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| Friedman | 500 | 2.25 | +8.1 (0.1) **worse** | +57.3 (0.4) **worse** | -0.2 (0.1) | +0.0 (0.0) | +0.0 (0.0) | -14.6 (0.6) better | -8.5 (0.7) better | +8.3 (0.2) **worse** | +8.1 (0.1) **worse** | +8.1 (0.1) **worse** | +22.6 (0.7) **worse** | +6.0 (0.2) **worse** |
| Friedman, noisy | 500 | 5.5 | +2.6 (0.1) **worse** | +17.0 (0.2) **worse** | +0.0 (0.0) | +0.0 (0.0) | +0.0 (0.0) | -1.1 (0.1) better | -0.7 (0.1) better | +2.6 (0.1) **worse** | +2.6 (0.1) **worse** | +2.6 (0.1) **worse** | +3.7 (0.2) **worse** | +0.4 (0.1) |
| Friedman, 20% missing | 500 | 3.17 | +4.9 (0.1) **worse** | +32.2 (0.3) **worse** | +0.0 (0.1) | +0.0 (0.0) | +0.0 (0.0) | -6.3 (0.3) better | -4.3 (0.3) better | +4.8 (0.1) **worse** | +4.9 (0.1) **worse** | +4.8 (0.1) **worse** | +11.1 (0.4) **worse** | +2.0 (0.1) **worse** |
| linear, 50 features | 500 | 2.9 | +7.4 (0.2) **worse** | +20.2 (0.2) **worse** | +0.0 (0.1) | +0.0 (0.0) | +0.0 (0.0) | -13.7 (0.5) better | -8.7 (0.7) better | +7.4 (0.2) **worse** | +7.4 (0.2) **worse** | +7.4 (0.2) **worse** | +21.1 (0.7) **worse** | +5.0 (0.2) **worse** |
| automobile | 161 | 0.143 | +6.3 (0.5) **worse** | +60.0 (2.1) **worse** | +0.2 (0.3) | +0.0 (0.0) | +0.1 (0.1) | -0.8 (0.5) | +5.2 (0.9) **worse** | +6.2 (0.6) **worse** | +6.3 (0.5) **worse** | +6.2 (0.5) **worse** | +7.1 (0.6) **worse** | +6.0 (0.6) **worse** |
| triazine | 149 | 0.119 | +4.9 (1.5) | +19.2 (3.0) **worse** | +1.1 (0.5) | +0.6 (0.5) | +0.2 (0.1) | +2.4 (0.7) | +5.5 (0.8) **worse** | +3.8 (1.4) | +4.3 (1.4) | +4.7 (1.5) | +2.5 (2.0) | +3.1 (0.8) |
| red wine | 1279 | 0.569 | +6.1 (0.3) **worse** | +23.1 (0.7) **worse** | -0.7 (0.1) better | +0.0 (0.0) | +0.0 (0.0) | -0.6 (0.1) better | +4.7 (0.4) **worse** | +6.9 (0.4) **worse** | +6.1 (0.3) **worse** | +6.1 (0.3) **worse** | +6.7 (0.4) **worse** | +5.3 (0.3) **worse** |
| line, little noise | 200 | 0.647 | +11.4 (0.2) **worse** | +55.2 (0.8) **worse** | -0.3 (0.1) | +0.0 (0.0) | +0.0 (0.0) | -42.8 (0.9) better | -35.1 (1.2) better | +11.6 (0.2) **worse** | +11.4 (0.2) **worse** | +11.4 (0.2) **worse** | +54.1 (0.9) **worse** | +7.6 (0.4) **worse** |
| curves, some noise | 500 | 2.29 | +8.2 (0.1) **worse** | +57.3 (0.4) **worse** | -0.3 (0.1) | +0.0 (0.0) | +0.0 (0.0) | -16.1 (0.6) better | -10.2 (0.6) better | +8.5 (0.2) **worse** | +8.2 (0.1) **worse** | +8.2 (0.1) **worse** | +24.3 (0.7) **worse** | +6.0 (0.1) **worse** |
| steps | 500 | 1.1 | -0.1 (0.1) | +46.2 (0.9) **worse** | -0.1 (0.1) | +0.0 (0.0) | -0.7 (0.1) better | -3.4 (0.2) better | -5.4 (0.3) better | -0.0 (0.1) | -0.1 (0.1) | +0.6 (0.1) **worse** | +3.3 (0.3) **worse** | -2.0 (0.1) better |
| curves, much noise | 500 | 10.4 | +0.8 (0.1) **worse** | +4.2 (0.1) **worse** | -0.3 (0.1) better | -0.1 (0.0) | -0.2 (0.0) better | +0.1 (0.0) | -0.2 (0.1) | +1.1 (0.1) **worse** | +1.0 (0.1) **worse** | +1.0 (0.1) **worse** | +0.8 (0.1) **worse** | -0.3 (0.1) |
| only noise | 200 | 1.04 | -2.9 (0.1) better | -2.9 (0.2) better | -1.6 (0.1) better | -2.6 (0.1) better | -2.6 (0.1) better | -2.4 (0.2) better | -0.2 (0.6) | -1.3 (0.1) better | -0.2 (0.1) | -0.3 (0.2) | -0.4 (0.2) | +2.2 (0.4) **worse** |

| comparison | better | worse | mean change, % |
|---|---|---|---|
| average against forest | 1 |  9 | +4.8 |
| average, eta = 1 against forest | 1 | 11 | +32.4 |
| nodesize tuned against forest | 3 |  0 | -0.2 |
| shrunk against forest | 1 |  0 | -0.2 |
| trimmed against forest | 3 |  0 | -0.3 |
| line against forest | 9 |  0 | -8.3 |
| average and line against forest | 7 |  3 | -4.8 |
| average against nodesize tuned | 1 |  9 | +5.0 |
| average against shrunk | 0 |  9 | +5.0 |
| average against trimmed | 0 | 10 | +5.1 |
| average against line | 0 | 10 | +13.1 |
| average and line against line | 1 |  8 | +3.4 |

* **The average makes predictions worse for all signals that are not steps.** An average of many deep trees needs no pruning: their noise cancels, but not the bias of smaller trees. What the paper proves is about each single tree and says nothing about the forest, as its authors write.
* **The `eta` of the paper is far too careful for regressions**: 4 to 60% worse than the forest, but for pure noise.
* **The line gains more, everywhere but for pure noise and `triazine`**: -8.3% on average against the forest. The average draws predictions still more towards the middle, so a line helps it too, but `average and line` is worse than the line alone on 8 of 12. Only for `steps` are both together the best.
* **With only noise the average is right**, and so are shrinking and trimming, which do no harm elsewhere, as they can choose to change nothing. The average cannot.

### Against the true mean

Where it is known: the change of the RMSE around the mean of the response, without the noise of the new responses, in % against the forest.

| data | RMSE of the forest | average | average, eta = 1 | nodesize tuned | shrunk | trimmed | line | average and line |
|---|---|---|---|---|---|---|---|---|
| line, little noise | 0.615 | +12.4 (0.2) | +58.7 (0.9) | -0.3 (0.1) | +0.0 (0.0) | +0.0 (0.0) | -50.6 (1.2) | -41.0 (1.6) |
| curves, some noise | 2.06 | +10.0 (0.1) | +64.8 (0.5) | -0.3 (0.1) | +0.0 (0.0) | +0.0 (0.0) | -20.7 (0.8) | -12.8 (0.8) |
| steps | 0.468 | -0.8 (0.5) | +112.1 (1.4) | -0.3 (0.3) | +0.0 (0.0) | -4.4 (0.4) | -21.9 (1.2) | -40.6 (1.6) |
| curves, much noise | 2.93 | +9.1 (1.4) | +37.7 (1.0) | -3.0 (0.6) | -1.8 (0.5) | -2.0 (0.4) | +1.1 (0.5) | -3.3 (1.1) |
| only noise | 0.257 | -127.6 (12.4) | -118.3 (9.0) | -34.9 (1.7) | -99.7 (9.4) | -120.9 (17.8) | -83.7 (12.4) | -16.2 (13.2) |

### What was chosen

Medians of what was chosen out of bag.

| data | eta | eta at the end of the values, % of the repetitions | nodesize | lambda, shrunk | alpha, trimmed |
|---|---|---|---|---|---|
| Friedman | 1000 | 100 | 1 | 0 | 0.15 |
| Friedman, noisy | 1000 | 100 | 5 | 0 | 0.7 |
| Friedman, 20% missing | 1000 | 100 | 5 | 0 | 0.4 |
| linear, 50 features | 1000 | 100 | 5 | 0 | 0.6 |
| automobile | 1000 | 100 | 1 | 0 | 0.25 |
| triazine | 1000 | 100 | 5 | 0 | 0.1 |
| red wine | 1000 | 100 | 1 | 0 | 0.15 |
| line, little noise | 1000 | 100 | 1 | 0 | 0.1 |
| curves, some noise | 1000 | 100 | 1 | 0 | 0.1 |
| steps | 1000 | 75 | 5 | 0 | 1.5 |
| curves, much noise | 1000 | 95 | 40 | 10 | 1.2 |
| only noise | 30 | 25 | 80 | 500 | 2 |

The largest `eta` was taken nearly always. So `afterwards.R` tried larger ones, after these results were seen (5 repetitions with other data; the change of the RMSE in %, against the forest). They do not help: then nearly all weight is on the pruning that is the best out of bag, and that is still worse than the whole tree.

| data | eta = 1000 | 10,000 | 100,000 | 1,000,000 |
|---|---|---|---|---|
| Friedman | +8.5 (0.3) | +7.7 (0.3) | +7.6 (0.3) | +7.6 (0.3) |
| Friedman, noisy | +2.5 (0.2) | +2.2 (0.2) | +2.2 (0.2) | +2.2 (0.2) |
| linear, 50 features | +7.5 (0.2) | +7.0 (0.2) | +7.0 (0.2) | +7.0 (0.2) |
| automobile | +6.2 (2.4) | +5.5 (2.1) | +5.4 (2.1) | +5.4 (2.1) |
| red wine | +7.0 (0.3) | +6.6 (0.3) | +6.6 (0.3) | +6.5 (0.3) |

### Is the reported error the true one?

How much larger, in %, the reported RMSE is than that for new data, for the average and for the usual forest. Then the share of new responses in the intervals of level 90%, and in how many % of the repetitions the comparison that `print()` shows tells rightly whether the average is better.

| data | average | forest | coverage, % | right, % |
|---|---|---|---|---|
| Friedman | +0.6 (0.8) | +0.9 (0.7) | 90.1 (0.3) | 100 |
| Friedman, noisy | -0.4 (0.7) | -0.5 (0.7) | 89.7 (0.4) | 100 |
| Friedman, 20% missing | +0.6 (0.8) | +0.9 (0.8) | 90.2 (0.2) | 100 |
| linear, 50 features | +1.1 (0.6) | +1.2 (0.6) | 90.5 (0.2) | 100 |
| automobile | -4.5 (2.4) | -3.9 (2.6) | 88.1 (1.5) | 100 |
| triazine | +7.3 (5.3) | +7.1 (5.8) | 90.3 (1.2) | 75 |
| red wine | +1.1 (1.0) | +1.9 (1.1) | 90.2 (0.4) | 100 |
| line, little noise | +0.7 (1.1) | +0.5 (1.2) | 90.1 (0.4) | 100 |
| curves, some noise | -0.7 (0.7) | -0.4 (0.7) | 89.8 (0.3) | 100 |
| steps | +0.3 (0.7) | +0.6 (0.6) | 89.8 (0.3) | 75 |
| curves, much noise | -0.9 (0.9) | -1.1 (0.9) | 89.7 (0.4) | 95 |
| only noise | -0.7 (1.2) | -0.3 (1.3) | 89.4 (0.6) | 90 |

**The reported error is honest**, no further from the truth than that of a forest, and `print()` nearly always tells rightly that the average does not help. The usual out-of-bag error would not be: `honesty.R` compares, for 100 trees, `eta` = 1000 and n observations, how much larger both are than the RMSE for new data, in % (20 repetitions).

| data | n | weights that know the observation | `rmse_oob` |
|---|---|---|---|
| only noise | 100 | -6.5 (1.7) | -0.5 (1.7) |
| only noise | 500 | -1.7 (0.6) | +0.0 (0.6) |
| curves, much noise | 100 | -9.3 (1.7) | -1.0 (1.8) |
| curves, much noise | 500 | -5.7 (0.6) | +0.5 (0.6) |
| curves, some noise | 100 | -11.7 (1.3) | +1.7 (1.5) |
| curves, some noise | 500 | -11.5 (0.6) | +0.5 (0.8) |

## Classifications

Changes of the log score and the Brier score in %, and of the share of wrong classes in percentage points; below 0, the first one is better.

### The log score

| data | n | of the forest | average against forest | average, eta = 1 against forest | nodesize tuned against forest | calibrated against forest | average against nodesize tuned | average against calibrated |
|---|---|---|---|---|---|---|---|---|
| Friedman, 2 classes | 500 | 0.396 | +13.5 (0.2) **worse** | +19.2 (0.4) **worse** | +0.0 (0.0) | -9.4 (0.5) better | +13.4 (0.2) **worse** | +22.9 (0.7) **worse** |
| Friedman, 4 classes | 500 | 0.981 | +8.7 (0.1) **worse** | +12.0 (0.2) **worse** | +0.0 (0.0) | -1.8 (0.1) better | +8.6 (0.1) **worse** | +10.4 (0.2) **worse** |
| german credit | 800 | 0.489 | +4.4 (0.4) **worse** | +8.5 (0.6) **worse** | -0.0 (0.2) | -1.0 (0.3) | +4.5 (0.4) **worse** | +5.5 (0.6) **worse** |
| haberman | 245 | 0.561 | -4.2 (1.4) | -2.3 (1.8) | -5.5 (1.1) better | -2.1 (1.2) | +1.3 (0.6) | -2.1 (0.5) better |
| ionosphere | 281 | 0.189 | +19.9 (1.8) **worse** | +26.0 (2.2) **worse** | +0.6 (0.3) | -15.1 (3.1) better | +19.3 (1.7) **worse** | +35.0 (4.2) **worse** |
| transfusion | 598 | 0.568 | -16.3 (2.1) better | -15.5 (2.3) better | -15.7 (2.0) better | -11.7 (2.2) better | -0.6 (0.3) | -4.6 (0.6) better |
| classes: a line, no noise | 500 | 0.265 | +21.5 (0.3) **worse** | +29.0 (0.4) **worse** | +0.0 (0.1) | -54.2 (2.0) better | +21.5 (0.3) **worse** | +75.7 (2.1) **worse** |
| classes: steps | 500 | 0.538 | -3.6 (0.2) better | -2.7 (0.3) better | -1.4 (0.2) better | -1.4 (0.1) better | -2.2 (0.2) better | -2.2 (0.2) better |
| classes: only noise | 500 | 0.715 | -3.1 (0.1) better | -3.1 (0.1) better | -1.3 (0.1) better | -3.0 (0.1) better | -1.8 (0.1) better | -0.1 (0.0) |

| comparison | better | worse | mean change |
|---|---|---|---|
| average against forest | 3 | 5 | +4.5 |
| average, eta = 1 against forest | 3 | 5 | +7.9 |
| nodesize tuned against forest | 4 | 0 | -2.6 |
| calibrated against forest | 7 | 0 | -11.1 |
| average against nodesize tuned | 2 | 5 | +7.1 |
| average against calibrated | 3 | 5 | +15.6 |

### The Brier score

| data | n | of the forest | average against forest | average, eta = 1 against forest | nodesize tuned against forest | calibrated against forest | average against nodesize tuned | average against calibrated |
|---|---|---|---|---|---|---|---|---|
| Friedman, 2 classes | 500 | 0.245 | +14.3 (0.3) **worse** | +21.2 (0.5) **worse** | +0.0 (0.0) | -7.5 (0.5) better | +14.2 (0.3) **worse** | +21.8 (0.8) **worse** |
| Friedman, 4 classes | 500 | 0.543 | +6.8 (0.2) **worse** | +10.1 (0.2) **worse** | -0.0 (0.0) | -1.4 (0.1) better | +6.9 (0.1) **worse** | +8.2 (0.3) **worse** |
| german credit | 800 | 0.321 | +5.2 (0.5) **worse** | +10.1 (0.7) **worse** | -0.1 (0.2) | -1.3 (0.3) | +5.2 (0.5) **worse** | +6.4 (0.8) **worse** |
| haberman | 245 | 0.375 | -5.2 (1.5) | -2.9 (2.0) | -6.7 (1.2) better | -2.1 (1.1) | +1.5 (0.7) | -3.1 (0.6) better |
| ionosphere | 281 | 0.0989 | +17.0 (1.6) **worse** | +22.8 (2.2) **worse** | +0.3 (0.3) | -11.2 (3.5) | +16.7 (1.6) **worse** | +28.2 (4.9) **worse** |
| transfusion | 598 | 0.346 | -11.9 (1.3) better | -10.7 (1.6) better | -11.7 (1.2) better | -6.0 (1.1) better | -0.2 (0.3) | -5.9 (0.7) better |
| classes: a line, no noise | 500 | 0.141 | +24.0 (0.4) **worse** | +33.4 (0.6) **worse** | -0.0 (0.1) | -41.5 (1.8) better | +24.1 (0.5) **worse** | +65.6 (2.1) **worse** |
| classes: steps | 500 | 0.349 | -4.3 (0.2) better | -3.2 (0.3) better | -1.5 (0.2) better | -1.4 (0.1) better | -2.9 (0.3) better | -2.9 (0.2) better |
| classes: only noise | 500 | 0.521 | -3.9 (0.1) better | -4.0 (0.1) better | -1.6 (0.1) better | -3.9 (0.2) better | -2.3 (0.1) better | -0.1 (0.0) |

| comparison | better | worse | mean change |
|---|---|---|---|
| average against forest | 3 | 5 | +4.7 |
| average, eta = 1 against forest | 3 | 5 | +8.5 |
| nodesize tuned against forest | 4 | 0 | -2.4 |
| calibrated against forest | 6 | 0 | -8.5 |
| average against nodesize tuned | 2 | 5 | +7.0 |
| average against calibrated | 3 | 5 | +13.1 |

### The share of wrong classes

| data | n | of the forest, % | average against forest | average, eta = 1 against forest | nodesize tuned against forest | calibrated against forest | average against nodesize tuned | average against calibrated |
|---|---|---|---|---|---|---|---|---|
| Friedman, 2 classes | 500 | 16.3 | +1.3 (0.1) **worse** | +2.1 (0.2) **worse** | -0.1 (0.0) | -0.1 (0.0) | +1.4 (0.1) **worse** | +1.4 (0.1) **worse** |
| Friedman, 4 classes | 500 | 43.4 | +1.2 (0.2) **worse** | +2.5 (0.2) **worse** | -0.1 (0.1) | -0.5 (0.1) better | +1.3 (0.2) **worse** | +1.7 (0.2) **worse** |
| german credit | 800 | 23.7 | +2.8 (0.4) **worse** | +4.8 (0.5) **worse** | -0.1 (0.2) | -0.4 (0.4) | +2.8 (0.4) **worse** | +3.1 (0.6) **worse** |
| haberman | 245 | 27.4 | -1.0 (0.9) | -1.3 (1.0) | -1.4 (0.8) | +0.2 (0.6) | +0.4 (0.7) | -1.2 (0.6) |
| ionosphere | 281 | 5.93 | +0.0 (0.4) | +0.1 (0.4) | +0.1 (0.1) | +0.6 (0.2) | -0.1 (0.4) | -0.6 (0.3) |
| transfusion | 598 | 24.4 | -2.7 (0.5) better | -1.5 (0.7) | -3.6 (0.6) better | -1.9 (0.6) | +0.9 (0.3) | -0.8 (0.4) |
| classes: a line, no noise | 500 | 6.58 | +1.0 (0.1) **worse** | +1.4 (0.1) **worse** | -0.0 (0.0) | -0.0 (0.0) | +1.0 (0.1) **worse** | +1.0 (0.1) **worse** |
| classes: steps | 500 | 21.3 | -1.1 (0.1) better | -1.1 (0.1) better | -0.6 (0.1) better | +0.0 (0.0) | -0.5 (0.2) | -1.1 (0.1) better |
| classes: only noise | 500 | 50.1 | -0.0 (0.2) | -0.0 (0.2) | -0.0 (0.1) | -0.2 (0.2) | +0.0 (0.2) | +0.2 (0.1) |

| comparison | better | worse | mean change |
|---|---|---|---|
| average against forest | 2 | 4 | +0.2 |
| average, eta = 1 against forest | 1 | 4 | +0.8 |
| nodesize tuned against forest | 2 | 0 | -0.6 |
| calibrated against forest | 1 | 0 | -0.2 |
| average against nodesize tuned | 0 | 4 | +0.8 |
| average against calibrated | 1 | 4 | +0.4 |

* **Worse where the classes can be told apart well, better where they cannot.** For `transfusion`, larger nodes do the same (-15.7% of the log score, against -16.3%). Only for `classes: steps` is the average clearly better than all others, by 2% of the log score.
* **`YARF_calibrate()` was clearly better than the forest on 7 of 9 data sets and never worse**, by the log score.
* The paper reports areas under the ROC curve. `afterwards.R` looks at them too (5 repetitions; the change of 100 times the area, above 0 is better): the picture is the same.

| data | eta = 1 | 10 | 100 | 1000 |
|---|---|---|---|---|
| Friedman, 2 classes | -1.6 (0.2) | -1.0 (0.1) | -1.0 (0.1) | -1.0 (0.1) |
| german credit | -1.0 (0.8) | -0.3 (0.6) | -0.1 (0.5) | -0.1 (0.5) |
| haberman | +1.1 (2.2) | +1.6 (1.4) | +1.3 (1.3) | +1.2 (1.4) |
| ionosphere | -1.7 (0.3) | -1.5 (0.3) | -1.5 (0.3) | -1.5 (0.3) |
| transfusion | +5.9 (1.9) | +5.3 (1.5) | +5.0 (1.4) | +4.9 (1.4) |

The paper finds the average equal to or better than a random forest on nearly all of its 14 data sets, which have up to millions of observations, with tuned settings. For 100 trees, the areas under the curve mostly differ by 0.003 or less there. This was not repeated here.

### What was chosen, and is the reported log score the true one?

How much larger, in %, the reported log score is than that for new data.

| data | eta, median | eta = 10, % of the repetitions | nodesize, median | average | forest |
|---|---|---|---|---|---|
| Friedman, 2 classes | 10 | 100 | 1 | +0.3 (0.7) | +0.3 (1.0) |
| Friedman, 4 classes | 10 | 100 | 5 | -0.2 (0.5) | +0.7 (0.7) |
| german credit | 10 | 100 | 5 | +1.2 (1.3) | +1.4 (1.5) |
| haberman | 10 | 100 | 80 | +1.8 (2.3) | +2.0 (3.0) |
| ionosphere | 10 | 100 | 1 | +5.9 (5.1) | +7.3 (7.5) |
| transfusion | 10 | 100 | 80 | +1.9 (2.5) | +3.7 (3.7) |
| classes: a line, no noise | 10 | 100 | 1 | +0.9 (0.7) | +1.3 (1.0) |
| classes: steps | 10 | 100 | 80 | +0.2 (0.8) | -0.2 (1.0) |
| classes: only noise | 1 | 30 | 80 | +0.1 (0.0) | +0.2 (0.3) |

## Few trees

The paper has 10 trees by default, and all of the above is for 500. So this was tried too, after the results were seen (`afterwards.R`, 5 repetitions). The change of the RMSE, or for classes of the log score, in % against the forest with as many trees; `eta` is chosen out of bag:

| data | 1 tree | 10 | 50 | 500 |
|---|---|---|---|---|
| Friedman | -12.0 (1.0) | +3.7 (1.4) | +6.6 (0.4) | +7.9 (0.1) |
| Friedman, noisy | -20.6 (0.4) | +0.1 (0.2) | +2.1 (0.2) | +2.5 (0.2) |
| red wine | -17.7 (0.7) | +1.4 (0.8) | +4.3 (0.5) | +5.6 (0.5) |
| Friedman, 2 classes | -94.3 (0.2) | -22.9 (2.3) | +13.0 (0.4) | +13.2 (0.3) |
| german credit | -94.7 (0.3) | -34.2 (10.6) | +1.8 (2.1) | +4.3 (1.8) |
| transfusion | -93.3 (0.5) | -68.5 (2.4) | -36.3 (8.7) | -16.1 (1.1) |

**A single tree is much better with the average**, as the paper proves, and so are the probabilities of 10 trees. (A large part of that is that no class gets the probability 0, which costs a log score of 36 if it happens.) More trees do the same for a forest, without the bias.

## Time

Times the time of a forest with 500 trees, its own fit and the predictions for some methods included, one thread for each, while other programs ran. So this is rough.

| method | time |
|---|---|
| forest | 1.0 |
| average | 6.5 |
| average, eta = 1 | 3.0 |
| nodesize tuned | 4.5 |
| shrunk | 2.1 |
| trimmed | 5.0 |
| line | 1.5 |
| average and line | 7.3 |
| calibrated | 1.5 |

## Advice

Leave the trees as they are. For a regression, try the line, and with much noise `YARF_shrink()` or `prune_YARF_model(prune = "alpha")`, which change nothing where they do not help. For probabilities, take `YARF_calibrate()`, and larger nodes if the classes can hardly be told apart. `YARF_aggregate_subtrees()` is
for a model that must be small, with one tree or a few, and for a truth with a few steps and much noise. Only keep it if `print()` shows a lower error.

## Running it

With the YARF of commit `e8d9c6d`, and R and YARF:

```sh
Rscript benchmarking/subtrees/compare.R --reps 20 --cores 2 --out fits.csv
Rscript benchmarking/subtrees/summarize.R --out report fits.csv
Rscript benchmarking/subtrees/honesty.R 20
Rscript benchmarking/subtrees/afterwards.R 5
```
