# Do weights for the trees make a forest better?

**`YARF_weight_trees()` is not in the package**, because of these results: a line through the out-of-bag predictions does nearly the same. They are kept so that nobody has to try it again. The function, and the version of YARF with which `compare.R` runs, is commit `3b8cb97`, branch `archive/weight-trees`.

`YARF_weight_trees()` finds weights for the trees of a fitted forest from the training data: by the adaptive lasso of Shang et al. (2025, [arXiv:2511.06698](https://arxiv.org/abs/2511.06698)), a plain lasso, Mallows' criterion (Chen, Yu and Zhang, 2023,
[arXiv:2305.10042](https://arxiv.org/abs/2305.10042)) or the out-of-bag errors of the trees (Winham, Freimuth and Biernacka, 2013). Here they are compared on the 7 regressions of `../data_sets.R` (with the same training and test data as in `../settings`), on 5 simulations with known truth, and on 5 classifications.
In three of the simulations weights should not help: `steps`, for which trees are right, `curves, much noise` and `only noise`. All forests have 500 trees, unless something else is said.

* `forest`, `forest, 100 trees`, `forest, 3000 trees`: equal weights. The last one has as many trees as are fitted for weights with their honest errors;
* `adaptive_lasso`, `lasso`, `mallows`, `oob_error`: the methods, for the trees of `forest`; `adaptive_lasso, 100 trees` for those of the small one;
* `line`: `lm(y ~ y_oob)`, a line through the out-of-bag predictions of `forest`: two numbers instead of one for each tree;
* `two halves`: the adaptive lasso as in the paper (algorithm 2), with a forest from one half of the data and `glmnet` on the other one;
* `boosted once`: `YARF_boost_once()`, two forests with 500 trees each.

This was fixed before the results were seen. Two things were tried before, with other random numbers. A correction for the noise of the out-of-bag predictions in the cross-validation, with 15 repetitions of 4 simulations: with much noise it raised the error of the adaptive lasso for the true mean from 3.28 to 3.70, against 3.24 for the
forest, and it changed little elsewhere, so it was not built. And 2 repetitions of 3 data sets, after which the honest errors of the plain lasso were left out to save time.

## What came out

20 repetitions on 2026-12-31, YARF 2.0.0, each with new training data; 74 minutes of processor time. In brackets: standard errors over the repetitions. `better` and `worse` are for p < 0.05 after Holm's correction for all 140 comparisons.

Change of the RMSE for new responses in %; below 0, the first one is better.

| data | n | RMSE of the forest | adaptive_lasso against forest | lasso against forest | mallows against forest | oob_error against forest | adaptive_lasso against forest, 3000 trees | adaptive_lasso against line | adaptive_lasso against two halves | adaptive_lasso against boosted once | line against forest | adaptive_lasso, 100 trees against forest, 100 trees |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| Friedman | 500 | 2.25 | -16.9 (0.6) better | -17.2 (0.6) better | -3.5 (0.2) better | -1.6 (0.1) better | -16.8 (0.6) better | -2.4 (0.2) better | -4.0 (0.8) better | +12.6 (0.5) **worse** | -14.6 (0.6) better | -13.5 (0.5) better |
| Friedman, noisy | 500 | 5.5 | -0.0 (0.0) | +1.3 (0.1) **worse** | +1.1 (0.1) **worse** | -0.0 (0.0) | +0.0 (0.0) | +1.0 (0.1) **worse** | -2.9 (0.5) better | +0.5 (0.2) | -1.1 (0.1) better | +0.0 (0.0) |
| Friedman, 20% missing | 500 | 3.17 | -5.4 (0.3) better | -4.4 (0.3) better | -0.3 (0.1) | -0.6 (0.1) better | -5.2 (0.3) better | +0.9 (0.1) **worse** | -4.2 (0.7) better | +4.1 (0.2) **worse** | -6.3 (0.3) better | -3.6 (0.4) better |
| linear, 50 features | 500 | 2.9 | -11.4 (0.5) better | -10.3 (0.4) better | -0.4 (0.1) | -0.1 (0.0) | -11.2 (0.5) better | +2.3 (0.4) **worse** | -4.9 (0.7) better | +2.9 (0.4) **worse** | -13.7 (0.5) better | -6.7 (0.7) better |
| automobile | 161 | 0.143 | -0.2 (0.4) | -0.0 (0.8) | +0.5 (0.8) | -0.7 (0.3) | +0.0 (0.4) | +0.6 (0.7) | -11.1 (2.0) better | +3.1 (1.5) | -0.8 (0.5) | -0.7 (0.4) |
| triazine | 149 | 0.119 | +0.5 (0.3) | +3.2 (1.9) | +3.2 (1.9) | +1.1 (0.8) | +0.7 (0.4) | -1.9 (0.7) | -6.1 (2.2) | -3.4 (2.5) | +2.4 (0.7) | +0.8 (0.5) |
| red wine | 1279 | 0.569 | +0.0 (0.1) | +0.4 (0.2) | +0.4 (0.2) | -0.1 (0.0) | +0.2 (0.1) | +0.6 (0.1) **worse** | -5.8 (0.6) better | +0.4 (0.5) | -0.6 (0.1) better | -0.0 (0.1) |
| line, little noise | 200 | 0.647 | -47.1 (1.0) better | -44.7 (0.9) better | -7.7 (0.4) better | -2.2 (0.2) better | -47.1 (1.0) better | -4.3 (0.7) better | -10.0 (1.1) better | +3.2 (1.1) | -42.8 (0.9) better | -37.0 (0.9) better |
| curves, some noise | 500 | 2.29 | -18.4 (0.6) better | -18.5 (0.6) better | -4.0 (0.2) better | -2.1 (0.2) better | -18.1 (0.7) better | -2.3 (0.3) better | -5.5 (0.7) better | +12.0 (0.5) **worse** | -16.1 (0.6) better | -14.8 (0.5) better |
| steps | 500 | 1.1 | -1.8 (0.3) better | -1.7 (0.3) better | -1.5 (0.2) better | -3.7 (0.2) better | -1.7 (0.3) better | +1.6 (0.4) **worse** | -3.2 (0.8) better | -1.5 (0.4) | -3.4 (0.2) better | -2.2 (0.3) better |
| curves, much noise | 500 | 10.4 | +0.3 (0.1) | +1.8 (0.1) **worse** | +1.5 (0.1) **worse** | +0.1 (0.1) | +0.3 (0.2) | +0.2 (0.1) | -1.1 (0.3) | -2.1 (0.2) better | +0.1 (0.0) | +0.3 (0.1) |
| only noise | 200 | 1.04 | -2.4 (0.2) better | -2.9 (0.2) better | +2.4 (0.1) **worse** | +0.3 (0.2) | -2.4 (0.2) better | +0.0 (0.3) | -2.2 (0.9) | -7.2 (0.2) better | -2.4 (0.2) better | -3.1 (0.1) better |

| comparison | better | worse | mean change, % |
|---|---|---|---|
| adaptive_lasso against forest | 7 | 0 | -8.6 |
| lasso against forest | 7 | 2 | -7.8 |
| mallows against forest | 4 | 3 | -0.7 |
| oob_error against forest | 5 | 0 | -0.8 |
| adaptive_lasso against forest, 3000 trees | 7 | 0 | -8.4 |
| adaptive_lasso against line | 3 | 5 | -0.3 |
| adaptive_lasso against two halves | 9 | 0 | -5.1 |
| adaptive_lasso against boosted once | 2 | 4 | +2.1 |
| line against forest | 9 | 0 | -8.3 |
| adaptive_lasso, 100 trees against forest, 100 trees | 7 | 0 | -6.7 |

* **The adaptive lasso helps with smooth signals and little noise, and was never clearly worse than equal weights.** With much noise it mostly chooses equal weights, as it should.
* **But the weights of single trees are not why.** A line through the out-of-bag predictions gives nearly the same: -8.3% on average against -8.6%, and clearly better than the forest on 9 data sets instead of 7. Against this line, the adaptive lasso was better on 3 data sets, by 2 to 4%, and worse on 5, by 1 to 2%.
  A forest draws predictions towards the middle, and both stretch them again. On `only noise` both shrink them to the mean.
* **The plain lasso hurts with much noise**, by 1 to 2%, as the paper says. **So does Mallows' criterion**, also on `only noise`: it has only the training data to judge trees by, and these know them. The paper reports large gains, but for forests with much larger leaves, which we did not repeat.
* **Weights by the errors of the trees change little**: at most 4%, for `steps`, where they were the best of all.
* **Fewer or more trees**: 3000 trees with equal weights do not replace the weights. With 100 trees the weights gain less than with 500.
* **`YARF_boost_once()` is better for smooth signals**, by up to 13%, and worse with much noise.
* **Fitting on out-of-bag predictions is better than dividing the data as in the paper**, on 9 of 12 data sets, as the forest has twice as many observations.
* **On the three real data sets, no method was clearly better than equal weights.** Only the line was, by 0.6% for the red wine.

### What was chosen

| data | mean theta | theta = 0, % of the repetitions | trees with a weight: lasso | mallows |
|---|---|---|---|---|
| Friedman | 0.25 | 0 | 124 | 83 |
| Friedman, noisy | 0.05 | 80 | 76 | 72 |
| Friedman, 20% missing | 0.25 | 0 | 103 | 79 |
| linear, 50 features | 0.25 | 0 | 129 | 79 |
| automobile | 0.07 | 80 | 46 | 44 |
| triazine | 0.07 | 75 | 24 | 31 |
| red wine | 0.06 | 75 | 96 | 90 |
| line, little noise | 0.25 | 0 | 122 | 64 |
| curves, some noise | 0.28 | 0 | 126 | 87 |
| steps | 0.17 | 30 | 86 | 80 |
| curves, much noise | 0.12 | 70 | 45 | 67 |
| only noise | 0.86 | 5 | 3 | 48 |

The cross-validation is on the careful side: an out-of-bag prediction has fewer trees than one for new data, which makes the lasso look worse than it is.

### Is the reported error the true one?

How much larger, in %, is the reported RMSE than that for new data? `reported`: `rmse_oob`, from fits without a part of the data. `choice`: the lowest error of the cross-validation by which the weights are chosen. `forest`: the same for the out-of-bag error of the forest with equal weights. Then the
share of new responses in the intervals of level 90%, and in how many % of the repetitions the comparison that `print()` shows tells rightly whether the weights are better.

| data | method | reported | choice | forest | coverage, % | right, % |
|---|---|---|---|---|---|---|
| Friedman | adaptive_lasso | +2.9 (0.8) | +4.6 (0.7) | +0.9 (0.7) | 91.0 (0.3) | 100 |
| Friedman, noisy | adaptive_lasso | +0.5 (0.8) | -0.5 (0.7) | -0.5 (0.7) | 90.0 (0.4) | 70 |
| Friedman, 20% missing | adaptive_lasso | +3.2 (0.8) | +3.7 (0.8) | +0.9 (0.8) | 90.9 (0.3) | 100 |
| linear, 50 features | adaptive_lasso | +4.1 (0.8) | +6.2 (0.8) | +1.2 (0.6) | 91.3 (0.3) | 100 |
| automobile | adaptive_lasso | +3.5 (3.0) | -4.1 (2.8) | -3.9 (2.6) | 90.8 (1.5) | 55 |
| triazine | adaptive_lasso | +10.0 (6.0) | +6.1 (5.9) | +7.1 (5.8) | 90.9 (1.1) | 70 |
| red wine | adaptive_lasso | +3.8 (1.1) | +1.7 (1.1) | +1.9 (1.1) | 90.8 (0.4) | 65 |
| line, little noise | adaptive_lasso | +6.4 (1.9) | +14.7 (1.4) | +0.5 (1.2) | 91.3 (0.6) | 100 |
| curves, some noise | adaptive_lasso | +3.0 (1.0) | +4.8 (1.0) | -0.4 (0.7) | 90.8 (0.3) | 100 |
| steps | adaptive_lasso | +0.8 (0.8) | +1.3 (0.7) | +0.6 (0.6) | 90.0 (0.3) | 70 |
| curves, much noise | adaptive_lasso | -0.9 (0.9) | -1.5 (0.9) | -1.1 (0.9) | 89.7 (0.4) | 90 |
| only noise | adaptive_lasso | -0.8 (1.2) | -1.8 (1.1) | -0.3 (1.3) | 89.1 (0.6) | 85 |
| Friedman | oob_error | +3.4 (0.8) | +1.0 (0.7) | +0.9 (0.7) | 91.2 (0.3) | 100 |
| Friedman, noisy | oob_error | +0.4 (0.8) | -0.6 (0.7) | -0.5 (0.7) | 89.9 (0.4) | 40 |
| Friedman, 20% missing | oob_error | +2.5 (0.8) | +0.9 (0.8) | +0.9 (0.8) | 90.7 (0.3) | 100 |
| linear, 50 features | oob_error | +2.4 (0.6) | +1.1 (0.6) | +1.2 (0.6) | 90.7 (0.3) | 65 |
| automobile | oob_error | +3.5 (2.8) | -4.1 (2.6) | -3.9 (2.6) | 90.4 (1.5) | 50 |
| triazine | oob_error | +9.1 (6.6) | +4.7 (6.3) | +7.1 (5.8) | 91.4 (1.1) | 40 |
| red wine | oob_error | +3.9 (1.1) | +1.9 (1.1) | +1.9 (1.1) | 90.9 (0.4) | 50 |
| line, little noise | oob_error | +5.6 (1.1) | +1.0 (1.2) | +0.5 (1.2) | 91.7 (0.4) | 95 |
| curves, some noise | oob_error | +2.8 (0.7) | +0.1 (0.7) | -0.4 (0.7) | 91.2 (0.2) | 100 |
| steps | oob_error | +1.2 (0.7) | +0.8 (0.6) | +0.6 (0.6) | 90.1 (0.3) | 100 |
| curves, much noise | oob_error | -0.9 (0.9) | -1.3 (0.9) | -1.1 (0.9) | 89.8 (0.3) | 75 |
| only noise | oob_error | -0.8 (1.4) | -0.7 (1.3) | -0.3 (1.3) | 89.1 (0.6) | 75 |

* **`rmse_oob` is not optimistic beyond chance**, and up to 6% too large where more observations help, as its forests have a fifth fewer. (The errors for `automobile` and `triazine` are off by more, but no more than their standard errors allow.) The intervals keep their level on average.
* **The comparison that `print()` shows was right wherever the difference is large.**

## Classifications

Change of the share of wrong classes in percentage points, and of the Brier score in %.

| data | wrong classes, %, of the forest | oob_error against forest | oob_error against forest, 3000 trees | Brier score: oob_error against forest | Brier score: oob_error against forest, 3000 trees |
|---|---|---|---|---|---|
| Friedman, 2 classes | 16.3 | +0.2 (0.1) | +0.4 (0.1) **worse** | -0.5 (0.3) | -0.2 (0.3) |
| Friedman, 4 classes | 43.4 | +0.0 (0.1) | +0.2 (0.1) | -0.2 (0.0) better | -0.0 (0.1) |
| german credit | 23.7 | -0.1 (0.1) | +0.0 (0.2) | +0.0 (0.0) | +0.2 (0.2) |
| haberman | 27.4 | +0.2 (0.2) | +0.1 (0.3) | +0.7 (0.4) | +0.7 (0.5) |
| ionosphere | 5.9 | -0.1 (0.2) | -0.2 (0.2) | -2.9 (1.1) | -1.8 (1.2) |

Nothing was gained but 0.2% of a Brier score. Take equal weights.

## Time

Times the time of a forest with 500 trees, its own fit included, one thread for each.

| method | time | with honest errors |
|---|---|---|
| forest | 1.0 |  |
| forest, 100 trees | 0.2 |  |
| forest, 3000 trees | 5.7 |  |
| oob_error | 1.2 | 5.8 |
| adaptive_lasso | 2.1 | 10.9 |
| lasso | 1.5 |  |
| mallows | 1.3 |  |
| adaptive_lasso, 100 trees | 0.3 |  |
| line | 1.0 |  |
| two halves | 4.4 |  |
| boosted once | 2.0 |  |

## Advice

For a regression with a smooth signal and a high R^2, first try the line, which costs nothing, and `YARF_boost_once()`. `YARF_weight_trees()` with its default is a safe third, and `print()` shows honestly whether it helps. Leave the plain lasso, Mallows' criterion with small leaves, and weights for classifications.

## Running it

With the YARF of commit `3b8cb97`, and R, YARF and glmnet:

```sh
Rscript benchmarking/weight_trees/compare.R --reps 20 --cores 2 --out fits.csv
Rscript benchmarking/weight_trees/summarize.R --out report fits.csv
```
