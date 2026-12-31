# What do honest trees cost, and what do they give?

With `honest = TRUE`, one half of the sample of each tree chooses its splits, and the other half estimates its leaves (Wager and Athey, 2018, procedure 1). So no response both attracts a split and is then averaged where it did. This should take a bias away and make intervals for the true mean possible.
But each tree sees fewer observations. `compare.R` measures both sides. The designs were fixed before any result was seen; only the sizes of the simulations were made smaller after a trial of the time, without looking at the results.

**Accuracy**: the error for test data on all 21 data sets of `../data_sets.R`, with the same splits and seeds as in `../settings`, 500 trees each:

| | |
|---|---|
| `default` | the default forest: bootstrap samples |
| `half` | `replace = FALSE, sample_fraction = 0.5`: ordinary trees with as many observations as those of `honest` |
| `honest` | `honest = TRUE`: half of the observations, a quarter for the splits and a quarter for the leaves |
| `honest_80` | `honest = TRUE, sample_fraction = 0.8` |
| `honest_mtry` | `honest = TRUE` with the other defaults of grf: `mtry` at least 20 (or all features) and `nodesize = 6`, which is its `min.node.size = 5`: grf splits nodes with *more* than so many observations. It also gets the same columns for factors as grf |
| `grf` | `regression_forest()` or `probability_forest()` of the package grf, with its defaults |
| `grf_keep` | the same with `honesty.prune.leaves = FALSE`: trees with an empty leaf for an observation do not count for it, instead of removing empty leaves |

**Truth**: four simulations whose true mean, or probability, is known at 40 fixed points, with 150, 600 and 2,400 training observations and twice as many trees (at least 1,000). `half_mtry` and `honest_mtry` try all features, as there are at most 10.

* `smooth`: the product of two steps of a sigmoid function (equation 28 of Wager and Athey), three features of noise, noise with standard deviation 1;
* `Friedman`: the Friedman function with five features of noise, noise with standard deviation 2;
* `outliers`: nothing depends on the 10 features, but 5% of the responses are 2 higher (appendix B of Wager and Athey);
* `classes`: a probability that depends on two of five features.

## What came out

### Accuracy: honest trees are worse for predictions

The results are from two runs on 2026-12-31 with the same data and seeds. In the first one, honest trees did not split nodes without a gain (see "Nodes with a single class" below), and `honest_mtry` had other settings than grf: `nodesize = 5`, or the default in the simulations, and other columns for factors. The second run has what this changed:
`honest_mtry` everywhere, and `honest` and `honest_80` on all real data, for classes and in `classes`. All other forests are bit-identical, which one repetition confirmed, and so are honest ones where no two responses are equal.

20 repetitions, YARF 2.0.0, grf 2.6.1. 100 times the logarithm of the ratio of the errors for test data (the root mean squared error of regressions, the Brier score of classifications), so about the difference in %. Above 0, the first of the two is worse. In brackets: standard errors over the
repetitions, or over the data sets in the last rows. *: clear after Holm's correction for all 126 comparisons (5%).

| data | n | honest / half | honest / default | honest_80 / default | honest_mtry / default | grf / honest_mtry | grf_keep / grf |
|---|---|---|---|---|---|---|---|
| Friedman | 500 | +18.3 (0.3)* | +21.1 (0.3)* | +13.8 (0.2)* | +13.8 (0.4)* | +0.4 (0.1)* | -0.2 (0.0)* |
| Friedman, noisy | 500 | +5.5 (0.2)* | +5.6 (0.2)* | +3.7 (0.1)* | +4.4 (0.2)* | +0.1 (0.1) | -0.1 (0.0)* |
| Friedman, 20% missing | 500 | +12.5 (0.2)* | +13.3 (0.2)* | +8.9 (0.1)* | +9.4 (0.2)* | +0.3 (0.1)* | -0.1 (0.0)* |
| linear, 50 features | 500 | +13.3 (0.2)* | +13.6 (0.2)* | +11.0 (0.2)* | +13.4 (0.2)* | -0.1 (0.1) | +0.0 (0.0) |
| Friedman, 2 classes | 500 | +15.4 (0.3)* | +16.0 (0.3)* | +10.6 (0.3)* | +13.3 (0.4)* | +0.2 (0.1) | +0.6 (0.0)* |
| Friedman, 4 classes | 500 | +6.7 (0.2)* | +6.7 (0.2)* | +3.9 (0.1)* | +4.2 (0.2)* | +0.4 (0.1)* | +0.1 (0.0)* |
| automobile | 161 | +19.3 (1.4)* | +23.7 (1.6)* | +13.1 (1.0)* | +22.8 (1.3)* | -0.1 (0.4) | -1.1 (0.2)* |
| triazine | 149 | +11.6 (1.9)* | +11.7 (2.5)* | +7.9 (2.0)* | +11.8 (2.4)* | -0.5 (0.2) | -0.5 (0.1)* |
| red wine | 1279 | +7.9 (0.3)* | +9.5 (0.4)* | +7.1 (0.4)* | +9.3 (0.4)* | +0.2 (0.1) | -0.1 (0.0)* |
| australian credit | 552 | +5.3 (1.0)* | +5.3 (1.1)* | +2.9 (0.9) | +2.6 (1.1) | +0.4 (0.3) | -0.1 (0.0) |
| breast cancer | 559 | +3.1 (2.4) | +3.6 (2.3) | +2.2 (2.1) | +15.5 (2.6)* | -0.7 (0.7) | +0.7 (0.1)* |
| german credit | 800 | +5.3 (0.7)* | +5.0 (0.6)* | +3.6 (0.5)* | +4.2 (0.6)* | +0.3 (0.2) | -0.1 (0.0) |
| haberman | 245 | -5.1 (1.2)* | -7.1 (1.3)* | -5.7 (1.1)* | -8.1 (1.5)* | +0.1 (0.2) | +0.1 (0.1) |
| ionosphere | 281 | +30.6 (2.6)* | +33.3 (2.9)* | +18.2 (2.1)* | +30.8 (2.8)* | +2.7 (1.0) | +0.7 (0.5) |
| liver | 466 | -0.3 (0.8) | +0.1 (0.9) | -0.9 (0.8) | +1.3 (1.0) | -0.1 (0.2) | +0.1 (0.1) |
| musk | 381 | +36.1 (1.6)* | +43.4 (1.7)* | +29.5 (1.2)* | +47.1 (1.7)* | +2.8 (0.3)* | -0.4 (0.1)* |
| parkinsons | 156 | +33.1 (3.2)* | +39.2 (3.5)* | +24.9 (2.4)* | +45.2 (3.5)* | -0.3 (0.6) | +0.0 (0.4) |
| sonar | 166 | +28.8 (1.4)* | +31.4 (1.4)* | +23.2 (1.1)* | +33.6 (1.4)* | +0.5 (0.6) | -0.0 (0.1) |
| tic | 766 | +54.3 (0.9)* | +66.6 (0.9)* | +41.0 (0.9)* | -2.1 (1.6) | +5.7 (0.7)* | -0.1 (0.1) |
| transfusion | 598 | -8.3 (0.9)* | -11.5 (1.2)* | -10.1 (1.1)* | -12.4 (1.4)* | +0.2 (0.2) | +0.1 (0.0) |
| voting | 348 | +17.8 (3.3)* | +19.3 (4.2)* | +10.7 (3.1) | +8.5 (6.1) | +0.7 (0.8) | +0.2 (0.3) |
| **mean, regressions** |  | +12.6 (1.9) | +14.1 (2.4) | +9.4 (1.3) | +12.1 (2.1) | +0.0 (0.1) | -0.3 (0.2) |
| **mean, classifications** |  | +15.9 (4.9) | +18.0 (5.9) | +11.0 (3.9) | +13.1 (5.1) | +0.9 (0.5) | +0.1 (0.1) |

* **Against the default forest, errors rise by 14% (standard error 2) for regressions and 18% (6) for classifications**, and nearly as much against ordinary trees with the same number of observations. So the cost is that of halving, not of drawing without replacement. 17.9% of the test observations were
  misclassified on average, and 16.3% by the default. Larger samples (`honest_80`) make up a third of it.
* **The exceptions have hardly any signal**: haberman and transfusion, where honest trees are 7 and 12% better, and liver, with no clear difference. There, ordinary trees with `nodesize = 1` probably fit mostly noise. A larger `nodesize`, which was not tried here, may help them as much.
* **YARF and grf agree.** With the same settings, regressions differ by 0.0% (0.1). For classifications YARF is 0.9% (0.5) better, most on tic, musk and ionosphere. grf limits how unequal every split may be and draws the number of features, which costs about as much there: see below.
* **Removing empty leaves or skipping such trees makes no difference**: 0.3% (0.2) in favor of skipping for regressions, 0.1% (0.1) against it for classifications. YARF removes them, as grf does by default: all trees count for every observation then.

### Truth: less variance and no bias from outliers, but no valid intervals by themselves

25 repetitions. *bias*: the root mean square over the points of the mean prediction minus the truth. *sd*: how much the prediction varies over the training data. *se*: the root mean square of `se.fit`. *Covered*: how often the prediction plus or minus 1.96 `se.fit` has the truth, or the mean prediction, in it, which should be
95%. The standard errors of the first are 1 to 4 points. *no se*: how often the estimated variance is negative; these are left out of the columns before, which look a little better for it. grf takes out the noise of the trees in another way, which cannot be negative. The report of `summarize.R` has `half` and the corners too.

| data | n | method | rmse | bias | sd | se | truth covered, % | mean covered, % | no se, % |
|---|---|---|---|---|---|---|---|---|---|
| smooth | 150 | default | 0.504 | 0.372 | 0.340 | 0.251 | 56 (2) | 81 | 5 |
|  |  | honest | 0.579 | 0.552 | 0.173 | 0.180 | 26 (2) | 91 | 5 |
|  |  | half_mtry | 0.424 | 0.059 | 0.420 | 0.483 | 93 (1) | 95 | 0 |
|  |  | honest_mtry | 0.366 | 0.281 | 0.235 | 0.240 | 75 (3) | 93 | 0 |
|  |  | grf | 0.377 | 0.304 | 0.223 | 0.246 | 71 (3) | 94 | 0 |
| smooth | 600 | default | 0.384 | 0.262 | 0.281 | 0.241 | 70 (3) | 82 | 19 |
|  |  | honest | 0.387 | 0.362 | 0.136 | 0.166 | 49 (2) | 92 | 22 |
|  |  | half_mtry | 0.386 | 0.025 | 0.385 | 0.421 | 92 (1) | 93 | 0 |
|  |  | honest_mtry | 0.207 | 0.113 | 0.173 | 0.180 | 86 (2) | 90 | 2 |
|  |  | grf | 0.209 | 0.127 | 0.166 | 0.186 | 86 (2) | 92 | 0 |
| smooth | 2400 | default | 0.298 | 0.184 | 0.233 | 0.188 | 74 (2) | 83 | 8 |
|  |  | honest | 0.267 | 0.244 | 0.107 | 0.117 | 59 (2) | 90 | 14 |
|  |  | half_mtry | 0.329 | 0.038 | 0.327 | 0.359 | 95 (1) | 95 | 0 |
|  |  | honest_mtry | 0.137 | 0.060 | 0.123 | 0.127 | 89 (1) | 93 | 2 |
|  |  | grf | 0.137 | 0.065 | 0.120 | 0.130 | 91 (1) | 94 | 0 |
| Friedman | 150 | default | 3.230 | 3.048 | 1.070 | 0.853 | 39 (1) | 81 | 5 |
|  |  | honest | 4.068 | 4.005 | 0.713 | 0.703 | 23 (1) | 89 | 4 |
|  |  | half_mtry | 3.003 | 2.665 | 1.384 | 1.567 | 69 (1) | 95 | 0 |
|  |  | honest_mtry | 3.813 | 3.698 | 0.926 | 0.947 | 35 (1) | 92 | 0 |
|  |  | grf | 3.819 | 3.710 | 0.905 | 1.003 | 37 (1) | 94 | 0 |
| Friedman | 600 | default | 2.470 | 2.362 | 0.725 | 0.748 | 46 (1) | 87 | 21 |
|  |  | honest | 3.099 | 3.061 | 0.482 | 0.643 | 29 (2) | 92 | 23 |
|  |  | half_mtry | 2.214 | 1.989 | 0.973 | 1.175 | 68 (1) | 95 | 0 |
|  |  | honest_mtry | 2.729 | 2.651 | 0.645 | 0.720 | 39 (1) | 92 | 3 |
|  |  | grf | 2.735 | 2.660 | 0.637 | 0.791 | 41 (1) | 95 | 0 |
| Friedman | 2400 | default | 1.988 | 1.895 | 0.602 | 0.521 | 39 (1) | 84 | 14 |
|  |  | honest | 2.454 | 2.422 | 0.395 | 0.442 | 27 (1) | 92 | 13 |
|  |  | half_mtry | 1.767 | 1.555 | 0.839 | 0.967 | 76 (1) | 95 | 0 |
|  |  | honest_mtry | 2.162 | 2.094 | 0.538 | 0.553 | 36 (1) | 93 | 0 |
|  |  | grf | 2.162 | 2.098 | 0.521 | 0.586 | 38 (1) | 94 | 0 |
| outliers | 150 | default | 0.281 | 0.219 | 0.175 | 0.115 | 59 (3) | 68 | 12 |
|  |  | honest | 0.064 | 0.011 | 0.063 | 0.059 | 86 (3) | 82 | 9 |
|  |  | half_mtry | 0.363 | 0.285 | 0.225 | 0.233 | 67 (3) | 75 | 0 |
|  |  | honest_mtry | 0.067 | 0.012 | 0.066 | 0.067 | 86 (4) | 83 | 9 |
|  |  | grf | 0.063 | 0.012 | 0.062 | 0.072 | 89 (3) | 86 | 0 |
| outliers | 600 | default | 0.279 | 0.250 | 0.124 | 0.109 | 65 (2) | 81 | 28 |
|  |  | honest | 0.034 | 0.006 | 0.033 | 0.051 | 92 (2) | 94 | 33 |
|  |  | half_mtry | 0.374 | 0.342 | 0.152 | 0.188 | 71 (2) | 83 | 9 |
|  |  | honest_mtry | 0.036 | 0.005 | 0.036 | 0.053 | 91 (2) | 93 | 29 |
|  |  | grf | 0.035 | 0.005 | 0.034 | 0.054 | 95 (2) | 96 | 0 |
| outliers | 2400 | default | 0.305 | 0.288 | 0.102 | 0.087 | 68 (2) | 83 | 24 |
|  |  | honest | 0.026 | 0.000 | 0.027 | 0.037 | 93 (1) | 93 | 33 |
|  |  | half_mtry | 0.407 | 0.388 | 0.124 | 0.151 | 76 (1) | 89 | 8 |
|  |  | honest_mtry | 0.032 | 0.000 | 0.032 | 0.043 | 94 (2) | 94 | 27 |
|  |  | grf | 0.022 | 0.002 | 0.022 | 0.037 | 98 (1) | 99 | 0 |
| classes | 150 | default | 0.171 | 0.103 | 0.136 | 0.105 | 72 (1) | 80 | 4 |
|  |  | honest | 0.164 | 0.144 | 0.078 | 0.081 | 52 (2) | 91 | 3 |
|  |  | half_mtry | 0.174 | 0.089 | 0.149 | 0.177 | 90 (1) | 88 | 1 |
|  |  | honest_mtry | 0.160 | 0.136 | 0.084 | 0.091 | 60 (2) | 91 | 1 |
|  |  | grf | 0.163 | 0.142 | 0.080 | 0.095 | 61 (2) | 93 | 0 |
| classes | 600 | default | 0.143 | 0.086 | 0.114 | 0.093 | 73 (2) | 80 | 15 |
|  |  | honest | 0.107 | 0.088 | 0.062 | 0.071 | 69 (2) | 90 | 18 |
|  |  | half_mtry | 0.153 | 0.088 | 0.126 | 0.154 | 88 (1) | 88 | 2 |
|  |  | honest_mtry | 0.096 | 0.072 | 0.064 | 0.071 | 76 (1) | 91 | 6 |
|  |  | grf | 0.098 | 0.077 | 0.062 | 0.074 | 78 (2) | 94 | 0 |
| classes | 2400 | default | 0.133 | 0.085 | 0.102 | 0.077 | 72 (1) | 80 | 8 |
|  |  | honest | 0.074 | 0.054 | 0.051 | 0.055 | 79 (2) | 92 | 11 |
|  |  | half_mtry | 0.151 | 0.097 | 0.115 | 0.135 | 88 (1) | 90 | 2 |
|  |  | honest_mtry | 0.066 | 0.040 | 0.053 | 0.055 | 85 (1) | 92 | 3 |
|  |  | grf | 0.065 | 0.042 | 0.049 | 0.055 | 84 (1) | 93 | 0 |

* **`outliers`: this is what honesty is for.** An ordinary tree cuts off the outliers and then predicts that they are common there. Its bias is 0.2 to 0.4, where the truth is 0.1 and all else is noise, and *more data do not help*. Honest trees have nearly no bias, and their error is a quarter of that of the default forest for n = 150 and a tenth for n = 2,400.
* **Honest trees vary less, and their standard errors are about right.** The mean prediction is covered in 89 to 94% of the cases (82% in `outliers` with n = 150), against 68 to 87% for the default forest, whose bootstrap samples make them too small.
* **But the truth is covered only where the bias is small.** With `mtry` for all features, coverage in `smooth` rises from 75 to 89% as n grows, as the theory says, and in `classes` from 60 to 85%. In `Friedman`, with 10 features, it stays at 35 to 40%: leaves are too wide to follow such a function, and honest trees have
  *wider* ones, as they are grown from fewer observations. Their bias is larger than that of ordinary trees, and their standard errors are smaller, so the intervals miss more often. Coverage of ordinary trees with all features tried (`half_mtry`) is higher in most cases, 67 to 95%, but only since they vary so much more: their errors are 2 to 12 times as large
  in `smooth` and `outliers` for n = 2,400. In `Friedman`, they have the smaller errors, too.
* **The default `mtry` is a bad choice here.** A third of 5 or 10 features is 1 or 3, so most splits are on features of noise, and the bias is large. `mtry = "all"` halved it or more in `smooth`. grf tries at least 20 features for this reason.
* grf has the same bias, spread and error, and its intervals hold the truth as often: in `classes`, 0.6 (1.7), 2.1 (1.6) and -0.9 (1.0) points more than `honest_mtry` for n = 150, 600 and 2,400.

### Nodes with a single class, or without a gain

In an ordinary tree, a node whose observations are all of one class is a leaf, and nothing is lost by that. In an honest tree, **the estimating half of such a node can have both classes**, so the leaf is wider than `nodesize` asks for, which adds bias.
The first version of honest trees stopped there, and the probabilities of grf, which goes on, were better. Now YARF goes on, too: it cuts off the lowest values of a feature that was drawn, at least 5% of the observations. The same splits and seeds before and after, both with the settings and columns of grf
(20 repetitions, and 25 for the coverage; in brackets: standard errors over the data sets, or the repetitions):

| | before | now |
|---|---|---|
| Brier score of YARF against grf, 14 classifications | +3.0% (0.8) | -0.9% (0.5) |
| error for red wine, whose responses are whole numbers, against grf | +0.8% (0.1) | -0.2% (0.1) |
| truth covered in `classes`, n = 150 (grf: 61%) | 48% (2) | 60% (2) |
| n = 600 (grf: 78%) | 60% (1) | 76% (1) |
| n = 2,400 (grf: 84%) | 70% (1) | 85% (1) |

**What else differs from grf** was measured before the change, with switches in an experimental copy of YARF. Each row adds one difference to those before it, until YARF does what grf does (coverage here with 50 repetitions, and 25 for n = 2,400):

| step | Brier score, % | truth covered, points: n = 150 | n = 600 | n = 2,400 |
|---|---|---|---|---|
| **nodes with a single class are split** | **4.3 (1.0) better** | **+11.7 (1.0)** | **+19.7 (1.0)** | **+16.5 (1.3)** |
| every split leaves at least 5% on each side (`alpha`), the number of features is drawn, and splits are at an observed value | 1.3 worse | -5.3 (1.0) | -5.8 (1.0) | -2.5 (0.9) |
| the standard error of grf | | +5.3 (1.2) | +3.9 (1.2) | +0.8 (1.0) |
| not explained | 0.0 (0.1) | | | |

* The standard errors of grf are larger than the true spread, by 20% for n = 150 and 12% for n = 2,400, and those of YARF by 10 and 4%. With the infinitesimal jackknife that YARF uses, the trees of grf gave the coverage of those of YARF. So this is no advantage.
* **Ordinary forests gain nothing** from such splits: 0.1% (0.1) with `nodesize = 1`, 0.0% (0.1) with 6. Both daughters predict the same there.
* A split of such a node has no best place. Splits near the middle were no better than those at the end: the Brier score was 1.2% (0.5) worse, and coverage 4 to 6 points lower.
* The rule is for all nodes where no split has a gain, not only for those with equal responses, as the reason is the same. For the Gini impurity the others are so rare that they made no difference. With `split_rule = "absolute"` or `"rank"` there are more of them.

## Advice

* **For the best predictions, do not use `honest = TRUE`.** If the data are very noisy, tune `nodesize` with `YARF_tune()` first.
* **Use it if the mean itself is the question**: outliers or heavy noise that trees could chase, statements about `fit` with a standard error, and as the base of estimates of effects. Then set `mtry = "all"` with up to some 20 features, use at least twice as many trees as observations, and have thousands of observations for few features that matter.
* **Do not call `fit` plus and minus two `se.fit` a 95% confidence interval for the truth**, honest or not, unless you know that the function is smooth and depends on few features. For new responses, there is `interval = `.

## Running it

`.github/workflows/honest-benchmark.yaml` runs it by hand for any branch, tag or commit of the package that has honest trees. Or here, with R and YARF (and grf, which is left out if it is not installed):

```sh
Rscript compare.R --design accuracy --reps 20 --cores 5 --out accuracy.csv
Rscript compare.R --design truth --reps 25 --cores 5 --out truth.csv
Rscript summarize.R --out report accuracy.csv truth.csv
```

`--data "Friedman;sonar"` chooses the data and `--methods "honest;grf"` the forests. It ran on the state before the row numbers of growing trees were moved into arrays, which changes no forest. Both take a while: with 5 processors, expect the first in less than half an hour and the second in an hour.
