# How good are the extreme quantiles of `predict(type = "extreme")`?

Extremal random forests (Gnecco, Terefe and Engelke, 2024, [arXiv:2201.12865](https://arxiv.org/abs/2201.12865)): above the quantile for 0.8 of each row, a generalized Pareto distribution is fitted with the weights of the forest, and gives quantiles beyond the data.
Is this closer to the true quantiles for 0.99, 0.995 and 0.999 than `type = "quantiles"`, and than something simpler?

12 simulations have known quantiles. All have 10 features, uniform between -1 and 1 (Friedman: 0 and 1), and 2000 observations unless another number is given. e is the noise:

| data | response | tail |
|---|---|---|
| scale step, t4 (example 1) | (1 + [x_1 > 0]) e, example 1 of the paper: the mean is 0 everywhere | heavy, shape 1/4 |
| scale and shape (model 1) | the first model of experiment 3 of the paper; the mean is 0, scale and shape depend on two features | heavy, 1/9 to 1/3 |
| mean and scale, t4 (also with n = 500), normal | 5 x_1 + (1.5 + x_1) e | heavy, 1/4; light |
| factor, exponential, Pareto 1/2, uniform | exp(x_1 + x_2 / 2) e | light; so heavy that there is no variance; with an end |
| counts | Poisson, with the mean 3 exp(x_1 + x_2 / 2) | light, many ties |
| same noise, t4 | 5 x_1 + 5 x_2 x_3 + e | the method should not help |
| Friedman (n = 500) | of `../data_sets.R`, normal noise | the method should not help |
| only noise, t4 | e | the method should not help |

Of the real data, automobile and red wine are there too, where the truth is not known, and 161 and 1279 observations say little about such quantiles.

Methods, all with 500 trees: `quantiles`; `extreme`; the same with `nodesize = 40` instead of 5 (`_40`), with `honest = TRUE`, and with other penalties (the number at the end; the default is 1). Two simple baselines:

* `errors`: **one tail for all rows**, fitted once to the out-of-bag errors `y - y_oob` above their quantile for 0.8, and added to the predictions;
* `one_tail`: the quantile for 0.8 of each row, with one tail for all excesses above it (the "unconditional" model of the paper).

`erf_grf` is the method with the forests of the authors, those of grf, which are honest and split where quantiles differ, and with the fit of the tail of YARF and the penalty 0.01. The package erf of the authors was not there to compare with, and neither is their cross-validation of settings.

The error is the root mean squared difference from the true quantile over 500 test observations.

## Two runs

The first run (repetitions 1 to 20) was planned before any result was seen, with the penalty 0.01, which the paper takes, as the default. **It went badly.** For 0.999 `extreme` was better than `quantiles` on 2 simulations and worse on 7, with errors up to 13 times as large, and against `errors` it was 2 and 7.
A few rows, with few excesses, had enormous quantiles. The penalties 1 and `Inf`, which were part of the plan, had none of this. So the default became 1.

A default that is chosen by results looks too good on the same results. So the second run (repetitions 21 to 40) has new data, and its 216 comparisons were fixed before it. Honest forests were added, because `erf_grf` was so much better. **All that follows is from the second run.**

## What came out

20 repetitions on 2027-01-01, YARF 2.0.0, grf 2.6.1. On how many of the 12 simulations is the method better / worse / no difference seen (Holm's correction for 216 comparisons, 5%)?

| method | against | 0.99 | 0.995 | 0.999 |
|---|---|---|---|---|
| `extreme` (default forest) | `quantiles` | 11 / 0 / 1 | 9 / 0 / 3 | 7 / 1 / 4 |
| | `errors` | 7 / 2 / 3 | 6 / 3 / 3 | 5 / 3 / 4 |
| `extreme_40` | `quantiles_40` | 12 / 0 / 0 | 11 / 0 / 1 | 7 / 0 / 5 |
| | `errors` | 8 / 3 / 1 | 8 / 3 / 1 | 6 / 4 / 2 |
| `honest_40` | `honest_quantiles_40` | 11 / 0 / 1 | 12 / 0 / 0 | 9 / 0 / 3 |
| | `errors` | 7 / 3 / 2 | 8 / 2 / 2 | 8 / 3 / 1 |

Change of the error of `extreme_40` in %, with standard errors over the repetitions. **Bold**: better; *italic*: worse; else no difference was seen.

| data | against `quantiles_40`: 0.99 | 0.995 | 0.999 | against `errors`: 0.99 | 0.995 | 0.999 |
|---|---|---|---|---|---|---|
| scale step, t4 (example 1) | **-21** (4) | **-19** (4) | -16 (4) | **-11** (2) | **-9** (2) | -4 (2) |
| scale and shape (model 1) | **-19** (3) | **-16** (2) | +3 (3) | **-26** (2) | **-24** (2) | **-18** (2) |
| mean and scale, t4 | **-45** (2) | **-45** (2) | **-34** (3) | **-31** (2) | **-29** (2) | **-21** (3) |
| mean and scale, t4, n = 500 | **-43** (2) | **-40** (2) | **-24** (3) | **-17** (3) | **-16** (3) | -7 (3) |
| mean and scale, normal | **-70** (0) | **-72** (1) | **-74** (1) | **-51** (1) | **-51** (1) | **-51** (1) |
| factor, exponential | **-17** (4) | -12 (5) | +22 (8) | **-43** (2) | **-40** (2) | **-30** (3) |
| factor, Pareto 1/2 | **-51** (5) | **-44** (6) | +11 (12) | -1 (6) | +7 (6) | *+29* (8) |
| factor, uniform | **-61** (1) | **-59** (1) | **-53** (2) | **-63** (1) | **-59** (1) | **-51** (1) |
| counts | **-37** (2) | **-47** (2) | **-61** (1) | **-24** (1) | **-31** (2) | **-45** (2) |
| same noise, t4 | **-31** (1) | **-34** (1) | **-27** (2) | *+21* (1) | *+25* (1) | *+54* (2) |
| Friedman | **-40** (1) | **-43** (1) | **-47** (1) | *+23* (1) | *+20* (1) | *+17* (2) |
| only noise, t4 | **-27** (5) | **-30** (5) | -20 (6) | *+146* (11) | *+173* (19) | *+150* (27) |

The error averaged over the simulations, against `extreme_40`, in %. Without a verdict:

| method | 0.99 | 0.995 | 0.999 |
|---|---|---|---|
| `quantiles` | +65 (2) | +63 (2) | +45 (2) |
| `extreme`, `nodesize = 5` | +7 (1) | +7 (1) | +7 (1) |
| the same, penalty 0.01 | +8 (1) | +25 (2) | +166 (15) |
| `nodesize = 40`, no penalty | +7 (1) | +20 (3) | +86 (10) |
| the same, penalty 0.01 | +4 (1) | +12 (1) | +51 (4) |
| the same, penalty `Inf`: one shape | +5 (0) | +7 (0) | +8 (1) |
| `honest_40` | +1 (1) | +1 (1) | -1 (1) |
| `errors` | +20 (1) | +17 (1) | +10 (1) |
| `one_tail` | +5 (1) | +4 (1) | +2 (1) |
| `erf_grf` | -35 (1) | -32 (1) | -24 (1) |

* **Beyond 0.99, do not take `type = "quantiles"`.** It can only give responses that it has seen. The mean difference was mostly above 0 for 0.99, as leaves also have observations with a higher mean, and for 0.999 of the heaviest tail below.
* **If the noise is the same everywhere, take one tail for the out-of-bag errors.** It is five lines of R (see `errors` in `compare.R`), and the local tails were 17 to 173% worse. Plot `abs(mod$residuals)` against `mod$y_oob` to see whether the noise differs.
* **If it differs, `type = "extreme"` was better** than that, by 11 to 63% for 0.99, except for the tail with the shape 1/2.
* **Most of the gain is the quantile for 0.8 and not the local tail.** `one_tail` was only 2 to 5% worse on average. The local tail pays where the scale grows with the mean and the tail is light (25 to 37% better for normal, exponential and uniform noise and counts), not much with heavy tails (3% worse to 13% better), and not with the shape 1/2.
* **A shape for each row hardly pays.** One shape with local scales was 5 to 8% worse, and shapes with less of a penalty were much worse for 0.999.
* **`nodesize = 40` was 7% better than 5.** With `honest = TRUE`, the errors were the same on average: much lower where only the noise depends on the features, or nothing does, and much higher where the mean does.
* **Light tails come out too heavy** for 0.999: with exponential noise by 4.3 on average, where a plain tail for each row without a penalty was off by 1.4. This is the price of the penalty where the thresholds are not exact: the excesses then have several scales, so together they look like a heavy tail.

### Why are the forests of grf so much better?

`erf_grf` had errors a quarter to a third lower than `extreme_40`. This question came after the results, so there is no verdict here, but the changes are large. grf tries all of up to 24 features at each split, and YARF a third of them, of which most are noise in these data. With `mtry` = all 10 features:

| against `extreme_40`, in % | 0.99 | 0.995 | 0.999 |
|---|---|---|---|
| `mtry` = all | +2 (1) | +2 (1) | +2 (1) |
| `honest = TRUE` | +1 (1) | +1 (1) | -1 (1) |
| **both** | -29 (1) | -26 (1) | -22 (1) |
| `erf_grf` | -35 (1) | -32 (1) | -24 (1) |

So the two together, and neither alone, explain most of it. Honest leaves do not single out large responses, and need an `mtry` with which the splits find the features. With both, the change for 0.99 was:

| data | against `errors` | against `erf_grf` |
|---|---|---|
| scale step, t4 (example 1) | -33 (3) | +133 (5) |
| scale and shape (model 1) | -41 (1) | +62 (3) |
| mean and scale, t4 | -67 (6) | +3 (4) |
| mean and scale, t4, n = 500 | -59 (7) | -15 (4) |
| mean and scale, normal | -78 (6) | -3 (3) |
| factor, exponential | -53 (4) | +3 (4) |
| factor, Pareto 1/2 | -35 (5) | +2 (4) |
| factor, uniform | -60 (3) | +2 (2) |
| counts | -33 (3) | -9 (1) |
| same noise, t4 | +29 (1) | 0 (0) |
| Friedman | +66 (1) | -5 (1) |
| only noise, t4 | -8 (3) | -2 (2) |

What is left are the two simulations whose mean is the same everywhere. Splits on the mean find little there, and those of grf on quantiles find the features.

* **Try `honest = TRUE, mtry = ncol(X), nodesize = 40`** if the noise depends on the features. These are results for 10 features, of which none to five matter; with many features that matter a smaller `mtry` may be better. Predictions of the mean get worse with honest trees on most data, so this is a second forest, for the quantiles only.

Real data: the average quantile loss for 0.99 was 0.0165 for red wine with `extreme_40`, 0.0154 with `quantiles_40` and 0.0168 with `errors`; and for automobile 0.0042, 0.0067 and 0.0048. Red wine has six different responses, which no Pareto distribution describes.

## Time

One thread, 500 trees, 10 features, medians of 3 calls, in seconds:

| observations | nodesize | fit | quantiles, 1000 rows | extreme, 1 row | extreme, 1000 rows |
|---|---|---|---|---|---|
| 1000 | 5 | 0.6 | 0.11 | 0.07 | 0.37 |
| 1000 | 40 | 0.7 | 0.16 | 0.08 | 0.74 |
| 5000 | 5 | 3.5 | 0.17 | 0.59 | 1.12 |
| 5000 | 40 | 1.6 | 0.2 | 0.62 | 1.86 |
| 20000 | 5 | 16.4 | 0.31 | 3.58 | 4.47 |
| 20000 | 40 | 9.1 | 0.34 | 4.19 | 6.61 |

A call first needs the thresholds of all training data, so one row takes long and many rows not much longer: predict all rows in one call.

## Running it

`.github/workflows/extreme_quantiles-benchmark.yaml` runs it by hand for any branch, tag or commit of the package that has `type = "extreme"`. Or here, with R and YARF, and grf if it is to be compared:

```sh
Rscript compare.R --reps 21:40 --cores 2 --out fits.csv
Rscript summarize.R --out report fits.csv
Rscript cost.R
```

20 repetitions take about 50 minutes of processor time with `--part planned`. `--part later` is the question on grf. `--data "Friedman;counts"` chooses. The report has the errors and mean differences of all methods on all data.
