# Do the errors of similar observations give better intervals and predictions?

`predict(interval = "local")` and `predict(type = "local_error")` weight the out-of-bag error of each training observation by how often it is out of bag in the same leaf as the new row (Lu and Hardin, 2021, section 4). Three questions:

1. Are the intervals of level 0.9 better than those of `interval = "oob"`, `interval = "conformal"` and `type = "quantiles"` from the same forest?
2. Are predictions better without the bias, `fit - bias`? The paper compares this with a second forest for the errors, which is `YARF_boost_once()`.
3. Does the mean squared error of a row say more than that of the whole forest?

The data are the 7 regressions of `../data_sets.R`, with the training and test data of `../settings`, and 8 simulations with known truth, the first five of them those of `../oob_intervals`. In `two sizes of noise` and `growing noise`, the noise depends on x_6, on which the mean does not. In `noise with the mean` it depends
on x_4, which also moves the mean. `step` is from the paper. In `same noise`, `Friedman, noisy` and `pure noise` the method should not help the intervals. Three simulations also have 100 and 2000 observations, and a `nodesize` of 20. The seeds, splits and csv columns are those of the other benchmarks of intervals, so the files can be joined.
Methods, data and comparisons were fixed before any result was seen.

## What came out

20 repetitions on 2026-12-31, YARF 2.0.0. In brackets: standard errors over the repetitions. Changes are in %, below 0 is better. "better" and "worse" take into account all comparisons of a table (Holm's correction, 5%).

The means over the 7 data sets, with changes against `oob`. `baseline` are the quantiles of `mod$residuals` in R, the common method of all benchmarks of intervals:

| intervals | coverage, % | of a data set | width | interval score |
|---|---|---|---|---|
| oob | 89.9 (0.3) | 87 to 90 | +0.0 (0.0) | +0.0 (0.0) |
| conformal | 90.4 (0.3) | 90 to 91 | +0.6 (0.2) | +0.7 (0.4) |
| quantiles | 92.1 (0.3) | 83 to 98 | +8.4 (0.4) | +2.0 (0.7) |
| local | 90.0 (0.3) | 86 to 93 | -5.3 (0.4) | -5.0 (0.4) |
| baseline | 89.6 (0.3) | 87 to 90 | -0.7 (0.1) | -0.0 (0.0) |

The change of the interval score, (upr - lwr) + 2 / 0.1 * (distance outside of the interval), by `local`:

| data | against oob | against quantiles | against conformal |
|---|---|---|---|
| Friedman | -13.3 (0.4) better | -37.0 (0.8) better | -13.4 (0.4) better |
| Friedman, noisy | +1.2 (0.2) **worse** | -3.2 (0.2) better | +1.4 (0.2) **worse** |
| Friedman, 20% missing | -5.6 (0.2) better | -14.6 (0.4) better | -5.6 (0.2) better |
| linear, 50 features | -5.6 (0.2) better | -12.1 (0.4) better | -5.4 (0.2) better |
| automobile | -2.2 (2.8)  | -10.3 (3.1) better | -2.3 (2.6)  |
| triazine | -3.1 (2.3)  | +16.1 (3.1) **worse** | -8.0 (2.9)  |
| red wine | -6.4 (0.8) better | +12.1 (0.9) **worse** | -6.2 (0.8) better |
| same noise | -2.5 (0.3) better | -10.9 (0.3) better | -2.3 (0.3) better |
| two sizes of noise | -3.9 (0.3) better | -5.8 (0.3) better | -3.8 (0.3) better |
| growing noise | -4.5 (0.2) better | -6.9 (0.2) better | -4.3 (0.2) better |
| skewed noise | -1.2 (0.3) better | -11.8 (0.3) better | -3.3 (0.5) better |
| heavy tails | +0.6 (0.3)  | -7.8 (0.4) better | +0.7 (0.3)  |
| noise with the mean | -14.8 (0.4) better | -10.8 (0.4) better | -14.9 (0.3) better |
| step | -5.8 (0.3) better | -33.5 (1.0) better | -5.7 (0.3) better |
| pure noise | +2.0 (0.1) **worse** | +0.0 (0.1)  | +2.2 (0.2) **worse** |

Coverage in % where the feature that matters is below and above 0.5 (x_6, x_4 for `noise with the mean`, x_1 for the last two):

| data | n | nodesize | local | oob | quantiles | interval score of local against oob |
|---|---|---|---|---|---|---|
| same noise | 500 | default | 90 / 90 | 89 / 89 | 94 / 94 | -2.5 (0.3) |
| two sizes of noise | 500 | default | 99 / 82 | 100 / 81 | 99 / 86 | -3.9 (0.3) |
| growing noise | 500 | default | 97 / 84 | 98 / 82 | 98 / 89 | -4.5 (0.2) |
| skewed noise | 500 | default | 91 / 91 | 90 / 90 | 94 / 94 | -1.2 (0.3) |
| heavy tails | 500 | default | 89 / 89 | 90 / 90 | 93 / 93 | +0.6 (0.3) |
| noise with the mean | 500 | default | 97 / 86 | 100 / 80 | 98 / 89 | -14.8 (0.4) |
| step | 500 | default | 89 / 90 | 90 / 90 | 91 / 92 | -5.8 (0.3) |
| pure noise | 500 | default | 89 / 89 | 90 / 90 | 88 / 89 | +2.0 (0.1) |
| two sizes of noise | 100 | 5 | 97 / 82 | 98 / 81 | 97 / 86 | -2.2 (0.4) |
| two sizes of noise | 2000 | 5 | 99 / 82 | 100 / 79 | 100 / 86 | -5.2 (0.2) |
| noise with the mean | 100 | 5 | 96 / 83 | 98 / 79 | 95 / 85 | -6.5 (0.7) |
| noise with the mean | 2000 | 5 | 96 / 87 | 100 / 80 | 98 / 90 | -21.0 (0.4) |

The mean squared error of the predictions, against those of the forest:

| data | without the bias | YARF_boost_once() |
|---|---|---|
| Friedman | -34.9 (0.7) better | -59.1 (0.7) better |
| Friedman, noisy | -1.7 (0.2) better | -1.0 (0.4)  |
| Friedman, 20% missing | -12.4 (0.4) better | -18.9 (0.5) better |
| linear, 50 features | -13.5 (0.3) better | -28.6 (0.3) better |
| automobile | -6.4 (1.4) better | -6.5 (2.9)  |
| triazine | +4.4 (2.4)  | +8.0 (5.1)  |
| red wine | -2.0 (0.4) better | -0.8 (1.0)  |
| same noise | -8.8 (0.3) better | -12.7 (0.4) better |
| two sizes of noise | -6.0 (0.3) better | -7.7 (0.4) better |
| growing noise | -5.6 (0.2) better | -7.8 (0.3) better |
| skewed noise | -8.8 (0.3) better | -11.0 (0.6) better |
| heavy tails | -6.4 (0.4) better | -8.1 (0.8) better |
| noise with the mean | -5.8 (0.3) better | -6.3 (0.4) better |
| step | -14.0 (0.5) better | -11.1 (0.6) better |
| pure noise | +1.7 (0.1) **worse** | +7.0 (0.2) **worse** |

The mean squared distance of the predictions to the true mean:

| data | forest | without the bias | YARF_boost_once() |
|---|---|---|---|
| same noise | 4.4 | 3.25 | 2.8 |
| two sizes of noise | 4.72 | 3.71 | 3.43 |
| growing noise | 4.49 | 3.6 | 3.26 |
| skewed noise | 4.39 | 3.27 | 3 |
| heavy tails | 4.48 | 3.5 | 3.25 |
| noise with the mean | 4.48 | 3.48 | 3.38 |
| step | 0.435 | 0.249 | 0.287 |
| pure noise | 0.0463 | 0.0639 | 0.122 |

The size of the errors: the score log(s) + e^2 / s of the estimates s of the mean squared error, less that of one number for all rows, and the mean estimate divided by the actual mean squared error:

| data | score |  | estimate / actual |
|---|---|---|---|
| Friedman | -0.054 (0.003) | better | 1.01 (0.01) |
| Friedman, noisy | +0.013 (0.001) | **worse** | 0.99 (0.01) |
| Friedman, 20% missing | -0.042 (0.002) | better | 1.02 (0.02) |
| linear, 50 features | -0.003 (0.001) | better | 1.02 (0.01) |
| automobile | -0.049 (0.019) | better | 1.05 (0.05) |
| triazine | -0.344 (0.032) | better | 1.22 (0.14) |
| red wine | -0.067 (0.008) | better | 1.01 (0.02) |
| same noise | +0.008 (0.001) | **worse** | 0.99 (0.01) |
| two sizes of noise | -0.079 (0.003) | better | 1.01 (0.02) |
| growing noise | -0.084 (0.003) | better | 1.02 (0.02) |
| skewed noise | +0.019 (0.003) | **worse** | 1.04 (0.02) |
| heavy tails | +0.033 (0.008) | **worse** | 0.96 (0.03) |
| noise with the mean | -0.252 (0.006) | better | 1.00 (0.02) |
| step | -0.005 (0.002) | better | 1.00 (0.03) |
| pure noise | +0.008 (0.001) | **worse** | 1.00 (0.01) |

* **The intervals were the best on average**: 5% better than `oob` by the score, 5% narrower, and with the same coverage. They were better than `oob` on 10 of 15 data sets and **worse on two**: 1.2% for the noisy Friedman function and 2.0% for pure noise.
* **They also helped where the noise is the same everywhere**, a little. We did not expect that. The probable reason: a forest is too low for high responses and too high for low ones, and the intervals move with this bias.
* **They do not find all noise.** If the noise depends on a feature that the mean depends on, they held 86% instead of 80% where there is much noise, and 87% with 2000 observations. If it does not, it was 82% against 81%, and more data did not help: the splits look for the mean, so similar observations are not similar in their noise.
  The paper says the same of its simulation "2D".
* **No interval is best everywhere.** `type = "quantiles"` was 12 and 16% better on red wine and triazine, and 3 to 37% worse on the other five.
* **Small data**: with 149 and 161 observations, `local` held 88 and 86%, and no difference to `oob` was seen.
* **Taking out the bias mostly helps**: a lower error on 13 of 15 data sets, by 2 to 35%. It was **worse for pure noise** (1.7%), and on triazine perhaps too (4.4%, with an error of 2.4). `YARF_boost_once()` takes out more where there is little noise, but was 7% worse for pure noise.
* **The estimates of the squared error are right on average**, 0.96 to 1.05 of the actual one but for triazine (1.22, with an error of 0.14), and tell rows apart where the errors differ. Where the noise is the same everywhere, one number for all rows is a little better.

So take `interval = "local"` if the errors may differ between rows, which `plot(mod$y_oob, abs(mod$residuals))` shows, and `interval = "oob"` for much noise that is the same everywhere. Try `fit - bias` with a validation part of the data, not with rows of the training data.

The package forestError was not installed, so it is not compared. The machine was busy with other work, so the times in the csv files are rough.

## Running it

`.github/workflows/local_errors-benchmark.yaml` runs it by hand for any branch, tag or commit of the package that has these intervals. Or here, with R and YARF:

```sh
Rscript compare.R --reps 20 --cores 3 --out intervals.csv --predictions predictions.csv
Rscript summarize.R --out report intervals.csv predictions.csv
```

`--data "Friedman;automobile"` chooses the data, and `--shard 1/4` a part of the repetitions. intervals.csv has the columns `data, repetition, method, level, coverage, width, interval_score, seconds, memory_mb` of all benchmarks of intervals, and more. The report has more tables, as for a `nodesize` of 20, with which nothing changed.
