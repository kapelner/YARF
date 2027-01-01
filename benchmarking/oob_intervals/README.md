# Do prediction intervals from out-of-bag errors keep their level?

`predict(mod, new, interval = "oob")` gives the prediction plus quantiles of the out-of-bag errors (Zhang et al., 2020). The theory promises the level on average over all new observations, for many of them in the training data.
Here it is measured with intervals of level 0.9 from the default forest: how often is the response of a new observation in its interval, how wide is this, and where does it fail?

Three ways to make the intervals, from the same forests:

* `oob`: `predict(interval = "oob")`, the 5% and 95% quantiles of the signed errors;
* `oob_symmetric`: the prediction plus and minus the 90% quantile of the absolute errors. Zhang et al. prefer it if the errors are symmetric, and the theorems of Wang et al. (2023) are for it. One line of R, see `compare.R`;
* `baseline`: the default quantiles of R of `mod$residuals`, without `predict(interval = )`. It is the common method of all benchmarks of intervals.

The data are the 7 regressions of `../data_sets.R`, with the same training and test data as in `../settings`, and 5 simulations with the mean of the Friedman function and known noise: the same everywhere, of two sizes, growing, skewed and with heavy tails (t with 3 degrees of freedom).
In those with two sizes and with growing noise, it depends on the feature x_6, on which the mean does not. Two of the simulations also have 100, 500 and 2000 training observations and a `nodesize` of 1, 5 (the default) and 20. All of this was fixed before any result was seen.

## What came out

25 repetitions on 2026-12-31, YARF 2.0.0, each with new training and test data. The share of test responses in the intervals in %, with its standard error over the repetitions:

| data | n | oob | oob_symmetric | baseline |
|---|---|---|---|---|
| Friedman | 500 | 90.1 (0.3) | 90.1 (0.3) | 89.9 (0.3) |
| Friedman, noisy | 500 | 90.0 (0.3) | 89.8 (0.3) | 89.8 (0.3) |
| Friedman, 20% missing | 500 | 90.1 (0.2) | 89.9 (0.2) | 90.0 (0.2) |
| linear, 50 features | 500 | 90.5 (0.3) | 90.5 (0.3) | 90.3 (0.3) |
| automobile | 161 | 87.8 (1.4) | 88.9 (1.3) | 87.8 (1.4) |
| triazine | 149 | 90.4 (0.9) | 91.0 (0.9) | 89.9 (1.1) |
| red wine | 1279 | 90.4 (0.4) | 90.5 (0.3) | 90.2 (0.3) |
| same noise | 500 | 89.6 (0.3) | 89.7 (0.3) | 89.4 (0.3) |
| two sizes of noise | 500 | 89.9 (0.3) | 89.7 (0.3) | 89.7 (0.3) |
| growing noise | 500 | 90.3 (0.2) | 90.1 (0.2) | 90.1 (0.2) |
| skewed noise | 500 | 90.3 (0.3) | 90.0 (0.3) | 90.1 (0.3) |
| heavy tails | 500 | 89.7 (0.3) | 89.6 (0.3) | 89.6 (0.3) |

The same for `oob`, where there is little and where there is much noise:

| data | n | all | x_6 below 0.5 | x_6 above 0.5 |
|---|---|---|---|---|
| same noise | 500 | 89.6 (0.3) | 89.5 (0.3) | 89.6 (0.3) |
| two sizes of noise (standard deviation 1 and 5) | 100 | 89.8 (0.8) | 98.1 (0.4) | **81.5** (1.2) |
| | 500 | 89.9 (0.3) | 99.6 (0.1) | **80.2** (0.5) |
| | 2000 | 89.8 (0.2) | 99.8 (0.0) | **79.7** (0.4) |
| growing noise (standard deviation 6 x_6) | 500 | 90.3 (0.2) | 98.2 (0.1) | **82.3** (0.4) |

* **On average, the level is kept**, for all kinds of noise and with only 100 observations. No size of the leaves changed that: the mean coverage was between 89.3 and 90.1% for each `nodesize`, `n` and noise.
* **But not everywhere.** All intervals have the same width. With noise of two sizes, they are too narrow for one half of the observations and far too wide for the other. More data do not help: this is what the method does, not an error that goes away.
* **A single forest from few observations can be off.** Between forests, the coverage has a standard deviation of about 4 points with 100 observations, 1.5 with 500 and 1 with 2000.
* **The three ways hardly differ.** The interval score, which counts width and misses, was within 0.3% of that of `oob` but for two data sets: with skewed noise, the symmetric intervals were 2.0% worse (0.2), and with triazine 4.1% worse, but with a large error (2.3). For the linear
  data, they were 0.24% better (0.06). The first and the last remain after Holm's correction for 24 comparisons (5%).
* **It costs nearly nothing**: one pass over the training data. With 500 observations, about a second for a fit, and half a second for the intervals of 5000 new ones, nearly all of it for their predictions. (The machine was busy, so the times are rough.)

So use these intervals if the errors have about the same size everywhere, or if only the average matters. Plot `abs(mod$residuals)` against `mod$y_oob` to see it. If the size of the errors depends on the features, use intervals whose width does too.

The package rfinterval has the same method, but was not installed, so it is not compared.

## Against the other intervals

The benchmarks of `conformal` and `quantile_forests` have the same data, splits and seeds: the quantiles of the out-of-bag errors that are computed in R agree in all three. So their csv files can be joined. For the 7 data sets and the first 15 repetitions that all have,
with changes against these quantiles:

| | coverage % (range over data sets) | width | interval score (standard error) |
|---|---|---|---|
| `interval = "oob"` | 89.9 (87 to 91) | +0.7% | +0.1% (0.0) |
| `interval = "conformal"` | 90.3 (89 to 91) | +1.5% | +0.7% (0.4) |
| `type = "quantiles"`, 0.05 and 0.95 | 92.1 (82 to 98) | +9.7% | +2.2% (0.9) |

The quantiles were 17 and 15% better by the interval score on red wine and triazine, and 4 to 27% worse on the other five, most on Friedman, where the noise is the same everywhere.

`interval = "local"`, from the errors of similar observations, was compared with all of these later: see `../local_errors`.

## Running it

`.github/workflows/oob_intervals-benchmark.yaml` runs it by hand for any branch, tag or commit of the package that has these intervals. Or here, with R and YARF:

```sh
Rscript compare.R --reps 25 --cores 3 --out intervals.csv
Rscript summarize.R --out report intervals.csv
```

`--data "Friedman;automobile"` chooses the data. The 25 repetitions take about 35 minutes of processor time together. The csv file has the columns `data, repetition, method, level, coverage, width, interval_score, seconds, memory_mb` of all benchmarks of intervals,
and more: `seconds` are those of the fit and the intervals, and the interval score is (upr - lwr) + 2 / 0.1 * (distance outside of the interval), where lower is better.
