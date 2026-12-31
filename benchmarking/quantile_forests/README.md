# How good are the quantiles of `predict(type = "quantiles")`?

Quantile regression forests (Meinshausen, 2006) for the 7 regressions of `../data_sets.R` and 2 simulations whose noise depends on a feature: `10 x1 + (0.5 + 3 x2) e` with 5 features and normal or exponential `e`.
All forests have 500 trees, and the default settings but for what is named. The training and test data of a repetition, with its number as the seed, are those of `../settings`.

The common method of the benchmarks of intervals is `oob_residuals`: the default forest, with the quantiles of its out-of-bag errors `y - y_oob` added to each prediction, so with the same width for all rows. Intervals are for 90%, from the
quantiles for 0.05 and 0.95. The interval score is the width, plus 20 times the distance of a response outside. The pinball loss is averaged over the quantiles for 0.05, 0.1, 0.25, 0.5, 0.75, 0.9 and 0.95. Lower is better for both.

The data, methods and comparisons were fixed before any result was seen, except for the two rows on `mtry` (see below).

## What came out

15 repetitions on 2026-12-31 (YARF 2.0.0, with ranger 0.18.0 and quantregForest 1.4.0). Changes are in % against `oob_residuals`, with standard errors over the repetitions. **Bold**: better, taking into account all 23 comparisons (Holm's correction, 5%);
*italic*: worse; else no difference was seen.

| method | coverage, %: mean | lowest and highest data set | width | interval score | pinball loss | time |
|---|---|---|---|---|---|---|
| `oob_residuals` | 89.8 | 87 to 91 | 1.00 | | | 1.0 |
| `type = "quantiles"`, default forest (`nodesize = 5`) | 92.3 | 82 to 98 | 1.12 | +2.3 (0.7) | **-1.0** (0.2) | 1.6 |
| `nodesize = 1` | 91.5 | 79 to 98 | 1.09 | *+2.7* (0.5) | **-0.7** (0.2) | 1.8 |
| `nodesize = 10` | 93.1 | 86 to 98 | 1.15 | *+2.6* (0.7) | -0.7 (0.2) | 1.4 |
| `nodesize = 20` | 94.0 | 90 to 98 | 1.19 | *+3.8* (0.7) | *+1.2* (0.3) | 1.2 |
| `nodesize = 50` | 94.8 | 91 to 98 | 1.29 | *+9.9* (0.8) | *+7.1* (0.4) | 1.3 |
| `nodesize = 10`, all training observations in the leaves | 93.9 | 88 to 98 | 1.19 | *+3.8* (0.8) | +0.5 (0.3) | 3.9 |
| ranger, `min.node.size = 10` (8 data sets) | 93.4 | 88 to 98 | 1.15 | +2.4 (1.0) | -0.4 (0.5) | 2.9 |
| quantregForest, `nodesize = 10` (7 data sets) | 93.7 | 87 to 98 | 1.15 | +2.8 (0.9) | -0.3 (0.3) | 2.7 |

Averages hide the main thing, as it depends on the data which method is better. For the default forest:

| data | coverage, %: `oob_residuals` | quantiles | interval score: `oob_residuals` | quantiles |
|---|---|---|---|---|
| Friedman | 89.9 (0.3) | 96.8 (0.2) | 9.28 (0.07) | 11.78 (0.04) |
| Friedman, noisy | 89.4 (0.4) | 91.2 (0.2) | 22.84 (0.09) | 23.86 (0.10) |
| Friedman, 20% missing | 90.1 (0.3) | 94.8 (0.2) | 13.19 (0.06) | 14.45 (0.05) |
| linear, 50 features | 90.5 (0.3) | 94.5 (0.2) | 12.04 (0.05) | 12.91 (0.06) |
| automobile (n = 201) | 86.7 (2.0) | 86.8 (1.4) | 0.65 (0.03) | 0.68 (0.02) |
| triazine (n = 186) | 90.8 (1.3) | 82.3 (1.6) | 0.57 (0.03) | 0.48 (0.02) |
| red wine | 90.7 (0.4) | 97.9 (0.2) | 2.58 (0.03) | 2.14 (0.04) |
| noise differs | 90.0 (0.4) | 92.4 (0.3) | 10.56 (0.05) | 10.66 (0.06) |
| noise differs, skewed | 90.1 (0.5) | 93.7 (0.2) | 10.74 (0.09) | 11.27 (0.07) |

Coverage in % in the third of the test data with the least and with the most noise:

| data | method | least noise | most noise |
|---|---|---|---|
| noise differs | `oob_residuals` | 99.4 (0.1) | 78.4 (0.8) |
| | quantiles | 97.8 (0.2) | 88.0 (0.5) |
| noise differs, skewed | `oob_residuals` | 97.9 (0.3) | 80.4 (0.8) |
| | quantiles | 96.1 (0.3) | 91.4 (0.4) |

* **Take quantiles if the noise differs between observations, or if a distribution is wanted.** Their coverage is then much more even. The score of the intervals was still not better in the two simulations with 500 observations, but clearly so for the
  red wine and triazine data.
* **If the noise is the same everywhere, take the out-of-bag errors.** The leaves have observations with other means than the row, which widens the quantiles: for the Friedman data, the intervals were half as wide again as those of the errors, and 97% instead of 90% of
  the responses were in them.
* **There is no guarantee for the coverage.** It was 82 to 98%: mostly too high, but too low for the triazine data, with 149 observations to learn from. There a `nodesize` of 10 or 20 gave 86 and 90%.
* **Leave `nodesize` as it is.** Between 1, 5 and 10 no difference was seen. With 20 and 50 the quantiles were worse, by 2 and 8% of the pinball loss.
* **The definition matters little.** The paper writes the leaves with all training observations, and not only those in the sample of the tree. From the same trees, this is 1.2% (0.1) worse than what YARF does, and wider.
  quantregForest, which draws one observation of each leaf, is 1.6% (0.1) worse than `nodesize = 10` of YARF.

**`mtry` matters more, if there are few features.** ranger was 6 and 10% better where the noise differs. This is not its quantiles: it tries sqrt(p) features at each split, so 2 of these 5, and YARF and quantregForest p / 3, which is 1. We found this out by two more methods,
which were added after the results were seen. The change of the pinball loss in % against `nodesize = 10`:

| method | all data sets | noise differs | noise differs, skewed |
|---|---|---|---|
| ranger | +0.8 (0.3) | -5.8 (0.1) | -10.2 (0.2) |
| YARF with the `mtry` of ranger | 0.0 (0.2) | -4.9 (0.2) | -9.5 (0.2) |
| ranger with the `mtry` of YARF | +2.4 (0.3) | -0.2 (0.1) | 0.0 (0.2) |

### Time and memory

Seconds and peak memory (MB, on top of the data and the model) for 10000 rows, from 500 trees with `nodesize = 10`, 10 features and 3 threads (quantregForest has one, and was not run for 50000 observations). Medians of 3 runs, on a machine with about three times as
many busy processes as processors, so compare them with each other only.

| observations | | YARF | ranger | quantregForest |
|---|---|---|---|---|
| 1000 | fit | 0.6 s, 18 MB | 1.5 s, 25 MB | 5.1 s, 73 MB |
| | predictions | 0.4 s, 2 MB | 2.2 s, 23 MB | |
| | 3 quantiles | 2.2 s, 1 MB | 11 s, 161 MB | 4.3 s, 135 MB |
| | 99 quantiles | 1.4 s, 15 MB | 19 s, 189 MB | 5.9 s, 142 MB |
| 10000 | fit | 8.8 s, 128 MB | 40 s, 192 MB | 119 s, 611 MB |
| | predictions | 1.1 s, 0 MB | 4.1 s, 124 MB | |
| | 3 quantiles | 4.8 s, 12 MB | 14 s, 206 MB | 4.3 s, 258 MB |
| | 99 quantiles | 3.4 s, 13 MB | 19 s, 76 MB | 5.3 s, 192 MB |
| 50000 | fit | 64 s, 627 MB | 370 s, 1140 MB | |
| | predictions | 1.9 s, 0 MB | 6.0 s, 542 MB | |
| | 3 quantiles | 7.5 s, 55 MB | 12 s, 542 MB | |
| | 99 quantiles | 6.8 s, 67 MB | 18 s, 412 MB | |

The number of quantiles hardly matters, as all of a row come from one pass through its responses.

## Running it

`.github/workflows/quantile_forests-benchmark.yaml` runs it by hand for any branch, tag or commit of the package that has `type = "quantiles"`. It fails only if a fit does. Or here, with R and YARF, and ranger and quantregForest if they are to be compared:

```sh
Rscript compare.R --reps 15 --cores 3 --out fits.csv
Rscript summarize.R --out report fits.csv
Rscript speed.R --out speed.csv
```

`--data "Friedman;red wine"` and `--methods oob_residuals,quantiles` choose. The 15 repetitions take about 50 minutes of processor time. quantregForest has no missing values, and ranger is slow with them, so they are left out for some data sets.
