# Forests for time series: is the out-of-bag error honest, and do blocks help?

`oob_gap` counts an observation as out of bag only if a tree has not seen its neighbors in time either. It needs samples of blocks of consecutive observations, which `clusters` can be: `clusters = (seq_len(n) - 1) %/% 24, oob_gap = 23`. Two questions:

1. How far is the out-of-bag error from the true one?
2. Are the predictions for the future better with samples of blocks, as Goehry, Yan, Goude, Massart and Poggi (2023, [Random forests for time series](https://www.ine.pt/revstat/pdf/Randomforestsfortimeseries.pdf), section 2.1) report? They draw moving, circular or non-overlapping blocks.

**Why YARF has no argument for blocks.** Commit `e500a7d` (branch `archive/time-series-blocks`) had `blocks` and `circular_blocks`, and the results below are from it. Moving and circular blocks made the predictions clearly better for no series, and clearly worse for one with a trend. For the error, `clusters` with the gap do as well, and they
also go with honest trees, samples without replacement, several series and standard errors. So these arguments were left out. `compare.R` now measures what is there: the usual forest, `clusters` without and with the gap, and the end of the series as a test. Its numbers for these are the same as in the tables.

## What came out

20 repetitions on 2026-12-31, YARF 2.0.0 (commit `e500a7d`). All numbers are 100 times the logarithm of a ratio of root mean squared errors, so about differences in % if they are small (-44 is 36% lower, +29 is 33% higher), with standard errors in brackets. The text has the differences in %.

**1. Only with the gap, and not with a trend.** The estimate against the true error of the same forest; below 0, it is too good. The true error is that for another long series of the same kind in the simulations but the trend, and for the future in the others.

| series | plain, oob | plain, last quarter | blocks, no gap | blocks, gap | blocks, gap, 2000 trees | 3 x as long, gap | circular, gap | clusters, no gap | clusters, gap |
|---|---|---|---|---|---|---|---|---|---|
| independent | -0.1 (0.7) | +3.1 (1.7) | +0.4 (0.8) | +4.9 (0.9) | +1.9 (0.8) | +10.1 (0.8) | +3.8 (0.8) | +0.5 (0.7) | +4.7 (0.8) |
| dependent errors | -28.9 (2.5) | -5.9 (3.7) | -9.1 (3.1) | -0.6 (3.3) | -3.2 (3.3) | +2.2 (2.8) | -1.8 (3.4) | -7.2 (3.2) | -1.0 (3.3) |
| seasonal | -29.7 (3.3) | -4.5 (4.8) | -3.4 (4.1) | +5.5 (5.1) | +4.0 (5.1) | +9.1 (5.6) | +5.3 (5.0) | +0.7 (4.6) | +6.2 (5.3) |
| trend | -60.4 (5.4) | -6.9 (7.0) | -45.3 (4.7) | -36.1 (4.6) | -37.6 (4.7) | -26.8 (4.3) | -34.7 (4.7) | -42.8 (4.6) | -31.0 (4.5) |
| noise | -44.4 (2.6) | -6.2 (5.9) | -11.9 (2.9) | +2.0 (3.4) | +0.7 (3.4) | +4.5 (3.3) | +1.9 (3.5) | -9.1 (3.1) | +2.1 (3.5) |
| temperature | +13.6 (2.2) | +11.2 (3.5) | +15.6 (2.4) | +15.7 (2.4) | +15.0 (2.4) | +20.4 (3.5) | +15.0 (2.2) | +15.3 (2.2) | +15.9 (2.3) |
| sunspots | -18.0 (6.5) | +3.6 (6.8) | -7.7 (7.0) | +2.7 (7.3) | +1.5 (7.3) | +4.6 (7.9) | +2.7 (7.4) | -6.6 (6.8) | +3.6 (7.3) |
| carbon dioxide | -143.2 (4.6) | +62.1 (6.3) | -132.7 (4.1) | -82.7 (4.2) | -87.6 (4.2) | -0.4 (3.7) | -75.3 (4.4) | -118.3 (4.1) | -63.0 (3.9) |
| road casualties | +9.7 (8.2) | +5.6 (11.2) | +7.8 (9.3) | +15.7 (9.6) | +13.7 (9.8) | +25.4 (10.9) | +18.7 (8.8) | +12.4 (8.7) | +19.4 (8.9) |
| stock returns | -2.4 (8.0) | -4.8 (7.9) | -2.6 (8.1) | -1.1 (8.1) | -2.2 (8.1) | -0.9 (8.0) | -1.1 (8.1) | -2.4 (8.0) | -0.8 (8.0) |
| tree rings | +2.0 (2.4) | +0.5 (2.7) | +2.0 (2.5) | +3.2 (2.5) | +2.3 (2.4) | +3.8 (2.5) | +3.3 (2.5) | +2.1 (2.5) | +3.6 (2.4) |
| **mean** | -27.4 (13.5) | +5.3 (6.0) | -17.0 (12.5) | -6.4 (8.7) | -8.3 (8.9) | +4.7 (4.0) | -5.7 (8.1) | -14.1 (11.4) | -3.7 (7.1) |
| **mean distance from 0** | 32.0 | 10.4 | 21.7 | 15.5 | 15.4 | 9.8 | 14.9 | 19.8 | 13.8 |

* **The usual out-of-bag error is far too good** where errors depend on time: by 25, 26 and 36% in the simulations. For pure noise, it finds a signal that is not there.
* **Blocks alone are not enough**: 3 to 11% too good, as the ends of what is out of bag have neighbors in the sample.
* **With the gap** it is within 6% in all five stationary simulations. It is a little too high where nothing depends on time (5%), mostly because only 5% of the trees judge an observation: with 2,000 trees instead of 500 it is 2%.
* **With a trend, no out-of-bag error is right** (30% and 56% too good with the gap), since the trees have seen times before and after each observation. A test on the last quarter of the series was much closer for the trend (7% too good), but 86% too high for the carbon dioxide.
* **The last quarter as a test is as good a guess overall** (mean distance from the truth 10, against 16 with the gap), also without blocks, but varies more from series to series.
* **`clusters` made of blocks do as well as moving or circular blocks**, if there is an `oob_gap`. They also go with honest trees, samples without replacement, several series and standard errors.

**2. No, and with a trend they are worse.** The error for the future, against the usual forest; below 0 is better. \*: clear after Holm's correction for all 55 comparisons (5%).

| series | small | moving | circular | clusters | moving_3 |
|---|---|---|---|---|---|
| independent | +6.6 (0.4)* | -0.1 (0.2) | -0.2 (0.2) | -0.0 (0.1) | +0.5 (0.2) |
| dependent errors | +2.6 (0.4)* | +0.5 (0.5) | -0.0 (0.3) | +0.2 (0.3) | +1.2 (0.6) |
| seasonal | +1.0 (0.5) | +0.6 (0.3) | +0.6 (0.4) | +0.8 (0.6) | +1.4 (0.8) |
| trend | +7.8 (1.5)* | +3.7 (1.9) | +1.3 (0.9) | +4.6 (1.3) | +17.9 (3.4)* |
| noise | -2.2 (0.5)* | -0.8 (0.4) | -1.5 (0.4) | -1.9 (0.5)* | -0.8 (0.6) |
| temperature | +2.9 (1.8) | -0.1 (0.6) | +0.5 (0.4) | -0.4 (0.4) | +0.7 (1.4) |
| sunspots | -1.2 (0.9) | -0.0 (0.5) | -0.2 (0.6) | -0.4 (0.7) | +0.7 (0.9) |
| carbon dioxide | +35.3 (1.6)* | +28.5 (1.5)* | +11.5 (1.0)* | +16.0 (1.6)* | +68.6 (2.8)* |
| road casualties | +5.1 (2.3) | +9.4 (4.2) | +4.5 (1.6) | +5.5 (2.0) | +13.4 (5.6) |
| stock returns | -1.1 (0.3) | -0.0 (0.2) | -0.1 (0.1) | -0.1 (0.1) | +0.1 (0.1) |
| tree rings | -1.1 (0.2)* | +0.0 (0.2) | -0.1 (0.1) | -0.1 (0.1) | +0.1 (0.1) |
| **mean** | +5.1 (3.2) | +3.8 (2.6) | +1.5 (1.1) | +2.2 (1.5) | +9.5 (6.2) |

*small*: usual samples with 30% of the observations. *moving*, *circular*: the blocks of commit `e500a7d`, which could overlap. *clusters*: blocks that do not overlap, as `clusters`. *moving_3*: blocks that are three times as long.

* Moving and circular blocks were clearly better for no series. The one clear gain of any kind of blocks is 2% for the pure noise, with `clusters`, and there smaller samples do the same. This does not agree with the paper, which reports up to 11% for the electric load of a building. That load and the M3 and M4 series are not in this benchmark, since they do not
  come with R, and the paper chose the length of the blocks on validation data, which was not done here.
* With a trend, blocks hurt: 33% for the carbon dioxide, and twice the error if they are three times as long. The newest observations matter most there, and moving blocks have them in the fewest samples. Circular blocks hurt less (12%).

For the real series, the 20 repetitions are windows that overlap, so their standard errors are too small, and the future of each is short. Trust the simulations more for the first question.

## Advice

* Fit the usual forest for the predictions. For its error, fit a second one with `clusters` made of blocks as long as the shortest season, an `oob_gap` that is one less, and 1,000 trees or more.
* **If there is a trend, hold out the last part of the series for a test instead.**
* Long blocks need many observations: with 108 observations and moving blocks of 36, up to half of them were never out of bag.

## Running it

    Rscript compare.R --reps 20 --cores 3 --out time_series.csv
    Rscript summarize.R --out report time_series.csv

This takes about 10 minutes of processor time. `.github/workflows/time_series-benchmark.yaml` runs it by hand for any branch, tag or commit. The series and all settings are at the top of `compare.R`, and were fixed before any result was seen. Please keep it so.
