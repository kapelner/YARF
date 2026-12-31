# Audit: should the default `nodesize` depend on n?

Date: 2026-12-29, on commit `2b36053`.

`nodesize` is how many observations a node must have to be split. The default is 5 for a regression and 1 for a classification, those of Breiman, whatever n is. A single tree needs larger leaves as n grows to be consistent, so should the default grow with n?

**Not for predicting new responses,** which is what was measured here. (For estimating the regression function itself, see the note of 2026-12-31 below.) The best value depends on how noisy the data are, and n does not tell that. All formulas tried were worse than the present default on average, and much worse on some data. Even with the best value for each case, the error would fall by only 0.8% for
regressions and 0.1% for classifications.

## How it was measured

Forests of 100 trees with the default `mtry` and `redraw_constant = FALSE`. Training rows were drawn at random, and the errors are on up to 5,000 other rows: the RMSE for a regression and the root of the Brier score for a classification. Within a repetition, all values of
`nodesize` had the same rows and seed. Values above n / 10 were not tried. The real data are from OpenML, most with many factors; the simulated ones are the Friedman function with 10 features.

## The error for each `nodesize`

Change against the default in %, below 0 is better. **Bold**: the lowest of the row. The standard errors are 0.2 in the median, and up to 0.9 where the change is below 3%, so small differences mean nothing.

### Regression, default 5

| data | n | repetitions | 1 | 5 | 10 | 20 | 40 | 80 | 160 |
|---|---|---|---|---|---|---|---|---|---|
| Friedman, noise SD 1 (simulated) | 500 | 3 | **-0.3** | 0 | +1.7 | +5.3 | +12.5 | | |
| Friedman, noise SD 1 (simulated) | 2,000 | 3 | **-0.2** | 0 | +1.0 | +4.5 | +11.1 | +22.0 | +37.0 |
| Friedman, noise SD 1 (simulated) | 8,000 | 3 | **-0.2** | 0 | +0.5 | +3.7 | +9.0 | +17.3 | +29.7 |
| Friedman, noise SD 1 (simulated) | 32,000 | 3 | **-0.3** | 0 | +0.8 | +3.0 | +7.3 | +14.0 | +24.4 |
| Friedman, noise SD 5 (simulated) | 500 | 3 | +0.3 | **0** | +0.3 | +0.2 | +0.8 | | |
| Friedman, noise SD 5 (simulated) | 2,000 | 3 | **-0.1** | 0 | -0.1 | +0.0 | -0.1 | +0.8 | +2.4 |
| Friedman, noise SD 5 (simulated) | 8,000 | 3 | +0.1 | 0 | **-0.1** | -0.1 | -0.1 | +0.3 | +1.3 |
| Friedman, noise SD 5 (simulated) | 32,000 | 3 | +0.0 | 0 | +0.0 | -0.3 | -0.4 | **-0.4** | +0.1 |
| avocado prices | 500 | 4 | **-0.6** | 0 | +0.7 | +2.5 | +6.1 | | |
| avocado prices | 2,000 | 4 | **-0.3** | 0 | +1.4 | +4.5 | +9.7 | +16.6 | +25.8 |
| avocado prices | 8,000 | 4 | **-0.8** | 0 | +2.7 | +7.2 | +15.4 | +26.2 | +38.1 |
| black friday | 500 | 3 | +0.8 | 0 | **-0.2** | +0.0 | +1.1 | | |
| black friday | 2,000 | 3 | +0.8 | 0 | -0.9 | **-0.9** | -0.6 | +1.3 | +5.0 |
| black friday | 8,000 | 3 | +0.8 | 0 | -0.9 | -1.6 | **-1.6** | -0.5 | +1.4 |
| black friday | 32,000 | 3 | +0.6 | 0 | -0.8 | -1.5 | **-1.5** | -1.3 | -0.1 |
| Mercedes test times | 500 | 4 | +0.4 | 0 | -0.5 | -0.9 | **-1.7** | | |
| Mercedes test times | 2,000 | 4 | +0.6 | 0 | -1.2 | -1.9 | -2.6 | -3.1 | **-3.5** |

### Classification, default 1

| data | n | repetitions | 1 | 5 | 10 | 20 | 40 | 80 | 160 |
|---|---|---|---|---|---|---|---|---|---|
| adult | 500 | 3 | 0 | -0.3 | -0.4 | **-0.9** | -0.5 | | |
| adult | 2,000 | 3 | 0 | +0.0 | -0.3 | **-0.4** | -0.4 | -0.1 | +0.9 |
| adult | 8,000 | 3 | **0** | +0.1 | +0.2 | +0.1 | +0.2 | +0.4 | +1.1 |
| adult | 32,000 | 3 | 0 | **-0.1** | +0.0 | -0.1 | +0.0 | +0.0 | +0.4 |
| bank marketing | 500 | 4 | 0 | **-0.2** | -0.1 | +0.1 | +0.6 | | |
| bank marketing | 2,000 | 4 | 0 | **-0.2** | +0.0 | -0.2 | +0.2 | +0.9 | +2.2 |
| bank marketing | 8,000 | 4 | 0 | -0.1 | +0.0 | **-0.1** | +0.2 | +1.0 | +1.9 |
| connect-4 | 500 | 3 | 0 | **+0.0** | +0.4 | +1.0 | +1.8 | | |
| connect-4 | 2,000 | 3 | **0** | +0.0 | +0.7 | +1.5 | +3.0 | +4.9 | +6.9 |
| connect-4 | 8,000 | 3 | **0** | +0.0 | +0.7 | +2.0 | +3.9 | +6.1 | +8.8 |
| nursery | 500 | 4 | **0** | +1.1 | +4.8 | +10.5 | +19.0 | | |
| nursery | 2,000 | 4 | **0** | +1.5 | +5.9 | +14.1 | +24.9 | +36.5 | +49.8 |
| nursery | 8,000 | 4 | **0** | +1.5 | +7.0 | +17.7 | +31.1 | +47.9 | +64.8 |
| phishing websites | 500 | 4 | **0** | +1.0 | +2.4 | +5.3 | +9.8 | | |
| phishing websites | 2,000 | 4 | **0** | +0.4 | +3.1 | +6.1 | +11.0 | +17.4 | +24.8 |
| phishing websites | 8,000 | 4 | **0** | +1.5 | +5.1 | +12.0 | +20.8 | +30.0 | +39.4 |

- **Only black friday and Mercedes, both noisy, are clearly better with a larger value,** and only there it seems to grow with n: 10, 20, 40 and 40 for black friday, though 20 and 40 do not differ from 8,000 rows on.
- **With little noise, 1 stays best at every n:** avocado prices, the Friedman function with noise of SD 1, nursery and phishing websites. Larger values lose much. This loss shrinks slowly with n for the Friedman function, and not at all for the real data.
- For adult, bank marketing and the noisy Friedman function it hardly matters up to 40.
- For regressions, 1 was slightly better than 5 without much noise, and slightly worse with it. This is no reason to change the 5.

## Formulas as the default

Change against the present default in %, the mean over the cases above and in brackets the worst one. Between the values that were tried, the error was interpolated.

| nodesize | at n = 500 / 8,000 / 32,000 | regression | classification |
|---|---|---|---|
| `sqrt(n) / 10` | 2 / 9 / 18 | +0.2 (+2.7) | +0.9 (+6.1) |
| `log2(n)` | 9 / 13 / 15 | +0.5 (+4.4) | +2.3 (+11.0) |
| `n^(1/3)` | 8 / 20 / 32 | +1.0 (+7.2) | +3.1 (+17.7) |
| `sqrt(n) / 5` | 4 / 18 / 36 | +0.8 (+6.6) | +2.4 (+16.0) |
| `sqrt(n) / 2` | 11 / 45 / 89 | +3.0 (+17.2) | +5.9 (+33.8) |
| 10, whatever n is | 10 / 10 / 10 | +0.3 (+2.7) | +1.8 (+7.0) |
| the best of the values tried, for each case | | -0.8 | -0.1 |

## Why the theory for a tree does not carry over

A single tree with small leaves predicts from a few noisy responses, and only larger leaves average them. A forest also averages over its trees, whose leaves have other observations, so much of the noise is gone without larger leaves, while large leaves add bias. What is left to gain
depends on the noise.

## Note of 2026-12-31: the regression function itself

The errors above are for new responses, whose own noise hides most of what `nodesize` does to the estimate of the regression function. Chetverikov, Shaikh and Wilhelm (2026, [arXiv:2612.06569](https://arxiv.org/abs/2612.06569)) prove, for one feature, that forests with bootstrap samples and a fixed
`nodesize` are inconsistent. They name two remedies without formulas: smaller samples, or a `nodesize` that grows with n. Simulated here, noise of SD 1, mean squared distance from the true function, 24 repetitions with one feature and 12 with ten:

| features | `nodesize` | n = 500 | 2,000 | 8,000 |
|---|---|---|---|---|
| 1 | 5 | 0.392 | 0.371 | 0.377 |
| 1 | 20 sqrt(n / 500) | 0.169 | 0.097 | 0.057 |
| 10 | 5 | 0.117 | 0.065 | 0.040 |
| 10 | 20 sqrt(n / 500) | 0.112 | 0.056 | 0.029 |

With ten features, 28% less error against the truth is only 0.5% less RMSE for new responses. A formula would still be wrong as the default, as the tables above show for data with little noise. **So `YARF_tune()` now also tries 1%, 3% and 10% of n** where that is at least 120. Change of
the test RMSE when these are added to the tuning of `mtry` and `nodesize`, 2 to 4 repetitions: -66% and -40% with one feature (n = 8,000 and 2,000, against the true function), -0.4% for Mercedes (n = 2,000), and between -0.1% and +0.1% for five other real data sets and a simulated one with ten features, in about
10% more time. Smaller samples were tried in the same way (`sample_fraction` from 0.01 besides 0.2 to 2) and not adopted: no clear gain on 21 small and 6 larger data sets, and mixed results with one feature, as more values leave fewer random combinations for the good ones.

## Decision

1. **The defaults stay** 5 and 1, whatever n is.
2. **For noisy data, tune:** `YARF_tune()` tries `nodesize` from 1 to 80 by default, and up to 10% of n for larger data. In the [benchmark with factors](../../benchmarking/factors/README.md) it chose 80 for black friday in 20 of 25 repetitions, else 40, and 1 for nursery in 20 of 25, else 5, and the error for black friday fell by 3.5% to 4.6% (`mtry` was tuned too).

## Limits

- 3 or 4 repetitions, which draw rows from the same data, so the standard errors are too small for new data of the same kind.
- Eight real data sets and one simulated function. 32,000 rows were the most, and only four data sets had so many.
- With the default `mtry`. The best `nodesize` can be another one with other values, and with `redraw_constant = TRUE`, which makes larger trees.
- The scripts of this comparison are not in the repository.
