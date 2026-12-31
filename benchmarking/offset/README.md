# A ridge regression first, and a forest for its residuals

`YARF_offset()` adds two predictions: of a ridge regression, and of a forest that was fitted to what the regression leaves over (Zhang, Nettleton and Zhu, 2017, [arXiv:1904.10416](https://arxiv.org/abs/1904.10416), who take the lasso).
Is this better than either alone, inside and outside of the range of the training data? And are its out-of-bag errors those for new data?

The data are 7 simulations and the 7 regressions of `../data_sets.R`, with the same training and test data as in `../settings` (at most 1000 test observations). The simulations have 500 training observations, 10 uniform features and normal noise with a standard deviation of 0.5, unless it says otherwise:

* `L`, `P`, `N`: the linear, partly linear and not additive truths of the paper (its equations 7 to 9). Outside, the third feature comes from beta(5, 1) instead of beta(4, 8). The paper has 1000 observations.
* `line that ends`: 5 min(x_1, 1) + 2 x_2. The training data end at x_1 = 1, so nothing in them says that the line does too. Outside, x_1 is between 1 and 2.
* `no line`: 8 |x_1 - 0.5| and an interaction. The method should not help here.
* `few rows, linear` and `few rows, noise`: 60 observations and 100 features, of which 5 or none matter.

What is compared: `forest`, the default with 500 trees; `forest_same_trees` with the 950 trees that `offset` fits in all; `forest_same_time` with as many as take its time; `offset`, the default; `offset_regression`, whose penalty is the best one for the regression alone; `ridge`, this regression alone; and
`lasso` and `lasso_offset`, the method of the paper by hand, with the penalty of `glmnet::cv.glmnet()`. The design was fixed before any result was seen. The columns for the corrected error came after a first run had shown that the errors were too low with few rows.

## What came out

20 repetitions on 2026-12-31, YARF 2.0.0, each with new training and test data. In brackets: standard errors over the repetitions. Mean RMSE for new data like the training data:

| data | forest | offset | offset_regression | forest_same_trees | forest_same_time | ridge | lasso | lasso_offset |
|---|---|---|---|---|---|---|---|---|
| L: linear | 0.565 | 0.518 | 0.518 | 0.565 | 0.565 | 0.510 | 0.509 | 0.517 |
| P: partly linear | 0.641 | 0.591 | 0.603 | 0.641 | 0.640 | 0.872 | 0.871 | 0.601 |
| N: partly linear, x3 x4 | 0.695 | 0.604 | 0.610 | 0.695 | 0.694 | 0.878 | 0.875 | 0.605 |
| line that ends | 0.615 | 0.514 | 0.515 | 0.614 | 0.613 | 0.505 | 0.503 | 0.513 |
| no line | 1.414 | 1.419 | 1.418 | 1.413 | 1.414 | 1.955 | 1.956 | 1.418 |
| few rows, linear | 1.206 | 1.121 | 1.113 | 1.206 | 1.206 | 1.127 | 0.639 | 0.639 |
| few rows, noise | 0.518 | 0.530 | 0.529 | 0.518 | 0.517 | 0.520 | 0.527 | 0.536 |
| Friedman | 2.244 | 1.666 | 1.667 | 2.241 | 2.241 | 2.645 | 2.640 | 1.665 |
| Friedman, noisy | 5.483 | 5.363 | 5.353 | 5.482 | 5.482 | 5.639 | 5.634 | 5.347 |
| Friedman, 20% missing | 3.184 | 2.865 | 2.863 | 3.180 | 3.179 | 3.312 | 3.274 | 2.838 |
| linear, 50 features | 2.902 | 2.111 | 2.108 | 2.899 | 2.899 | 2.092 | 2.041 | 2.060 |
| automobile | 0.143 | 0.139 | 0.150 | 0.143 | 0.143 | 0.167 | 0.174 | 0.153 |
| triazine | 0.119 | 0.119 | 0.121 | 0.119 | 0.119 | 0.136 | 0.133 | 0.119 |
| red wine | 0.569 | 0.569 | 0.571 | 0.569 | 0.569 | 0.649 | 0.649 | 0.572 |

Outside of the training data:

| data | forest | offset | offset_regression | forest_same_trees | forest_same_time | ridge | lasso | lasso_offset |
|---|---|---|---|---|---|---|---|---|
| L: linear | 0.898 | 0.518 | 0.518 | 0.899 | 0.900 | 0.506 | 0.507 | 0.517 |
| P: partly linear | 0.979 | 0.627 | 0.620 | 0.978 | 0.978 | 0.867 | 0.873 | 0.621 |
| N: partly linear, x3 x4 | 1.551 | 0.798 | 0.780 | 1.550 | 1.550 | 0.991 | 1.003 | 0.786 |
| line that ends | 0.919 | 2.880 | 2.922 | 0.919 | 0.919 | 2.929 | 2.872 | 2.887 |
| no line | 5.476 | 5.476 | 5.472 | 5.476 | 5.474 | 6.609 | 6.632 | 5.483 |
| few rows, linear | 2.270 | 1.610 | 1.584 | 2.272 | 2.270 | 1.609 | 0.789 | 0.783 |
| few rows, noise | 0.511 | 0.524 | 0.524 | 0.511 | 0.511 | 0.514 | 0.521 | 0.529 |

Change of the RMSE of `offset` in %, below 0 is better. Bold: a difference after Holm's correction for all 63 comparisons in both tables (5%). Inside:

| data | against the forest with as many trees | against the forest that takes as long | against the ridge regression alone |
|---|---|---|---|
| L: linear | **-8.3 (0.2)** | **-8.3 (0.2)** | **+1.6 (0.2)** |
| P: partly linear | **-7.8 (0.5)** | **-7.7 (0.5)** | **-32.3 (0.3)** |
| N: partly linear, x3 x4 | **-13.1 (0.7)** | **-13.1 (0.7)** | **-31.3 (0.4)** |
| line that ends | **-16.2 (0.5)** | **-16.1 (0.5)** | **+1.7 (0.2)** |
| no line | +0.4 (0.4) | +0.4 (0.4) | **-27.5 (0.7)** |
| few rows, linear | **-7.1 (1.2)** | **-7.0 (1.3)** | -0.5 (0.6) |
| few rows, noise | +2.2 (1.0) | +2.3 (0.9) | **+1.9 (0.5)** |
| Friedman | **-25.6 (0.6)** | **-25.6 (0.6)** | **-37.0 (0.3)** |
| Friedman, noisy | **-2.2 (0.3)** | **-2.2 (0.4)** | **-4.9 (0.2)** |
| Friedman, 20% missing | **-9.9 (0.5)** | **-9.9 (0.5)** | **-13.5 (0.3)** |
| linear, 50 features | **-27.2 (0.4)** | **-27.2 (0.4)** | **+0.9 (0.1)** |
| automobile | **-2.8 (0.7)** | **-2.7 (0.7)** | **-16.9 (2.0)** |
| triazine | -0.1 (0.3) | -0.2 (0.3) | **-13.2 (2.3)** |
| red wine | -0.0 (0.3) | +0.0 (0.3) | **-12.3 (0.5)** |

Outside:

| data | against the forest with as many trees | against the forest that takes as long | against the ridge regression alone |
|---|---|---|---|
| L: linear | **-42.3 (0.9)** | **-42.4 (0.9)** | **+2.3 (0.6)** |
| P: partly linear | **-35.9 (0.9)** | **-35.9 (0.9)** | **-27.8 (0.9)** |
| N: partly linear, x3 x4 | **-48.5 (0.8)** | **-48.5 (0.8)** | **-19.5 (0.9)** |
| line that ends | **+213.2 (6.2)** | **+213.5 (6.2)** | -1.7 (0.9) |
| no line | -0.0 (0.3) | +0.0 (0.3) | **-17.2 (0.7)** |
| few rows, linear | **-30.2 (2.9)** | **-30.2 (2.9)** | +0.0 (1.1) |
| few rows, noise | +2.5 (1.1) | +2.5 (1.1) | +1.9 (0.6) |

* **Where it helps**: with a line in the truth, by 2 to 27% on ten of the 14 data sets. More trees, or more time, do nothing of the kind for a forest.
* **Where it does not**: without a line, for noise, and for triazine and red wine there was no clear difference. With noise and few rows it was 2.2% worse on average (1.0). A penalty that is chosen can leave the line out, and mostly does nearly so.
* **If all is a line, the regression alone is better**, by 1 to 2%.
* **Outside it is a bet.** Where the line went on, the error was 30 to 48% lower than that of a forest. Where it ended, it was **three times as high**, and no number from the training data warns of this. The regression alone and the lasso fail in the same way.
* **The lasso is far better with few rows of which few features matter**: 0.64 instead of 1.12. Elsewhere both were alike, and with the prices of cars, `offset` was better.
* **The penalty for the sum or for the regression alone** made little difference, except for the cars, where that for the regression alone was worse than no regression.
* It takes about twice as long as 500 trees.

## Out-of-bag errors and intervals

By how many % the out-of-bag RMSE is above that for new data like the training data, and the share of new responses in the intervals of level 0.9, in %:

| data | n | offset | offset, corrected for the choice | offset_regression | forest | ridge | intervals of offset, inside | of forest, inside | of offset, outside | of forest, outside |
|---|---|---|---|---|---|---|---|---|---|---|
| L: linear | 500 | -1.7 (1.0) | -0.2 (1.0) | -1.5 (1.0) | -2.1 (0.9) | -2.2 (1.0) | 89.4 (0.5) | 89.5 (0.4) | 89.4 (0.5) | 65.1 (1.0) |
| P: partly linear | 500 | -0.2 (0.7) | +0.9 (0.8) | +0.0 (0.7) | +0.1 (0.9) | -1.4 (0.6) | 89.6 (0.4) | 90.0 (0.5) | 87.2 (0.4) | 68.8 (0.9) |
| N: partly linear, x3 x4 | 500 | +0.2 (1.0) | +1.7 (0.8) | +0.5 (0.9) | -0.6 (0.8) | -0.7 (0.7) | 90.0 (0.4) | 89.8 (0.4) | 78.2 (0.8) | 48.5 (1.3) |
| line that ends | 500 | +1.8 (1.0) | +3.2 (1.1) | +1.9 (1.0) | +1.7 (0.9) | +1.2 (1.0) | 90.6 (0.4) | 90.5 (0.4) | 18.1 (0.6) | 69.7 (0.9) |
| no line | 500 | +0.7 (0.5) | +1.6 (0.6) | +0.4 (0.5) | +0.4 (0.5) | +0.0 (0.4) | 90.4 (0.4) | 90.1 (0.3) | 19.4 (0.8) | 18.9 (0.8) |
| few rows, linear | 60 | -9.1 (2.8) | -7.5 (3.1) | -8.2 (3.0) | -2.8 (2.3) | -9.3 (2.9) | 85.8 (1.3) | 88.0 (1.0) | 66.7 (3.1) | 47.9 (1.9) |
| few rows, noise | 60 | -5.7 (2.5) | -3.0 (2.6) | -5.9 (2.2) | -3.9 (1.8) | -6.4 (2.2) | 87.2 (1.2) | 87.7 (1.0) | 87.8 (1.2) | 87.9 (1.0) |
| Friedman | 500 | +2.2 (0.9) | +3.5 (1.0) | +2.2 (0.9) | +1.3 (0.8) | +0.8 (0.7) | 90.4 (0.3) | 90.5 (0.3) |  |  |
| Friedman, noisy | 500 | +0.1 (1.0) | +1.8 (1.0) | +0.5 (0.9) | -0.1 (0.8) | -1.0 (0.8) | 90.2 (0.4) | 90.0 (0.4) |  |  |
| Friedman, 20% missing | 500 | +1.5 (0.9) | +2.6 (0.9) | +1.6 (0.9) | +0.5 (0.9) | -0.5 (0.9) | 90.0 (0.4) | 89.9 (0.3) |  |  |
| linear, 50 features | 500 | +3.0 (0.9) | +4.2 (1.0) | +3.1 (0.9) | +1.3 (0.7) | +0.8 (0.9) | 91.1 (0.3) | 90.7 (0.3) |  |  |
| automobile | 161 | -1.7 (2.7) | +3.9 (3.7) | -0.7 (2.8) | -3.8 (2.5) | -5.2 (2.9) | 89.4 (1.4) | 87.4 (1.6) |  |  |
| triazine | 149 | +7.7 (6.3) | +11.3 (6.4) | +8.0 (6.1) | +7.4 (6.3) | +7.9 (4.8) | 89.9 (1.4) | 90.3 (1.1) |  |  |
| red wine | 1279 | +1.8 (1.1) | +3.1 (1.2) | +1.8 (1.1) | +1.9 (1.1) | +0.7 (1.2) | 90.4 (0.4) | 90.5 (0.4) |  |  |

* With 150 observations or more, the errors and the intervals are as good as those of a forest.
* **With 60 observations and 100 features the errors are too low.** `honesty.R` has more repetitions (200) of such cases, with 200 trees:

| truth | n | features | penalty | out-of-bag MSE, % above that for new data | corrected | out-of-bag R^2 |
|---|---|---|---|---|---|---|
| line | 60 | 100 | 0.01 | +0.2 (2.6) |  | 0.28 |
| line | 60 | 100 | regression | -8.4 (1.9) | -4.2 (2.1) | 0.39 |
| line | 60 | 100 | sum | -11.0 (1.7) | -3.9 (2.1) | 0.40 |
| noise | 60 | 100 | 0.01 | -4.2 (2.2) |  | -1.34 |
| noise | 60 | 100 | regression | -3.0 (1.7) | -0.2 (1.7) | -0.08 |
| noise | 60 | 100 | sum | -2.4 (1.7) | +2.1 (1.7) | -0.09 |
| line | 40 | 5 | 0.01 | +4.0 (1.8) |  | 0.82 |
| line | 40 | 5 | regression | +3.7 (1.8) | +8.0 (1.9) | 0.82 |
| line | 40 | 5 | sum | +3.3 (1.8) | +10.4 (2.0) | 0.82 |
| bent | 100 | 20 | 0.01 | +6.9 (1.5) |  | 0.32 |
| bent | 100 | 20 | regression | +3.2 (1.3) | +6.8 (1.4) | 0.39 |
| bent | 100 | 20 | sum | -0.2 (1.1) | +7.1 (1.3) | 0.41 |

With a penalty that is given, there is hardly anything of this, so it comes from the choice: the same observations choose and judge. The corrected error, for which one half chooses and the other half judges as in `YARF_tune()`, takes away most of it, and is 7 to 10% too high (of the mean squared error) where there was nothing to correct. For pure noise, the out-of-bag R^2 is below 0.
* **Outside, the intervals promise nothing**: they held between 18 and 89% of the responses. Those of a forest held between 19 and 88%, and fail in other places.

## Advice

Use `YARF_offset()` if some features have an effect that is about linear, or if you must predict outside of the data and know why the line should go on. Compare `rmse_oob` with that of `YARF()` and with `rmse_linear_oob`. With few observations and many features, look at `rmse_oob_corrected`, and try the lasso.

## How to run it

```sh
Rscript benchmarking/offset/compare.R --reps 20 --cores 2 --out offset.csv
Rscript benchmarking/offset/summarize.R --out report offset.csv
Rscript benchmarking/offset/honesty.R --reps 200 --cores 2
```

The first took 20 minutes with 2 processes on a busy computer, and about as much time of each processor. `.github/workflows/offset-benchmark.yaml` runs the first two by hand for any branch, tag or commit of the package that has the function.

Not compared: a lasso whose penalty is chosen for the sum, `mtry` and `nodesize` chosen together with the penalty (both in the paper), and the authors' own code.
