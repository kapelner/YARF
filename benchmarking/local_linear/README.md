# Local linear forests

`YARF_local_linear()` fits a ridge regression for each new observation, with the weights that a forest gives to the training observations (Friedberg, Tibshirani, Athey and Wager, 2020, [arXiv:1807.11408](https://arxiv.org/abs/1807.11408)).
Is this better than the forest, at the edges of the data and elsewhere? Is it better than one line for all observations, `YARF_offset()`? And are its out-of-bag errors those for new data?

The data are 7 simulations and the 7 regressions of `../data_sets.R`, with the same training and test data as in `../settings` (at most 1000 test observations). The simulations have uniform features:

* `softplus`, `cubic and lines`, `two S-curves`: equations 1, 8 and 26 of the paper, with 20, 20 and 5 features, and 500, 600 and 500 observations.
* `waves`: 5 sin(6 x_1) x_2 + 3 cos(6 x_3), smooth and without a line for all of the data, with 10 or 50 features.
* `no slopes`: steps in three features. `noise`: nothing at all. The method should not help here.

New observations are drawn like the training data; `edge` are those of them with a feature that matters within 0.1 of its smallest or largest value; `outside` have x_1 between 1 and 1.2.

What is compared: `forest`, the default with 500 trees; `local`, this function with this forest; `local_stepwise` with forward selection; `forest_same_time`, a forest with as many trees as take the time of `local`; `offset`, which has 950 trees in all; `honest` and `honest_local`, the same with `honest = TRUE`, as in the paper;
and of the authors' package grf 2.6.1 `grf`, `grf_local` and `grf_local_splits`, whose splits are by the residuals of regressions, which YARF does not have. The methods, the data and the 168 comparisons were fixed before any result was seen.

## What came out

20 repetitions on 2026-12-31, YARF 2.0.0, each with new training and test data. In brackets: standard errors over the repetitions. Mean RMSE for new data like the training data:

| data | forest | local | local_stepwise | forest_same_time | offset | honest | honest_local | grf | grf_local | grf_local_splits |
|---|---|---|---|---|---|---|---|---|---|---|
| softplus (eq. 1) | 4.599 | 4.603 | 4.588 | 4.598 | 4.600 | 4.575 | 4.575 | 4.543 | 4.546 | 4.537 |
| cubic and lines (eq. 8) | 2.689 | 1.166 | 1.166 | 2.689 | 1.045 | 3.331 | 1.122 | 3.173 | 1.141 | 1.140 |
| two S-curves (eq. 26) | 5.283 | 5.280 | 5.228 | 5.281 | 5.217 | 5.306 | 5.188 | 5.144 | 5.147 | 5.137 |
| waves | 1.273 | 1.273 | 1.239 | 1.272 | 1.268 | 1.586 | 1.569 | 1.164 | 1.136 | 1.101 |
| waves, 50 features | 1.468 | 1.468 | 1.439 | 1.467 | 1.475 | 1.834 | 1.834 | 1.569 | 1.576 | 1.496 |
| no slopes | 1.304 | 1.253 | 1.305 | 1.304 | 1.302 | 1.436 | 1.314 | 1.364 | 1.292 | 1.274 |
| noise | 0.512 | 0.512 | 0.512 | 0.512 | 0.513 | 0.502 | 0.502 | 0.502 | 0.502 | 0.502 |
| Friedman | 2.244 | 1.984 | 1.960 | 2.243 | 1.666 | 2.777 | 2.121 | 2.589 | 2.120 | 2.074 |
| Friedman, noisy | 5.483 | 5.487 | 5.421 | 5.484 | 5.363 | 5.811 | 5.545 | 5.743 | 5.542 | 5.543 |
| Friedman, 20% missing | 3.184 | 3.049 | 2.984 | 3.183 | 2.865 | 3.640 | 3.089 | 3.404 | 3.077 | 3.062 |
| linear, 50 features | 2.902 | 2.291 | 2.074 | 2.901 | 2.111 | 3.328 | 2.178 | 3.316 | 2.182 | 2.195 |
| automobile | 0.143 | 0.142 | 0.143 | 0.143 | 0.139 | 0.182 | 0.170 | 0.179 | 0.183 | 0.181 |
| triazine | 0.119 | 0.120 | 0.119 | 0.118 | 0.119 | 0.133 | 0.132 | 0.132 | 0.129 | 0.127 |
| red wine | 0.569 | 0.570 | 0.566 | 0.569 | 0.569 | 0.631 | 0.597 | 0.626 | 0.594 | 0.602 |

New data like the training data:

| data | local / forest | local / forest_same_time | local / offset | local_stepwise / local | honest_local / honest | local / grf_local |
|---|---|---|---|---|---|---|
| softplus (eq. 1) | +0.1 (0.1) | +0.1 (0.1) | +0.1 (0.1) | -0.3 (0.1) | +0.0 (0.1) | **+1.2 (0.2)** |
| cubic and lines (eq. 8) | **-56.6 (0.4)** | **-56.6 (0.4)** | **+11.6 (0.3)** | +0.0 (0.0) | **-66.3 (0.4)** | **+2.2 (0.2)** |
| two S-curves (eq. 26) | -0.1 (0.1) | -0.0 (0.1) | **+1.2 (0.2)** | **-1.0 (0.1)** | **-2.2 (0.2)** | **+2.6 (0.2)** |
| waves | -0.0 (0.0) | +0.0 (0.1) | +0.4 (0.2) | -2.7 (0.7) | -1.0 (0.4) | **+12.0 (0.8)** |
| waves, 50 features | +0.0 (0.0) | +0.1 (0.1) | -0.4 (0.3) | -2.1 (0.8) | +0.0 (0.0) | **-6.8 (0.4)** |
| no slopes | **-3.9 (0.5)** | **-3.9 (0.5)** | **-3.7 (0.5)** | **+4.2 (0.5)** | **-8.5 (0.5)** | **-3.0 (0.4)** |
| noise | +0.0 (0.0) | +0.0 (0.0) | -0.1 (0.1) | -0.0 (0.0) | +0.0 (0.0) | **+2.0 (0.1)** |
| Friedman | **-11.6 (0.6)** | **-11.6 (0.6)** | **+19.0 (0.6)** | -1.2 (0.4) | **-23.6 (0.6)** | **-6.4 (0.3)** |
| Friedman, noisy | +0.1 (0.1) | +0.1 (0.1) | **+2.3 (0.4)** | **-1.2 (0.2)** | **-4.6 (0.3)** | **-1.0 (0.2)** |
| Friedman, 20% missing | **-4.2 (0.3)** | **-4.2 (0.3)** | **+6.4 (0.4)** | **-2.1 (0.2)** | **-15.1 (0.5)** | -0.9 (0.2) |
| linear, 50 features | **-21.0 (0.4)** | **-21.0 (0.4)** | **+8.6 (0.5)** | **-9.5 (0.4)** | **-34.6 (0.4)** | **+5.0 (0.3)** |
| automobile | -0.4 (0.6) | -0.4 (0.6) | +2.5 (1.0) | +0.7 (0.9) | -6.4 (2.9) | **-22.2 (1.9)** |
| triazine | +1.0 (1.0) | +1.2 (1.0) | +1.1 (1.2) | -1.0 (1.0) | -0.9 (1.8) | **-7.4 (1.5)** |
| red wine | +0.1 (0.2) | +0.2 (0.2) | +0.2 (0.3) | **-0.7 (0.1)** | **-5.5 (0.4)** | **-4.0 (0.5)** |

At the edges:

| data | local / forest | local / forest_same_time | local / offset | local_stepwise / local | honest_local / honest | local / grf_local |
|---|---|---|---|---|---|---|
| softplus (eq. 1) | +0.0 (0.0) | +0.0 (0.0) | +0.1 (0.1) | -0.2 (0.2) | -0.1 (0.1) | +0.3 (0.2) |
| cubic and lines (eq. 8) | **-56.7 (0.4)** | **-56.7 (0.4)** | **+11.6 (0.3)** | +0.0 (0.0) | **-66.4 (0.4)** | **+2.2 (0.2)** |
| two S-curves (eq. 26) | -0.1 (0.2) | -0.1 (0.2) | **+1.4 (0.3)** | -0.8 (0.3) | **-3.3 (0.4)** | **+3.0 (0.4)** |
| waves | +0.0 (0.0) | +0.0 (0.1) | -0.0 (0.2) | -3.2 (0.9) | **-2.7 (0.5)** | **+11.8 (1.1)** |
| waves, 50 features | -0.0 (0.0) | +0.1 (0.1) | -0.6 (0.3) | -2.6 (1.0) | +0.0 (0.0) | **-7.8 (0.4)** |
| no slopes | **-8.8 (0.7)** | **-8.8 (0.7)** | **-8.8 (0.7)** | **+9.8 (0.8)** | **-13.8 (0.5)** | **-3.8 (0.5)** |
| noise | +0.0 (0.0) | +0.0 (0.0) | -0.1 (0.1) | -0.0 (0.0) | +0.0 (0.0) | **+2.4 (0.4)** |

Outside:

| data | local / forest | local / forest_same_time | local / offset | local_stepwise / local | honest_local / honest | local / grf_local |
|---|---|---|---|---|---|---|
| softplus (eq. 1) | +0.1 (0.1) | +0.1 (0.1) | +0.9 (0.2) | **-3.0 (0.5)** | -0.9 (0.4) | -1.5 (0.5) |
| cubic and lines (eq. 8) | **-37.8 (0.6)** | **-37.8 (0.6)** | **+15.1 (1.3)** | +0.0 (0.0) | **-45.1 (0.4)** | -0.4 (0.2) |
| two S-curves (eq. 26) | -1.0 (0.4) | -1.1 (0.4) | -1.1 (1.4) | +1.1 (1.2) | -2.7 (1.3) | **+2.5 (0.5)** |
| waves | +0.0 (0.0) | +0.2 (0.1) | **-7.5 (1.0)** | **+9.8 (1.3)** | **+26.9 (3.0)** | **-15.7 (1.0)** |
| waves, 50 features | +0.0 (0.0) | +0.1 (0.1) | -3.7 (1.2) | **+10.7 (1.9)** | +0.0 (0.0) | -2.3 (0.6) |
| no slopes | **-18.0 (1.0)** | **-18.0 (1.1)** | **-18.2 (1.1)** | **+22.0 (1.5)** | **-23.2 (0.7)** | -2.9 (1.0) |
| noise | -0.0 (0.1) | -0.1 (0.1) | -0.6 (0.3) | +0.0 (0.1) | +0.0 (0.0) | +3.5 (0.9) |

* **It never was clearly worse than the forest** for data like the training data, or at the edges, and clearly better on five of 14 data sets, by 4 to 57%. A forest with as many trees as take its time was as good as the usual one.
* **Where it did nothing**: for one feature under much noise, for S-curves and for both waves, which are smooth. For the waves, the infinite penalty was chosen each time: with all features in each regression, the slopes cost more than they bring.
* **`YARF_offset()` was clearly better on six data sets, and clearly worse on one.** Where a forest misses a slope, it is often the same one everywhere.
* **A wrong guess of ours**: we expected no gain for the steps without slopes, but it was 4%, and 9% at the edges. A slope can also make up for steps that the trees have not found, as for x_1 and x_2 here, of which neither has an effect alone.
* **Forward selection** was clearly better than all features on five data sets, by 1 to 10%, and clearly worse on one, the steps, where it leaves out x_1 and x_2.
* **Honest forests gain much more** (clearly on eight data sets, by 2 to 66%), as their leaves are larger. With slopes, their mean RMSE was below that of the usual forest with slopes on five data sets (2 to 5%, not tested), and above it on nine, by up to 25%.
* **Outside it is a bet**, as for every line: up to 38% better than the forest where the truth goes on, and with honest trees 27% worse for the waves.
* **Splits by residuals** (`grf_local_splits` against `grf_local`) changed the mean RMSE by -5 to +1%. This was not tested. The differences to grf itself come mostly from its other samples, leaves and number of features to try.

Outside of the training data, the mean RMSE was

| data | forest | local | local_stepwise | forest_same_time | offset | honest | honest_local | grf | grf_local | grf_local_splits |
|---|---|---|---|---|---|---|---|---|---|---|
| softplus (eq. 1) | 4.763 | 4.766 | 4.624 | 4.762 | 4.726 | 5.004 | 4.957 | 4.849 | 4.838 | 4.807 |
| cubic and lines (eq. 8) | 4.834 | 3.003 | 3.003 | 4.834 | 2.612 | 5.454 | 2.995 | 5.401 | 3.015 | 3.017 |
| two S-curves (eq. 26) | 5.354 | 5.297 | 5.360 | 5.354 | 5.367 | 5.423 | 5.277 | 5.149 | 5.172 | 5.140 |
| waves | 2.702 | 2.702 | 2.974 | 2.697 | 2.922 | 2.732 | 3.482 | 2.927 | 3.203 | 3.076 |
| waves, 50 features | 2.789 | 2.789 | 3.097 | 2.788 | 2.897 | 2.723 | 2.723 | 2.830 | 2.856 | 2.828 |
| no slopes | 1.264 | 1.037 | 1.265 | 1.265 | 1.268 | 1.404 | 1.079 | 1.332 | 1.068 | 1.052 |
| noise | 0.520 | 0.520 | 0.520 | 0.521 | 0.523 | 0.502 | 0.502 | 0.502 | 0.502 | 0.503 |

## Out-of-bag errors and intervals

By how many % the out-of-bag RMSE is above that for new data, and the share of new responses in the intervals from out-of-bag errors, in %.

| data | n | local | local, corrected | local_stepwise | forest | intervals of local | of forest | local, edge | forest, edge | local, outside | forest, outside |
|---|---|---|---|---|---|---|---|---|---|---|---|
| softplus (eq. 1) | 500 | -0.2 (1.0) | -0.0 (1.0) | -0.2 (0.9) | -0.0 (1.0) | 89.6 (0.4) | 89.7 (0.5) | 89.3 (0.6) | 89.4 (0.7) | 88.2 (0.5) | 88.2 (0.5) |
| cubic and lines (eq. 8) | 600 | +2.0 (1.0) | +2.1 (1.0) | +2.0 (1.0) | +0.9 (1.0) | 90.2 (0.4) | 90.0 (0.4) | 90.2 (0.4) | 90.0 (0.4) | 36.5 (0.8) | 56.6 (0.8) |
| two S-curves (eq. 26) | 500 | -1.0 (0.7) | -0.7 (0.7) | -0.9 (0.7) | -0.8 (0.7) | 89.4 (0.3) | 89.6 (0.3) | 89.3 (0.4) | 89.7 (0.4) | 89.0 (0.4) | 88.7 (0.4) |
| waves | 500 | +0.1 (0.7) | +0.1 (0.7) | +1.0 (0.8) | +0.1 (0.7) | 89.4 (0.3) | 89.4 (0.3) | 86.9 (0.5) | 86.9 (0.5) | 51.5 (1.1) | 51.5 (1.1) |
| waves, 50 features | 500 | +0.0 (0.6) | +0.0 (0.6) | +0.5 (0.8) | +0.0 (0.6) | 90.0 (0.3) | 90.0 (0.3) | 86.6 (0.5) | 86.6 (0.5) | 56.6 (0.9) | 56.6 (0.9) |
| no slopes | 500 | -0.3 (0.9) | -0.1 (0.9) | -0.2 (0.6) | -0.0 (0.6) | 89.8 (0.3) | 90.3 (0.3) | 91.8 (0.3) | 91.0 (0.4) | 94.3 (0.3) | 91.2 (0.5) |
| noise | 500 | +0.3 (0.9) | +0.4 (0.9) | +0.3 (0.9) | +0.3 (0.9) | 90.1 (0.3) | 90.2 (0.3) | 89.8 (0.4) | 89.8 (0.4) | 89.2 (0.4) | 89.3 (0.4) |
| Friedman | 500 | +3.1 (0.8) | +3.6 (0.8) | +1.7 (0.8) | +1.3 (0.8) | 90.9 (0.2) | 90.5 (0.3) |  |  |  |  |
| Friedman, noisy | 500 | -0.4 (0.8) | -0.1 (0.8) | -0.6 (0.8) | -0.1 (0.8) | 90.0 (0.4) | 90.0 (0.4) |  |  |  |  |
| Friedman, 20% missing | 500 | +0.6 (0.8) | +1.0 (0.8) | +0.4 (0.7) | +0.5 (0.9) | 90.2 (0.4) | 89.9 (0.3) |  |  |  |  |
| linear, 50 features | 500 | +4.4 (0.9) | +4.9 (0.9) | +1.4 (1.0) | +1.3 (0.7) | 91.8 (0.3) | 90.7 (0.3) |  |  |  |  |
| automobile | 161 | -4.5 (2.3) | -2.7 (2.5) | -4.8 (2.2) | -3.8 (2.5) | 87.6 (1.3) | 87.4 (1.6) |  |  |  |  |
| triazine | 149 | +6.2 (6.3) | +6.9 (6.3) | +7.4 (6.3) | +7.4 (6.3) | 90.0 (1.1) | 90.3 (1.1) |  |  |  |  |
| red wine | 1279 | +1.5 (1.2) | +1.7 (1.2) | +1.9 (1.3) | +1.9 (1.1) | 90.5 (0.4) | 90.5 (0.4) |  |  |  |  |

* The errors are those for new data, within about two standard errors, except for `linear, 50 features` and `Friedman`, where they are 4 and 3% too high: out of bag, only a third of the trees give weights.
* The intervals hold for data like the training data. Outside they promise nothing.

`honesty.R` has more repetitions (100) with few observations and 200 trees. `oob` is the penalty chosen by the out-of-bag error:

| truth | n | features | stepwise | penalty | out-of-bag MSE, % above that for new data | corrected | out-of-bag R^2 |
|---|---|---|---|---|---|---|---|
| noise | 60 | 100 | no | 0.01 | -14.4 (1.8) |  | -1.01 |
| noise | 60 | 100 | no | oob | -2.7 (2.2) | +0.7 (2.4) | -0.06 |
| noise | 60 | 100 | yes | 0.01 | +45.1 (5.8) |  | -2.10 |
| noise | 60 | 100 | yes | oob | -1.4 (2.1) | +0.3 (2.1) | -0.07 |
| line | 60 | 100 | no | 0.01 | -4.1 (2.3) |  | -0.13 |
| line | 60 | 100 | no | oob | -5.6 (2.1) | +1.3 (2.4) | 0.18 |
| line | 60 | 100 | yes | 0.01 | +45.3 (5.9) |  | -0.55 |
| line | 60 | 100 | yes | oob | +1.2 (2.5) | +8.6 (2.7) | 0.24 |
| noise | 100 | 5 | no | 0.01 | +3.1 (1.6) |  | -0.32 |
| noise | 100 | 5 | no | oob | +0.8 (1.5) | +2.0 (1.6) | -0.11 |
| noise | 100 | 5 | yes | 0.01 | +2.0 (1.5) |  | -0.13 |
| noise | 100 | 5 | yes | oob | +1.6 (1.5) | +1.7 (1.5) | -0.11 |
| line | 40 | 5 | no | 0.01 | +6.5 (2.8) |  | 0.41 |
| line | 40 | 5 | no | oob | +1.6 (2.6) | +9.0 (2.9) | 0.46 |
| line | 40 | 5 | yes | 0.01 | +10.4 (3.1) |  | 0.36 |
| line | 40 | 5 | yes | oob | +1.9 (2.6) | +8.8 (2.8) | 0.42 |
| bent | 100 | 20 | no | 0.01 | +5.7 (2.0) |  | 0.40 |
| bent | 100 | 20 | no | oob | +1.6 (1.5) | +1.7 (1.5) | 0.76 |
| bent | 100 | 20 | yes | 0.01 | +0.1 (1.9) |  | 0.74 |
| bent | 100 | 20 | yes | oob | -1.5 (1.6) | +1.7 (1.8) | 0.77 |

With a chosen penalty the error is about right, and the corrected one is right or too high. The first row is no leak, as the out-of-bag R^2 of -1 shows: with a tiny penalty and 100 features, the regressions of 60 observations follow the noise, and those out of bag, whose weights are on fewer observations, do so a little less than those for new data.

## Penalties, features and time

The quartiles of the penalty of `local`, and how often it was infinite, so that it is the forest. Seconds of one processor to fit 500 trees and all that follows, and for the predictions of 1000 new observations.

| data | 25% | 50% | 75% | infinite | features of local_stepwise | trees of forest_same_time | fit: forest | local | local_stepwise | offset | 1000 new: forest | local | local_stepwise |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| softplus (eq. 1) | 16 | Inf | Inf | 75% | 1.2 of 20 | 586 | 0.72 | 0.85 | 0.80 | 1.61 | 0.08 | 0.22 | 0.17 |
| cubic and lines (eq. 8) | 0.0039 | 0.0039 | 0.0039 | 0% | 20.0 of 20 | 588 | 0.82 | 0.97 | 0.96 | 1.97 | 0.08 | 0.28 | 0.27 |
| two S-curves (eq. 26) | 1 | 1 | 4 | 20% | 2.1 of 5 | 644 | 0.27 | 0.34 | 0.34 | 0.63 | 0.08 | 0.18 | 0.16 |
| waves | Inf | Inf | Inf | 100% | 1.5 of 10 | 597 | 0.45 | 0.55 | 0.52 | 0.99 | 0.08 | 0.17 | 0.15 |
| waves, 50 features | Inf | Inf | Inf | 100% | 2.2 of 50 | 610 | 1.40 | 1.72 | 1.48 | 2.96 | 0.08 | 0.22 | 0.17 |
| no slopes | 0.062 | 0.25 | 0.25 | 5% | 1.1 of 10 | 594 | 0.48 | 0.57 | 0.56 | 1.02 | 0.08 | 0.20 | 0.16 |
| noise | Inf | Inf | Inf | 85% | 0.1 of 10 | 602 | 0.49 | 0.59 | 0.57 | 1.10 | 0.09 | 0.19 | 0.17 |
| Friedman | 0.016 | 0.062 | 0.062 | 0% | 4.0 of 10 | 598 | 0.46 | 0.55 | 0.54 | 1.05 | 0.08 | 0.20 | 0.18 |
| Friedman, noisy | 1 | 4 | Inf | 30% | 4.0 of 10 | 600 | 0.46 | 0.55 | 0.54 | 1.03 | 0.08 | 0.19 | 0.17 |
| Friedman, 20% missing | 0.016 | 0.062 | 0.062 | 0% | 4.1 of 10 | 584 | 0.55 | 0.64 | 0.63 | 1.22 | 0.07 | 0.22 | 0.18 |
| linear, 50 features | 0.062 | 0.062 | 0.25 | 0% | 10.7 of 50 | 618 | 1.47 | 1.83 | 1.57 | 3.22 | 0.08 | 0.60 | 0.23 |
| automobile | 4 | 4 | 4 | 0% | 5.0 of 17 | 544 | 0.32 | 0.34 | 0.34 | 0.70 | 0.32 | 0.40 | 0.29 |
| triazine | Inf | Inf | Inf | 95% | 4.5 of 58 | 654 | 0.29 | 0.38 | 0.31 | 0.68 | 0.42 | 0.37 | 0.26 |
| red wine | 1 | 4 | 4 | 0% | 6.0 of 11 | 678 | 0.85 | 1.15 | 1.10 | 2.79 | 0.30 | 0.38 | 0.32 |

`cost.R`: milliseconds for each new observation, with 500 trees, and seconds for the out-of-bag errors of all nine penalties, of one processor:

| n | features | forest | local | out of bag |
|---|---|---|---|---|
| 500 | 5 | 0.08 | 0.19 | 0.1 |
| 500 | 20 | 0.10 | 0.33 | 0.1 |
| 500 | 50 | 0.05 | 0.46 | 0.3 |
| 5000 | 5 | 0.10 | 0.34 | 1.1 |
| 5000 | 20 | 0.10 | 0.49 | 1.9 |
| 5000 | 50 | 0.10 | 1.06 | 4.0 |
| 20000 | 5 | 0.15 | 0.61 | 5.7 |
| 20000 | 20 | 0.16 | 0.95 | 8.3 |
| 20000 | 50 | 0.15 | 1.43 | 18.0 |

## Advice

If you have a forest, `YARF_local_linear(forest)` costs little to try: compare `rmse_oob` with `rmse_forest_oob`. Try `stepwise = TRUE` if there are many features, and `YARF_offset()`, which was better more often. Do not trust any of them outside of the training data without a reason to believe in the line.

## How to run it

```sh
Rscript benchmarking/local_linear/compare.R --reps 20 --cores 2 --out local.csv
Rscript benchmarking/local_linear/summarize.R --out report local.csv
Rscript benchmarking/local_linear/honesty.R --reps 100 --cores 2
Rscript benchmarking/local_linear/cost.R
```

The first took 73 minutes of processor time on a very busy computer. `.github/workflows/local_linear-benchmark.yaml` runs the first two by hand for any branch, tag or commit of the package that has the function.

Not compared: the lasso for the choice of the features and tuned forests (both in the paper), and the paper's confidence intervals, which YARF does not have.
