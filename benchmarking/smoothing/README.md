# Smoothing a forest

A forest predicts steps. Two recent papers smooth them after the fit, without other trees: is one of them worth a place in YARF?

* **Kernel smoothing** (Liu, Luong, Boley and Schmidt, 2025, [arXiv:2505.06852](https://arxiv.org/abs/2505.06852)): each tree is averaged over points around the new observation, from a normal distribution (their equations 2 to 5), and a line follows (equation 3).
* **RanBu** (Mendonça dos Santos, Izbicki and Esteves, 2025, [arXiv:2510.23624](https://arxiv.org/abs/2510.23624)): a mean of all training responses with the weights exp(-(d / h)^2), where d is the share of the trees in which the two observations are in different leaves (their equation 2).

**Neither is worth it, and YARF has neither.** What helps is the line that Liu et al. draw after the smoothing, and it does nearly as much without it.

`prototypes.R` and `prototypes.cpp` have both, and `check.R` compares them with direct calculations. They are for this comparison only.

The data are 5 simulations, the 7 regressions of `../data_sets.R` with the same training and test data as in `../settings` (at most 1000 test observations), and 3 variants of these: two with only 100 training observations, as smoothing is said to help most there, and one with 100 more features that have no effect, where the paper reports the largest gains of RanBu.
The simulations have 10 uniform features, 500 training observations and noise with a standard deviation of 0.5, unless it says otherwise:

* `one peak, 100 rows`: 5 + 2x + 12 exp(-(x / 0.1)^2) for one feature between -1 and 1 and noise of 1, like figure 1 of Liu et al.;
* `waves`: 5 sin(6 x_1) x_2 + 3 cos(6 x_3), smooth and without a line for all of the data, with 500 or 100 rows;
* `steps`, for which trees are right, and `noise`, nothing at all. Smoothing should not help here.

What is compared, all from the same forest with 500 trees unless it says otherwise. Whatever is chosen is chosen by out-of-bag errors:

* `forest`: the default. `line`: a line through its out-of-bag predictions, `lm(y ~ y_oob)`. `leaves`: the best `nodesize` of 5, 10, 20 and 40.
* `kernel`: one width for the kernel in standard deviations of the features (0, 0.05, 0.1, 0.2, 0.3, 0.5 or 0.8), then the line. `kernel_no_line`: without it. `kernel_features`: a width for each feature, by gradients, then the line.
* `ten_trees` and `ten_trees_kernel`: 10 trees, and the paper's recommendation (EST-PD), a width for each feature and tree by the errors of single trees.
* `ranbu_forest`: RanBu with the best h of 0.05, 0.1, 0.15, 0.2, 0.3, 0.5 and 1. `ranbu_forest_line`: a line after that.
* `bushes`: 50 trees with at most 5 splits on the way to a leaf. `ranbu`: RanBu with these and h = 0.2, as in the paper. `ranbu_chosen`: with the best h.
* `offset`: `YARF_offset()`, a ridge regression first. `local`: `YARF_local_linear()`, a ridge regression at each new observation.

**The rule, fixed with the methods, the data and the comparisons before any result was seen.** A method is built only if its version with 500 trees

1. has on average an RMSE at least 2% below that of `line`, is clearly better than it on at least 4 of the 15 data sets and clearly worse on at most 1, and
2. is clearly better than both `offset` and `local` on at least 2 data sets.

## What came out

20 repetitions on 2027-01-01, each with new training and test data, with the branch of `YARF_local_linear()` (YARF 2.0.0). In brackets: standard errors over the repetitions. `better` and `worse`, and bold numbers, are for p < 0.05 after Holm's correction for all 255 comparisons.

On how many data sets the first one is clearly better or worse, and the mean change of the RMSE in %, below 0: the first one is better.

| comparison | better | worse | mean change, % |
|---|---|---|---|
| kernel / forest | 12 | 0 | -8.1 |
| kernel / line | 9 | 0 | -1.1 |
| kernel / leaves | 12 | 0 | -8.2 |
| kernel / offset | 5 | 4 | -0.2 |
| kernel / local | 9 | 1 | -4.3 |
| kernel_features / line | 10 | 1 | -1.4 |
| kernel_features / local | 9 | 1 | -4.6 |
| ranbu / forest | 3 | 9 | +3.9 |
| ranbu_chosen / forest | 4 | 7 | +0.9 |
| ranbu_forest / forest | 5 | 8 | +2.4 |
| ranbu_forest_line / line | 0 | 12 | +8.5 |
| ranbu_forest_line / local | 3 | 10 | +4.9 |
| ranbu_forest_line / kernel | 0 | 12 | +9.7 |
| line / forest | 11 | 0 | -7.0 |
| ten_trees_kernel / ten_trees | 10 | 1 | -5.3 |
| ten_trees_kernel / forest | 4 | 5 | +1.0 |
| ranbu / bushes | 5 | 4 | -3.4 |

Change of the RMSE for new data in %. Bold: a difference after Holm's correction for all 255 (5%).

Kernel smoothing:

| data | kernel / forest | kernel / line | kernel / leaves | kernel / offset | kernel / local | kernel_features / line | kernel_features / local |
|---|---|---|---|---|---|---|---|
| one peak, 100 rows | **-5.7 (1.1)** | **-6.2 (0.9)** | **-6.7 (0.8)** | **-5.7 (1.1)** | **-4.6 (1.0)** | **-5.7 (0.7)** | **-4.1 (0.8)** |
| waves | **-18.0 (0.5)** | **-1.4 (0.1)** | **-18.0 (0.5)** | **-18.0 (0.6)** | **-18.0 (0.5)** | **-2.1 (0.2)** | **-18.5 (0.5)** |
| waves, 100 rows | **-15.7 (1.0)** | -0.8 (0.3) | **-15.8 (1.0)** | **-16.0 (1.1)** | **-15.8 (1.0)** | **-1.9 (0.4)** | **-16.7 (1.1)** |
| steps | **-5.9 (0.4)** | +0.0 (0.0) | **-5.9 (0.4)** | **-5.9 (0.5)** | -2.2 (0.8) | **-0.8 (0.1)** | -3.0 (0.8) |
| noise | **-1.9 (0.2)** | +0.0 (0.1) | **-1.4 (0.2)** | **-2.1 (0.2)** | **-1.9 (0.2)** | +0.1 (0.1) | **-1.9 (0.2)** |
| Friedman | **-14.9 (0.7)** | **-1.3 (0.1)** | **-14.9 (0.7)** | **+14.6 (1.0)** | **-3.8 (0.7)** | **-2.3 (0.2)** | **-4.7 (0.7)** |
| Friedman, noisy | **-1.8 (0.2)** | **-0.7 (0.1)** | **-1.8 (0.1)** | +0.4 (0.3) | **-1.8 (0.2)** | **-0.9 (0.1)** | **-2.1 (0.2)** |
| Friedman, 20% missing | **-6.7 (0.4)** | **-0.6 (0.1)** | **-6.9 (0.4)** | **+3.7 (0.5)** | **-2.6 (0.4)** | **-1.0 (0.1)** | **-2.9 (0.3)** |
| linear, 50 features | **-14.0 (0.6)** | **-1.2 (0.2)** | **-14.1 (0.6)** | **+18.2 (0.9)** | **+8.9 (0.7)** | **-1.3 (0.1)** | **+8.8 (0.6)** |
| automobile | -0.8 (0.5) | +0.0 (0.0) | -0.8 (0.5) | +2.0 (0.8) | -0.4 (0.7) | +0.6 (0.2) | +0.2 (0.7) |
| triazine | +2.3 (0.8) | -0.1 (0.2) | +1.4 (0.7) | +2.3 (0.8) | +1.3 (1.2) | -0.6 (0.3) | +0.8 (1.3) |
| red wine | **-0.6 (0.1)** | +0.0 (0.0) | **-0.6 (0.1)** | -0.5 (0.3) | **-0.7 (0.2)** | **+0.2 (0.0)** | -0.5 (0.2) |
| Friedman, 100 rows | **-18.3 (1.0)** | **-1.5 (0.3)** | **-18.3 (1.0)** | **+10.7 (2.0)** | -4.5 (1.2) | **-2.1 (0.3)** | **-5.1 (1.2)** |
| red wine, 100 rows | -0.3 (0.3) | **-1.2 (0.3)** | -0.7 (0.3) | -0.2 (0.3) | -0.7 (0.5) | -1.0 (0.3) | -0.4 (0.6) |
| Friedman, 100 more features | **-14.5 (0.7)** | **-1.1 (0.1)** | **-14.5 (0.6)** | +0.7 (1.1) | **-14.5 (0.7)** | **-2.1 (0.3)** | **-15.4 (0.6)** |

RanBu:

| data | ranbu / forest | ranbu_chosen / forest | ranbu_forest / forest | ranbu_forest_line / line | ranbu_forest_line / local | ranbu_forest_line / kernel |
|---|---|---|---|---|---|---|
| one peak, 100 rows | **+6.8 (0.9)** | +2.4 (0.7) | **+10.5 (0.8)** | **+10.4 (0.6)** | **+12.3 (0.7)** | **+17.7 (1.6)** |
| waves | **-5.3 (0.8)** | **-5.0 (0.9)** | **-9.6 (0.5)** | **+7.1 (0.8)** | **-10.9 (0.5)** | **+8.7 (0.7)** |
| waves, 100 rows | **-5.7 (1.2)** | **-8.3 (1.1)** | **-9.9 (0.8)** | +1.3 (1.4) | **-14.0 (1.1)** | +2.1 (1.5) |
| steps | -2.1 (2.6) | -2.1 (2.6) | **-5.9 (0.8)** | -0.2 (0.8) | -2.3 (1.2) | -0.2 (0.8) |
| noise | **+5.5 (0.5)** | **-2.1 (0.2)** | **-2.1 (0.2)** | **+7.5 (1.1)** | **+5.5 (1.2)** | **+7.5 (1.1)** |
| Friedman | **+5.2 (0.6)** | **+4.2 (0.5)** | **+3.3 (0.5)** | **+19.3 (0.7)** | **+16.3 (0.7)** | **+20.9 (0.8)** |
| Friedman, noisy | **+9.8 (0.6)** | **+2.5 (0.2)** | **+13.1 (0.4)** | **+10.9 (0.2)** | **+9.6 (0.2)** | **+11.6 (0.3)** |
| Friedman, 20% missing | **+8.8 (0.5)** | **+2.3 (0.3)** | **+9.6 (0.3)** | **+16.8 (0.5)** | **+14.5 (0.4)** | **+17.5 (0.6)** |
| linear, 50 features | **+5.0 (0.6)** | **+3.0 (0.4)** | **+1.2 (0.2)** | **+15.2 (0.5)** | **+26.9 (0.7)** | **+16.5 (0.6)** |
| automobile | +1.1 (2.0) | +0.1 (1.6) | +6.1 (2.0) | +6.5 (2.0) | +6.0 (1.6) | +6.5 (2.0) |
| triazine | **+12.0 (2.5)** | **+11.0 (2.4)** | **+17.8 (2.0)** | **+6.1 (0.9)** | **+7.6 (1.3)** | **+6.2 (0.9)** |
| red wine | **+9.0 (0.5)** | **+7.0 (0.4)** | **+7.2 (0.6)** | **+7.6 (0.7)** | **+6.8 (0.7)** | **+7.6 (0.7)** |
| Friedman, 100 rows | +3.0 (1.1) | -1.0 (0.9) | -0.9 (0.8) | **+14.0 (1.3)** | **+10.5 (1.2)** | **+15.7 (1.3)** |
| red wine, 100 rows | **+13.6 (1.0)** | **+5.8 (0.6)** | **+7.0 (0.6)** | **+2.5 (0.4)** | **+3.0 (0.7)** | **+3.7 (0.5)** |
| Friedman, 100 more features | **-5.0 (0.7)** | **-4.4 (0.6)** | **-6.2 (0.5)** | **+4.8 (0.7)** | **-9.4 (0.5)** | **+6.0 (0.7)** |

The line, and the settings of the papers:

| data | line / forest | ten_trees_kernel / ten_trees | ten_trees_kernel / forest | ranbu / bushes |
|---|---|---|---|---|
| one peak, 100 rows | +0.5 (0.3) | -4.6 (1.3) | -2.5 (1.4) | **+10.5 (1.3)** |
| waves | **-16.8 (0.5)** | **-14.1 (0.6)** | -4.4 (1.1) | **-29.0 (0.7)** |
| waves, 100 rows | **-15.0 (0.9)** | **-5.3 (0.7)** | +5.0 (1.7) | **-11.7 (1.1)** |
| steps | **-5.9 (0.4)** | **-5.2 (0.4)** | +1.6 (1.2) | **-14.8 (2.3)** |
| noise | **-1.9 (0.2)** | **-6.3 (0.2)** | **-1.9 (0.1)** | **+6.7 (0.5)** |
| Friedman | **-13.8 (0.7)** | **-15.1 (0.5)** | **-6.5 (0.6)** | **-11.9 (0.6)** |
| Friedman, noisy | **-1.1 (0.1)** | **-4.4 (0.3)** | +0.7 (0.2) | **+6.7 (0.6)** |
| Friedman, 20% missing | **-6.1 (0.4)** | **-2.1 (0.4)** | **+4.8 (0.5)** | +1.4 (0.5) |
| linear, 50 features | **-13.0 (0.6)** | **-8.9 (0.4)** | **-2.8 (0.4)** | +0.1 (0.5) |
| automobile | -0.8 (0.5) | +4.2 (1.5) | **+9.5 (2.1)** | -4.8 (2.1) |
| triazine | +2.4 (0.7) | +4.4 (1.9) | **+9.0 (1.9)** | +7.3 (3.3) |
| red wine | **-0.6 (0.1)** | **+5.0 (0.6)** | **+10.5 (0.6)** | -1.4 (0.6) |
| Friedman, 100 rows | **-17.0 (1.0)** | **-6.2 (0.9)** | -0.5 (1.4) | -1.6 (1.1) |
| red wine, 100 rows | +1.0 (0.3) | -2.2 (0.6) | **+2.3 (0.4)** | **+12.6 (1.0)** |
| Friedman, 100 more features | **-13.6 (0.7)** | **-15.1 (0.4)** | **-7.4 (0.5)** | **-11.1 (0.6)** |

* **Kernel smoothing fails the first condition.** It was never clearly worse than the line and clearly better on 9 data sets, but by 1.1% on average, not 2%, and by less than 2% on all but one. A width for each feature gives 1.4%, and was clearly worse than the line once, by 0.2%. The second condition holds: for the peak, the waves and `noise` it was better than both kinds of
  linear models, though all but the peak is mostly the line again.
* **The exception is the peak in one dimension**, like the figure by which the paper explains the method: 6% better than the line. With 10 features or more, the mean of 500 random trees is probably smooth enough already.
* **The line does the work.** Smoothing alone (`kernel_no_line`) changed the RMSE by -0.4% on average, and the line alone by -7.0% (the first one was not tested). A forest predicts too close to the middle, and the line, with a median slope of up to 2, stretches its predictions. It was never clearly worse than the forest; its largest mean loss was
  2.4% (triazine, 149 observations).
* **The gain in the paper is there, for its 10 trees**: smoothing them lowered the RMSE by 5% on average, about what the paper reports (10% of the squared error). But 490 more trees do that too: 10 smoothed trees were clearly better than the usual forest on 4 data sets and clearly worse on 5.
* **RanBu is worse than the usual forest**: clearly on 9 of 15 data sets, by up to 14%, and better on 3, by 5 to 6%, the two waves and the 100 features without an effect. Against the forest that it is made of (`bushes`), it was clearly better on 5 and worse on 4. With the best h, or with all of the usual forest, it was still
  worse more often than better, and it never was clearly better than the line. The paper too has it better than a full forest on only 4 of 26 real data sets.
* **Few rows** did not make smoothing more useful, apart from the peak: 1 to 2% better than the line with 100 rows, as with 500.
* **Larger leaves** are no way to smooth: the best `nodesize` was mostly the default.
* **For lines, linear models are better**: `YARF_offset()` was better than the kernel on 4 data sets, by up to 15%.

## Mean RMSE

| data | n | forest | line | leaves | kernel | kernel_no_line | kernel_features | ranbu_forest | ranbu_forest_line | ten_trees | ten_trees_kernel | bushes | ranbu | ranbu_chosen | offset | local |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| one peak, 100 rows | 100 | 1.245 | 1.251 | 1.259 | 1.175 | 1.184 | 1.180 | 1.376 | 1.380 | 1.272 | 1.215 | 1.204 | 1.330 | 1.274 | 1.244 | 1.231 |
| waves | 500 | 1.272 | 1.059 | 1.272 | 1.044 | 1.271 | 1.037 | 1.150 | 1.134 | 1.417 | 1.218 | 1.697 | 1.206 | 1.211 | 1.273 | 1.272 |
| waves, 100 rows | 100 | 1.833 | 1.559 | 1.836 | 1.547 | 1.835 | 1.531 | 1.652 | 1.581 | 2.036 | 1.930 | 1.959 | 1.733 | 1.685 | 1.839 | 1.835 |
| steps | 500 | 1.310 | 1.234 | 1.310 | 1.234 | 1.310 | 1.224 | 1.235 | 1.233 | 1.407 | 1.333 | 1.505 | 1.296 | 1.296 | 1.310 | 1.259 |
| noise | 500 | 0.512 | 0.503 | 0.510 | 0.503 | 0.507 | 0.503 | 0.501 | 0.541 | 0.536 | 0.502 | 0.507 | 0.541 | 0.501 | 0.513 | 0.512 |
| Friedman | 500 | 2.244 | 1.935 | 2.244 | 1.910 | 2.241 | 1.891 | 2.318 | 2.307 | 2.472 | 2.098 | 2.678 | 2.360 | 2.338 | 1.666 | 1.984 |
| Friedman, noisy | 500 | 5.483 | 5.423 | 5.486 | 5.386 | 5.474 | 5.373 | 6.198 | 6.012 | 5.780 | 5.523 | 5.642 | 6.021 | 5.619 | 5.363 | 5.487 |
| Friedman, 20% missing | 500 | 3.184 | 2.989 | 3.189 | 2.970 | 3.185 | 2.961 | 3.488 | 3.491 | 3.409 | 3.337 | 3.415 | 3.462 | 3.257 | 2.865 | 3.049 |
| linear, 50 features | 500 | 2.902 | 2.526 | 2.906 | 2.496 | 2.902 | 2.493 | 2.936 | 2.909 | 3.095 | 2.820 | 3.042 | 3.046 | 2.988 | 2.111 | 2.291 |
| automobile | 161 | 0.143 | 0.142 | 0.143 | 0.142 | 0.143 | 0.143 | 0.152 | 0.151 | 0.151 | 0.157 | 0.152 | 0.145 | 0.143 | 0.139 | 0.142 |
| triazine | 149 | 0.119 | 0.122 | 0.120 | 0.122 | 0.119 | 0.121 | 0.140 | 0.129 | 0.124 | 0.129 | 0.124 | 0.134 | 0.133 | 0.119 | 0.120 |
| red wine | 1279 | 0.569 | 0.566 | 0.569 | 0.566 | 0.569 | 0.567 | 0.610 | 0.609 | 0.600 | 0.629 | 0.630 | 0.621 | 0.609 | 0.569 | 0.570 |
| Friedman, 100 rows | 100 | 3.092 | 2.567 | 3.094 | 2.529 | 3.090 | 2.513 | 3.063 | 2.926 | 3.285 | 3.085 | 3.234 | 3.183 | 3.062 | 2.284 | 2.645 |
| red wine, 100 rows | 100 | 0.681 | 0.688 | 0.685 | 0.680 | 0.683 | 0.681 | 0.729 | 0.705 | 0.713 | 0.698 | 0.687 | 0.774 | 0.721 | 0.681 | 0.685 |
| Friedman, 100 more features | 500 | 2.754 | 2.382 | 2.754 | 2.356 | 2.750 | 2.331 | 2.583 | 2.496 | 3.004 | 2.552 | 2.945 | 2.618 | 2.634 | 2.339 | 2.754 |

## Out-of-bag errors

By how many % the out-of-bag RMSE is above that for new data.

| data | forest | line | kernel | kernel_features | ranbu_forest | ranbu_forest_line | ranbu_chosen | ten_trees_kernel |
|---|---|---|---|---|---|---|---|---|
| one peak, 100 rows | +1.7 (2.6) | +3.6 (2.5) | +3.3 (2.6) | +2.5 (2.4) | +0.9 (2.9) | +1.2 (2.4) | +0.8 (2.5) | -0.7 (2.5) |
| waves | -0.5 (0.8) | +0.8 (0.7) | +0.3 (0.7) | -0.3 (0.7) | +1.5 (0.7) | +2.4 (0.7) | +6.8 (1.2) | +2.2 (1.0) |
| waves, 100 rows | +3.0 (1.5) | +5.0 (1.7) | +4.3 (1.7) | +2.0 (1.5) | +1.8 (2.2) | +4.7 (2.4) | +7.7 (2.2) | -4.2 (1.8) |
| steps | -0.4 (0.5) | +0.3 (0.6) | +0.3 (0.6) | -0.4 (0.6) | -0.2 (1.2) | -0.0 (1.2) | +4.3 (1.6) | -2.2 (0.7) |
| noise | +0.6 (0.8) | -0.2 (1.0) | -0.2 (0.9) | -0.3 (0.9) | +0.1 (0.9) | -28.7 (3.7) | +0.1 (0.9) | -2.0 (0.8) |
| Friedman | +1.3 (0.8) | +2.0 (1.1) | +1.5 (1.1) | +0.9 (1.1) | +1.9 (1.2) | +2.3 (1.2) | +4.9 (0.9) | +4.1 (1.1) |
| Friedman, noisy | -0.1 (0.8) | +0.4 (0.9) | -0.1 (0.8) | -0.7 (0.8) | -0.3 (0.8) | -0.0 (0.9) | +1.4 (0.8) | -3.5 (0.8) |
| Friedman, 20% missing | +0.5 (0.9) | +1.3 (0.9) | +1.0 (0.9) | +0.2 (0.9) | +0.2 (1.0) | +0.3 (1.0) | +3.4 (0.9) | -1.5 (1.0) |
| linear, 50 features | +1.3 (0.7) | +3.0 (1.1) | +2.6 (1.0) | +0.8 (1.0) | +2.3 (0.9) | +3.3 (0.9) | +3.5 (0.8) | -6.8 (0.8) |
| automobile | -3.8 (2.5) | -3.3 (2.5) | -3.3 (2.5) | -4.5 (2.5) | -1.7 (2.6) | -0.7 (2.7) | +2.3 (3.0) | -10.1 (3.3) |
| triazine | +7.4 (6.3) | +6.4 (6.4) | +6.0 (6.3) | +5.4 (6.3) | -0.6 (5.7) | +6.2 (6.5) | +5.2 (7.1) | -7.1 (5.1) |
| red wine | +1.9 (1.1) | +2.2 (1.2) | +2.2 (1.2) | +2.1 (1.2) | +1.2 (1.2) | +1.3 (1.2) | +2.2 (1.2) | -1.4 (1.1) |
| Friedman, 100 rows | -1.0 (1.7) | +4.9 (2.1) | +4.4 (2.1) | +2.2 (2.0) | -1.1 (2.0) | +2.8 (2.4) | +4.1 (1.8) | -8.7 (2.0) |
| red wine, 100 rows | +1.4 (2.9) | +2.0 (3.0) | +1.7 (3.0) | -0.7 (2.7) | -3.4 (2.5) | +0.5 (2.9) | -2.6 (2.7) | -9.7 (2.7) |
| Friedman, 100 more features | +0.6 (0.9) | +1.3 (0.9) | +1.0 (0.9) | -0.1 (0.9) | +1.8 (1.0) | +4.0 (0.9) | +3.8 (0.9) | -5.7 (1.0) |

The errors of `line`, `kernel` and `ranbu_forest_line` leave each observation out of its own line, but not out of the choice of the widths and of h. Most are right or a little too high. Those of the 10 trees are too low, by up to 10%, and so is the one of `ranbu_forest_line` for `noise`, by 29%: its out-of-bag predictions with h = 1 are nearly the mean of all others, which falls
when the response of the observation itself is high. A line through these finds this, and it is a leak. RanBu would need another error if it were built.

## Settings

Medians: the slope of the line, nodesize, widths in standard deviations of the features, h of RanBu.

| data | line | leaves | kernel | kernel_features | ranbu_forest | ranbu_chosen | ten_trees_kernel |
|---|---|---|---|---|---|---|---|
| one peak, 100 rows | 0.97 | 5 | 0.05 | 0.049 | 0.3 | 0.3 | 0.063 |
| waves | 1.3 | 5 | 0.05 | 0.082 | 0.2 | 0.2 | 0.53 |
| waves, 100 rows | 1.6 | 5 | 0.05 | 0.085 | 0.3 | 0.3 | 0.51 |
| steps | 1.5 | 5 | 0 | 0.05 | 0.2 | 0.2 | 0.62 |
| noise | -0.16 | 40 | 0.8 | 1.1 | 1 | 1 | 1.5 |
| Friedman | 1.3 | 5 | 0.1 | 0.12 | 0.2 | 0.3 | 0.56 |
| Friedman, noisy | 1.2 | 5 | 0.2 | 0.23 | 0.2 | 0.3 | 0.76 |
| Friedman, 20% missing | 1.4 | 5 | 0.1 | 0.15 | 0.2 | 0.3 | 0.77 |
| linear, 50 features | 2 | 7.5 | 0.1 | 0.13 | 0.15 | 0.3 | 0.86 |
| automobile | 1 | 5 | 0 | 0.017 | 0.2 | 0.3 | 0.2 |
| triazine | 1.1 | 5 | 0.1 | 0.1 | 0.4 | 0.3 | 0.5 |
| red wine | 1.1 | 5 | 0 | 0.01 | 0.3 | 0.3 | 0.51 |
| Friedman, 100 rows | 1.6 | 5 | 0.1 | 0.1 | 0.3 | 0.3 | 0.69 |
| red wine, 100 rows | 0.99 | 10 | 0.3 | 0.51 | 0.5 | 0.5 | 0.8 |
| Friedman, 100 more features | 1.5 | 10 | 0.1 | 0.094 | 0.15 | 0.3 | 0.65 |

## Time

Times that of the forest, for the fit with all that it needs and for predictions, and seconds of one processor for 1000 predictions.

| method | fit | predict | 1000 predictions |
|---|---|---|---|
| forest | 1.0 | 1.0 | 0.05 |
| line | 1.0 | 0.9 | 0.04 |
| leaves | 2.6 | 0.9 | 0.04 |
| kernel | 8.0 | 15.4 | 0.98 |
| kernel_no_line | 8.5 | 15.3 | 0.98 |
| kernel_features | 13.0 | 21.1 | 1.10 |
| ranbu_forest | 1.2 | 1.7 | 0.08 |
| ranbu_forest_line | 1.2 | 1.7 | 0.08 |
| ten_trees | 0.0 | 0.1 | 0.01 |
| ten_trees_kernel | 1.6 | 0.9 | 0.05 |
| bushes | 0.0 | 0.1 | 0.01 |
| ranbu | 0.1 | 0.3 | 0.02 |
| ranbu_chosen | 0.1 | 0.3 | 0.02 |
| offset | 2.2 | 1.0 | 0.05 |
| local | 1.3 | 4.3 | 0.20 |

The kernel visits a large part of each tree for each prediction, not one way to a leaf. A real implementation would be faster than this prototype, but hardly 15 times as fast. RanBu with 50 bushes is fast, but so are these bushes without it, and their predictions are worse than those of the usual forest.

## What is different from the papers

* The kernel is the normal one; the paper found no difference to the hyperbolic secant. Factors (as dummies), other features with two values, and missing values are not smoothed: the papers say nothing about them.
* In `kernel` and `kernel_features`, the widths are chosen by the error of the whole forest, not by that of single trees. Single trees vary more, and so take widths that are too large for 500 of them. `ten_trees_kernel` follows the paper. The optimizer is a plain Adam with 30 steps, for `kernel_features` with the first 100 trees.
* The paper tunes the depth of its 10 trees, and tries 80% of the features in each node. Here both are YARF's defaults. RanBu's trees come from YARF too, not from ranger.
* Neither the quantiles of RanBu, nor DiNo, the other method of its paper, nor classifications were tried.
* A mistake that was corrected after a first run: `red wine, 100 rows` took the first rows of the training data, which are in the order of the file, so all out-of-bag errors were 20 to 31% too low. Now they are drawn, and this data set was run again. Neither method passed the rule before that either.

## Advice

Look at `coef(lm(y ~ y_oob))` of a regression forest: if the slope is far above 1, predictions on this line are better, at no cost. With `line = coef(lm(fit$y ~ fit$y_oob))` they are `line[1] + line[2] * predict(fit, X)`. Then try `YARF_offset()` if there may be a linear trend.

## How to run it

```sh
Rscript benchmarking/smoothing/check.R
Rscript benchmarking/smoothing/compare.R --reps 20 --cores 2 --out smoothing.csv
Rscript benchmarking/smoothing/summarize.R --out report smoothing.csv
```

The second took 73 minutes of processor time. `.github/workflows/smoothing-benchmark.yaml` runs all by hand for any branch, tag or commit of the package.
