# A regression forest on a line

The predictions of a forest are too close to the middle. `YARF_calibrate()` puts those of a regression on the line of `lm(y ~ y_oob)`. Is that better for new data, where does it harm, and are the out-of-bag errors after it honest?

**In short:** yes, by 8% of the RMSE on average over 22 data sets, clearly on 17 of them, and it was clearly worse on none. On the three real data sets little was won: -0.8%, -0.6%, and +2.4%, a loss. The errors are honest, and a plain line with a slope of at least 0 was as good as or better than more careful rules.

## What is compared

The data are the 7 regressions of `../data_sets.R`, with the same training and test data as in `../settings`, and 15 simulations with 10 uniform features and a known mean (`common.R`): Friedman's function with 50, 100 and 200 observations, a linear trend with little noise, waves, steps, much noise, nothing but
noise with 50 to 1000 observations, noise with heavy tails (t with 3 degrees of freedom) and a skewed response that is never negative. The RMSE of a simulation has the variance of new noise in it.

All lines are for the same forest with 500 trees:

* `line`: what `YARF_calibrate()` does, least squares of the responses on the out-of-bag predictions with a slope of at least 0. A negative slope says that the forest is right when it is turned upside down. That only happens by chance, or because an out-of-bag prediction is a mean of the *other* responses, and so the lower, the higher the one
  of its own observation is. The script also checks that the package gives the line that is calculated in R.
* `any slope`: `lm(y ~ y_oob)`, as `corr.bias = TRUE` in the R package randomForest.
* `slope of at least 1`: never closer to the mean than the forest.
* `only if clearly better`: the forest stays, unless the squared error of the line, with each observation left out of its own line, is lower by more than one standard error of the difference, like the rule of `YARF_tune()`.

`YARF_boost_once()` has 500 trees in each of its two forests, and `YARF_offset()` 500 trees after a ridge regression.

**The rule, written down before any result was seen.** `YARF_calibrate()` does what `line` does, unless `slope of at least 1` or `only if clearly better` is

1. clearly better than it on at least 3 data sets and clearly worse on at most 1, with a mean change of the RMSE over all data sets of -0.5% or less, or
2. not clearly worse than the forest on any data set, while `line` is on at least 2.

And the slope is corrected for the number of trees (see below) if this lowers the RMSE by at least 0.5% on average with 100 trees or more.

## What came out

20 repetitions on 2027-01-01, each with new data. In brackets: standard errors over the repetitions. Clearly better or worse, and bold: p < 0.05 after Holm's correction for all 176 cells.

The RMSE of the first one against that of the second one for new data; below 0, the first one is better.

| comparison | clearly better | clearly worse | mean change, % | largest mean loss, % |
|---|---|---|---|---|
| line / forest | 17 | 0 | -8.1 | +2.4 |
| any slope / line | 0 | 0 | +0.1 | +0.9 |
| slope of at least 1 / line | 0 | 4 | +0.5 | +3.5 |
| only if clearly better / line | 0 | 1 | +0.4 | +4.4 |
| slope of at least 1 / forest | 13 | 0 | -7.7 | +1.7 |
| only if clearly better / forest | 13 | 0 | -7.8 | +0.1 |
| line / YARF_boost_once() | 9 | 7 | +0.8 | +16.9 |
| line / YARF_offset() | 7 | 8 | +4.4 | +70.0 |

* **Neither rule passes, so the line is the plain one.** A slope of at least 1 gives the gain for pure noise away, and nothing else changes much. Waiting until the line is clearly better helped where the line lost a little (triazine, much noise with 100 rows), and cost more elsewhere, as with 50 rows and heavy tails.
* **Where does it harm?** Nowhere clearly. The largest mean loss was 2.4% (standard error 0.7) for triazine with 149 observations, which would be clear if it were the only comparison. With much noise and 100 observations it was 0.5%.
* **Other methods are better where the signal is strong**: `YARF_offset()` if there is a linear trend, `YARF_boost_once()` for all smooth signals, by 3 to 17%. With noise, the line is the safer choice: boosting was 3 to 10% worse there. The line takes a fraction of a second.
* A limit at 0 instead of `any slope` changed the RMSE only for pure noise, by up to 0.9%, and protects from the worst case: with a single leaf in each tree, `lm()` finds a steep line that falls, and believes in it. The tests have an example.

The change of the RMSE in %.

| data | n | RMSE of the forest | line / forest | any slope / line | slope of at least 1 / line | only if clearly better / line | slope of at least 1 / forest | only if clearly better / forest | line / YARF_boost_once() | line / YARF_offset() |
|---|---|---|---|---|---|---|---|---|---|---|
| Friedman | 500 | 2.25 | **-14.6 (0.6)** | +0.0 (0.0) | +0.0 (0.0) | +0.0 (0.0) | **-14.6 (0.6)** | **-14.6 (0.6)** | **+15.0 (0.5)** | **+14.7 (0.8)** |
| Friedman, noisy | 500 | 5.5 | **-1.1 (0.1)** | +0.0 (0.0) | +0.0 (0.0) | +0.5 (0.1) | **-1.1 (0.1)** | -0.5 (0.1) | -0.5 (0.2) | **+1.1 (0.3)** |
| Friedman, 20% missing | 500 | 3.17 | **-6.3 (0.3)** | +0.0 (0.0) | +0.0 (0.0) | +0.0 (0.0) | **-6.3 (0.3)** | **-6.3 (0.3)** | **+3.1 (0.1)** | **+4.3 (0.4)** |
| linear, 50 features | 500 | 2.9 | **-13.7 (0.5)** | +0.0 (0.0) | +0.0 (0.0) | +0.0 (0.0) | **-13.7 (0.5)** | **-13.7 (0.5)** | +0.6 (0.4) | **+18.1 (0.7)** |
| automobile | 161 | 0.143 | -0.8 (0.5) | +0.0 (0.0) | +0.0 (0.0) | +0.8 (0.5) | -0.8 (0.5) | +0.0 (0.0) | +2.4 (1.5) | +2.0 (0.8) |
| triazine | 149 | 0.119 | +2.4 (0.7) | +0.0 (0.0) | -0.7 (0.4) | -2.4 (0.7) | +1.7 (0.7) | +0.0 (0.0) | -1.6 (2.4) | +2.4 (0.7) |
| red wine | 1279 | 0.569 | **-0.6 (0.1)** | +0.0 (0.0) | +0.0 (0.0) | +0.3 (0.1) | **-0.6 (0.1)** | -0.3 (0.1) | -0.2 (0.4) | -0.5 (0.3) |
| Friedman, 50 rows | 50 | 3.53 | **-15.3 (1.0)** | +0.0 (0.0) | +0.0 (0.0) | +4.4 (1.8) | **-15.3 (1.0)** | **-11.0 (1.7)** | **+4.6 (0.7)** | **+11.5 (1.3)** |
| Friedman, 100 rows | 100 | 3.05 | **-19.5 (1.4)** | +0.0 (0.0) | +0.0 (0.0) | +0.0 (0.0) | **-19.5 (1.4)** | **-19.5 (1.4)** | **+6.3 (1.1)** | **+10.7 (1.3)** |
| Friedman, 200 rows | 200 | 2.65 | **-18.6 (0.9)** | +0.0 (0.0) | +0.0 (0.0) | +0.0 (0.0) | **-18.6 (0.9)** | **-18.6 (0.9)** | **+10.3 (0.8)** | **+9.6 (1.0)** |
| line, little noise | 200 | 0.644 | **-42.2 (1.6)** | +0.0 (0.0) | +0.0 (0.0) | +0.0 (0.0) | **-42.2 (1.6)** | **-42.2 (1.6)** | **+8.0 (1.5)** | **+70.0 (1.6)** |
| waves | 500 | 1.27 | **-19.2 (0.6)** | +0.0 (0.0) | +0.0 (0.0) | +0.0 (0.0) | **-19.2 (0.6)** | **-19.2 (0.6)** | **+16.9 (0.6)** | **-18.9 (0.7)** |
| steps | 500 | 1.11 | **-3.5 (0.2)** | +0.0 (0.0) | +0.0 (0.0) | +0.0 (0.0) | **-3.5 (0.2)** | **-3.5 (0.2)** | **-2.9 (0.1)** | **-3.5 (0.2)** |
| steps, 100 rows | 100 | 1.43 | **-13.7 (0.8)** | +0.0 (0.0) | +0.0 (0.0) | +0.0 (0.0) | **-13.7 (0.8)** | **-13.7 (0.8)** | **-2.3 (0.5)** | **-13.8 (1.1)** |
| much noise | 500 | 15.5 | -0.2 (0.1) | +0.0 (0.0) | +0.2 (0.1) | +0.2 (0.1) | +0.0 (0.0) | +0.0 (0.1) | **-3.2 (0.2)** | -0.2 (0.1) |
| much noise, 100 rows | 100 | 10.8 | +0.5 (0.3) | +0.1 (0.1) | -0.4 (0.3) | -0.4 (0.2) | +0.1 (0.1) | +0.1 (0.2) | **-3.0 (0.5)** | +0.3 (0.4) |
| only noise, 50 rows | 50 | 1.05 | **-3.2 (0.3)** | +0.9 (0.3) | **+3.3 (0.3)** | +1.6 (0.5) | +0.0 (0.1) | -1.6 (0.4) | **-10.3 (0.6)** | **-3.8 (0.4)** |
| only noise, 100 rows | 100 | 1.05 | **-3.5 (0.2)** | +0.6 (0.2) | **+3.5 (0.2)** | +1.0 (0.4) | +0.0 (0.0) | **-2.4 (0.4)** | **-10.0 (0.4)** | **-4.0 (0.3)** |
| only noise, 200 rows | 200 | 1.03 | **-2.6 (0.1)** | +0.4 (0.2) | **+2.6 (0.1)** | +0.7 (0.3) | -0.0 (0.0) | **-1.9 (0.3)** | **-7.2 (0.2)** | **-2.7 (0.1)** |
| only noise, 1000 rows | 1000 | 1.02 | **-1.7 (0.0)** | +0.0 (0.0) | **+1.7 (0.0)** | +0.0 (0.0) | -0.0 (0.0) | **-1.7 (0.0)** | **-4.4 (0.1)** | **-1.7 (0.0)** |
| heavy tails | 200 | 5.86 | **-1.4 (0.2)** | +0.0 (0.0) | +0.0 (0.0) | **+1.3 (0.2)** | **-1.4 (0.2)** | -0.1 (0.1) | -0.8 (0.3) | +0.5 (0.3) |
| skewed, positive | 500 | 8.9 | -0.4 (0.3) | +0.0 (0.0) | +0.3 (0.2) | +0.4 (0.3) | -0.1 (0.1) | +0.0 (0.0) | **-4.1 (0.8)** | -0.4 (0.3) |

## The slope, the reported errors, and predictions outside of the range

The slope: median, smallest and largest of `lm(y ~ y_oob)`. Then by how many % the reported RMSE is above that for new data, and the shares of the new predictions that are outside of the range of the training responses, and below 0 if no response is.

| data | slope | reported: forest | line | YARF_offset() | outside: forest | line | below 0: line |
|---|---|---|---|---|---|---|---|
| Friedman | 1.33 (1.30 to 1.37) | +0.9 (0.7) | +1.3 (0.7) | +2.5 (0.9) | 0% | 0.007% |  |
| Friedman, noisy | 1.21 (1.12 to 1.27) | -0.5 (0.7) | -0.1 (0.7) | +1.3 (0.8) | 0% | 0% |  |
| Friedman, 20% missing | 1.36 (1.32 to 1.41) | +0.9 (0.8) | +1.7 (0.8) | +3.1 (0.8) | 0% | 0% | 0% |
| linear, 50 features | 2.01 (1.85 to 2.17) | +1.2 (0.6) | +2.6 (1.0) | +4.0 (0.8) | 0% | 0% |  |
| automobile | 1.05 (1.03 to 1.06) | -3.9 (2.6) | -3.4 (2.6) | +3.8 (3.5) | 0% | 0% | 0% |
| triazine | 1.06 (0.84 to 1.20) | +7.1 (5.8) | +6.2 (6.0) | +10.7 (5.7) | 0% | 0% | 0% |
| red wine | 1.11 (1.08 to 1.13) | +1.9 (1.1) | +2.2 (1.1) | +3.0 (1.1) | 0% | 0% | 0% |
| Friedman, 50 rows | 1.76 (1.58 to 2.16) | -1.2 (2.7) | +5.4 (3.2) | +4.7 (3.4) | 0% | 0.34% | 0% |
| Friedman, 100 rows | 1.63 (1.51 to 1.90) | -1.8 (2.1) | +2.2 (2.1) | +3.9 (2.3) | 0% | 0.2% | 0% |
| Friedman, 200 rows | 1.49 (1.37 to 1.64) | +0.7 (1.4) | +2.5 (1.4) | +3.8 (1.5) | 0% | 0.067% |  |
| line, little noise | 1.63 (1.51 to 1.76) | +0.5 (1.5) | +5.1 (1.5) | +2.7 (0.9) | 0% | 0.38% | 0% |
| waves | 1.34 (1.30 to 1.38) | -0.0 (0.8) | +1.2 (0.8) | +0.8 (0.7) | 0% | 0.002% |  |
| steps | 1.11 (1.09 to 1.12) | +0.1 (0.8) | +0.8 (0.8) | +1.5 (0.8) | 0% | 0% |  |
| steps, 100 rows | 1.34 (1.27 to 1.40) | +0.5 (1.8) | +1.8 (1.7) | +3.9 (2.0) | 0% | 0.005% |  |
| much noise | 0.67 (0.19 to 0.95) | -0.5 (0.8) | -0.5 (0.8) | +1.1 (0.8) | 0% | 0% |  |
| much noise, 100 rows | 0.68 (-0.27 to 1.27) | -3.6 (1.7) | -3.4 (1.6) | -0.4 (1.7) | 0% | 0% |  |
| only noise, 50 rows | -0.33 (-1.13 to 0.98) | -2.7 (2.8) | -2.6 (2.5) | -0.7 (2.8) | 0% | 0% |  |
| only noise, 100 rows | -0.23 (-1.06 to 0.84) | +0.8 (1.8) | +0.5 (1.6) | +1.9 (2.1) | 0% | 0% |  |
| only noise, 200 rows | -0.09 (-1.13 to 0.79) | -2.0 (1.0) | -2.5 (0.9) | +0.1 (1.1) | 0% | 0% |  |
| only noise, 1000 rows | -0.03 (-0.39 to 0.32) | -0.3 (0.6) | -0.4 (0.5) | +0.9 (0.6) | 0% | 0% |  |
| heavy tails | 1.29 (1.08 to 1.42) | -8.4 (2.3) | -7.6 (2.3) | -5.5 (2.1) | 0% | 0% |  |
| skewed, positive | 0.77 (0.55 to 1.01) | -10.7 (4.9) | -10.4 (5.1) | -8.6 (4.9) | 0% | 0% | 0% |

Single forests can have a slope far from the best one if there are few observations and much noise (-0.27 to 1.27 for 100 rows), and still little is lost, as all predictions are then close to the mean. Predictions outside of the range of the responses were rare, and none of these data had a negative one where no response is. Skewed counts can have them: see the help.

## Are the errors after the correction honest?

The line of an observation is fitted without it, and without its cluster. But the out-of-bag predictions of the others come from trees that saw it. `honesty.R` looks for what this does, also with large leaves, where an observation counts in many predictions, and with 40 clusters of 5.

By how many % the reported RMSE is above that for new data, for three sizes of the leaves (`nodesize`), and the out-of-bag R^2 of the line, which should not be above 0 for noise.

| data | leaves | forest | line | line, fitted with the observation | any slope | line, without the observation only | R^2, line | R^2, any slope |
|---|---|---|---|---|---|---|---|---|
| only noise, 50 rows | default | -2.7 (2.8) | -2.6 (2.5) | -5.3 (2.6) | -3.3 (2.4) |  | -0.044 (0.007) | -0.049 (0.009) |
| only noise, 50 rows | n / 10 | -2.7 (2.8) | -2.6 (2.5) | -5.3 (2.6) | -3.3 (2.4) |  | -0.044 (0.007) | -0.049 (0.009) |
| only noise, 50 rows | n / 2 | -2.2 (2.7) | -2.6 (2.5) | -5.2 (2.5) | -4.7 (2.3) |  | -0.043 (0.006) | -0.031 (0.013) |
| only noise, 200 rows | default | -2.0 (1.0) | -2.5 (0.9) | -3.2 (0.9) | -3.2 (1.0) |  | -0.010 (0.002) | -0.005 (0.004) |
| only noise, 200 rows | n / 10 | -2.0 (1.0) | -2.3 (0.9) | -3.0 (0.9) | -3.1 (1.0) |  | -0.012 (0.001) | -0.006 (0.005) |
| only noise, 200 rows | n / 2 | -1.9 (0.9) | -2.2 (0.9) | -2.8 (0.9) | -3.1 (1.0) |  | -0.012 (0.001) | -0.006 (0.006) |
| only noise, 1000 rows | default | -0.3 (0.6) | -0.4 (0.5) | -0.6 (0.5) | -0.4 (0.5) |  | -0.002 (0.000) | -0.003 (0.000) |
| only noise, 1000 rows | n / 10 | -0.2 (0.6) | -0.4 (0.5) | -0.6 (0.5) | -0.5 (0.5) |  | -0.002 (0.000) | -0.002 (0.001) |
| only noise, 1000 rows | n / 2 | -0.3 (0.6) | -0.4 (0.5) | -0.6 (0.5) | -0.6 (0.5) |  | -0.002 (0.000) | -0.001 (0.001) |
| much noise, 100 rows | default | -3.6 (1.7) | -3.4 (1.6) | -5.3 (1.5) | -3.4 (1.6) |  | 0.029 (0.012) | 0.027 (0.012) |
| much noise, 100 rows | n / 10 | -3.4 (1.6) | -3.2 (1.5) | -5.1 (1.5) | -3.2 (1.5) |  | 0.024 (0.012) | 0.023 (0.012) |
| much noise, 100 rows | n / 2 | -3.5 (1.6) | -3.1 (1.6) | -5.0 (1.6) | -3.2 (1.6) |  | 0.022 (0.012) | 0.019 (0.012) |
| much noise | default | -0.5 (0.8) | -0.5 (0.8) | -0.9 (0.8) | -0.5 (0.8) |  | 0.034 (0.006) | 0.034 (0.006) |
| much noise | n / 10 | -0.7 (0.8) | -0.6 (0.8) | -1.0 (0.8) | -0.6 (0.8) |  | 0.041 (0.006) | 0.041 (0.006) |
| much noise | n / 2 | -0.7 (0.7) | -0.3 (0.8) | -0.7 (0.8) | -0.3 (0.8) |  | 0.041 (0.005) | 0.041 (0.005) |
| Friedman, 50 rows | default | -1.2 (2.7) | +5.4 (3.2) | +1.4 (3.1) | +5.4 (3.2) |  | 0.554 (0.022) | 0.554 (0.022) |
| Friedman, 50 rows | n / 10 | -1.2 (2.7) | +5.4 (3.2) | +1.4 (3.1) | +5.4 (3.2) |  | 0.554 (0.022) | 0.554 (0.022) |
| Friedman, 50 rows | n / 2 | -1.5 (2.5) | +6.7 (3.4) | +2.6 (3.4) | +6.7 (3.4) |  | 0.487 (0.026) | 0.487 (0.026) |
| Friedman, 200 rows | default | +0.7 (1.4) | +2.5 (1.4) | +1.5 (1.4) | +2.5 (1.4) |  | 0.793 (0.005) | 0.793 (0.005) |
| Friedman, 200 rows | n / 10 | +0.4 (1.4) | +2.3 (1.4) | +1.3 (1.4) | +2.3 (1.4) |  | 0.781 (0.006) | 0.781 (0.006) |
| Friedman, 200 rows | n / 2 | +0.1 (1.1) | +2.5 (1.4) | +1.5 (1.4) | +2.5 (1.4) |  | 0.700 (0.007) | 0.700 (0.007) |
| clusters, only noise | default | +0.7 (2.5) | +0.4 (2.5) | -2.4 (2.4) | -2.0 (2.9) | -1.8 (2.4) | -0.055 (0.003) | -0.038 (0.017) |
| clusters, only noise | n / 10 | +1.2 (2.5) | +0.4 (2.5) | -2.3 (2.4) | -2.3 (3.0) | -1.7 (2.5) | -0.053 (0.003) | -0.034 (0.017) |
| clusters, only noise | n / 2 | +0.7 (2.4) | +0.3 (2.5) | -2.3 (2.5) | -2.2 (3.0) | -1.7 (2.5) | -0.051 (0.003) | -0.035 (0.018) |
| clusters, signal | default | +3.0 (2.3) | +8.1 (2.5) | +3.6 (2.5) | +8.1 (2.5) | +4.5 (2.5) | 0.375 (0.020) | 0.375 (0.020) |
| clusters, signal | n / 10 | +3.0 (2.4) | +7.9 (2.6) | +3.4 (2.6) | +7.9 (2.6) | +4.4 (2.6) | 0.375 (0.021) | 0.375 (0.021) |
| clusters, signal | n / 2 | +2.5 (2.2) | +8.4 (2.6) | +3.9 (2.6) | +8.4 (2.6) | +4.9 (2.6) | 0.346 (0.022) | 0.346 (0.022) |

* With pure noise, nothing remains to be seen: the R^2 is below 0, and the error is as close to that for new data as the forest's own.
* With a signal and few observations or clusters, the reported error is too high, by 5 to 8%. So the gain is larger than it looks.
* If the observation is not left out, as in randomForest, the errors are 2 to 3% lower with 50 observations. For noise that is too low. With clusters, the cluster must be left out, not only the observation.

## Few trees

An out-of-bag prediction is a mean of about a third of the trees, so it has more noise than that of the whole forest, and noise makes a slope smaller. `trees.R` compares the line with one without this noise, whose variance is known from the differences between the trees, and with the best line for the true means of new data.

The mean slope of `YARF_calibrate()`, of the same without the noise of the missing trees, and of the best line for the true means of new data. Then the change of the RMSE in %.

| data | trees | slope | without the noise | best | line / forest | without the noise / line | best / line |
|---|---|---|---|---|---|---|---|
| Friedman, 100 rows | 20 | 1.21 | 1.49 | 1.52 | -6.08 (0.49) | -3.54 (0.77) | -4.95 (0.79) |
| Friedman, 100 rows | 50 | 1.47 | 1.60 | 1.63 | -14.08 (1.15) | -0.82 (0.47) | -2.49 (0.47) |
| Friedman, 100 rows | 100 | 1.56 | 1.64 | 1.67 | -17.31 (1.18) | -0.38 (0.24) | -1.80 (0.40) |
| Friedman, 100 rows | 200 | 1.62 | 1.66 | 1.69 | -18.71 (1.42) | -0.11 (0.12) | -1.56 (0.35) |
| Friedman, 100 rows | 500 | 1.65 | 1.66 | 1.70 | -19.49 (1.38) | -0.03 (0.05) | -1.45 (0.33) |
| Friedman, 100 rows | 2000 | 1.66 | 1.66 | 1.70 | -19.75 (1.40) | -0.01 (0.01) | -1.45 (0.34) |
| Friedman, 200 rows | 20 | 1.22 | 1.41 | 1.39 | -8.17 (0.48) | -1.86 (0.61) | -2.98 (0.57) |
| Friedman, 200 rows | 50 | 1.38 | 1.46 | 1.45 | -14.56 (0.79) | -0.33 (0.22) | -1.08 (0.20) |
| Friedman, 200 rows | 100 | 1.45 | 1.49 | 1.47 | -16.70 (0.86) | +0.01 (0.13) | -0.68 (0.12) |
| Friedman, 200 rows | 200 | 1.47 | 1.49 | 1.49 | -18.07 (0.91) | -0.00 (0.06) | -0.55 (0.09) |
| Friedman, 200 rows | 500 | 1.49 | 1.50 | 1.49 | -18.60 (0.88) | +0.01 (0.02) | -0.53 (0.11) |
| Friedman, 200 rows | 2000 | 1.50 | 1.50 | 1.50 | -18.85 (0.85) | +0.00 (0.01) | -0.52 (0.12) |
| waves | 20 | 1.19 | 1.31 | 1.29 | -10.08 (0.41) | -1.45 (0.29) | -1.90 (0.24) |
| waves | 50 | 1.29 | 1.34 | 1.33 | -15.92 (0.54) | -0.22 (0.10) | -0.50 (0.07) |
| waves | 100 | 1.32 | 1.34 | 1.34 | -17.49 (0.52) | -0.05 (0.04) | -0.29 (0.05) |
| waves | 200 | 1.33 | 1.35 | 1.34 | -18.58 (0.54) | -0.01 (0.02) | -0.24 (0.05) |
| waves | 500 | 1.34 | 1.35 | 1.34 | -19.22 (0.57) | +0.00 (0.01) | -0.22 (0.04) |
| waves | 2000 | 1.35 | 1.35 | 1.35 | -19.57 (0.55) | +0.00 (0.00) | -0.21 (0.03) |
| steps | 20 | 1.05 | 1.09 | 1.10 | -1.77 (0.19) | -0.63 (0.10) | -0.87 (0.14) |
| steps | 50 | 1.09 | 1.10 | 1.11 | -3.08 (0.21) | -0.12 (0.04) | -0.32 (0.07) |
| steps | 100 | 1.10 | 1.11 | 1.11 | -3.27 (0.18) | -0.03 (0.02) | -0.19 (0.04) |
| steps | 200 | 1.10 | 1.11 | 1.11 | -3.43 (0.19) | -0.01 (0.01) | -0.18 (0.03) |
| steps | 500 | 1.11 | 1.11 | 1.11 | -3.48 (0.19) | -0.00 (0.00) | -0.17 (0.03) |
| steps | 2000 | 1.11 | 1.11 | 1.11 | -3.56 (0.20) | -0.00 (0.00) | -0.16 (0.03) |
| much noise | 20 | 0.26 | 0.44 | 0.47 | -1.46 (0.17) | -0.19 (0.05) | -0.46 (0.07) |
| much noise | 50 | 0.41 | 0.54 | 0.60 | -0.57 (0.14) | -0.10 (0.06) | -0.40 (0.06) |
| much noise | 100 | 0.51 | 0.60 | 0.66 | -0.34 (0.12) | -0.05 (0.03) | -0.34 (0.07) |
| much noise | 200 | 0.58 | 0.63 | 0.70 | -0.24 (0.11) | -0.02 (0.02) | -0.33 (0.07) |
| much noise | 500 | 0.64 | 0.66 | 0.72 | -0.19 (0.10) | -0.00 (0.01) | -0.30 (0.07) |
| much noise | 2000 | 0.67 | 0.68 | 0.73 | -0.18 (0.08) | -0.00 (0.00) | -0.29 (0.06) |
| heavy tails | 20 | 0.84 | 1.10 | 1.14 | +1.02 (0.24) | -1.23 (0.23) | -1.74 (0.28) |
| heavy tails | 50 | 1.10 | 1.23 | 1.26 | -0.51 (0.14) | -0.33 (0.11) | -0.80 (0.18) |
| heavy tails | 100 | 1.20 | 1.28 | 1.29 | -1.07 (0.15) | -0.09 (0.06) | -0.55 (0.14) |
| heavy tails | 200 | 1.26 | 1.30 | 1.32 | -1.29 (0.18) | -0.02 (0.04) | -0.51 (0.12) |
| heavy tails | 500 | 1.28 | 1.29 | 1.33 | -1.39 (0.18) | -0.01 (0.01) | -0.51 (0.13) |
| heavy tails | 2000 | 1.30 | 1.30 | 1.33 | -1.44 (0.19) | -0.00 (0.00) | -0.50 (0.12) |

Without the noise, the RMSE was lower by 1.5% on average with 20 trees, 0.3% with 50, 0.1% with 100, and nothing with 500. This is below the limit of the rule, so the slope is not corrected, and the help says so. Even the best line was only 0.5% better than the one of `YARF_calibrate()` with 500 trees.

## Time

Seconds, mean over the data sets: forest 1.6, the line for it 0.36, `YARF_boost_once()` 3.4 without its errors, `YARF_offset()` 3.7.

## What the literature says

* The R package randomForest (Liaw and Wiener, 2002) has the line as `corr.bias = TRUE`, "experimental": in its code (`regrf.c`), it is fitted to the out-of-bag predictions, and the errors that it reports are those around this line.
* Chen, Withana Gamage and Ryan (2022, [doi:10.3329/jsr.v56i2.67466](https://doi.org/10.3329/jsr.v56i2.67466)) compare it with quadratic, cubic and smooth curves and with second forests. For Friedman's function with 200 observations, the mean squared error went from 6.44 to 3.92 with the line, 3.79 to 3.83 with the curves and 3.39 with a second forest, and with much
  noise all were about the same. They say that the line often works poorly compared with second forests. Here too it is not the best one, but it was never clearly worse than the forest.
* Zhang and Lu (2012, [doi:10.1080/02664763.2011.578621](https://doi.org/10.1080/02664763.2011.578621)) compare five corrections, and Song (2015, [doi:10.1016/j.jkss.2015.01.003](https://doi.org/10.1016/j.jkss.2015.01.003)) turns the line of the residuals. We could only read the abstract of the first one and descriptions of the second.

## Advice

Correct a regression forest if you want the best predictions of the mean, and look at `calibration$scores` of the model before and after. Do not if you need standard errors, conformal intervals or predictions that stay within the responses, or if the forest predicts medians. If the slope is far above 1, also try `YARF_offset()` and `YARF_boost_once()`.

**As a default in YARF 3.0?** Not on this evidence. The simulations speak for it, but there are only 3 real data sets, and on them the line won less than 1% twice and lost 2.4% once. First compare it on 20 or more real regressions, and find standard errors for corrected predictions, which a default must not take away.

## How to run it

```sh
Rscript benchmarking/calibrate_regression/compare.R --reps 20 --cores 3 --out compare.csv
Rscript benchmarking/calibrate_regression/trees.R --reps 20 --cores 3 --out trees.csv
Rscript benchmarking/calibrate_regression/honesty.R --reps 20 --cores 3 --out honesty.csv
Rscript benchmarking/calibrate_regression/summarize.R --out report compare.csv trees.csv honesty.csv
```

They took 40 minutes of processor time. `.github/workflows/calibrate_regression-benchmark.yaml` runs all by hand for any branch, tag or commit of the package.
