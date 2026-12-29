# `YARF_tune()` against the default forest

Is a forest that was tuned by `YARF_tune()` better than `YARF(X, y)`, and what does it cost? Two are compared with the default: `YARF_tune(X, y)`, which tunes `mtry` and `nodesize`, and
one with the number of trees tuned too. The difference between these two is what tuning the number of trees adds.
`.github/workflows/tuning-benchmark.yaml` compares them on the 6 simulated and 15 real data sets of `../data_sets.R`, the same as `../convergence`: monthly and by hand with 20 repetitions,
and with 8 on pull requests that change the package. It measures the error on test data (the RMSE, or the misclassification rate), the time and the memory.

## What to expect

40 repetitions on 2026-12-27, one thread, on a computer with 12 processors where 8 fits ran at the same time.

| task | tuned | change of the error | 95% interval | data sets better / worse / all | time / default | memory / default |
|---|---|---|---|---|---|---|
| regression | `mtry` and `nodesize` | -0.95% of the RMSE | -1.26 to -0.64 | 4 / 0 / 7 | 9.7 | 2.9 |
| regression | also the number of trees | -0.91% of the RMSE | -1.25 to -0.58 | 4 / 0 / 7 | 10.3 | 3.1 |
| classification | `mtry` and `nodesize` | -0.17 percentage points | -0.28 to -0.06 | 4 / 2 / 14 | 10.0 | 2.5 |
| classification | also the number of trees | -0.19 percentage points | -0.30 to -0.08 | 3 / 0 / 14 | 13.0 | 3.0 |

* **For most data, the default is about as good.** Tuned forests were clearly better on 7 or 8 of the 21 data sets. With two settings, they were clearly worse on two, the Friedman function with 2 and with 4
  classes, but only by 0.1 and 0.2 percentage points.
* **Where it helps, it can help much.** The RMSE of the Friedman function falls by 5%, as only 5 of its 10 features matter and the default `mtry` of 3 is too small. For the transfusion data, the
  misclassification rate falls from 24.3% to 21.4% with a `nodesize` of 80 instead of 1.
* **Tuning the number of trees does not lower the error on average**: it changes it by +0.04% of the RMSE (-0.01 to +0.09) and -0.02 percentage points (-0.09 to +0.05). 500 trees are enough for most of these data. It
  made one classification clearly better, that with 4 classes, by 0.2 points and with some 6,000 trees. It takes 1.1 and 1.3 times as long as tuning the other two, as the race takes most of the time, but up to 2.6 times
  where thousands of trees are needed. What it gives is that you need not know how many trees are enough.
* **The default wins unless another combination is clearly better**, by more than one standard error. Before this rule, the race chose the lowest error, and tuned forests were clearly worse on 4 data
  sets, small ones above all: 1.4 percentage points on the sonar data (n = 166). The rule was chosen for these data sets among others, but not fitted to them: one standard error was the only value tried.

The report also has the calibration: the out-of-bag error of a forest minus its error on test data. Out-of-bag errors of the default forest are a little too high (+1.4% of the RMSE, +0.5 percentage points), as
only 37% of the trees predict an observation. That of a tuned forest is lower, as it was chosen for it (+0.7% and 0.0 with two settings), and `corrected_error` takes this back: +1.7% and +0.9. So it is on the cautious
side, for classifications more than needed. With the number of trees tuned too, it is about the same.

## More settings: `sample_fraction` and `max_leaves`

`YARF_tune()` can also tune the size of the samples of the trees and their largest number of leaves. Neither is a default. The rules below were chosen on the simulated data of
`simulations.R`, not on the data sets above, which then judged them once.

### Comparing samples of different sizes

A tree has not seen an observation with a probability of about exp(-`sample_fraction`): 61% at 0.5, 37% at 1 and 14% at 2. So with equally many trees, the out-of-bag error is that of a forest which is the
smaller, the larger the samples. `YARF_tune()` therefore gives each forest of the race as many trees as make these forests equally large: when a `sample_fraction` of 1 has 25 trees, 0.5 has 15 and 2 has 68.
`fairness.R` compares the out-of-bag errors of 7 values from 0.2 to 2 with the errors of the forests of 500 trees on 20,000 new observations. 24 repetitions of 8 data sets with n = 300, on 2026-12-28:

| task | trees at `sample_fraction` 1 | rule | bias at 0.2 | 0.5 | 1.5 | 2 | regret |
|---|---|---|---|---|---|---|---|
| regression | 25 | equally many trees | -14.8 | -10.4 | +14.9 | +36.6 | 12.7 |
| | | **as in `YARF_tune()`** | -6.2 | -3.1 | +0.8 | +2.0 | 2.7 |
| | 100 | equally many trees | -4.2 | -3.4 | +3.3 | +10.0 | 3.8 |
| | | **as in `YARF_tune()`** | -1.4 | -1.3 | -0.4 | -0.7 | 1.0 |
| | 183 | equally many trees | -2.5 | -1.8 | +1.9 | +5.1 | 1.9 |
| | | **as in `YARF_tune()`** | -0.9 | -0.8 | -0.1 | +0.1 | 0.6 |
| classification | 25 | equally many trees | -1.8 | -3.2 | +5.9 | +10.9 | 1.7 |
| | | **as in `YARF_tune()`** | +10.5 | +2.9 | -1.5 | -3.3 | 3.4 |
| | 100 | equally many trees | -0.3 | -0.9 | +2.2 | +4.7 | 1.4 |
| | | **as in `YARF_tune()`** | +4.4 | +0.2 | -0.4 | -0.9 | 1.9 |
| | 183 | equally many trees | +0.7 | -1.0 | +1.5 | +4.0 | 1.6 |
| | | **as in `YARF_tune()`** | +3.6 | +1.4 | -0.2 | -0.2 | 2.0 |

*Bias*: by how many % the error of a value, relative to that of 1, is off. *Regret*: by how many % the true error of the value with the lowest out-of-bag error is higher than the lowest true error. 183 is what 500 trees
allow when 2 is among the values. All mean squared errors or misclassification rates.

* For large samples, the rule removes the bias in both tasks. For regressions, it makes the choice much better.
* For classifications, small samples look somewhat worse than they are. This is no matter of who is out of bag: a small forest of such trees is indeed worse, as they differ more from each other, and a vote needs more of
  them. All small forests of a race have this, whatever is tuned, and it falls as they grow. With equally many trees, small samples have more trees out of bag, which happens to make up for it, and small samples were the best
  ones on these three data sets. So that rule chose slightly better there: by 0.4% to 0.5% of the misclassification rate in the last two rounds.
* For regressions, the error of infinitely many trees can be estimated without bias, from the products of the residuals of different out-of-bag trees. That is noisier, and its regret is not lower from 50 trees on (0.9 with 183
  trees). It does not exist for votes, custom aggregations or custom costs, so there is one rule for all.

### Which combinations

All combinations of four settings are about 1,000. `search.R` compares ways to try fewer. 20 repetitions of the same 8 data sets with n = 300; the time is that of the processor.

| tried | RMSE, against the default | time / default | misclassification rate, against the default | time / default |
|---|---|---|---|---|
| only `mtry` and `nodesize` | -24.06% | 7 | -0.08 points | 7 |
| these first, then the other two | -24.90% | 15 | -0.25 | 14 |
| 30 random combinations | -23.94% | 7 | -0.41 | 7 |
| **60 random combinations** | -25.19% | 12 | -0.47 | 14 |
| 120 random combinations | -25.68% | 23 | -0.57 | 26 |
| 240 random combinations | -25.96% | 46 | -0.57 | 52 |
| all | -26.18% | 131 | -0.49 | 160 |

The standard errors are 0.3% to 0.6% and 0.1 points. 60 random combinations are better than two stages, in no more time, and get most of what all combinations get in a tenth of the time. `num_combinations` changes the 60.
The gains are large because of these data: on four of the five regressions, a larger `mtry` than the default is much better.

### Is it worth it?

20 repetitions of the 21 data sets on 2026-12-28, as above. In each row, `mtry`, `nodesize` and the number of trees are tuned too. The first row has only these, and the others are compared with it as well.

| task | also tuned | change against the default (95% interval) | change against tuning the three | better / worse / all, against the three | time / default | memory / default |
|---|---|---|---|---|---|---|
| regression | nothing | -1.03% of the RMSE (-1.26 to -0.80) | | | 10.9 | 3.1 |
| regression | `sample_fraction` | -1.49 (-1.80 to -1.19) | **-0.46 (-0.75 to -0.17)** | 3 / 0 / 7 | 25.8 | 7.7 |
| regression | `max_leaves` | -0.78 (-0.96 to -0.59) | **+0.26 (+0.08 to +0.44)** | 0 / 2 / 7 | 11.9 | 3.1 |
| regression | both | -0.97 (-1.32 to -0.63) | +0.06 (-0.29 to +0.41) | 0 / 2 / 7 | 15.1 | 4.3 |
| classification | nothing | -0.31 percentage points (-0.44 to -0.18) | | | 14.2 | 3.1 |
| classification | `sample_fraction` | -0.41 (-0.62 to -0.20) | -0.10 (-0.28 to +0.08) | 1 / 0 / 14 | 29.9 | 5.8 |
| classification | `max_leaves` | -0.26 (-0.44 to -0.08) | +0.05 (-0.05 to +0.14) | 0 / 0 / 14 | 20.7 | 4.2 |
| classification | both | -0.30 (-0.54 to -0.07) | +0.01 (-0.17 to +0.18) | 0 / 0 / 14 | 26.0 | 5.4 |

* **`max_leaves` does not help.** For regressions it does a little harm. This is probably because `nodesize` already limits the size of the trees, and because with one more setting, fewer of the 60 combinations have good values of those that matter.
* **`sample_fraction` helps a little with regressions**, mostly with samples of 1.5 or 2 n: 2% on the automobile data, and 1% on the red wine data and the Friedman function, against tuning the three. For
  classifications the gain may be chance. It takes about twice as long, as large samples need more trees and have larger ones.
* **Both together are no better than the three settings alone.** So neither is in the default of `tune`. Try `sample_fraction` for a regression if time does not matter; tune `max_leaves` if you want small trees anyway.
* `corrected_error` stays on the cautious side: with both, it is higher than the error on test data by 1.7% of the RMSE and 1.1 percentage points on average, much as with the three (1.6% and 1.0).

## More settings: `max_depth` and `min_leaf_size`

They can be tuned for experiments, but are no defaults, as **they did not help**. Each was tuned besides `mtry`, `nodesize` and the number of trees, with 60 random combinations. 10 repetitions of the 21 data sets on
2026-12-29, one thread, on a computer that was busy with other work, so the times are rough:

| task | besides the three | change against the default | change against the three | better / worse / all, against the three | time / default | memory / default |
|---|---|---|---|---|---|---|
| regression | nothing | -1.23% of the RMSE (-1.60 to -0.86) | | | 11.4 | 3.0 |
| regression | `max_depth` | -1.38 (-1.90 to -0.85) | -0.15 (-0.54 to +0.24) | 0 / 0 / 7 | 14.7 | 3.6 |
| regression | `min_leaf_size` | -1.14 (-1.58 to -0.71) | +0.08 (-0.07 to +0.24) | 0 / 0 / 7 | 14.5 | 3.2 |
| classification | nothing | -0.34 percentage points (-0.56 to -0.13) | | | 14.5 | 2.9 |
| classification | `max_depth` | -0.28 (-0.61 to +0.05) | +0.06 (-0.08 to +0.20) | 0 / 0 / 14 | 21.0 | 3.8 |
| classification | `min_leaf_size` | -0.09 (-0.31 to +0.14) | **+0.25 (+0.11 to +0.40)** | 0 / 0 / 14 | 23.0 | 3.9 |

The race kept trees without a limit of the depth in 65% of the fits, and leaves of any size in 72%. As with `max_leaves`, `nodesize` already limits the trees, and one more setting leaves fewer combinations for those that matter.

## The check

The run fails if, over all data sets of a task, either kind of tuned forests is worse than the default by more than 1% of the RMSE or 0.5 percentage points, with a one-sided confidence of 99%. Time and
memory never fail it.

## Running it

Needs R with YARF and ggplot2, and Linux or macOS (memory: only Linux).

```sh
Rscript compare.R --reps 20 --cores 8 --out fits.csv
Rscript summarize.R --out report fits.csv
```

`--data "Friedman;sonar"` chooses data sets. Every fit has a process of its own. Its memory is the peak during the fit minus what was in use before, so the data and R do not count.

`--forests "default,two,three,fraction,leaves,five,depth,leaf_size"` adds forests for which `sample_fraction`, `max_leaves` or both are tuned too, or `max_depth` or `min_leaf_size`. The workflow does not, as this takes more than three times as long, and the check does not
look at them. `fairness.R` and `search.R` are only for the choices described above, and take about 20 and 80 minutes with 7 and 5 processors.
