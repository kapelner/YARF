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
