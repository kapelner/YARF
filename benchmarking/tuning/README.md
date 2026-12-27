# `YARF_tune()` against the default forest

Is a forest whose `mtry`, `nodesize` and number of trees were tuned by `YARF_tune()` better than `YARF(X, y)`, and what does it cost?
`.github/workflows/tuning-benchmark.yaml` compares them on the 6 simulated and 15 real data sets of `../data_sets.R`, the same as `../convergence`: monthly and by hand with 20 repetitions,
and with 8 on pull requests that change the package. It measures the error on test data (the RMSE, or the misclassification rate), the time and the memory.

## What to expect

40 repetitions on 2026-12-27, one thread, on a computer with 12 processors where 11 fits ran at the same time.

| task | change of the error | 95% interval | data sets better / worse / all | time / default | memory / default |
|---|---|---|---|---|---|
| regression | -0.9% of the RMSE | -1.3 to -0.6 | 4 / 0 / 7 | 11 | 3.1 |
| classification | -0.19 percentage points | -0.30 to -0.08 | 3 / 0 / 14 | 14 | 3.1 |

* **For most data, the default is about as good.** Tuned forests were clearly better on 7 of the 21 data sets and clearly worse on none.
* **Where it helps, it can help much.** The RMSE of the Friedman function falls by 5%, as only 5 of its 10 features matter and the default `mtry` of 3 is too small. For the transfusion data, the
  misclassification rate falls from 24.3% to 21.4% with a `nodesize` of 80 instead of 1.
* **The default wins unless another combination is clearly better**, by more than one standard error. Before this rule, the race chose the lowest error, and tuned forests were clearly worse on 4 data
  sets, small ones above all: 1.4 percentage points on the sonar data (n = 166). The rule was chosen for these data sets among others, but not fitted to them: one standard error was the only value tried.
* **The number of trees** goes from about 200 to 10,000, and is most of the time for some classifications: see `../convergence`.

The report also has the calibration: the out-of-bag error of a forest minus its error on test data. Out-of-bag errors of the default forest are a little too high (+1.4% of the RMSE, +0.5 percentage points), as
only 37% of the trees predict an observation. That of a tuned forest is lower, as it was chosen for it (+0.7% and +0.1), and `corrected_error` takes this back: +1.8% and +1.0. So it is on the cautious side, for
classifications more than needed.

## The check

The run fails if, over all data sets of a task, tuned forests are worse than the default by more than 1% of the RMSE or 0.5 percentage points, with a one-sided confidence of 99%. Time and
memory never fail it.

## Running it

Needs R with YARF and ggplot2, and Linux or macOS (memory: only Linux).

```sh
Rscript compare.R --reps 20 --cores 8 --out fits.csv
Rscript summarize.R --out report fits.csv
```

`--data "Friedman;sonar"` chooses data sets. Every fit has a process of its own. Its memory is the peak during the fit minus what was in use before, so the data and R do not count.
