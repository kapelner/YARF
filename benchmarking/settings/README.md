# Are the settings that are not the default worth it?

Each forest here is the default one, `YARF(X, y)`, with one other setting, and is compared with the default forest on the same data and with the same seed: errors on test data, time and memory, on
the 6 simulated and 15 real data sets of `../data_sets.R`. The settings are in `settings.R`, one entry for each. A setting that needs a second one to do anything is compared with a forest that has this second one too.

The values were fixed before any result was seen. They are defaults, or from the papers and help pages. Please keep it so: a value that is chosen because it does well here says nothing about other data.

## What came out

40 repetitions on 2026-12-28 (time and memory: 26), YARF 2.0.0 (commit `11a5ec8`). *Better* and *worse* take into account how many settings are looked at (Holm's correction, 5%).

| setting | regression, RMSE | classification, misclassification rate | time / default | memory / default |
|---|---|---|---|---|
| `sample_fraction` tuned by `YARF_tune()` | **-0.8%, better** | **-0.27 points, better** | 3 to 4 | 1.3 to 2.3 |
| `poisson_bootstrap = TRUE` | 0.0% | +0.05 | 1.0 | 1.0 |
| `replace = FALSE` (63.2% of the rows) | +0.1% | 0.00 | 0.7 to 0.8 | 0.8 to 1.0 |
| `max_depth = 10` | +1.0%, worse | +0.05 | 0.7 to 0.9 | 0.8 to 1.0 |
| `min_leaf_size = 5` | +2.5%, worse | +0.65, worse | 0.6 to 0.8 | 0.7 to 0.9 |
| `YARF_shrink()` | 0.0% | | 1.8 | 1.3 |
| `prune = "alpha"` | 0.0% | | 4 | 1.3 |
| `sample_sizes = "balanced"` | | +1.1, worse; **balanced error -2.4, better** | 0.8 | 1.0 |
| `class_weights = "balanced"` | | +0.4, worse; balanced error -0.2 | 1.1 | 1.0 |
| `class_weights = "balanced"`, both with `min_leaf_size = 5` | | +0.6, worse; **balanced error -3.0, better** | 1.7 | 1.0 |

* **The default forest is hard to beat.** Only a tuned `sample_fraction` lowers the usual errors on average, and also the Brier score of the probabilities (-0.4 x 100).
* **Rare classes: use `sample_sizes = "balanced"`.** It costs no time and lowers the balanced error, the mean of the error rates of the classes, by 2.4 points. Its price is a higher plain error and worse probabilities
  (Brier score +1.6 x 100). `class_weights` do about as much, but only with leaves that are not too small, whose own effect is bad: compared with the default forest, not with one of large leaves, the balanced error
  falls by 1.8 points and the plain error rises by 1.3.
* **Sampling without replacement and Poisson bootstraps** are as good as the usual bootstrap. Without replacement is also a quarter faster.
* **Limits of depth and leaf size** make trees smaller and faster, not better. On some data they help: with `min_leaf_size = 5`, the error for the transfusion data falls by 2.4 points.
* **Shrinking and trimming change next to nothing here**, since the penalty is chosen out of bag and is nearly always 0: averaging the trees has done the work already. They are for data with very little signal. On the Friedman
  function with n = 200 and noise with a standard deviation of 20, about four times that of the signal, shrinking brought the forest 18% closer to the truth and trimming 13%; at 10, both were about 0.5% farther, and at 1 and 5 they changed next to nothing.

These are averages. The report has the changes for each data set, and some are large in both directions.

## Running it

`.github/workflows/settings-benchmark.yaml` runs it by hand for any branch, tag or commit of the package, so that a new setting can be judged before it is merged, and every three months for master. It fails only if a fit does.
A setting that does not help is a result, not an error. Or here, with R, YARF and ggplot2:

```sh
Rscript compare.R --reps 40 --cores 8 --out fits.csv
Rscript summarize.R --out report fits.csv
```

`--data "Friedman;sonar"` and `--settings max_depth,shrinkage` choose. Settings that the installed YARF does not have are left out, and the report names them. 40 repetitions take about 3 hours of processor time.

To add a setting, add an entry to `settings.R`: what it is, how to fit it, which arguments or functions it needs, and what to compare it with.
