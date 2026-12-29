# Are the settings that are not the default worth it?

Each forest here is the default one, `YARF(X, y)`, with one other setting, and is compared with the default forest on the same data and with the same seed: errors on test data, time and memory, on
the 6 simulated and 15 real data sets of `../data_sets.R`. The settings are in `settings.R`, one entry for each. A setting that needs a second one to do anything is compared with a forest that has this second one too.
Some settings are only for certain data, such as responses that are never negative, and are measured on those.

The values were fixed before any result was seen. They are defaults, or from the papers and help pages. Please keep it so: a value that is chosen because it does well here says nothing about other data.

## What came out

40 repetitions on 2026-12-29, YARF 2.0.0 (commit `c7b151b`). **Bold**: better, taking into account how many settings are looked at (Holm's correction, 5%); *italic*: worse; else no difference was seen.
Errors are the change of the RMSE in %, and of the misclassification rate in percentage points. Below 0 is better.

| setting | regression | classification | time / default | memory / default |
|---|---|---|---|---|
| `sample_fraction` tuned by `YARF_tune()` | **-0.8** | **-0.27** | 3 to 4 | 1.3 to 2.2 |
| `split_rule = "extratrees"` | *+3.6* | **-0.50** | 0.6 to 1.0 | 1.0 |
| `split_rule = "entropy"` | | **-0.18** | 1.2 | 1.0 |
| `split_rule = "poisson"` (3 data sets without negative responses) | -0.1 | | 2.9 | 1.0 |
| `split_rule = "rank"` | *+0.9* | | 1.3 | 1.0 |
| `split_rule = "absolute"`, both with `min_leaf_size = 10` | *+2.5* | | 10 | 1.0 |
| `factors = "ordered"` (4 data sets with such factors) | -0.1 | 0.0 | 0.8 to 1.0 | 1.1 |
| `YARF_calibrate()` | | 0 by design; **Brier score -1.8, log score -3.6** (x 100) | 1.4 | 1.0 |
| `sample_sizes = "balanced"` | | *+1.1*; **balanced error -2.4** | 0.8 | 1.0 |
| `class_weights = "balanced"` | | *+0.4*; balanced error -0.2 | 1.1 | 1.0 |
| `class_weights = "balanced"`, both with `min_leaf_size = 5` | | *+0.6*; **balanced error -3.0** | 1.7 | 1.0 |
| `poisson_bootstrap = TRUE` | 0.0 | +0.05 | 1.0 | 1.0 |
| `replace = FALSE` (63.2% of the rows) | +0.1 | 0.0 | 0.7 to 0.8 | 0.8 to 1.0 |
| `max_depth = 10` | *+1.0* | +0.05 | 0.7 to 0.9 | 0.8 to 1.0 |
| `min_leaf_size = 5` | *+2.5* | *+0.65* | 0.7 to 0.8 | 0.7 to 0.9 |
| `YARF_shrink()` | 0.0 | | 1.8 | 1.3 |
| `prune = "alpha"` | 0.0 | | 4 | 1.3 |

Two more data sets are simulated for the settings that are made for such data. Here the error is the distance from the true mean, in %, with its 95% interval:

| data | setting | change | time / default |
|---|---|---|---|
| Poisson counts | `split_rule = "poisson"` | **-3.7** (-4.5 to -3.0) | 4.7 |
| noise with very heavy tails | `split_rule = "rank"` | **-10.2** (-13.1 to -7.4) | 1.5 |
| | `min_leaf_size = 10` | **-7.0** (-10.3 to -3.7) | 0.5 |
| | `split_rule = "absolute"`, both with `min_leaf_size = 10` | **-2.7** (-4.7 to -0.7) | 8.5 |

* **If you need probabilities, use `YARF_calibrate()`.** It has the largest effect of all: the Brier score was better on 12 of 14 data sets and worse on one. It takes no new forest, and leaves the predicted classes as they are.
* **For a classification, try `"extratrees"` and `"entropy"`.** Extremely randomized trees gave the largest drop of the error, but of the balanced error none, slightly worse probabilities, and a higher error on the Australian credit data. Entropy
  gains less, but was worse nowhere, and better for the probabilities too. For a regression, extremely randomized trees are clearly worse: with one random value for each feature, a third of the features is too few to find a good split.
* **For counts and for outliers there are better rules than the default:** `"poisson"`, and `"rank"`, which does more than `"absolute"` in a fraction of the time. On other data they are the same or worse, so choose them for what the responses are.
* **A tuned `sample_fraction`** is the only setting that lowers the usual error for regressions and classifications.
* **Rare classes: use `sample_sizes = "balanced"`.** It costs no time. Its price is a higher plain error and worse probabilities (Brier score +1.6 x 100). `class_weights` need leaves that are not too small, whose own effect is bad: against the
  default forest, the balanced error falls by 1.8 points and the plain error rises by 1.3.
* **Ordered factors** change the errors little here, but give better probabilities on the tic-tac-toe data (over the three data sets: Brier score -0.3, log score -0.5, x 100). Only 4 data sets have factors with more than two levels, and none has many.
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

`--data "Friedman;sonar"` and `--settings max_depth,shrinkage` choose. Settings that the installed YARF does not have are left out, and the report names them. The fits of 40 repetitions take about 4 hours of processor time together.

To add a setting, add an entry to `settings.R`: what it is, how to fit it, which arguments or functions it needs, and what to compare it with.
