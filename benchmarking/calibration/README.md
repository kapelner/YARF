# Do the probabilities and the standard errors come true?

Two studies, each with a workflow of its own, and a third one without, [on the standard errors of predictions](#the-standard-errors-of-predictions):

| study | question | workflow | pull requests | monthly and by hand |
|---|---|---|---|---|
| `probabilities.R` | When `predict(fit, new, type = "prob")` says 70%, does it happen 70% of the time? And out of bag? | `probability-calibration.yaml` | 8 repetitions | 40 |
| `importance.R` | Are the standard errors of `YARF_importance()` as large as the importance really varies? | `importance-calibration.yaml` | 60 repetitions | 300 |

They run on pull requests that change the package. The report is on the summary page of the run.

## Class probabilities

Forests of 500 trees, with a `nodesize` of 1 and of 30, on 6 simulated data sets (1,000 observations, and 4,000 new ones to judge by) and on the 12 real ones of `../data_sets.R` with classes. For five of the
simulated sets, the true probabilities are known. ranger does the same with the same settings. Each forest gets a Brier score, a log score, the *calibration error* (the mean distance between what is said and what
happens, in 10 bins) and, where the truth is known, the distance from it. Every fit also checks that the out-of-bag scores that the package tells are those of its out-of-bag probabilities.

### What to expect

12 repetitions on 2026-12-28. Means over the data sets, with 95% intervals:

| | `nodesize` 1 | `nodesize` 30 |
|---|---|---|
| Brier score out of bag against that for new data (simulated data) | +0.0% (-1.7 to +1.8) | -0.2% (-1.8 to +1.5) |
| Brier score against that of ranger | +0.0% (-0.2 to +0.3) | -0.1% (-0.3 to +0.1) |
| calibration error minus that of ranger | +0.002 (+0.001 to +0.004) | -0.001 (-0.003 to +0.001) |
| mean probability of the last class minus its share | -0.002 (-0.007 to +0.003) | -0.004 (-0.010 to +0.002) |

* **YARF is as good as ranger**, also in the distance from the true probabilities: they are the same to 0.001 on all five simulated sets.
* **The probabilities of forests are not perfect, in either package.** Where nothing can be predicted and the chance is always 30%, forests still say between about 10% and 50%, and the calibration error is 0.06. A
  larger `nodesize` helps a little: the distance from the truth falls from 0.094 to 0.083.
* **Out-of-bag scores are a good guide to those for new data.** On single real data sets they can differ by more, in both directions (haberman 0.390 out of bag and 0.341 for new data, voting the other way), as these have
  few test observations.

## Importance

The same data are drawn again and again, each time with a forest of 300 trees and 50 subsamples for the standard errors. The spread of the importances over these data sets is what a standard error should say. The settings are
the Friedman function with three features of noise, as a regression and as a classification, with 500 and 1,500 observations; and one with groups: two features that are nearly the same, a factor, and two features of noise.

### What to expect

60 repetitions on 2026-12-28. *Coverage*: how often the importance plus or minus 1.96 standard errors has the mean importance in it, which should be 95%.

| setting | coverage, variables that matter | noise called important |
|---|---|---|
| regression, n = 500 | 92.3% (89.6 to 95.0) | 0.0% |
| regression, n = 1500 | 93.0% (90.0 to 96.0) | 0.0% |
| classification, n = 500 | 97.0% (95.1 to 98.9) | 0.0% |
| classification, n = 1500 | 93.3% (90.7 to 96.0) | 1.7% |
| groups, n = 500 | 93.9% (90.5 to 97.2) | 0.0% |

* **For what matters, the standard errors are about right**: 0.8 to 1.2 times the spread.
* **For noise, they are too large**, 1.2 to 2.1 times the spread. This is the cautious side: noise is called important less often than the 2.5% that right ones would give.
* The mean importance is that of forests on data of this size, not of a forest on infinitely many data. The intervals say nothing about the difference.

## The checks

A run fails only if it is off by more than a margin, with a one-sided confidence of 99%, so that chance alone rarely fails it. The probabilities, for each `nodesize`:

| | may be off by |
|---|---|
| Brier score out of bag against that for new data, simulated data only | 3%, both sides |
| Brier score, worse than that of ranger | 2% |
| calibration error, larger than that of ranger | 0.01 |
| mean probability of the last class against its share | 0.01, both sides |

The first is judged on the simulated data only, because the test data of the real sets are what is left of a small sample. In 12 repetitions, that alone made a difference of 3%.

The importance, for each setting: the coverage of the variables that matter must be at least 85%, and noise may be called important in at most 5% of the cases. Standard errors that are too large do not fail it. With fewer than
20 repetitions, nothing is judged.

The checks were tried on faults that were put in on purpose. Standard errors of half the size fail in all five settings (coverage 57% to 67%). Probabilities that are pushed towards 0 and 1 (squared, then
scaled to a sum of 1) fail against ranger, by the Brier score and the calibration error, after 6 repetitions of the simulated data, and so do "out-of-bag" probabilities from all trees, whose Brier score is 48% to 87% too low. Probabilities of the last class
that are 0.025 too high fail the last check.

## Running it

Needs R with YARF, ranger and ggplot2, and Linux or macOS. A repetition of `probabilities.R` takes some two minutes of one processor for all data sets.

```sh
Rscript probabilities.R --reps 12 --cores 8 --out fits
Rscript summarize_probabilities.R --out report-probabilities fits-scores.csv fits-bins.csv
Rscript importance.R --reps 60 --cores 8 --out fits
Rscript summarize_importance.R --out report-importance fits-importance.csv
```

`--data "smooth;sonar"` chooses data sets or settings, and `--shard 1/4` a part of the repetitions; the summaries take the files of all parts.

## The standard errors of predictions

`predictions.R` asks whether the standard errors of `predict(fit, new, se = TRUE)` are as large as the predictions really vary. It draws training data again and again, with the features and the regression of Friedman,
and predicts the same 100 new observations. `summarize_predictions.R` makes the table. There are no checks that can fail: `reference_packages.R` compares the numbers with those of ranger, and this tells how good the method is.

```sh
Rscript predictions.R --reps 100 --cores 8 --out fits
Rscript summarize_predictions.R --out report-predictions fits-predictions.csv
```

100 repetitions on 2026-12-29, with 5 trees for each observation. *Ratio*: the mean standard error divided by the spread, the standard deviation of the prediction over the training sets, so 1 is right. *Typical error*: the
root mean squared difference between the two, as a share of the spread. *Coverage*: how often the prediction plus or minus 1.96 standard errors has the mean prediction in it, which should be 95%, or the truth.

| setting | kind | ratio | typical error | `NA` | coverage of the mean | coverage of the truth |
|---|---|---|---|---|---|---|
| regression, n = 200 | `"infjack"` | 0.79 | 38% | 13% | 82% | 37% |
| | calibrated | 0.76 | 28% | | 86% | 35% |
| | `"jack"` | 0.97 | 52% | | 81% | 44% |
| regression, n = 1000 | `"infjack"` | 0.78 | 34% | 6% | 83% | 36% |
| | calibrated | 0.79 | 26% | | 87% | 36% |
| | `"jack"` | 1.01 | 40% | | 87% | 45% |
| regression, n = 200, half without replacement | `"infjack"` | 1.05 | 35% | 4% | 92% | 42% |
| | calibrated | 1.07 | 21% | | 96% | 43% |
| | `"jack"` | 1.00 | 40% | | 88% | 40% |
| regression, n = 1000, a tenth without replacement | `"infjack"` | 0.97 | 15% | 0% | 94% | 17% |
| | calibrated | 0.98 | 11% | | 95% | 17% |
| | `"jack"` | 0.97 | 15% | | 94% | 17% |
| probabilities, n = 200 | `"infjack"` | 0.83 | 34% | 3% | 82% | 60% |
| | calibrated | 0.85 | 30% | | 87% | 65% |
| probabilities, n = 1000 | `"infjack"` | 0.81 | 33% | 3% | 83% | 64% |
| | calibrated | 0.83 | 32% | | 87% | 68% |

* **With bootstrap samples, the infinitesimal jackknife is about 20% too small.** This is the method and not the program, as ranger gives the same numbers for the same trees. The jackknife after bootstrap is right on average, but
  it varies more. **With samples without replacement, all are about right**, and the smaller the samples, the less noise there is.
* **They say nothing about the bias**, and forests have a large one here: with `mtry = 1`, the default for 5 features, and small samples even more. So the truth is in few of the intervals.
* **One tree for each observation is not enough.** With bootstrap samples, 20 to 39% of the standard errors of the infinitesimal jackknife are then `NA`. For regressions, those that are left are 14 to 27% too large on
  average, since the negative variances are missing. The typical error is 41 to 64%, and 89 to 105% for the jackknife. Those that are calibrated have no `NA` and a typical error of 33 to 47%, but are 11 to 32% too small.
* **The calibration lowers the typical error in every setting**, the more so the fewer trees there are. It does not make the standard errors larger where the method makes them too small.

## The correction of `YARF_calibrate()`

`correction.R` compares the class probabilities before and after `YARF_calibrate()` on new observations, in five simulations with 300 and 2,000 observations. Its results are at its end.
The logistic curve improves the log score in 9 of 10 cases, by up to 28%, and the Brier score in 8 of 10. The monotone curve makes the log score worse in 9 of 10 cases, as it gives probabilities of 0. The scores
that the models tell out of bag, from curves that did not see the observations, are close to those on new observations, and disagree about which one is better only where both are nearly the same.
