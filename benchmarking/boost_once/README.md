# Is a one-step boosted forest better than a forest?

`YARF_boost_once()` fits a second forest to the out-of-bag residuals of the first and adds the two predictions (Ghosal and Hooker, 2020, [arXiv:1803.08000](https://arxiv.org/abs/1803.08000)). This should lower the bias and raise the variance.
Here both are measured, with the errors for new data, on the 7 regressions of `../data_sets.R` (with the same training and test data as in `../settings`) and on 5 simulations whose mean is known.
In three of these the method should not help: `steps`, for which trees are right, `curves, much noise` and `only noise`.

* `boosted`: `YARF_boost_once(X, y)`, 500 trees for each of the two forests;
* `boosted, samples of 20%`: the same with `replace = FALSE, sample_fraction = 0.2` for both, as in the paper;
* `forest`, `forest, samples of 20%`: the first forests of these alone, 500 trees;
* `forest, 2 x trees`: as many trees, and about as much time, as the two forests;
* `forest, 12 x trees`: about as much time as boosting with its errors, which need 5 more fits of both. Only in the simulations.

All of this was fixed before any result was seen, but for the last restriction, which was made after a trial with 2 repetitions of 2 data sets, to save time.

## What came out

20 repetitions on 2026-12-31, YARF 2.0.0, each with new training data. Change of the RMSE for new data in %, with its standard error; below 0, boosting is better. **Bold**: p < 0.05 after Holm's correction for all 53 comparisons.

| data | n | boosted against a forest with 2 x trees | boosted against the first forest | the same, both with samples of 20% | boosted, samples of 20%, against 2 x trees |
|---|---|---|---|---|---|
| Friedman | 500 | **-29.4** (0.3) | **-29.6** (0.3) | **-33.0** (0.3) | **-16.9** (0.2) |
| Friedman, noisy | 500 | -0.5 (0.2) | -0.5 (0.2) | **-4.2** (0.1) | **-2.2** (0.1) |
| Friedman, 20% missing | 500 | **-9.3** (0.3) | **-9.4** (0.3) | **-14.6** (0.2) | **-7.1** (0.2) |
| linear, 50 features | 500 | **-14.1** (0.2) | **-14.3** (0.2) | **-13.6** (0.2) | **-7.9** (0.1) |
| automobile | 161 | -3.4 (1.4) | -3.2 (1.4) | **-16.1** (1.3) | **+5.0** (1.2) |
| triazine | 149 | +3.9 (2.6) | +4.0 (2.6) | **-5.2** (1.3) | -0.1 (1.3) |
| red wine | 1279 | -0.3 (0.5) | -0.4 (0.5) | **-3.9** (0.3) | **+2.9** (0.3) |
| line, little noise | 200 | **-51.4** (0.7) | **-51.4** (0.7) | **-44.7** (0.6) | **-23.6** (0.5) |
| curves, some noise | 500 | **-30.9** (0.4) | **-30.9** (0.4) | **-34.3** (0.3) | **-17.8** (0.3) |
| steps | 500 | -0.7 (0.2) | -0.7 (0.2) | **-13.4** (0.4) | +0.1 (0.2) |
| curves, much noise | 500 | **+2.5** (0.1) | **+2.5** (0.1) | -0.0 (0.1) | -0.2 (0.1) |
| only noise | 200 | **+4.9** (0.2) | **+4.8** (0.2) | **+2.1** (0.1) | **+0.3** (0.1) |

12 times the trees instead of 2 times changed these numbers by at most 0.1.

Bias and variance, means over 300 fixed points, without the noise of new responses:

| data | squared bias: forest, 2 x trees | boosted | variance: forest, 2 x trees | boosted | sum: forest, 2 x trees | boosted |
|---|---|---|---|---|---|---|
| line, little noise | 0.338 | 0.062 | 0.046 | 0.051 | 0.385 | 0.112 |
| curves, some noise | 3.86 | 1.24 | 0.42 | 0.61 | 4.28 | 1.84 |
| steps | 0.144 | 0.039 | 0.073 | 0.161 | 0.217 | 0.200 |
| curves, much noise | 3.61 | 1.47 | 5.22 | 13.0 | 8.83 | **14.5** |
| only noise | 0.00 | 0.00 | 0.069 | 0.181 | 0.068 | **0.178** |

* **It does what it says.** The squared bias falls by 59 to 82% wherever there is some, and the variance rises, by 10% with hardly any noise and to about 2.5 times with much of it.
* **It helps a lot with smooth signals and little noise, and hurts with much noise.** On the three real data sets, no difference to a usual forest was seen.
* **"Near universal improvement", as the paper has it, is a matter of the baseline.** With samples of 20% in all forests, as in the paper, boosting was better on 10 of 12. But such small samples have much bias, and part of the gain only makes up for it: against a usual forest, boosting with
  them was better on 6 and worse on 3. With the bootstrap samples of the default, boosting was better than with samples of 20% where there is little noise, and worse where there is much.

### Is the reported error the true one?

How much larger, in %, is the reported RMSE than that for new data? `rmse_oob` is from fits without each fifth of the data; `sum` is from the out-of-bag predictions of the two forests, simply added, which YARF does not report. The last columns have the share of new responses in the intervals
of level 90% of `predict(interval = "oob")`, and in how many of the repetitions the comparison that `print()` shows, `rmse_oob` with `rmse_oob_first`, was right about whether boosting is better.

| data | rmse_oob | sum | first forest, out of bag | coverage, % | right choice, % |
|---|---|---|---|---|---|
| Friedman | +3.9 (0.8) | +6.2 (0.7) | +0.9 (0.7) | 91.2 (0.3) | 100 |
| Friedman, noisy | +0.3 (0.8) | +3.4 (0.8) | -0.5 (0.7) | 89.8 (0.4) | 65 |
| Friedman, 20% missing | +2.2 (0.9) | +5.9 (0.8) | +0.9 (0.8) | 90.5 (0.4) | 100 |
| linear, 50 features | +2.9 (0.7) | +5.2 (0.7) | +1.2 (0.6) | 90.9 (0.3) | 100 |
| automobile | +3.8 (3.2) | +10.0 (2.8) | -3.9 (2.6) | 90.2 (1.2) | 55 |
| triazine | +7.5 (7.7) | +16.8 (7.7) | +7.1 (5.8) | 90.4 (1.3) | 40 |
| red wine | +4.7 (1.3) | +6.1 (1.3) | +1.9 (1.1) | 90.8 (0.4) | 40 |
| line, little noise | +7.4 (1.6) | +11.6 (1.5) | -0.7 (1.1) | 92.6 (0.5) | 100 |
| curves, some noise | +3.9 (0.9) | +6.7 (0.8) | -0.7 (0.7) | 91.1 (0.4) | 100 |
| steps | +2.4 (0.9) | +5.7 (0.8) | +1.2 (0.8) | 90.8 (0.5) | 95 |
| curves, much noise | +1.7 (1.0) | +5.3 (0.8) | +1.5 (0.8) | 90.2 (0.5) | 100 |
| only noise | -1.9 (1.7) | +2.9 (1.7) | -2.4 (1.6) | 89.0 (0.7) | 100 |

* **`rmse_oob` is not optimistic.** It is up to 7% too large where there is much to learn from more observations, as its forests have a fifth fewer. (`only noise`: the error of the first forest alone is off by as much, so this is the noise of these training data.)
* **`sum` is too large nearly everywhere with bootstrap samples**, by 2 to 5 percentage points more than `rmse_oob` in the simulations. With samples of 20% the two hardly differ.
* **The comparison was right wherever it matters.** It failed only where no clear difference was seen for new data either.
* **Intervals keep their level on average**, and are slightly too wide where the error is too large.

### Standard errors

`standard_errors.R` compares the variance estimate of the paper (its equation 3.8) with the true variance over 40 new sets of training data, at 20 fixed points, with 2000 trees for each forest and the noise 1. Each cell is the mean estimate divided by the true variance, so 1 is right.
`paper`: as it is there. `corrected`: without what the noise of a finite number of trees adds, as in `predict(se = TRUE)`. `scaled`: also with the factor for samples without replacement, as there.

| model | signal | n | samples | paper | corrected | scaled |
|---|---|---|---|---|---|---|
| boosted | line | 100 | 20% | 1.52 | 1.26 | 1.96 |
| boosted | line | 100 | 50% | 0.75 | 0.57 | 2.26 |
| boosted | line | 100 | bootstrap | 1.73 | 1.09 | 1.09 |
| boosted | line | 400 | 20% | 2.70 | 1.20 | 1.87 |
| boosted | line | 400 | 50% | 1.54 | 0.51 | 2.02 |
| boosted | line | 400 | bootstrap | 4.66 | 1.02 | 1.02 |
| boosted | only noise | 100 | 20% | 1.36 | 1.16 | 1.82 |
| boosted | only noise | 100 | 50% | 0.65 | 0.52 | 2.07 |
| boosted | only noise | 100 | bootstrap | 1.40 | 0.95 | 0.95 |
| boosted | only noise | 400 | 20% | 2.14 | 1.08 | 1.69 |
| boosted | only noise | 400 | 50% | 1.28 | 0.49 | 1.94 |
| boosted | only noise | 400 | bootstrap | 4.01 | 0.95 | 0.95 |
| first forest | line | 100 | 20% | 1.05 | 0.73 | 1.14 |
| first forest | line | 100 | 50% | 0.54 | 0.32 | 1.29 |
| first forest | line | 100 | bootstrap | 1.41 | 0.66 | 0.66 |
| first forest | line | 400 | 20% | 2.41 | 0.69 | 1.07 |
| first forest | line | 400 | 50% | 1.50 | 0.31 | 1.23 |
| first forest | line | 400 | bootstrap | 4.95 | 0.67 | 0.67 |
| first forest | only noise | 100 | 20% | 0.84 | 0.62 | 0.97 |
| first forest | only noise | 100 | 50% | 0.46 | 0.30 | 1.21 |
| first forest | only noise | 100 | bootstrap | 1.12 | 0.57 | 0.57 |
| first forest | only noise | 400 | 20% | 1.92 | 0.65 | 1.01 |
| first forest | only noise | 400 | 50% | 1.29 | 0.31 | 1.24 |
| first forest | only noise | 400 | bootstrap | 4.53 | 0.67 | 0.67 |

* **As it is in the paper, it depends on the number of trees**, and is up to 4.7 times too large. The tables of the paper show the same, with 1.1 to 2.5 times.
* **With both corrections it is right for the first forest without replacement (1.0 to 1.3), and 1.7 to 2.3 times too large for the sum.** The estimate leaves out that the residuals change with the first forest (condition 1 of the paper): a response that is high by chance raises the first forest and lowers
  the residuals of its neighbors, so the two forests make up for each other.
* **With bootstrap samples it is about right for the sum (0.95 to 1.1), but a third too small for the first forest.** So two errors cancel. We have no reason to think that they do for other data, so YARF gives no standard errors for this model.

## Advice

Use it for regressions with a smooth signal and a high R^2, look at the two errors that `print()` shows, and take the first forest alone if they are about the same. With much noise, leave it.

## Running it

`.github/workflows/boost_once-benchmark.yaml` runs it by hand for any branch, tag or commit of the package that has the function. Or here, with R and YARF:

```sh
Rscript compare.R --reps 20 --cores 2 --out fits.csv
Rscript summarize.R --out report fits.csv
Rscript standard_errors.R --reps 40 --cores 2 --out variances.csv
```

`--data "Friedman;only noise"` chooses the data. The 20 repetitions take about 55 minutes of processor time together. `compare.R` also writes `fits-points.csv` with the predictions for the fixed points. Boosting without errors took 1.1 times as long as a forest with 2 x trees, and with errors 6.4 times.
