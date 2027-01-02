# YARF and the packages that do the same

Some functions of YARF follow a paper that has a package of its own. Here they are compared with these packages, on the same data: are they as good, and as fast? Before, they were only checked against direct calculations.

| comparison | YARF | against | judged by |
|---|---|---|---|
| `select` | `YARF_select()` | Boruta | useful features and noisy copies of them that are found, noise that is kept |
| `rules` | `YARF_rules()` | sirus 0.3.3 | error for new data, number of rules, stability between samples |
| `sobol` | `YARF_importance(type = "sobol")` | sobolMDA | useful features above useless ones, distance from the true values, the value of a useless copy; how far the packages agree |
| `interactions` | `YARF_interactions()` | iRF | true sets found, false sets |
| `penalty` | `feature_penalty` | RRF, and ranger with `regularization.factor` | the error for new data at the same number of features, over the penalty |
| `conformal` | `predict(interval = "conformal")` | coverforest (Python) | coverage, width and interval score; size of sets of classes |
| `oob` | `predict(interval = "oob")` | rfinterval | coverage, width, interval score |
| `mixed` | `YARF_mixed()` | MixRF | error for known and for new clusters, variances of the effects |

Each also has the time, of one thread, for the fit and what is asked from it.

## The design

Fixed on 2027-01-01, before any of these comparisons was run. Until then, the other packages had only been called on small examples with a known answer, to see that they are called rightly. Please keep it so: what is chosen because YARF does well says nothing. Changes after results were seen are listed below.

* **Settings.** Each package has its defaults. Where these differ in a way that decides the result, there is a second variant with equal settings, mostly of the other package. All are in the files of `comparisons/`.

| comparison | defaults that differ | with equal settings |
|---|---|---|
| `select` | For a regression, the forests of Boruta try the square root of the number of features in each split, those of YARF a third. Both have 500 trees, at most 100 rounds and the level 0.01 | `Boruta, mtry of YARF` |
| `rules` | sirus chooses the number of trees itself, and YARF has 1000. sirus repeats its cross-validation 10 times, which would take more than 10 minutes for one list: here both do it once, so the time of sirus with its defaults is about ten times that in the report. sirus chooses the number of rules for classes by the error alone, and takes their plain mean | `sirus, settings of YARF`: 1000 trees, the same mtry, and the choice by error and stability also for classes |
| `sobol` | none here: sobolMDA tries the square root of the number of features and YARF a third, which is 3 for 10 and for 11 features | |
| `interactions` | YARF builds 3 forests, iRF 5, whose sets tell high from low values, and for classes only looks at the paths to class 1. The default of iRF is one bootstrap sample, which says nothing about stability: here it has 20, as YARF | `YARF, settings of iRF`: 5 forests, the mtry of iRF, paths to class 1. `iRF, without signs`. For a regression, iRF only looks at leaves with high predictions, and YARF cannot |
| `penalty` | ranger tries the square root of the number of features also for regressions | `ranger, mtry of YARF` |
| `conformal` | coverforest has 5 folds with 5 trees each, and sets that are random and have a penalty for their size | `coverforest, settings of YARF`: jackknife+-after-bootstrap, 500 trees, the same mtry and size of nodes. Its score for classes stays as it is: it also counts the class itself, which is of no use without the random part, see `../conformal` |
| `oob` | rfinterval takes quantiles of the absolute errors, and the square root of the number of features | `rfinterval, settings of YARF`: signed errors and the same mtry |
| `mixed` | The forests have the same defaults. MixRF builds up to 1000 of them, YARF up to 50 | `MixRF, at most 50 forests`. With up to 1000, a fit can take a quarter of an hour, so this is only run for two data sets |

* **Data.** `select`, `interactions`, `sobol` and `mixed` need a known truth, so they have simulations (and `sobol` the red wine data, to compare the values). The others have data of `../data_sets.R`, `../conformal`, `../oob_intervals` and `../mixed`.
  All packages get the same data and the same seeds, and every repetition new data.
* **Repetitions**: 30, and 20 for `penalty`, `mixed` and `rules`. `interactions`, `mixed`, `rules` and `select` are divided among several jobs, see `plan.py`. The report has means with standard errors, and differences on the same data. The verdicts are about the mean over the data sets. All measures in the overview are corrected together (Holm, 5%), and so are all data sets and measures in the tables of a comparison.
  If a job has used 100 minutes, it begins no new fits, and the report says how many are missing. Whole repetitions come first, so this does not depend on results.
* **Time** is that of the processor, with one thread for each fit. So it does not count the waiting for other fits on the same computer. Every fit has a process of its own, and loading packages and data does not count. A fit that takes longer than a limit (10 to 30 minutes, see `limit`) is "too slow".
* **The measures.**
  * `select`: shares of the features that are *confirmed*. Copies have a correlation of 0.9 with a useful feature and no effect of their own. Both methods promise to find all features that tell something, so finding them is right.
  * `rules`: the RMSE for a regression. For classes, 1 - AUC as in the paper, and the Brier score. The stability is that of the paper (Dice-Sorensen): twice the number of rules that two lists share, divided by the sum of their lengths, for lists from two samples. For simulations, these are two
    independent samples; for real data, they have three quarters of their observations in common. Two samples have slightly different quantiles, so a split is taken as the same if it is at the same tenth of all data. "If x < 1 then a, else b" and "if x >= 1 then b, else a" are the same rule.
  * `sobol`: all values are in % of the variance of the responses. The true value is the variance that no function of the other features can explain, which is what the estimate tends to. To see how much chance there is in the agreement, YARF is also compared with itself with another seed.
  * `interactions`: a set counts as found if its stability is at least 0.5, as in the paper, and is false if it is no part of a true one. iRF has three more criteria, on which its authors filter; what is left then is in the tables, without a verdict, as YARF has none of them.
  * `penalty`: the numbers of the packages do not mean the same. So each forest is a point with its number of features and its error, and the curves through these points are compared over the numbers of features that all methods reach, on a logarithmic scale. How few features the largest penalty leaves is a measure of its own, as it is what the penalty is for.
  * `conformal` and `oob`: level 90%. The interval score is the width plus 20 times the distance of the responses outside from the interval. A width or size only says something together with the coverage, so they have no verdict.
  * `mixed`: YARF without its folds for the errors of new data, as MixRF has nothing like them.

### What the design cannot show

* `sobol`, and most data sets of `interactions` and `select`, are easy: with a few repetitions both packages had the ranking or the true sets right every time. Then the other measures tell them apart: the distance from the true values, false sets, noise, time.
* `penalty`: the common range of the curves ends where the first package cannot leave out more features. What RRF does below it is only in the table of the curves and the plot.
* `rules`: YARF has weights for the rules of classes, and sirus their plain mean, as the paper. So the Brier score compares two things at once, and 1 - AUC less so.

### Changes after results were seen

All on 2027-01-01, while the scripts were tested with a few repetitions:

* `conformal`: the second variant of coverforest first had sets that were not random and without a penalty, to be like those of YARF. In the first three data sets, two had all classes in all sets, as `../conformal` had found for this score. That says nothing about the package, so its score is the default one.
* `rules`: 20 repetitions instead of 30, and one cross-validation in both variants of sirus, because of the time.
* `sobol`: a variant of sobolMDA with the mtry of YARF was left out, as it was the same as the default for 10 and 11 features.
* `mixed`: MixRF with its defaults only for two of the six data sets, because of the time.
* `penalty`: the number of features left by the largest penalty got a verdict, after YARF used 80 of 166 features of the musk data and RRF 4. The common range of the curves alone would have hidden this.
  RRF without a penalty is called with `flagReg = 0` instead of `coefReg = 1`, which is not the same forest: on 12 samples of the sonar data it had 19% errors instead of 14%.
* `oob`: the data with 20% missing values are in the tables but not in the overview. There the intervals of rfinterval were 50% wider, only because the forest of ranger had an RMSE of 4.9 and that of YARF 3.2. This alone had made YARF "better" on average; on the other data, the two were the same with equal settings.

## The packages

| package | from | licence |
|---|---|---|
| Boruta, RRF, ranger, rfinterval, MixRF | CRAN, the version of the day | GPL |
| sirus 0.3.3 | the archive of CRAN | GPL-3 |
| sobolMDA | [gitlab.com/drti/sobolmda](https://gitlab.com/drti/sobolmda), commit `bc7803a`. It is a changed ranger 0.13.1, and is also called ranger | GPL-3 |
| iRF | [github.com/karlkumbier/iRF2.0](https://github.com/karlkumbier/iRF2.0), commit `e983ca1` | GPL-3 |
| coverforest 0.0.3 | PyPI, with scikit-learn 1.6.1, as it does not start with 1.10 | BSD |

They are only installed and called. Do not copy from them into YARF, which has the MIT licence, and do not add them to its `DESCRIPTION`. Each comparison has a library of its own, as two packages are called ranger. All versions are in the report.

sirus and sobolMDA only compile as C++11, and Eigen needs C++14 since RcppEigen 0.5. So they get RcppEigen 0.3.4.0.2 in their library, which the fits of YARF do not see.

If one cannot be installed, it is "not available" in the report, and GitHub shows a warning on the page of the run; if a fit fails or is too slow, this is counted, with the first message. All others go on. Only a fit of YARF that fails makes the run fail, after the results were saved.

## How to run

By hand on GitHub: the workflow competitors-benchmark, for any branch, tag or commit of YARF, all comparisons or some, with other repetitions if you like. It also runs every month.

Or here, on Linux with R, YARF and ggplot2:

```sh
export COMPETITORS_LIB=~/competitors COMPETITORS_PYTHON=~/venv/bin/python    # where to install, and a Python environment for coverforest
Rscript install.R --comparison "rules;oob"
Rscript compare.R --comparison oob --reps 3 --cores 3 --out results --data "Friedman;triazine"
Rscript summarize.R --out report results
```

On GitHub, all comparisons should take 15 to 60 minutes of fits in each of 20 jobs, and 10 to 20 minutes for the installation. This is from the processor time of 2 repetitions on a busy computer on 2027-01-01, not from a run there.

There are no results here yet: until now, each comparison has run with 2 repetitions only (`oob` with 6), to see that everything works. That is too few to say anything.

A new comparison is a file in `comparisons/` and an entry in `packages.R`.
