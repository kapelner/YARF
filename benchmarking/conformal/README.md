# Conformal intervals and sets of classes

`predict(model, new, interval = "conformal", level = 0.9)` promises that a new response is in its interval, or its class in its set, in at least 80% of the cases on average, whatever the data are, and hopes for 90%. Here is what it reaches
on data that the forest has not seen, and what it costs. The data are the 6 simulated and 15 real data sets of `../data_sets.R`, with the splits of `../settings`, and five simulations that are hard for intervals:

- `small n (30)`: the Friedman function with 30 training observations;
- `heavy tails`: the same function, with noise from a t distribution with 2 degrees of freedom, whose variance is infinite;
- `heteroscedastic`: noise with a standard deviation from 0.5 to 5, which depends on a feature. The coverage is also measured in the quarter with the least and in that with the most noise;
- `unstable forest`: `nodesize = 1` and 20 trees;
- `clusters`: 50 clusters of 1 to 19 observations with a common effect, `clusters` given to the forest, and test data from new clusters.

The forests are the default ones otherwise. The methods and the data were chosen before any result was seen.

| for a regression | |
|---|---|
| `out-of-bag errors` | the baseline: the prediction plus the 5% and 95% quantiles of the out-of-bag errors |
| `conformal` | `predict(interval = "conformal")` |
| `conformal, random number of trees` | the same with a number of trees from a binomial distribution, for which alone the guarantee is proved in full |

| for a classification | |
|---|---|
| `until the level` | the baseline: the most probable classes until their probabilities add up to 90% |
| `conformal` | `predict(interval = "conformal")` |
| `score: ...` | not conformal sets, but sets with one limit from the out-of-bag scores, only to compare three scores: the probability of the more probable classes (that of YARF), with that of the class itself (adaptive prediction sets without their random part), and 1 - the probability of the class |

The interval score is the width plus 20 times the distance of the responses outside from the interval: lower is better.

## What came out

20 repetitions on 2026-12-31, on the branch that added the method, level 90%. In brackets: standard errors over the repetitions, or 95% intervals. "Below" and "above" count the data sets whose coverage differs from 90% (t tests, Holm's correction, 5%).

| intervals | coverage, % | lowest of a data set | below / above | width | interval score |
|---|---|---|---|---|---|
| `out-of-bag errors` | 89.5 (0.3) | 85.6 (`small n (30)`) | 2 / 1 of 12 | | |
| `conformal` | 90.8 (0.2) | 89.3 (`heavy tails`) | 0 / 1 of 12 | +3.4% (+2.9 to +4.0) | +0.6% (+0.0 to +1.1) |
| `conformal, random number of trees` | 90.7 (0.3) | 89.3 (`heavy tails`) | 0 / 1 of 11 | +3.3% (+2.7 to +3.8) | +0.7% (+0.0 to +1.4) |

| intervals, coverage in % | `out-of-bag errors` | `conformal` |
|---|---|---|
| 30 observations | 85.6 (1.2) | 90.6 (0.9) |
| heavy tails | 88.8 (0.2) | 89.3 (0.2) |
| unstable forest | 93.0 (0.3) | 95.3 (0.2) |
| new clusters | 89.3 (0.7) | 91.2 (0.6) |
| heteroscedastic: all / little noise / much noise | 89.4 / 99.8 / 74.7 | 89.8 / 99.8 / 75.4 |

| sets of classes, 14 data sets | coverage, % | lowest of a data set | below / above | mean size | one class | empty | coverage of the rarest / commonest class |
|---|---|---|---|---|---|---|---|
| `until the level` | 98.9 (0.1) | 94.8 | 0 / 14 | 1.72 | 36% | 0% | 96.7 / 99.7 |
| `conformal` | 93.1 (0.2) | 90.1 | 0 / 7 | 1.25 | 78% | 0% | 84.7 / 96.7 |
| `score: more probable classes` | 92.4 (0.2) | 89.3 | 0 / 5 | 1.23 | 79% | 0% | 83.6 / 96.2 |
| `score: and the class itself` | 98.7 (0.0) | 90.8 | 0 / 13 | 1.94 | 8% | 0.6% | 98.9 / 98.6 |
| `score: 1 - probability` | 90.6 (0.2) | 89.3 | 0 / 1 | 1.21 | 77% | 2.4% | 80.1 / 95.2 |

- **The coverage is about the level, not only the guarantee**: no data set was far below 90%. A fixed number of trees did as well as a random one.
- **With some hundred observations, conformal intervals are hardly different from the simple quantiles of the out-of-bag errors**: 3% wider, with 1.3 points more coverage, and an interval score that is the same or slightly worse.
  It was worse for the unstable forest (+3.4%, standard error 0.1) and perhaps for the triazine data (+5.0%, 2.5), and within 0.5% elsewhere. They pay off where a guarantee is needed, and with few observations: with 30, the simple ones were too narrow, though their score was the same.
- **The coverage is an average.** Where the noise depends on the features, both had 75% of the responses where there is much noise, and nearly all where there is little. Use quantiles of the response if this matters.
- **Few trees make the intervals too wide**: errors out of bag are those of fewer trees than the forest has.
- **Sets of classes are much smaller than those up to the level**, which have both classes in most cases for no reason: the probabilities of forests with small leaves are not those of the outcomes. With `nodesize = 10`, the results are nearly the same.
- **The coverage is above the level where the forest is right more often than that**: 99% for the tic-tac-toe data, with one class in 98% of the sets. Smaller sets would be empty ones.
- **The rarest class is covered less often**, on average 85%, and 67% for the Haberman and transfusion data. Nothing is promised for single classes.
- **The score with the class itself is of no use for two classes** if it is not random: nearly all sets have both. 1 - the probability gives the smallest sets, but some are empty.

## Time and memory

With 500 trees and 1,000 new observations, on a machine that was busy with other work (load 25 on 12 processors); the memory is on top of what the forest takes:

| training observations | regression, 1 core | 3 cores | 3 classes, 1 core | 3 cores | memory |
|---|---|---|---|---|---|
| 1,000 | 0.7 s | 0.2 s | 0.6 s | 0.4 s | 12 MB |
| 10,000 | 3.9 s | 1.8 s | 8.0 s | 4.1 s | 23 MB |
| 30,000 | 13 s | 6.7 s | 24 s | 8.4 s | 76 MB |

## Running it

`.github/workflows/conformal-benchmark.yaml` runs it by hand for any branch, tag or commit of the package. Or here, with R, YARF and ggplot2:

```sh
Rscript compare.R --reps 20 --cores 3 --out results
Rscript summarize.R --out report results
```

This takes about 40 minutes of processor time. `--data "Friedman;sonar"` chooses. The report has a table for each data set and a plot. `intervals.csv` has the columns that the benchmarks of other kinds of intervals have too, so that they can be joined.
The package coverforest was not there to compare with.
