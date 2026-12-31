# Are mixed-effects forests better for clustered data?

`YARF_mixed()` (Hajjem, Bellavance and Larocque, 2014) adds random effects of the clusters to a forest. Here it is compared with forests that ignore the clusters, or know them in another way: by the RMSE for new observations of known clusters and of new clusters.

* `mixed`: the default, where the trees draw observations, as in the paper; `mixed, whole clusters`: `sample_clusters = TRUE`; for random slopes also `mixed, intercepts only`, which leaves them out;
* `forest`: a plain one with the same settings; `as many trees`: with as many as all iterations of `mixed` have together; `as much time`: with as many as fit into its time;
* `forest with clusters`: the `clusters` of `YARF()`, which only keep clusters together in or out of bag;
* `clusters as a factor`: a feature with a level for each cluster, as dummies or with `factors = "ordered"`. A new cluster is a missing value.

The simulations have the mean function of the paper (equation 3.3), with 9 independent features of which 3 matter, and errors with the variance 1 unless it says "much noise" (6). The clusters are those of the paper (100, with 1, 3, 5, 7 or 9 observations, 500 in all),
100 with 5, or 10 with 20 to 100. The variance of the intercepts is 0.9 (small) or 8 (large, as much as that of the mean). `random slopes` has intercepts with the variance 2 and slopes with 4. In `features of clusters`, two of the three features that matter have one value for each cluster.
`Friedman` and `red wine` are from `../data_sets.R` and have no clusters: random ones show what the method costs if there is nothing to find.

## What came out

20 repetitions on 2026-12-31, YARF 2.0.0, 100 trees in each forest, new training and test data each time. The mean change of the RMSE against the plain forest in %, with its standard error. Below 0 is better; bold: a difference after Holm's correction for all cells (5%).

Known clusters:

| data | RMSE of the forest | mixed | mixed, whole clusters | forest, as many trees | forest, as much time | forest with clusters | clusters as a factor | as an ordered factor |
|---|---|---|---|---|---|---|---|---|
| paper, no effect | 1.87 | +0.2 (0.2) | +0.1 (0.3) | -0.7 (0.2) | -0.7 (0.2) | -0.3 (0.2) | -0.4 (0.2) | **+14.2** (0.5) |
| paper, small effects | 2.1 | **-4.5** (0.4) | **-4.6** (0.3) | **-0.7** (0.1) | **-0.7** (0.2) | -0.2 (0.2) | **-1.8** (0.2) | **+7.6** (0.6) |
| paper, large effects | 3.5 | **-37.3** (0.7) | **-37.3** (0.7) | **-0.4** (0.1) | **-0.5** (0.1) | -0.2 (0.1) | **-10.4** (0.4) | **-22.1** (0.7) |
| paper, much noise | 3.18 | **-1.4** (0.2) | **-1.3** (0.2) | **-0.6** (0.1) | **-0.6** (0.1) | +0.1 (0.1) | **-0.9** (0.2) | **+4.8** (0.4) |
| equal sizes | 3.48 | **-38.4** (0.9) | **-38.4** (0.8) | -0.3 (0.1) | -0.3 (0.1) | -0.1 (0.1) | **-10.2** (0.5) | **-24.1** (0.8) |
| few large clusters | 3.5 | **-45.1** (2.1) | **-45.4** (1.9) | **-0.5** (0.1) | **-0.5** (0.1) | -0.4 (0.1) | **-33.3** (2.1) | **-33.8** (2.1) |
| few large, no effect | 1.81 | +0.1 (0.2) | -0.3 (0.3) | **-0.9** (0.2) | **-0.9** (0.2) | -0.2 (0.3) | **+1.7** (0.3) | **+3.7** (0.3) |
| random slopes | 3.17 | **-21.9** (0.6) | **-21.8** (0.7) | **-0.5** (0.1) | **-0.5** (0.1) | -0.0 (0.2) | **-4.0** (0.2) | +0.4 (0.4) |
| features of clusters | 2.19 | **-7.6** (0.9) | **-6.6** (0.9) | -0.2 (0.2) | -0.1 (0.2) | +0.8 (0.3) | **-4.8** (0.3) | -0.2 (0.8) |
| features of clusters, no effect | 1.77 | +2.7 (0.7) | **+6.7** (1.0) | -0.5 (0.2) | -0.5 (0.2) | +0.9 (0.4) | -1.2 (0.4) | **+13.7** (0.6) |
| Friedman | 2.28 | +0.5 (0.1) | +0.6 (0.3) | **-1.1** (0.2) | **-1.1** (0.2) | -0.2 (0.2) | -0.7 (0.3) | **+15.7** (0.5) |
| red wine | 0.572 | +0.3 (0.2) | +0.3 (0.3) | -0.5 (0.1) | -0.5 (0.1) | -0.2 (0.2) | **+1.9** (0.2) | **+12.4** (0.8) |

New clusters:

| data | RMSE of the forest | mixed | mixed, whole clusters | forest, as many trees | forest, as much time | forest with clusters | clusters as a factor | as an ordered factor |
|---|---|---|---|---|---|---|---|---|
| paper, no effect | 1.9 | +0.0 (0.2) | -0.1 (0.2) | -0.7 (0.2) | -0.7 (0.2) | -0.4 (0.2) | **+15.2** (1.1) | **+12.2** (0.5) |
| paper, small effects | 2.15 | +0.5 (0.2) | +0.5 (0.2) | **-0.7** (0.2) | **-0.7** (0.2) | -0.3 (0.2) | **+17.5** (3.2) | **+10.7** (0.7) |
| paper, large effects | 3.52 | **-1.8** (0.3) | **-1.8** (0.2) | **-0.4** (0.1) | **-0.4** (0.1) | -0.2 (0.1) | **+14.8** (2.5) | **+4.3** (0.3) |
| paper, much noise | 3.2 | +0.0 (0.1) | +0.0 (0.2) | **-0.4** (0.1) | **-0.4** (0.1) | +0.2 (0.1) | **+7.5** (1.1) | **+4.4** (0.2) |
| equal sizes | 3.51 | **-1.8** (0.2) | **-1.7** (0.2) | -0.2 (0.1) | -0.3 (0.1) | +0.1 (0.2) | **+21.8** (4.1) | **+5.0** (0.5) |
| few large clusters | 3.63 | **-3.0** (0.5) | **-3.7** (0.5) | **-0.5** (0.1) | **-0.5** (0.1) | -0.4 (0.1) | **+7.8** (1.9) | +4.5 (1.5) |
| few large, no effect | 1.82 | -0.1 (0.2) | -0.5 (0.3) | **-1.0** (0.2) | **-0.9** (0.2) | -0.4 (0.3) | **+3.9** (0.4) | **+4.5** (0.3) |
| random slopes | 3.19 | **+2.3** (0.4) | **+2.3** (0.5) | **-0.5** (0.1) | **-0.5** (0.1) | -0.2 (0.1) | **+9.7** (1.7) | **+4.3** (0.2) |
| features of clusters | 2.48 | **+8.8** (0.6) | **+10.5** (0.6) | -0.2 (0.1) | -0.2 (0.1) | +0.2 (0.3) | **+17.8** (3.6) | **+11.0** (0.8) |
| features of clusters, no effect | 1.93 | **+7.2** (1.4) | **+14.9** (1.1) | -0.5 (0.2) | -0.5 (0.1) | +0.6 (0.4) | **+31.2** (3.9) | **+20.6** (1.0) |
| Friedman | 2.28 | +0.4 (0.1) | +0.5 (0.3) | **-1.1** (0.2) | **-1.1** (0.2) | -0.2 (0.2) | **+15.1** (0.8) | **+12.5** (0.5) |
| red wine | 0.572 | +0.2 (0.2) | +0.2 (0.2) | -0.5 (0.1) | -0.5 (0.1) | -0.2 (0.2) | **+11.0** (0.9) | **+8.2** (0.5) |

Where it hurts:

* **Features that have one value for each cluster.** For new clusters, the errors were 9% higher than those of a plain forest, and 7% if the clusters had no effect at all. The effect of such a feature and that of the cluster are hard to tell apart, and the random effects take a part of it: their variance
  was 3.1 instead of 2, and 0.9 instead of 0. We had expected `sample_clusters = TRUE` to help here. **It made things worse.**
* **Random slopes, for new clusters**: 2% higher. Without the slopes, there was no such loss, but known clusters gained only 5% instead of 22%.
* Where there is nothing to find, nearly nothing is lost (up to 0.5%). But a plain forest that gets the same time is about 1% better.

Where it helps:

* **Known clusters that differ.** The errors were 37 to 45% lower where the clusters mattered as much as the features, and 4.5% lower for small effects. It was always better than the clusters as a factor where they had an effect. More trees or `clusters` in a plain forest do not help.
* New clusters gain little: 2 to 3% if the effects are large, as they are in the way of the trees then.

The errors that the model reports, `rmse_oob`, are from five folds. How much larger they are than those for new data, in %:

| data | known clusters | new clusters |
|---|---|---|
| paper, no effect | +7.5 (1.8) | +5.5 (2.2) |
| paper, small effects | +3.8 (1.6) | +1.5 (1.5) |
| paper, large effects | +5.9 (2.0) | +2.2 (1.3) |
| paper, much noise | +3.1 (1.4) | +2.3 (1.3) |
| equal sizes | +12.0 (2.0) | +3.2 (1.4) |
| few large clusters | +7.2 (2.5) | +3.9 (5.4) |
| few large, no effect | +10.2 (1.6) | +10.3 (2.3) |
| random slopes | +3.7 (1.9) | +2.5 (1.3) |
| features of clusters | +1.3 (2.1) | -1.2 (1.4) |
| features of clusters, no effect | +9.1 (2.4) | +7.0 (3.1) |
| Friedman | +9.6 (0.8) | +9.8 (0.9) |
| red wine | +6.7 (1.3) | +6.5 (1.3) |

They are **too large, by up to 12%**, as each of the five models has only 60% of the data. They are not too good, which matters more. So do not compare them with the out-of-bag error of another forest, which is within 5% for most data here: a mixed-effects forest would look worse than it is. More folds help.

The variances of the effects were close to the truth: 7.8 for 8, 0.87 for 0.9, 0.05 for 0, and 1.9 and 4.3 for intercepts and slopes with 2 and 4. Only features of clusters disturb them, see above. The variance of the errors was 3.3 to 3.9 instead of 1, as it has the errors of the forest in it.

All fits converged, after 6 forests at the median (the least that is possible) and 10 or 11 with slopes or features of clusters; the most was 18. So a model takes 6 to 10 times as long as a forest, and 22 to 39 times with the errors by five folds.

A first run with the same data had found a fault: the rule for convergence never ended for variances that go to 0, so half of the fits without effects used all 50 iterations. It was changed, and all was run again. The errors were the same up to 0.2 points.

## Advice

Use it if you predict for clusters that are in the training data, and if they differ: `rmse_oob` for known clusters is then clearly below that for new ones. For new clusters, take a plain forest, above all if features have one value for each cluster. Name a feature in `random` if its slope may differ
between clusters and you predict for known ones.

The package MixRF was not installed, so it is not compared. For given predictions of the forest, the variances and effects are those of `lme4::lmer(REML = FALSE)`: the likelihood to all 8 digits that were looked at, the effects up to 0.00002.

## How to run

```sh
Rscript compare.R --reps 20 --cores 2 --trees 100 --out fits.csv
Rscript summarize.R --out report fits.csv
```

This took 14 minutes on a busy machine. By hand on GitHub, for any ref and with 300 trees, as in the paper: the workflow mixed-benchmark.
