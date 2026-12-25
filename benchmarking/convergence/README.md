# Trees until convergence against the default forest

Is a forest with `fit_until_convergence = TRUE` as accurate as the default forest of 500 trees, and what does it cost?
`.github/workflows/convergence-benchmark.yaml` compares them on 6 simulated and 15 real data sets: monthly and by hand with 40 repetitions, and with
12 on pull requests that change the package.

## What to expect

40 repetitions on 2026-12-25. The gain is that of R² (regression) or accuracy (classification) on test data, averaged over the data sets.

| task | forest | tolerance | gain over 500 trees | 95% interval | median trees | time / default |
|---|---|---|---|---|---|---|
| regression | converged | 0.001 | +0.0002 | 0.0000 to +0.0004 | 562 | 1.7 |
| regression | tight | 0.0005 | +0.0007 | +0.0003 to +0.0011 | 1124 | 3.2 |
| classification | converged | 0.005 | -0.0006 | -0.0016 to +0.0004 | 665 | 6 |
| classification | tight | 0.0025 | -0.0001 | -0.0010 to +0.0008 | 7881 | 18 |

* **Accuracy hardly changes.** 500 trees are already near the limit of infinitely many on these data, so no rule for the number of trees can gain much.
* **The number of trees does.** At the default tolerance it went from about 120 to 850 for regressions, and from about 50 to the limit of 10,000 for
  classifications. That is what convergence is for: it finds out how many trees your data need, instead of assuming 500.
* **A classification can need thousands of trees** if n is small or the classes are hard to tell apart, as the misclassification rate of few observations is noisy. 11% of
  the classifications had not converged at 10,000 trees, most of them on the sonar data (n = 166). A `tolerance` of 0.01 is much faster: a median of 113 trees in about
  the time of the default forest, for 0.0013 less accuracy than 500 trees (95% interval: 0.0026 less to the same).
* **For the best accuracy, whatever the time**, use a smaller `tolerance`, or just more trees.

## The check

The run fails if, over all data sets of a task, a forest that has converged is less accurate than the default by more than a quarter of the
default tolerance (0.00025 in R², 0.00125 in accuracy), with a one-sided confidence of 99%. It does not demand that converged forests are *more* accurate:
the differences above are too small for that, and the tolerance allows a forest to be a little worse than 500 trees. Run the workflow by hand with
`require: better` to demand it.

## Running it

Needs R with YARF and ggplot2, and Linux or macOS.

```sh
Rscript compare.R --reps 40 --cores 8 --out fits.csv
Rscript summarize.R --out report fits.csv
```

`--data "Friedman;sonar"` chooses data sets. All forests get the same seed, so their first trees are the same and only the number of trees
differs. The sources and terms of the real data are in `../Data/README.md` and `?benchmark_datasets`.
