# Two forests or one for counts with many zeros?

`YARF_counts()` (Mathlouthi, Larocque and Fredette, 2019) fits a forest for zero or not and one for the counts above zero. Here it is compared with

* `Poisson forest`: a single one, `YARF_counts(zero_forest = FALSE)`, with as many trees as the two have together;
* `ordinary forest`: `YARF()`, with squared errors. The exposure is a feature of it;
* `hurdle regression`: the same distribution with two generalized linear models, by the package pscl;
* `splits of the paper`: the second forest with splits by the likelihood of the Poisson distribution without zeros, as a custom cost in C++, and `as in the paper`, where also lambda is the mean of those of the trees. Without exposures only;
* `rates of the forest`: with exposures, the rates of the second forest as they are, as if no zeros were missing.

The first two have the usual settings of YARF, and again `larger leaves`: those of the paper (`nodesize = 30`, `min_leaf_size = 10`, and in the simulations `mtry = 3`), which the arms of the paper have too.

The simulations have 9 features and 1,000 observations, as in the paper. "Main effects", "curves" and "steps" are its models A, B and C. `hurdle` counts have a probability of zero of their own, `inflated` ones are always zero with some probability and Poisson otherwise. For four of them **two forests should not help**: `Poisson` counts with no zeros too many, with and
without exposures, `overdispersed` ones (negative binomial, the wrong model for both) and `no signal`. The real data are from the packages pscl (articles of PhD students) and AER (boat trips to a lake; hospital stays and doctor visits of the elderly; doctor visits in Medicaid, with the days of observation as exposures). A fifth of them, drawn anew each time, is for the test.

Two measures for new data: the **Poisson deviance** judges the predicted mean. The **log score**, the mean of -log(the probability of the count), judges the whole distribution. A single forest and the ordinary one are taken for Poisson distributions.

## What came out

20 repetitions on 2026-12-31, YARF 2.0.0, 200 trees in each of the two forests and 400 in the single ones. The change by two forests against each other method on the same data, with its standard error. Below 0, two forests are better. Bold: a difference after Holm's correction for all 378 comparisons of the report (5%).
The hurdle regression is compared with the usual settings.

| data | zeros, % | one Poisson forest: deviance, % | log score | the same, larger leaves: deviance, % | log score | ordinary forest: deviance, % | log score | hurdle regression: deviance, % | log score |
|---|---|---|---|---|---|---|---|---|---|
| hurdle, main effects | 35 | -0.3 (0.2) | **-0.169 (0.004)** | **-1.1 (0.2)** | **-0.174 (0.003)** | **-2.4 (0.2)** | **-0.182 (0.003)** | **-10.0 (0.5)** | **-0.062 (0.003)** |
| hurdle, curves | 55 | -2.1 (0.6) | **-1.759 (0.029)** | -2.1 (0.6) | **-1.740 (0.026)** | **-7.5 (0.5)** | **-1.904 (0.029)** | **-32.5 (0.6)** | **-0.805 (0.011)** |
| hurdle, steps | 35 | -0.1 (0.2) | **-0.147 (0.003)** | -0.8 (0.2) | **-0.154 (0.003)** | **-2.0 (0.2)** | **-0.161 (0.003)** | **-11.2 (0.5)** | **-0.089 (0.003)** |
| inflated, curves | 43 | -0.6 (0.3) | **-1.578 (0.019)** | +0.4 (0.3) | **-1.569 (0.018)** | **-4.5 (0.3)** | **-1.676 (0.018)** | **-38.1 (0.5)** | **-1.059 (0.015)** |
| inflated, exposures | 49 | -0.1 (0.3) | **-0.301 (0.004)** | -0.1 (0.2) | **-0.301 (0.005)** | **-6.5 (0.3)** | **-0.370 (0.006)** | **-7.9 (0.5)** | **-0.022 (0.003)** |
| Poisson | 24 | +0.2 (0.2) | **+0.027 (0.002)** worse | -0.1 (0.1) | **+0.013 (0.001)** worse | -0.4 (0.2) | **+0.023 (0.002)** worse | **+5.1 (0.3)** worse | **+0.050 (0.002)** worse |
| Poisson, exposures | 20 | +0.6 (0.3) | **+0.026 (0.002)** worse | **+1.5 (0.2)** worse | **+0.027 (0.002)** worse | **-5.5 (0.3)** | **-0.011 (0.002)** | **+6.6 (0.5)** worse | **+0.054 (0.003)** worse |
| overdispersed | 41 | -0.1 (0.1) | **-0.161 (0.006)** | -0.0 (0.1) | **-0.164 (0.006)** | **-1.9 (0.2)** | **-0.184 (0.006)** | **+4.0 (0.3)** worse | **+0.053 (0.004)** worse |
| no signal | 40 | -0.4 (0.1) | **-0.102 (0.003)** | -0.2 (0.1) | **-0.104 (0.002)** | **-0.6 (0.1)** | **-0.104 (0.003)** | **+1.9 (0.1)** worse | **+0.024 (0.001)** worse |
| articles | 30 | -0.4 (0.2) | -0.025 (0.006) | -0.5 (0.2) | **-0.034 (0.005)** | -0.5 (0.2) | **-0.025 (0.006)** | -1.5 (0.6) | +0.000 (0.005) |
| boat trips | 64 | -0.5 (0.8) | **-0.150 (0.030)** | -0.2 (0.8) | **-0.188 (0.029)** | -5.4 (1.3) | **-0.215 (0.030)** | -14.7 (6.6) | -0.719 (0.323) |
| hospital stays | 80 | -1.5 (0.4) | **-0.032 (0.003)** | **-1.0 (0.2)** | **-0.034 (0.002)** | **-2.0 (0.4)** | **-0.035 (0.003)** | +1.4 (0.7) | **+0.017 (0.004)** worse |
| doctor visits | 15 | -0.7 (0.2) | **-0.443 (0.015)** | -0.2 (0.1) | **-0.408 (0.012)** | **-1.2 (0.2)** | **-0.457 (0.014)** | **+4.8 (0.5)** worse | **+0.117 (0.012)** worse |
| Medicaid visits, exposures | 41 | -0.9 (0.6) | **-0.253 (0.019)** | -0.6 (0.3) | **-0.271 (0.018)** | -2.6 (0.8) | **-0.280 (0.020)** | +0.0 (1.2) | +0.034 (0.016) |

Against the truth of the simulations, the change of the mean absolute error in % against the Poisson forest:

| data | the mean | probability of zero | lambda |
|---|---|---|---|
| hurdle, main effects | **-3.6 (0.6)** | **-45.2 (0.7)** | **-56.3 (0.7)** |
| hurdle, curves | **-6.6 (0.8)** | **-68.3 (0.4)** | **-61.0 (0.4)** |
| hurdle, steps | -2.3 (0.6) | **-38.2 (0.8)** | **-55.4 (0.9)** |
| inflated, curves | -1.4 (0.7) | **-57.1 (0.7)** | **-51.2 (0.6)** |
| inflated, exposures | -1.9 (1.0) | **-33.7 (1.2)** | **-63.3 (0.9)** |
| Poisson | +1.7 (0.7) | **+57.4 (2.9)** worse | **+23.1 (2.0)** worse |
| Poisson, exposures | +2.5 (1.0) | **+122.0 (5.2)** worse | +3.7 (1.3) |
| overdispersed | **-3.1 (0.6)** | **-50.6 (1.0)** |  |
| no signal | **-5.0 (0.7)** | **-44.2 (1.3)** | **-55.0 (1.3)** |

**Where it helps: the probabilities.** With too many zeros, the log score was better in all 5 simulations made for it and on 4 of the 5 real data sets (on all 5 with larger leaves), and the error of the probability of zero 34 to 68% lower. This holds for `overdispersed` and `no signal` too, where we had not expected it: the first has more zeros than a Poisson distribution in any case, and the second has too many of them, only that no feature tells where.

**Where it hardly matters: the predicted mean.** With the usual settings, the deviance differed from that of the single Poisson forest on none of the 14 data sets by more than chance; the largest gain was 2%. The RMSE was lower on two, by 0.7 and 1.8%, and the error against the true mean by 3 to 7% in 4 of 9 simulations. That is little beside the noise. If you only need the mean, one forest is enough. The paper shows large gains against a Poisson forest, but for lambda and for the probability of zero, where we find them too. It does not show the mean.

**Where it hurts:**

* **Without too many zeros**, the probabilities are worse: the log score by 0.03, the probability of zero by 57% (without exposures) and 122% (with), and with larger leaves and exposures also the deviance, by 1.5%, and the error of the mean by 10%. The two forests must learn what a Poisson distribution knows already.
* **A hurdle regression was better where the truth is smooth and simple** (`Poisson`, `overdispersed`), where there is nothing to find, and for the log score also on hospital stays and doctor visits. Larger leaves made up for it on the last two. In the 5 simulations made for two forests, where the zeros follow a curve, it was far worse than the forests. It is a matter of a second to try it.

**An ordinary forest** was never better for the mean, and worse than two forests on 10 of the 14 data sets, by 0.6 to 7.5% of the deviance; for these counts, whose variance grows with the mean, this is mostly the split rule.

**Larger leaves helped on real data.** Two forests with the settings of the paper had a deviance 5 to 7% below that of a Poisson forest with the usual ones on hospital stays and doctor visits, where there is much noise. They were 4% worse for `inflated, curves`. Tune `nodesize`.

### The differences from the paper

Against `YARF_counts()` with the same larger leaves:

| data | splits of the paper: deviance, % | log score | error of lambda, % | as in the paper: deviance, % | log score | error of lambda, % |
|---|---|---|---|---|---|---|
| hurdle, main effects | **-0.2 (0.0)** | -0.0004 (0.0002) | -1.3 (0.5) | -0.1 (0.1) | +0.0005 (0.0004) | -0.1 (1.1) |
| hurdle, curves | -0.1 (0.0) | -0.0028 (0.0009) | -0.7 (0.2) | **-0.7 (0.1)** | **-0.0192 (0.0012)** | **-4.4 (0.2)** |
| hurdle, steps | -0.1 (0.0) | -0.0000 (0.0003) | -0.5 (0.4) | -0.1 (0.1) | +0.0007 (0.0005) | +0.1 (1.0) |
| inflated, curves | +0.0 (0.1) | +0.0008 (0.0012) | -0.0 (0.3) | **-0.7 (0.1)** | **-0.0154 (0.0014)** | **-3.9 (0.3)** |
| Poisson | +0.0 (0.1) | -0.0006 (0.0003) | **-3.4 (0.5)** | +0.1 (0.1) | -0.0011 (0.0006) | **-8.3 (1.0)** |
| overdispersed | -0.1 (0.0) | -0.0018 (0.0006) |  | -0.0 (0.0) | -0.0019 (0.0007) |  |
| no signal | +0.0 (0.0) | -0.0000 (0.0002) | +0.8 (0.5) | +0.1 (0.0) | +0.0009 (0.0002) | **+4.5 (1.0)** worse |

The splits of the paper made next to no difference: at most 0.2% of the deviance. They took about 4 times as long. The mean of the lambdas of the trees, instead of one lambda for the mean count, was **a little better than what the package does** where the counts are large and vary much (0.7% of the deviance, 4% of the error of lambda) and for lambda of `Poisson` counts, and worse
for lambda without a signal. It was not changed after this was seen: the package's way keeps the mean of the forest, works with custom functions, and has the same meaning with exposures.

### Exposures

Taking the rates of the second forest as they are makes the error of lambda 59 to 69% larger, the deviance 1.5 to 4.4% and the log score 0.03 to 0.05, as short exposures only have counts that are high for them. So the likelihood without zeros is needed. On the Medicaid data, where all were observed for about as long, there was no such loss: the deviance was even 0.3% lower without it.

### Is the reported error the true one?

Yes, within the standard errors for nearly all: the out-of-bag deviance of two forests was between 1.2% below and 2.9% above that for new data, apart from the boat trips (13% above, with a standard error of 12, as few people make most of the trips). The log score of two forests was up to 0.03 too high in the simulations. **The out-of-bag log scores of the two models told rightly which one is
better for new data in all repetitions** of 12 data sets, and in 85% for articles and boat trips.

### Time

Two forests took 0.43 of the time of a single Poisson forest with as many trees: the second has fewer observations, and splits by the Poisson deviance take long. An ordinary forest took 0.22.

## Advice

* Fit both, and take the one with the lower `log_score_oob`. That choice was right nearly always.
* Two forests are for questions about probabilities, or about what decides on zero and what on the size: they can have different features. For the mean alone, `zero_forest = FALSE` is nearly as good.
* Give a larger `nodesize`, 10 to 30, if there is much noise.

Not compared: ranger, whose Poisson splits take no exposures, and forests of zero-inflated trees (Lee and Jin, 2006), for which no package was there. The second part of the paper, for rates that change with time, is not built.

## How to run

```sh
Rscript compare.R --reps 20 --cores 2 --out fits.csv
Rscript summarize.R --out report fits.csv
```

It needs a C++ compiler and the packages pscl and AER. This took 49 minutes with 2 processes on a busy machine. The number of trees was lowered from 500 to 200 after a first run for the time, whose errors were not looked at. By hand on GitHub, for any ref: the workflow counts-benchmark.
