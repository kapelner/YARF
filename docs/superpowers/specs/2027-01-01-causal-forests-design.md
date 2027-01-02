# Design: causal and generalized forests (ROADMAP 2.3)

Status: approved by the owner on 2027-01-01, with approach A first and the pass mark below. Nothing is built.

## What it is for
Estimate the effect of a treatment as a function of the features, not only its average, with standard errors, from randomized or observational data. Sources: Wager & Athey (2018), Athey, Tibshirani & Wager (2019, GRF), Nie & Wager (2020, R-learner). Reference implementation: grf (installed).

## What the user sees
```r
fit = YARF_causal(X, y, treatment)                # treatment: 0/1, a factor with two levels, or a number
fit                                               # average effect, overlap, test for differences between observations
predict(fit, new, se = TRUE)                      # effect for each row
YARF_average_effect(fit, target = "all")          # or "treated", "control", "overlap"; with standard error and interval
YARF_heterogeneity(fit)                           # do the effects really differ? test, and the best linear description
```
- An object of its own class, like YARF_boost_once() and YARF_offset(): functions for forests stop with an error on it. importance, plots and trees work on fit$forest, with a word on what they mean.
- `y_hat` and `propensity` can be given, e.g. a known propensity of 0.5 in an experiment.
- `...` are arguments of YARF().

## How it works
1. Two ordinary forests predict y and the treatment from X, out of bag (whole clusters). Their errors are y~ and w~. This removes what X does to both (confounding).
2. A third, honest forest finds where the relation of y~ to w~ differs.
3. The effect at x is the slope of y~ on w~ with the forest's weights at x.
4. The average effect is doubly robust (AIPW): right if one of the two first forests is.

## Three ways to build step 2
**A. Weighted regression on a transformed response.** The response y~/w~ with weights w~^2, in an honest YARF forest as it is. In each leaf, the weighted mean is exactly the slope of y~ on w~ (through the origin), and the usual weighted split search looks for differences in it. Needs no change of the engine for splits; only the prediction from weights is new, and visit_leaves() is there already.
  Risk: with a rare treatment, leaves with hardly any treated observations.

**B. The general engine of GRF.** In each node, gradients of a moment equation become the response for the split search. One engine for effects, instruments, quantiles, later survival. The most general, and the largest change of the tree builder.

**C. A cost function of its own for effects only.** Between the two, without the generality of B and with a change of the builder.

**Recommendation: A first, with a gate, then B only if it earns it.** In the last ten features, the simple version nearly always did as well as the complicated one. So A is built first and compared with grf, which is B. The pass mark is fixed now:
- error of the effects (RMSE against the truth) not more than 3% above grf on average over the simulations, and not clearly worse by more than 10% on any;
- coverage of 95% intervals for the average effect between 92 and 97% where overlap holds;
- without any difference in effects, the test rejects at 5% in 3 to 7% of the cases.
If A passes, B is built only when instruments or another moment equation are wanted. If A fails, B follows, and A stays as the baseline in its benchmark.

## Defaults
- honest = TRUE, half of the data per tree (as grf); more features per split than usual, min(p, ceiling(sqrt(p) + 20)) as grf, because honest trees with few features per split have a large bias (benchmarking/honest).
- At least 5 treated and 5 untreated observations in each leaf, in the half that chooses and the half that estimates, for two arms. This needs a rule in the split search: min_leaf_size exists; whether a second count is needed is decided by the rare-treatment simulation.
- 2000 trees; a warning if there are too few for the standard errors.

## Uncertainty
Standard errors of single effects by the infinitesimal jackknife on numerator and denominator of the slope (delta method). They leave out the bias, as for all honest forests: the help says so, with the coverage that we measure. The average effect has a valid interval under overlap, and that is the number to recommend.

## Guards
- Overlap: propensities below 0.05 or above 0.95 give a warning with their share; print() shows their range.
- Clusters stay together in all three forests. Weights count in all three.
- Errors: missing treatment or response, more than two arms (later), classification as the third forest. A binary y is a number 0/1.
- Custom functions: those for splits work in each forest and see the transformed response; functions for leaves and aggregation are errors in the third forest, as they would replace the effect.

## Benchmark (benchmarking/causal)
Simulations with known effects: none, constant, smooth, step, many useless features, confounding, rare treatment (5%), continuous treatment, binary response; n = 500, 2000, 8000. Against grf, two separate forests (one per arm), one forest with the treatment as a feature, and the constant average effect. Measures: error of the effects, coverage for single and average effects, size and power of the test, time.

## Not now
Instruments, several arms, causal survival forests (2.5), policies and ranking of whom to treat, fixed-point splits. Each has its row in the ROADMAP or gets one.

## Order of work
1. YARF_causal() with predict(), and the benchmark against grf: the gate.
2. Average effect, overlap, heterogeneity test.
3. Vignette section on the staging example, which now uses custom functions for the same question.
4. Only if needed: B, then instruments.

## Changes after the small comparison (2027-01-01)
The prototype (`benchmarking/causal/prototype.R`) compared approach A with grf on five of the simulations (none, smooth, step, confounding, rare), with n = 500 and 2000 and 8 repetitions. Its choices were made on these runs, so they say nothing about the gate, which uses other seeds and two kinds of simulations that had not been looked at. The marks stay as they are.

1. **The first two forests are honest**, with the features per split of grf and nodesize 6, and not ordinary ones. This is still approach A: it changes what is subtracted, not the third forest. With ordinary forests (bootstrap samples, a third of the features) the error of the effects was 2 to 12% larger in most cases, as their predictions are noisy: where half of the observations were treated at random, the propensities were between 0.13 and 0.86, and for honest forests between 0.34 and 0.66. Such propensities also spoil the average effect, which divides by them.
2. **The third forest has nodesize = 20 and min_leaf_size = 10**, and this is fixed from now on. With leaves of at least 5, the error was 9 to 11% larger than that of grf where no effects differ, and with no limit 34 to 40%. A count of treated and untreated observations in each leaf is not needed: with 5% treated, the error was 12 to 24% below that of grf. So the tree builder does not change.
3. **What weighted splits are.** For y~/w~ with the weights w~^2, the split with the lowest squared error is the one with the largest S_L S_R / (S_L + S_R) (t_L - t_R)^2, where t is the slope through the origin and S the sum of w~^2 of a side. The gradients of GRF (equations 9 and 20 there) give n_L n_R / n^2 (t_L - t_R)^2, to first order, with slopes that have an intercept. So they are the same but for two things (`benchmarking/causal/criterion.R`): a side counts by how much the treatment varies in it, and not by its number of observations, which keeps splits away from sides with hardly any treated observations; and there is no intercept in the node, so that approach A is a little worse if the first forests are wrong by a constant in the node. The slope that is predicted has an intercept, as in GRF.
4. **The test for differences is sequential** (Luedtke and van der Laan 2016; Wager 2024, arXiv:2405.05534). The data are divided into five parts. Each part but the first is tested with a forest for the parts before it, by the best linear predictor of Chernozhukov et al., and the sum of the four z is divided by 2. Chosen by its level, before the gate and on seeds of its own (`benchmarking/causal/test_level.R`): n = 500, 250 repetitions each of no effect and of a constant one, and 100 of a weak difference (0.6 for a half of the observations). Shares of p < 0.05, one-sided:

| | no effect | constant effect | weak difference |
|---|---|---|---|
| out-of-bag effects, as in grf | 1.6% | 1.6% | 41% |
| test_calibration() of grf | 1.2% | 1.2% | 41% |
| **sequential** | 5.2% | 5.6% | 48% |
| the last of its four parts alone | 3.6% | 4.8% | 23% |
| cross-fitted, one regression | 2.4% | 2.4% | 37% |
| cross-fitted, centered in each part | 8.8% | 7.6% | 59% |

   The first is too cautious, as the out-of-bag effect of an observation is lower if its own error is high, and its z also vary too much (standard deviation 1.6). The last one rejects too often, as Wager found too.
   print() does not run the test, since it fits four forests: it names YARF_heterogeneity(). The first two forests are not kept in the model, only their predictions.

## How the gate is read (fixed before it ran)
`compare.R` with its own seeds, which nothing has used before; the simulations `useless`, `continuous`, `binary` and `constant`, and n = 8000, were not looked at with regard to errors. All defaults: 2000 trees in both packages.
- Errors: the mean over all simulations and sizes of 100 log(RMSE of YARF_causal / RMSE of grf), as a percentage, must be at most +3, and the largest mean of any simulation and size at most +10.
- Average effect: n = 500, 200 repetitions (400 for `none` and `constant`), target "all", each simulation but `rare` (where the propensity is 0.05) and all together between 92 and 97%.
- Test: n = 500, 400 repetitions each of `none` and `constant`, each and both together between 3 and 7%.

The number of repetitions for the average effect was 400 for all at first. It was lowered after an hour, as the machine was too busy, before any result of this part had been looked at.
