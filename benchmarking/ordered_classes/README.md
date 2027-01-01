# Ordered classes

`YARF_ordinal()` fits a regression forest to the scores 1, 2, 3, ... of the classes and cuts its predictions into classes where a measure is best out of bag. Ordinal forests (Hornung, 2020, [doi:10.1007/s00357-018-9302-x](https://doi.org/10.1007/s00357-018-9302-x), read in the
[technical report](https://epub.ub.uni-muenchen.de/41183) of 2017) search for better scores instead, with many small forests. Three questions: are these scores better? What is the best way from a prediction to a class? And are the out-of-bag errors those for new data?

**In short: cuts that are chosen out of bag help, and the search for scores does not help beyond them, so the package does not offer it.** With the best cuts for both, scores that were searched for were not clearly better for the quadratic kappa than 1, 2, 3, ... on any of 12 data sets, and took about 20 times as long.

The search, and votes of the trees instead of cuts, existed in commit `ea244ad` (branch `archive/ordinal-search`), which also has the `compare.R` and `summarize.R` of all results below. The scripts here are the same without them: the data, seeds and other methods did not change.

## Data and methods

Nine simulations. Unless it says otherwise, they have 500 training observations, and a hidden number, the function of Friedman with 10 uniform features and noise with a standard deviation of 2, that is cut into classes:

* `equal classes`, `nine classes`: 5 or 9 classes of equal size.
* `large middle` (5, 10, 70, 10 and 5%; also with 100 observations): where the paper finds the most to gain. `many low` (60, 20, 10, 6 and 4%), `two classes` (85 and 15%).
* `65 features, random widths`: 200 observations, 15 of 65 normal features have a linear effect, and 6 classes of random width, drawn anew each time. After section 3.2.1 of the paper, which does not give the coefficients.
* `wrong order`: the 5 equal classes with the labels 3, 1, 5, 2, 4. Their order means nothing, so the method should not help.
* `noise`: 200 observations, and classes that have nothing to do with the features.

And three real ones, with a fifth of the observations for the test: the quality of `red wine` (6 classes), the reliability of 76 cars (`rpart::car90`, 5 classes), and the prices of `automobile` in five classes of equal size, which are no ordered classes by themselves.

`classification` is `YARF()` without the order. `ranks` are the scores 1, 2, 3, ..., and `search` those of the search: 200 random sets of scores with 50 trees each, and the mean of the 10 best, as in the paper. Then comes how a prediction becomes a class: `middle` (rounding, for the ranks), `cuts` for a measure, `median` of the probabilities, `votes` of the trees, and `line`:
the prediction is moved by `lm(y ~ y_oob)` first and then rounded. `search, votes for Youden` is the way of the paper, and `ranks, votes` its "naive" forest. All forests have 500 trees. The data, methods, measures and the 14 comparisons were fixed before any result was seen; one simulation was taken out before the run to save time
(40, 7, 6, 7 and 40%). The package ordinalForest was not installed, so it was not compared.

## Advice

* Use the defaults, or the `measure` that fits what mistakes cost.
* **Every measure has its price.** Cuts for the quadratic kappa or for Youden's index predict the outer classes more often, and are more often wrong: 63% right classes instead of 69% for red wine, and for pure noise a mean distance of 1.07 instead of 0.80.
* For a low mean distance, `classes = "median"` needs no choice. Cuts with `measure = "mae"` were better on six data sets and worse on three.
* For the share of right classes, a classification does as well.
* **If the order means nothing, do not use it**: the forest was then worse than a classification in the ranked probability score, in the share of right classes and in Youden's index.
* Believe `measures_oob`, not `measures_oob_uncorrected`, which was too high everywhere, by 0.02 to 0.13. The honest one is rather a little too low with few observations.

## What came out

20 repetitions on 2027-01-01, YARF 2.0.0, each with new training and test data. In brackets: standard errors over the repetitions.

On how many of the 12 data sets the first method was better or worse than the second one, after Holm's correction for all 168 comparisons (5%).

| method | compared with | measure | better | worse | no clear difference |
|---|---|---|---|---|---|
| search, votes for Youden | ranks, votes | Mean of Youden's indices | 4 | 0 | 8 |
| search, votes for Youden | ranks, cuts for Youden | Mean of Youden's indices | 1 | 7 | 4 |
| search, middle for kappa | ranks, middle | Weighted kappa, quadratic | 9 | 0 | 3 |
| search, middle for kappa | ranks, cuts for kappa | Weighted kappa, quadratic | 0 | 6 | 6 |
| search, cuts for kappa | ranks, cuts for kappa | Weighted kappa, quadratic | 0 | 0 | 12 |
| search, median for RPS | ranks, median | Ranked probability score | 1 | 0 | 11 |
| ranks, cuts for kappa | ranks, middle | Weighted kappa, quadratic | 9 | 0 | 3 |
| ranks, cuts for kappa | ranks, line | Weighted kappa, quadratic | 7 | 0 | 5 |
| ranks, median | ranks, middle | Mean distance in classes | 6 | 2 | 4 |
| ranks, median | ranks, cuts for MAE | Mean distance in classes | 3 | 6 | 3 |
| ranks, cuts for kappa | classification | Weighted kappa, quadratic | 9 | 0 | 3 |
| ranks, median | classification | Mean distance in classes | 9 | 0 | 3 |
| ranks, median | classification | Share of right classes | 3 | 3 | 6 |
| ranks, median | classification | Ranked probability score | 7 | 3 | 2 |

The mean differences. Bold: clear ones.

| data | search, votes for Youden - ranks, votes: youden | search, votes for Youden - ranks, cuts for Youden: youden | search, middle for kappa - ranks, middle: kappa_quadratic | search, middle for kappa - ranks, cuts for kappa: kappa_quadratic | search, cuts for kappa - ranks, cuts for kappa: kappa_quadratic | search, median for RPS - ranks, median: rps | ranks, cuts for kappa - ranks, middle: kappa_quadratic |
|---|---|---|---|---|---|---|---|
| equal classes | +0.001 (0.002) | **-0.042 (0.004)** | **+0.088 (0.003)** | -0.000 (0.002) | +0.001 (0.001) | -0.001 (0.000) | **+0.088 (0.003)** |
| large middle | **+0.037 (0.004)** | **-0.295 (0.009)** | **+0.068 (0.004)** | **-0.039 (0.003)** | -0.002 (0.003) | +0.000 (0.000) | **+0.107 (0.004)** |
| many low | **+0.012 (0.003)** | **-0.160 (0.008)** | **+0.061 (0.004)** | **-0.031 (0.003)** | +0.002 (0.003) | -0.001 (0.000) | **+0.093 (0.004)** |
| nine classes | +0.000 (0.002) | **-0.033 (0.004)** | **+0.060 (0.001)** | **-0.015 (0.001)** | +0.000 (0.001) | **-0.003 (0.001)** | **+0.075 (0.001)** |
| two classes | **+0.078 (0.004)** | **-0.278 (0.011)** | **+0.130 (0.010)** | -0.007 (0.005) | +0.001 (0.002) | -0.000 (0.000) | **+0.137 (0.009)** |
| large middle, n = 100 | **+0.019 (0.004)** | **-0.282 (0.010)** | **+0.159 (0.018)** | **-0.040 (0.007)** | -0.008 (0.005) | +0.001 (0.001) | **+0.200 (0.017)** |
| 65 features, random widths | +0.005 (0.002) | **-0.115 (0.015)** | **+0.191 (0.011)** | **-0.084 (0.008)** | +0.009 (0.006) | -0.003 (0.001) | **+0.276 (0.013)** |
| wrong order | -0.001 (0.002) | **+0.148 (0.004)** | **+0.057 (0.005)** | **-0.031 (0.004)** | -0.001 (0.003) | -0.001 (0.000) | **+0.088 (0.003)** |
| noise | +0.000 (0.001) | +0.000 (0.003) | -0.000 (0.004) | +0.001 (0.005) | +0.003 (0.004) | +0.001 (0.000) | -0.002 (0.005) |
| red wine | +0.006 (0.003) | -0.053 (0.015) | **+0.031 (0.006)** | -0.003 (0.005) | +0.002 (0.004) | -0.000 (0.000) | **+0.034 (0.005)** |
| automobile, 5 classes | -0.025 (0.009) | +0.034 (0.021) | +0.005 (0.003) | +0.012 (0.005) | +0.005 (0.004) | -0.000 (0.001) | -0.007 (0.005) |
| car reliability | +0.000 (0.022) | +0.069 (0.044) | +0.045 (0.014) | +0.004 (0.016) | -0.033 (0.016) | -0.006 (0.003) | +0.041 (0.019) |

| data | ranks, cuts for kappa - ranks, line: kappa_quadratic | ranks, median - ranks, middle: mae | ranks, median - ranks, cuts for MAE: mae | ranks, cuts for kappa - classification: kappa_quadratic | ranks, median - classification: mae | ranks, median - classification: accuracy | ranks, median - classification: rps |
|---|---|---|---|---|---|---|---|
| equal classes | **+0.012 (0.002)** | **-0.078 (0.003)** | **+0.029 (0.004)** | **+0.053 (0.002)** | **-0.081 (0.005)** | +0.005 (0.003) | **-0.013 (0.001)** |
| large middle | **+0.037 (0.003)** | **+0.011 (0.002)** | **+0.013 (0.003)** | **+0.357 (0.014)** | **-0.040 (0.002)** | **+0.009 (0.001)** | **-0.010 (0.001)** |
| many low | **+0.027 (0.003)** | **-0.033 (0.004)** | **+0.016 (0.003)** | **+0.180 (0.008)** | **-0.068 (0.003)** | +0.010 (0.003) | **-0.005 (0.001)** |
| nine classes | **+0.009 (0.001)** | **-0.102 (0.004)** | **+0.073 (0.005)** | **+0.068 (0.002)** | **-0.189 (0.009)** | **-0.027 (0.003)** | **-0.035 (0.001)** |
| two classes | **+0.046 (0.006)** | +0.000 (0.000) | +0.003 (0.002) | **+0.135 (0.010)** | +0.000 (0.000) | -0.000 (0.000) | +0.000 (0.000) |
| large middle, n = 100 | +0.076 (0.020) | **+0.012 (0.003)** | -0.009 (0.007) | **+0.428 (0.014)** | **-0.025 (0.004)** | +0.009 (0.002) | **-0.018 (0.002)** |
| 65 features, random widths | **+0.055 (0.006)** | -0.114 (0.033) | **+0.105 (0.015)** | **+0.346 (0.037)** | **-0.161 (0.032)** | **-0.070 (0.016)** | **-0.050 (0.003)** |
| wrong order | **+0.146 (0.005)** | **-0.060 (0.003)** | **-0.016 (0.003)** | **+0.068 (0.005)** | **-0.138 (0.008)** | **-0.128 (0.004)** | **+0.027 (0.001)** |
| noise | -0.001 (0.005) | +0.009 (0.002) | **+0.029 (0.004)** | -0.005 (0.007) | **-0.075 (0.007)** | **+0.032 (0.004)** | **+0.004 (0.001)** |
| red wine | +0.017 (0.004) | **-0.011 (0.002)** | **-0.014 (0.003)** | **+0.028 (0.007)** | -0.007 (0.003) | +0.002 (0.003) | **+0.002 (0.001)** |
| automobile, 5 classes | -0.009 (0.004) | **-0.024 (0.006)** | **-0.059 (0.013)** | -0.004 (0.004) | **-0.047 (0.012)** | **+0.049 (0.011)** | -0.005 (0.002) |
| car reliability | +0.010 (0.017) | -0.050 (0.038) | -0.007 (0.044) | +0.068 (0.028) | -0.090 (0.038) | -0.027 (0.025) | **-0.026 (0.006)** |

### Weighted kappa, quadratic

| data | classification | ranks, middle | ranks, line | ranks, votes | ranks, median | ranks, cuts for kappa | ranks, cuts for MAE | ranks, cuts for Youden | search, votes for Youden | search, middle for kappa | search, cuts for kappa | search, median for RPS |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| equal classes | 0.763 | 0.728 | 0.804 | 0.777 | 0.787 | 0.816 | 0.814 | 0.813 | 0.776 | 0.816 | 0.818 | 0.789 |
| large middle | 0.341 | 0.592 | 0.661 | 0.404 | 0.500 | 0.698 | 0.645 | 0.675 | 0.470 | 0.660 | 0.696 | 0.495 |
| many low | 0.584 | 0.671 | 0.736 | 0.605 | 0.676 | 0.763 | 0.746 | 0.741 | 0.610 | 0.732 | 0.765 | 0.671 |
| nine classes | 0.778 | 0.772 | 0.838 | 0.797 | 0.814 | 0.847 | 0.844 | 0.836 | 0.796 | 0.832 | 0.847 | 0.817 |
| two classes | 0.413 | 0.410 | 0.501 | 0.388 | 0.410 | 0.547 | 0.530 | 0.500 | 0.458 | 0.540 | 0.548 | 0.408 |
| large middle, n = 100 | 0.146 | 0.375 | 0.498 | 0.186 | 0.246 | 0.574 | 0.430 | 0.529 | 0.229 | 0.534 | 0.567 | 0.249 |
| 65 features, random widths | 0.278 | 0.349 | 0.569 | 0.362 | 0.386 | 0.624 | 0.574 | 0.578 | 0.376 | 0.540 | 0.633 | 0.386 |
| wrong order | 0.093 | 0.073 | 0.015 | 0.103 | 0.115 | 0.161 | 0.092 | 0.105 | 0.104 | 0.130 | 0.160 | 0.114 |
| noise | 0.003 | 0.000 | -0.000 | 0.004 | 0.003 | -0.001 | -0.001 | -0.001 | 0.008 | 0.000 | 0.002 | 0.003 |
| red wine | 0.629 | 0.623 | 0.640 | 0.631 | 0.640 | 0.657 | 0.635 | 0.638 | 0.638 | 0.654 | 0.659 | 0.641 |
| automobile, 5 classes | 0.901 | 0.905 | 0.907 | 0.912 | 0.913 | 0.898 | 0.897 | 0.899 | 0.906 | 0.910 | 0.903 | 0.915 |
| car reliability | 0.600 | 0.627 | 0.658 | 0.628 | 0.624 | 0.668 | 0.675 | 0.650 | 0.616 | 0.672 | 0.634 | 0.662 |

### Mean distance in classes (lower is better)

| data | classification | ranks, middle | ranks, line | ranks, votes | ranks, median | ranks, cuts for kappa | ranks, cuts for MAE | ranks, cuts for Youden | search, votes for Youden | search, middle for kappa | search, cuts for kappa | search, median for RPS |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| equal classes | 0.662 | 0.660 | 0.554 | 0.635 | 0.582 | 0.558 | 0.553 | 0.566 | 0.644 | 0.544 | 0.552 | 0.580 |
| large middle | 0.348 | 0.298 | 0.301 | 0.335 | 0.309 | 0.332 | 0.295 | 0.438 | 0.325 | 0.322 | 0.329 | 0.310 |
| many low | 0.493 | 0.458 | 0.425 | 0.482 | 0.425 | 0.423 | 0.409 | 0.485 | 0.480 | 0.407 | 0.424 | 0.427 |
| nine classes | 1.276 | 1.190 | 1.018 | 1.207 | 1.087 | 1.022 | 1.014 | 1.087 | 1.226 | 1.044 | 1.016 | 1.075 |
| two classes | 0.114 | 0.115 | 0.109 | 0.117 | 0.115 | 0.118 | 0.111 | 0.168 | 0.111 | 0.115 | 0.120 | 0.115 |
| large middle, n = 100 | 0.387 | 0.349 | 0.360 | 0.374 | 0.361 | 0.472 | 0.371 | 0.679 | 0.375 | 0.445 | 0.468 | 0.361 |
| 65 features, random widths | 1.145 | 1.098 | 0.940 | 1.058 | 0.984 | 0.937 | 0.879 | 1.073 | 1.059 | 0.968 | 0.920 | 0.982 |
| wrong order | 1.262 | 1.183 | 1.198 | 1.276 | 1.123 | 1.390 | 1.139 | 1.235 | 1.301 | 1.213 | 1.393 | 1.124 |
| noise | 0.911 | 0.826 | 0.798 | 0.901 | 0.835 | 1.073 | 0.806 | 1.440 | 0.947 | 0.947 | 1.118 | 0.836 |
| red wine | 0.338 | 0.342 | 0.341 | 0.339 | 0.331 | 0.402 | 0.345 | 0.465 | 0.345 | 0.361 | 0.402 | 0.331 |
| automobile, 5 classes | 0.339 | 0.315 | 0.312 | 0.299 | 0.291 | 0.362 | 0.350 | 0.338 | 0.319 | 0.324 | 0.347 | 0.289 |
| car reliability | 0.883 | 0.843 | 0.813 | 0.850 | 0.793 | 0.857 | 0.800 | 0.883 | 0.863 | 0.837 | 0.887 | 0.763 |

### Share of right classes

| data | classification | ranks, middle | ranks, line | ranks, votes | ranks, median | ranks, cuts for kappa | ranks, cuts for MAE | ranks, cuts for Youden | search, votes for Youden | search, middle for kappa | search, cuts for kappa | search, median for RPS |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| equal classes | 0.481 | 0.402 | 0.508 | 0.491 | 0.486 | 0.526 | 0.523 | 0.525 | 0.491 | 0.528 | 0.529 | 0.488 |
| large middle | 0.720 | 0.723 | 0.712 | 0.725 | 0.729 | 0.695 | 0.735 | 0.609 | 0.729 | 0.691 | 0.698 | 0.728 |
| many low | 0.651 | 0.609 | 0.632 | 0.655 | 0.661 | 0.656 | 0.663 | 0.618 | 0.657 | 0.662 | 0.656 | 0.661 |
| nine classes | 0.302 | 0.214 | 0.315 | 0.313 | 0.274 | 0.348 | 0.340 | 0.342 | 0.313 | 0.283 | 0.351 | 0.284 |
| two classes | 0.886 | 0.885 | 0.891 | 0.883 | 0.885 | 0.882 | 0.889 | 0.832 | 0.889 | 0.885 | 0.880 | 0.885 |
| large middle, n = 100 | 0.699 | 0.702 | 0.672 | 0.707 | 0.708 | 0.573 | 0.682 | 0.478 | 0.703 | 0.577 | 0.578 | 0.707 |
| 65 features, random widths | 0.463 | 0.269 | 0.327 | 0.482 | 0.393 | 0.402 | 0.468 | 0.400 | 0.483 | 0.318 | 0.409 | 0.398 |
| wrong order | 0.481 | 0.228 | 0.207 | 0.453 | 0.354 | 0.208 | 0.321 | 0.334 | 0.453 | 0.239 | 0.191 | 0.355 |
| noise | 0.351 | 0.387 | 0.402 | 0.358 | 0.383 | 0.297 | 0.399 | 0.207 | 0.342 | 0.327 | 0.287 | 0.382 |
| red wine | 0.693 | 0.681 | 0.682 | 0.691 | 0.694 | 0.631 | 0.679 | 0.596 | 0.685 | 0.666 | 0.633 | 0.694 |
| automobile, 5 classes | 0.672 | 0.699 | 0.701 | 0.714 | 0.721 | 0.654 | 0.665 | 0.679 | 0.695 | 0.689 | 0.667 | 0.721 |
| car reliability | 0.467 | 0.257 | 0.303 | 0.487 | 0.440 | 0.390 | 0.437 | 0.400 | 0.493 | 0.360 | 0.390 | 0.443 |

### Mean of Youden's indices

| data | classification | ranks, middle | ranks, line | ranks, votes | ranks, median | ranks, cuts for kappa | ranks, cuts for MAE | ranks, cuts for Youden | search, votes for Youden | search, middle for kappa | search, cuts for kappa | search, median for RPS |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| equal classes | 0.350 | 0.252 | 0.385 | 0.363 | 0.357 | 0.407 | 0.403 | 0.406 | 0.364 | 0.410 | 0.410 | 0.361 |
| large middle | 0.117 | 0.237 | 0.337 | 0.148 | 0.178 | 0.444 | 0.326 | 0.479 | 0.184 | 0.347 | 0.434 | 0.176 |
| many low | 0.195 | 0.267 | 0.311 | 0.203 | 0.241 | 0.372 | 0.329 | 0.376 | 0.216 | 0.280 | 0.370 | 0.238 |
| nine classes | 0.215 | 0.115 | 0.230 | 0.227 | 0.183 | 0.266 | 0.257 | 0.260 | 0.227 | 0.193 | 0.270 | 0.195 |
| two classes | 0.319 | 0.316 | 0.432 | 0.294 | 0.316 | 0.565 | 0.495 | 0.650 | 0.371 | 0.534 | 0.575 | 0.314 |
| large middle, n = 100 | 0.041 | 0.121 | 0.206 | 0.054 | 0.071 | 0.312 | 0.181 | 0.355 | 0.073 | 0.236 | 0.311 | 0.072 |
| 65 features, random widths | 0.073 | 0.049 | 0.145 | 0.098 | 0.078 | 0.213 | 0.181 | 0.219 | 0.103 | 0.116 | 0.219 | 0.078 |
| wrong order | 0.353 | 0.037 | 0.010 | 0.317 | 0.194 | 0.010 | 0.153 | 0.168 | 0.316 | 0.050 | -0.010 | 0.196 |
| noise | 0.001 | -0.001 | -0.000 | 0.002 | -0.000 | -0.000 | 0.000 | 0.002 | 0.002 | -0.001 | 0.001 | -0.000 |
| red wine | 0.274 | 0.242 | 0.256 | 0.272 | 0.272 | 0.262 | 0.253 | 0.332 | 0.279 | 0.275 | 0.281 | 0.271 |
| automobile, 5 classes | 0.604 | 0.631 | 0.635 | 0.652 | 0.660 | 0.576 | 0.583 | 0.593 | 0.627 | 0.620 | 0.594 | 0.662 |
| car reliability | 0.259 | 0.130 | 0.187 | 0.309 | 0.286 | 0.230 | 0.257 | 0.240 | 0.309 | 0.252 | 0.243 | 0.298 |

All ways from the scores 1, 2, 3, ... to a class have the same probabilities, so they are there once:

### Ranked probability score (lower is better)

| data | classification | ranks, median | search, votes for Youden | search, middle for kappa | search, cuts for kappa | search, median for RPS |
|---|---|---|---|---|---|---|
| equal classes | 0.435 | 0.421 | 0.421 | 0.421 | 0.421 | 0.421 |
| large middle | 0.234 | 0.224 | 0.226 | 0.226 | 0.224 | 0.224 |
| many low | 0.311 | 0.306 | 0.305 | 0.306 | 0.305 | 0.305 |
| nine classes | 0.817 | 0.782 | 0.779 | 0.778 | 0.779 | 0.779 |
| two classes | 0.082 | 0.082 | 0.082 | 0.082 | 0.082 | 0.082 |
| large middle, n = 100 | 0.291 | 0.273 | 0.277 | 0.277 | 0.274 | 0.274 |
| 65 features, random widths | 0.741 | 0.690 | 0.689 | 0.690 | 0.687 | 0.687 |
| wrong order | 0.717 | 0.744 | 0.743 | 0.746 | 0.745 | 0.743 |
| noise | 0.626 | 0.630 | 0.632 | 0.632 | 0.632 | 0.631 |
| red wine | 0.248 | 0.250 | 0.250 | 0.250 | 0.250 | 0.250 |
| automobile, 5 classes | 0.233 | 0.228 | 0.230 | 0.229 | 0.229 | 0.227 |
| car reliability | 0.561 | 0.535 | 0.528 | 0.528 | 0.533 | 0.529 |

### Out-of-bag errors

The measure out of bag minus that for new data. `honest`: what was chosen for an observation did not see it. `same`: with what was chosen for all observations.

| data | ranks, cuts: kappa, honest | same | search, cuts: kappa, honest | same | ranks, median: mean distance | ranks, median: RPS |
|---|---|---|---|---|---|---|
| equal classes | -0.000 (0.004) | +0.018 (0.004) | -0.003 (0.004) | +0.018 (0.003) | +0.005 (0.007) | +0.002 (0.004) |
| large middle | -0.010 (0.006) | +0.030 (0.005) | -0.009 (0.007) | +0.034 (0.006) | -0.001 (0.005) | -0.000 (0.003) |
| many low | -0.008 (0.005) | +0.021 (0.004) | -0.012 (0.005) | +0.021 (0.005) | -0.005 (0.007) | -0.001 (0.004) |
| nine classes | -0.002 (0.004) | +0.016 (0.004) | -0.003 (0.004) | +0.016 (0.004) | -0.006 (0.012) | -0.000 (0.006) |
| two classes | +0.008 (0.018) | +0.048 (0.015) | +0.009 (0.016) | +0.044 (0.013) | -0.001 (0.003) | -0.003 (0.002) |
| large middle, n = 100 | -0.054 (0.025) | +0.069 (0.019) | -0.037 (0.021) | +0.084 (0.019) | +0.007 (0.015) | +0.005 (0.008) |
| 65 features, random widths | -0.022 (0.015) | +0.037 (0.015) | -0.023 (0.016) | +0.035 (0.015) | +0.005 (0.027) | +0.001 (0.009) |
| wrong order | -0.029 (0.014) | +0.035 (0.011) | -0.033 (0.012) | +0.039 (0.010) | +0.002 (0.012) | +0.001 (0.005) |
| noise | -0.030 (0.021) | +0.087 (0.013) | -0.045 (0.014) | +0.095 (0.011) | -0.002 (0.009) | -0.001 (0.006) |
| red wine | +0.007 (0.006) | +0.027 (0.007) | +0.002 (0.007) | +0.024 (0.007) | -0.004 (0.007) | -0.000 (0.004) |
| automobile, 5 classes | +0.011 (0.008) | +0.034 (0.008) | +0.003 (0.007) | +0.030 (0.006) | +0.019 (0.019) | +0.005 (0.011) |
| car reliability | -0.012 (0.032) | +0.088 (0.029) | +0.031 (0.036) | +0.130 (0.037) | +0.024 (0.053) | +0.019 (0.020) |

### With as many sets as in the paper

The paper tries 1000 sets with 100 trees each, ten times as many trees. This run came after the results above, to see whether a longer search changes them: 10 repetitions on four of the simulations, with the same data. It does not. The differences:

| data | votes for Youden, long search - default search | - ranks, votes | - ranks, cuts for Youden | cuts for kappa, long search - default search | - ranks, cuts for kappa |
|---|---|---|---|---|---|
| equal classes | -0.001 (0.003) | -0.000 (0.004) | -0.039 (0.006) | -0.003 (0.002) | -0.001 (0.003) |
| large middle | +0.003 (0.003) | +0.042 (0.003) | -0.289 (0.012) | +0.005 (0.006) | -0.001 (0.004) |
| 65 features, random widths | +0.005 (0.003) | +0.010 (0.003) | -0.082 (0.016) | +0.009 (0.005) | +0.021 (0.011) |
| large middle, n = 100 | +0.004 (0.005) | +0.019 (0.007) | -0.280 (0.017) | -0.002 (0.005) | -0.011 (0.007) |

### Time

Seconds of one processor. `search, middle` was without honest errors, `search, cuts` with them.

| data | n | classification | ranks, median | ranks, cuts | search, middle | search, cuts |
|---|---|---|---|---|---|---|
| equal classes | 500 | 0.2 | 0.2 | 0.2 | 3.5 | 4.8 |
| large middle | 500 | 0.2 | 0.2 | 0.2 | 2.8 | 3.9 |
| many low | 500 | 0.2 | 0.2 | 0.2 | 2.7 | 3.8 |
| nine classes | 500 | 0.2 | 0.3 | 0.3 | 3.9 | 5.5 |
| two classes | 500 | 0.1 | 0.1 | 0.1 | 1.5 | 2.2 |
| large middle, n = 100 | 100 | 0.0 | 0.0 | 0.0 | 0.3 | 0.5 |
| 65 features, random widths | 200 | 0.2 | 0.2 | 0.2 | 4.7 | 6.0 |
| wrong order | 500 | 0.2 | 0.2 | 0.2 | 3.9 | 5.3 |
| noise | 200 | 0.1 | 0.1 | 0.1 | 1.3 | 1.8 |
| red wine | 1279 | 0.5 | 0.6 | 0.6 | 9.2 | 12.7 |
| automobile, 5 classes | 161 | 0.1 | 0.1 | 0.1 | 1.8 | 2.4 |
| car reliability | 61 | 0.0 | 0.1 | 0.1 | 0.7 | 0.9 |

## Run it

```sh
Rscript compare.R --reps 20 --cores 2 --out ordinal.csv     # a few minutes. With the search it was 38 minutes with 2 processors
Rscript summarize.R --out report ordinal.csv                # report/summary.md, summary.csv and comparisons.csv
```

Or start the workflow `ordered_classes-benchmark` by hand, for any branch or tag.
