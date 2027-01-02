# Does an isolation forest find outliers better than simple distances do?

`YARF_isolation()` (Liu, Ting and Zhou, 2008) gives each observation a score, without a response. Here the observations that are outliers are known, but no method sees that. Measures: the area under the ROC curve (AUC), which share of pairs of an outlier
and a usual observation is in the right order, and the average precision, which looks at the highest scores and is the better one for rare outliers.

* `isolation`: the defaults, out of bag, with 500 trees on samples of 256, or half of the data if that is less;
* `isolation, as in the paper`: 100 trees on samples of 256, or all data if that is less, and all trees score all observations;
* `10th neighbor`: the distance to the 10th nearest other observation;
* `Mahalanobis`: the distance to the mean, by the covariance matrix of all data;
* `largest feature`: the largest absolute value of all features.

The last three are some lines of R, on features with the variance 1; factors are 0/1 columns, and missing values are replaced by the mean of the column. No setting of any method was tuned.

The simulations have 1000 observations, 50 of them outliers (100 in `outliers in clumps`). The real data are classes: all of the usual class, and so many of the other one, drawn anew each time, that they are 5%. Whether the other class is unusual in its features is not known, so
AUCs near 0.5 are possible for all methods.

Written down before any result was seen: the isolation forest should do well for `scattered`, `long tails`, and with useless features; the Mahalanobis distance should win for `broken correlation`, as single features cannot see it; the 10th neighbor for `ring`, and lose for
`outliers in clumps`. `no outliers` must give an AUC of 0.5.

## What came out

**On the whole, the isolation forest is not better than the distance to the 10th neighbor**: on 19 data sets (without `no outliers`), by average precision it was better on 7, worse on 7, and no difference was seen on 5. Against the Mahalanobis distance: 6, 7 and 6.
It was better than the largest feature on 11, and worse on 5. What counts is the kind of outliers:

* **It was worse**, often by much, if single features do not show the outliers (`broken correlation`: average precision 0.10 against 0.83 of the Mahalanobis distance; `ring`: 0.10 against 0.37 of the neighbors), on `ionosphere` and `musk`, which have 34 and 166 features,
  with many useless features, against what we expected, and in the simulation with factors and missing values.
* On `musk`, `liver` and `sonar`, no method did much better than guessing, so the differences there mean little.
* **It was no better** for what it is made for, outliers scattered around one or two groups: all distances that fit the data do as well.
* **It was better** with long tails, and on `breast cancer` (0.92 against 0.64), `australian credit` and `voting`, whose features are levels, 0/1 or have long tails. Scaling all features to the variance 1 does not suit these.
* It failed less badly than the distances where these failed: the neighbors for `outliers in clumps` (AUC 0.01, against 0.93), and the Mahalanobis distance for `ring` (0.00, against 0.76).
* The settings of the paper and our out-of-bag scores hardly differ: no difference on 14 of 19. Out of bag was better where there are many useless features and on two real data sets, and worse on `ionosphere` and `parkinsons`, which are small: with half of the data in a sample, a tree has fewer than 256 observations there. This may be the reason.

20 repetitions on 2027-01-01, YARF 2.0.0, 3 minutes with 2 processes. In brackets: standard errors over the repetitions. `+`: the isolation forest (first column) is better than this method, `**-**`: it is worse, both for p < 0.05 after Holm's correction for all 160 comparisons.
In the real data, only the drawn outliers change from one repetition to the next, so their standard errors do not say what would happen with other data of this kind.

Average precision (guessing has the share of outliers, 0.05, and 0.10 for the clumps):

| data | isolation | isolation, as in the paper | 10th neighbor | Mahalanobis | largest feature |
|---|---|---|---|---|---|
| scattered | 0.914 (0.006) | 0.910 (0.006) | 0.918 (0.006) | 0.920 (0.007) | 0.812 (0.014) + |
| scattered, 45 useless features | 0.285 (0.013) | 0.228 (0.013) + | 0.420 (0.012) **-** | 0.397 (0.012) **-** | 0.238 (0.007) |
| two groups | 0.932 (0.006) | 0.928 (0.006) | 0.942 (0.005) **-** | 0.855 (0.008) + | 0.162 (0.010) + |
| long tails | 0.796 (0.009) | 0.796 (0.009) | 0.756 (0.010) + | 0.702 (0.010) + | 0.692 (0.011) + |
| outliers in clumps | 0.410 (0.010) | 0.405 (0.010) | 0.052 (0.000) + | 0.517 (0.006) **-** | 0.605 (0.009) **-** |
| factors, 10% missing | 0.869 (0.010) | 0.869 (0.010) | 0.957 (0.006) **-** | 0.958 (0.006) **-** | 0.942 (0.008) **-** |
| broken correlation | 0.095 (0.002) | 0.099 (0.003) | 0.500 (0.015) **-** | 0.827 (0.011) **-** | 0.082 (0.003) + |
| ring | 0.101 (0.005) | 0.094 (0.007) | 0.366 (0.018) **-** | 0.026 (0.000) + | 0.026 (0.000) + |
| no outliers | 0.054 (0.002) | 0.053 (0.001) | 0.054 (0.002) | 0.054 (0.002) | 0.054 (0.002) |
| breast cancer | 0.917 (0.007) | 0.916 (0.006) | 0.643 (0.010) + | 0.585 (0.010) + | 0.581 (0.009) + |
| ionosphere | 0.577 (0.029) | 0.665 (0.027) **-** | 0.861 (0.020) **-** | 0.852 (0.018) **-** | 0.840 (0.020) **-** |
| parkinsons | 0.083 (0.004) | 0.094 (0.005) **-** | 0.078 (0.004) | 0.102 (0.006) | 0.120 (0.008) **-** |
| sonar | 0.072 (0.003) | 0.076 (0.002) | 0.062 (0.002) + | 0.100 (0.012) | 0.060 (0.002) |
| musk | 0.048 (0.003) | 0.050 (0.002) | 0.070 (0.004) **-** | 0.092 (0.008) **-** | 0.043 (0.002) |
| liver | 0.041 (0.001) | 0.041 (0.001) | 0.039 (0.001) + | 0.045 (0.001) **-** | 0.048 (0.001) **-** |
| german credit | 0.079 (0.003) | 0.078 (0.003) | 0.076 (0.003) | 0.079 (0.003) | 0.060 (0.002) + |
| australian credit | 0.359 (0.017) | 0.324 (0.016) + | 0.159 (0.008) + | 0.129 (0.006) + | 0.117 (0.006) + |
| transfusion | 0.095 (0.007) | 0.095 (0.007) | 0.090 (0.007) | 0.086 (0.007) | 0.083 (0.006) + |
| haberman | 0.135 (0.012) | 0.125 (0.011) | 0.148 (0.012) | 0.124 (0.012) | 0.119 (0.011) + |
| voting | 0.203 (0.012) | 0.169 (0.010) + | 0.111 (0.010) + | 0.085 (0.006) + | 0.106 (0.003) + |

Area under the ROC curve (guessing has 0.5):

| data | isolation | isolation, as in the paper | 10th neighbor | Mahalanobis | largest feature |
|---|---|---|---|---|---|
| scattered | 0.987 (0.002) | 0.986 (0.002) | 0.987 (0.002) | 0.987 (0.002) | 0.978 (0.002) + |
| scattered, 45 useless features | 0.813 (0.005) | 0.787 (0.009) | 0.863 (0.003) **-** | 0.857 (0.004) **-** | 0.853 (0.004) **-** |
| two groups | 0.983 (0.002) | 0.983 (0.002) | 0.983 (0.002) | 0.946 (0.004) + | 0.600 (0.011) + |
| long tails | 0.948 (0.005) | 0.949 (0.005) | 0.942 (0.005) + | 0.927 (0.005) + | 0.918 (0.005) + |
| outliers in clumps | 0.928 (0.002) | 0.925 (0.003) | 0.008 (0.001) + | 0.956 (0.001) **-** | 0.969 (0.001) **-** |
| factors, 10% missing | 0.976 (0.003) | 0.977 (0.003) | 0.989 (0.002) **-** | 0.990 (0.002) **-** | 0.989 (0.002) **-** |
| broken correlation | 0.732 (0.007) | 0.734 (0.007) | 0.926 (0.005) **-** | 0.950 (0.005) **-** | 0.643 (0.007) + |
| ring | 0.760 (0.012) | 0.728 (0.018) | 0.866 (0.012) **-** | 0.000 (0.000) + | 0.000 (0.000) + |
| no outliers | 0.501 (0.009) | 0.500 (0.009) | 0.500 (0.009) | 0.499 (0.008) | 0.497 (0.009) |
| breast cancer | 0.994 (0.001) | 0.994 (0.001) | 0.984 (0.001) + | 0.978 (0.001) + | 0.979 (0.001) + |
| ionosphere | 0.902 (0.011) | 0.924 (0.009) **-** | 0.977 (0.005) **-** | 0.967 (0.005) **-** | 0.965 (0.009) **-** |
| parkinsons | 0.604 (0.022) | 0.637 (0.020) **-** | 0.578 (0.021) | 0.628 (0.020) | 0.645 (0.023) |
| sonar | 0.573 (0.013) | 0.595 (0.012) | 0.509 (0.014) + | 0.626 (0.018) | 0.506 (0.014) + |
| musk | 0.387 (0.021) | 0.421 (0.018) | 0.523 (0.016) **-** | 0.615 (0.019) **-** | 0.331 (0.015) |
| liver | 0.399 (0.012) | 0.398 (0.013) | 0.371 (0.011) + | 0.448 (0.012) **-** | 0.458 (0.012) **-** |
| german credit | 0.597 (0.009) | 0.597 (0.009) | 0.604 (0.010) | 0.598 (0.011) | 0.553 (0.008) + |
| australian credit | 0.840 (0.009) | 0.831 (0.009) + | 0.785 (0.009) + | 0.745 (0.010) + | 0.678 (0.010) + |
| transfusion | 0.559 (0.013) | 0.570 (0.013) | 0.563 (0.012) | 0.496 (0.012) + | 0.505 (0.013) + |
| haberman | 0.664 (0.017) | 0.657 (0.018) | 0.666 (0.017) | 0.582 (0.018) + | 0.576 (0.017) + |
| voting | 0.860 (0.007) | 0.817 (0.007) + | 0.717 (0.012) + | 0.624 (0.012) + | 0.716 (0.007) + |

On how many of the 19 data sets with outliers is the isolation forest better or worse?

| against | AUC: better | worse | no difference seen | precision: better | worse | no difference seen |
|---|---|---|---|---|---|---|
| isolation, as in the paper | 2 | 2 | 15 | 3 | 2 | 14 |
| 10th neighbor | 7 | 6 | 6 | 7 | 7 | 5 |
| Mahalanobis | 8 | 7 | 4 | 6 | 7 | 6 |
| largest feature | 12 | 5 | 2 | 11 | 5 | 3 |

Time: 0.09 seconds on average, as much as the distances to all neighbors for these small data. The time of a forest grows only with the number of observations, and not with its square: 100,000 observations with 10 features took about 1.1 seconds with two threads.

## Advice

* Scale the features, and look at the 10th neighbor or the Mahalanobis distance first: they are simple, and as good on the whole.
* Take the isolation forest for many observations, for features with long tails or few values, if outliers may come in groups, or if new observations must be scored fast. It needs no scaling.
* If an outlier is extreme in one of many features only, such as a typing error, the distances find it sooner, as each split draws one feature. The vignette has such an example.
* If two features belong together, such as a price and a size, give their ratio or difference as a feature too, or use splits of your own (`split_candidates_script`).
* Out-of-bag scores do not tell how far outside an observation is. To compare extreme observations with one another, use `predict(fit, X)`, where the trees that have seen them count too.
* No method says how many outliers there are.

## Missing values

Before this benchmark, we tried the way in which `YARF()` treats missing values: they go to the side of a split where they fit the response best, or are parted from the others. With 5 normal features, 2000 observations and 1% of the values missing at random, the observations with a missing value then were at the 98th
percentile of the scores on average, although nothing was unusual about them: a few missing values are soon alone. Now such an observation goes on on both sides of the split, and is at the 53rd. So an isolation forest does not take missing values for a sign.

## Not compared

isotree and scikit-learn were not installed. The trees were compared with the algorithm of the paper, written in some lines of R: the mean path lengths agree within the error of the simulation (see `R/tests/testthat/test-isolation.R`).

## How to run

    Rscript compare.R --reps 20 --cores 2 --out scores.csv
    Rscript summarize.R --out report scores.csv

or `.github/workflows/isolation-benchmark.yaml` by hand, for any branch.
