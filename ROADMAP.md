# YARF Roadmap

Random forests have changed a lot since Breiman (2001). This file lists the improvements, additions and variants from the literature (searched in December
2026) that fit YARF, and places them into versions. References are at the end. Finished work is in [FINISHED](#finished).

## How to read this

- YARF 2.0 made every step replaceable by a custom function. So the versions below mostly add **built-in** methods, which need neither a compiler nor code of your own.
  "Today" says what already makes a method possible, and "–" means that nothing does without work outside of YARF.
- **Size** is a guess of the work relative to the other rows: S, M or L.
- The versions are ordered by what depends on what, then by use for the effort. The order and the names of arguments are proposals.

Rules for all versions:

1. In 2.x, the default forest does not change. New methods are off until asked for. Defaults change only in 3.0, and only with evidence from `benchmarking/`.
2. Each method is compared with a reference implementation (named in the row, if there is one) or with a direct calculation, before it is released.
3. The default path does not get slower, and no argument is accepted and then ignored.
4. A new method comes with its plot, where one helps: importance with error bars, calibration curves and vote margins, SHAP overviews and single predictions, the error against each setting that is tuned,
   intervals against the actual values, survival curves by group and the Brier score over time.
5. The engine computes what is drawn: the points, lines, bins, places, labels and limits of a plot, as plain tables (`yarf_plots.h`). R only passes them to ggplot2 (to its base graphics for the drawings of trees), and computes nothing for a plot. So a plot shows the
   same in every language, and can be tested without looking at it.

## PLANNED VERSIONS

| Version | Theme | Needs |
|---|---|---|
| [2.1](#21-sampling-splitting-and-what-other-packages-have) | Sampling and splitting, and other things that users expect; plots | |
| [2.2](#22-importance-explanation-and-regularization) | Importance and explanation; shrinkage, pruning, constraints and tuning; adding trees and calibration | 2.1 (sampling rate, split rules) |
| [2.3](#23-uncertainty-and-causal-forests) | Uncertainty and probabilities; honest, generalized and causal forests | 2.1 (subsampling) |
| [2.4](#24-linear-leaves-oblique-splits-and-boosting) | Linear leaves and oblique splits; boosting and weighted trees | |
| [2.5](#25-other-responses-dependent-data-and-new-kinds-of-forests) | Survival and other responses; dependent data; new kinds of forests; sparse data | 2.1 (clusters), 2.3 (causal survival forests), 2.4 (oblique survival forests, boosting for ranking) |
| [3.0](#30-all-14-languages-with-the-same-results-everywhere) | All 14 languages, with the same results in each and on Linux, macOS and Windows | all of the above |

### 2.1 Sampling, splitting and what other packages have

All of it is [finished](#finished).

### 2.2 Importance, explanation and regularization

All of it is [finished](#finished).

### 2.3 Uncertainty and causal forests

#### Uncertainty and probabilities

All of it is [finished](#finished).

#### Honest, generalized and causal forests

The hooks for all of this exist. This part adds the statistics and the speed. Causal forests are [finished](#finished), without the general engine.

| Method | What it is | Today | What YARF would add | Size |
|---|---|---|---|---|
| **Generalized random forests** [52] | Solves an equation of moments with forest weights, and splits on its gradients | `honest = TRUE`, custom costs, and `query.weights()` in `aggregation_script`, which are the forest weights of the estimating halves | The general engine, for example for quantiles, with standard errors. Builds on honest estimation. Compare with grf | L |
| **Instruments, and several treatments** [52] | The effect of a treatment that was not free of hidden reasons, by something that only moves the treatment; and effects of more than two arms, or of several numbers at once | `YARF_causal()` for one treatment, two arms at a time | `instrument =` and more arms for `YARF_causal()`: another equation of moments, so with the general engine above. Compare with grf | L |
| **Whom to treat** | A rule from the effects, such as a shallow tree, with what it gains out of bag; split rules of uplift trees | The effects of `YARF_causal()`, and `YARF_heterogeneity()` | A function that learns a rule from the scores of `YARF_average_effect()`, and the gain if the best are treated first. Compare with policytree and YDF | M |
| **Fixed-point splits** [54] | Splits without the inverse of the gradient, several times faster for many treatments | – | An option of the engine | M |
| **Distributional forests** [56, 57] | Splits on the whole distribution of one or several responses (MMD). Worth it for several responses; for one number, splits on the mean stay the better default [57] | Custom cost, `query.weights()` | `split_rule = "mmd"`. Compare with drf | M |

### 2.4 Linear leaves, oblique splits and boosting

#### Linear leaves and oblique splits

Where ordinary forests lose most: smooth or linear functions, and borders that are not parallel to an axis.

| Method | What it is | Today | What YARF would add | Size |
|---|---|---|---|---|
| **Linear leaves** [58] | A ridge regression in each leaf, with splits chosen for it | `node_assign_script` and `leaf_predict_script` | `leaf_model = "linear"`: a choice of features and penalty, and a rule for small leaves and missing values. Compare with Rforestry | L |
| **RaFFLE** [59, 60] | A forest of PILOT trees, which choose in each node between a constant, a line and pieces of lines. Its authors report better accuracy than random forests and XGBoost on 136 regression data sets | – | `leaf_model = "pilot"`, after the ridge version | L |
| **Sparse oblique splits** [62] | SPORF: splits on sums of a few random features. More accurate on a benchmark of more than 100 classification problems, and still robust to noise features | `split_candidates_script` and `split_direction_script` | `split_shape = "sparse_oblique"` with fast scoring in the engine | M |
| **Supervised oblique splits** [63, 64] | Directions from a ridge regression or from canonical correlations in the node | As above | `split_shape = "ridge"`, `"cca"` | M |
| **Rotations** [65] | A random rotation of the numeric features for each tree | – | Only if sparse oblique splits turn out not to be enough | S |

#### Boosting and weighted trees

| Method | What it is | Today | What YARF would add | Size |
|---|---|---|---|---|
| **Boosting** | Each tree corrects those before it | `prepare_tree_script`, `aggregation_script`, `max_leaves` | A function such as `YARFBOOST()` with a learning rate, losses for regression and classification, and early stopping | L |

### 2.5 Other responses, dependent data and new kinds of forests

This is the last version with new methods before 3.0.

#### Survival and other responses

| Method | What it is | Today | What YARF would add | Size |
|---|---|---|---|---|
| **Random survival forests** [72] | Log-rank splits and a cumulative hazard in each leaf, for censored times | Custom cost, `Xother`, several numbers for each leaf | A `Surv` response, survival curves, and the C-index and Brier score out of bag. Compare with randomForestSRC | L |
| **Competing risks** [73] | Cumulative incidence of each cause | As above | Follows from the above | M |
| **Unbiased survival splits** [74] | Maximally selected rank statistics, which do not favor features with many values | `choose_split_script` | `split_rule = "maxstat"` | S |
| **Late entry and features that change** [75] | Observations enter late, or their features change over time | – | `Surv(start, stop, event)` | M |
| **Oblique survival forests** [76] | Linear combinations from Cox regressions in the nodes | Custom splits | With the oblique splits of 2.4. Compare with aorsf | M |
| **Causal survival forests** [77] | Effects of a treatment on censored times | – | With the causal forests of 2.3 | L |
| **Several responses** [78] | One forest for several outcomes, with splits on all of them | `Xother`, custom cost, several numbers for each leaf | A matrix as `y`, for numbers and classes | M |
| **Trees for ordered responses** [102, 103] | Splits made for ordered classes, by models for the odds that do or do not assume proportional odds, and the importance by the ranked probability score | `YARF_ordinal()`, whose splits are those of a regression on the scores | A split rule of its own, which changes the tree builder. Scores that were searched for did not beat cuts alone, so first show that other splits do | M |
| **Ranking** | Orders the items of a query, such as search results, by relevance. The losses compare the items of a query with each other | `prepare_tree_script`, in part | `query = ` for the groups, the NDCG out of bag, with whole queries in or out of bag (the clusters of 2.1), and a ranking loss for the boosting of 2.4. Compare with LightGBM and YDF | L |

#### Dependent data

| Method | What it is | Today | What YARF would add | Size |
|---|---|---|---|---|
| **Clustered forests** [5] | Leaves are weighted least squares that use the correlation in a cluster. Almost linear time, narrower confidence intervals | – | `correlation = ` together with `clusters` | L |
| **Spatial data** [83, 84] | RF-GLS uses the spatial covariance in splits and leaves. In a comparison no method was always best, but spatial basis functions as extra features did well | Extra features by hand | A vignette on basis functions first; RF-GLS only if it is asked for | S, then L |

#### New kinds of forests and sparse data

These need another kind of engine, or another way to search for splits.

| Method | What it is | What YARF would do | Size |
|---|---|---|---|
| **Online forests** [85, 86] | Mondrian forests learn from one observation at a time, with optimal rates of convergence | A model of its own kind. Ordinary forests can be updated exactly with `YARF_update()`, but the more observations come at once, the closer that is to building them again | L |
| **Adversarial random forests** [88, 89] | Estimate densities without a response, make synthetic data and fill in missing values | A function of its own, as `YARF_isolation()` is for outliers | L |
| **Responses in metric spaces** [90, 91] | Curves, matrices, distributions. Medoids avoid most of the cost | A distance as a custom function | L |
| **Jointly optimized first splits** [92] | Unity forests choose the first few splits together, and so find interactions without main effects. From January 2026 | Watch, and try if others confirm it | L |
| **Sparse data** | Text and genetics have thousands of features that are nearly always 0. Now each is sorted and stored in full | Sparse matrices as `X` (`dgCMatrix` in R), of which only the other values are stored and searched for splits, with the same trees as for the full matrix. Compare with LightGBM and ranger | L |

#### Candidates for new defaults

| Method | What it is | What YARF would do | Size |
|---|---|---|---|
| **New defaults** | Candidates: groups of categories, shrinkage, a tuned sampling rate, trees that are less deep for probabilities | Compare them in `benchmarking/`, and offer what wins as one argument that is off. 3.0 turns it on, and the same argument then restores the 2.x forest | M |

### 3.0 All 14 languages, with the same results everywhere

No new methods. YARF has a package for each of 14 languages, and the same data, settings and seed give the same forest, bit for bit, in every language and on Linux and other Unix systems, macOS and Windows.

#### The languages

R is done. The other 13 are Python, Julia, JavaScript, Java, C#, Go, Rust, PHP, Erlang, Ruby, Swift, MATLAB and Stata.

| Part | Today | What 3.0 needs | Size |
|---|---|---|---|
| **The 13 packages** | – | All features of the R package under the names that are usual in each language, installed from its usual package manager, with binaries for each system | 13 x M |
| **Custom functions** | C++ and JavaScript, given as text, so the engine needs nothing new | The same files work in every language. JavaScript works without a compiler on every system | S |
| **Models** | `YARF_export()` writes a file that does not depend on R | Each language reads the files of all others, and predicts the same from them | S |
| **Graphics** | R draws with ggplot2 what the engine computes (since 2.1) | The engine also draws, for all languages but R: the same tables as PNG and SVG files. It brings its own font, so that a picture is the same on every system. R stays with ggplot2, and with its base graphics for trees | L |
| **Documentation** | One master vignette, `bindings/vignette`, with R's code | The code of the 13 others in it. Each build compares its numbers with `r_outputs.txt` | M |
| **The vignette's title and text** | "YARF: Fully Customizable and Fully Featured Random Forests Software". The text speaks of R only | Update the text for all languages, and change the title to "YARF: Fully Customizable and Fully Featured Random Forests Software in 14 Languages", once all 14 packages exist | S |

#### The same results everywhere

The engine does this for all languages, once: see [FINISHED](#finished). A package only converts values, and the interfaces in `bindings/cpp` and `bindings/c` check the arguments: it draws no random numbers but a seed where none is given, does no arithmetic on
results and sets no compiler flags that change numbers. What is left:

| Part | Today | What 3.0 needs | Size |
|---|---|---|---|
| **Mathematical functions** | The engine itself uses only `sqrt`, which is the same everywhere. But custom functions, in JavaScript too, get `log`, `exp` and `pow` from the system, and these differ in the last digit | One implementation in the engine, such as [CORE-MATH](https://core-math.gitlabpages.inria.fr), which JavaScript uses for `Math.log()` etc., and which `YARF.h` offers to custom functions in C++. Functions that call the system's instead are the one exception | M |
| **Compiling custom functions** | R calls `sourceCpp()`, though the engine's toolchain can call a compiler itself. The numbers are the same | R uses the engine's toolchain too, unless the code needs Rcpp's attributes | S |
| **Proof for every language** | The checksums of `cpp_tests/reference_checksums.txt` are compared for the engine alone, in CI on Linux, macOS and Windows | Each package gives the same checksums on each system | M |

3.0 is released when that comparison passes for all 14 languages, without exceptions for a system.

## NOT PLANNED

| Method | Why not |
|---|---|
| Deep forests [93] | Cascades of forests can be built from YARF models, and need no support in the engine |
| Histograms and smooth approximations of the splits [94] | The [engine audit](metadata/audits/engine_audit.md) rejected histograms because their splits are only approximate. To be reconsidered if n above a million becomes a goal |
| Smoothing of a forest, by kernels [70] or by RanBu [71] | Compared as prototypes in [benchmarking/smoothing](benchmarking/smoothing/README.md). Kernel smoothing was only 1.1% better than a line through the out-of-bag predictions, `lm(y ~ y_oob)`, which costs nothing, and made predictions about 15 times slower. RanBu was worse than the usual forest on 9 of 15 data sets and better on 3. To be reconsidered for one or two features, where the kernel gained 6% |
| Weights for the trees, by a lasso or by model averaging [67, 68] | Built and compared in [benchmarking/weight_trees](benchmarking/weight_trees/README.md). The best one, an adaptive lasso, lowered the RMSE by 8.6% on average, but the line `lm(y ~ y_oob)` by 8.3%, and it was clearly better than the line on 3 of 12 data sets and worse on 5. Nothing useful for classes |
| The average over all prunings of each tree (WildWood) [69] | Built and compared in [benchmarking/subtrees](benchmarking/subtrees/README.md). It raised the RMSE clearly on 9 of 12 regressions and lowered it on one, and the log score of classes was worse on 5 of 9 data sets and better on 3. It only helps models of one or very few trees |
| Bayesian additive regression trees | Another algorithm (MCMC over trees), with packages of its own |
| Differential privacy, federated learning [95, 96] | Active research with few users of YARF, and each changes how trees are grown and stored |
| Imputation such as missForest [98] | Removed in 2.0, because the trees handle missing values themselves [99, 100] |
| Dashboards | They need a web server, and are products of their own. The plots can be used in any of them |
| Forests with neural networks, attention or language models | Need large dependencies |

## FINISHED

Each of these can be replaced by C++ code of your own, or be set by an argument. `?YARF_custom_functions` describes the functions, and the vignette
has an example of each.

| Part | How | What it allows |
|---|---|---|
| **Interfaces for other languages** | `bindings/cpp/yarf.hpp`, and `bindings/c/yarf.h` for languages that can only call C | One set of argument checks, defaults, messages and texts for all languages. R uses the C++ interface, so its tests test what the others get. Options are set by name |
| **Leaf prediction** | `leaf_predict_script` | Linear models in leaves, local smoothing |
| **Leaf output** | `node_assign_script` returns several numbers; `output_names` | Class probabilities, full distributions, survival curves, multiple outcomes |
| **Aggregation** | `aggregation_script` with a `Query` | Weighting trees or neighbors by `x`, as in generalized random forests |
| **Honest estimation by hand** | `other_indices`, with `node.other_ys()` etc. in all custom functions | Choosing splits on one sample and estimating leaves on another of your own, which is useful for causal inference. `honest = TRUE` draws both |
| **Split shape** | `split_candidates_script` and `split_direction_script` | Splits on combinations of features or groups of categories |
| **Accepting a split** | `choose_split_script` | Minimum gain, significance tests, penalties for new features, random choice among the best few |
| **Missing values** | `missing_direction_script`, `no_missing_data_split_rule` | Your own routing rule, and `CONDITIONAL_ON_QUANTILE` as documented |
| **Observation weights** | `weights`, or `tree.weights` in `prepare_tree_script` | Survey weights, causal weights |
| **Growth order** | `split_priority_script`, `max_leaves` | Best-first growth with a limit on leaves |
| **When to stop adding trees** | `convergence_script` | Your own convergence rule |
| **Dependence between trees** | `prepare_tree_script`, `trees_per_round` | Boosting or adaptive sampling |
| **Choosing trees for a prediction** ([#2](https://github.com/kapelner/YARF/issues/2)) | `predict_if()` with a C++ function `predictIf` | Predicting with only the trees that pass a test, such as those where the row lands in a large leaf, or that never split on a feature |
| **The same results everywhere** | Compensated sums in `double`; no fused multiply-adds, also in custom functions; all random numbers from the engine and the seed of the model; convergence judged in the order of the trees | One forest for a seed, bit for bit, whatever the system, the compiler, its flags and the number of cores. `cpp_tests/test_reference.cpp` compares checksums |
| **Principled convergence** ([#3](https://github.com/kapelner/YARF/issues/3)) | `fit_until_convergence`, `tolerance` | Stopping when the estimated gap to infinitely many trees is at most `tolerance`, instead of when the average change per tree is small |
| **Tuning out of bag** [1, 13, 16] | `YARF_tune()`: a race of forests, for any of `mtry`, `nodesize` and the number of trees | Finding good settings without cross-validation, with an error that is corrected for the choice, and a plot. The default wins unless others are clearly better |
| **Subsampling and sampling rate** [1, 2, 3] | `replace = FALSE`, `sample_fraction` | Samples without replacement, or smaller or larger than n. The best rate depends on the data: on 39 regression data sets, a rate of 1 was best in only 4 |
| **Balanced and stratified samples** [4] | `strata`, `sample_sizes`, with `"balanced"` | Each tree gets as many observations of the rare class as of the others, or any numbers of each group |
| **Samples of whole clusters** [5] | `clusters` | Clusters, such as patients, are in or out of bag together. Otherwise the out-of-bag error is too optimistic |
| **A time limit** | `max_seconds` | Stops adding trees after so many seconds, and keeps those that there are. How many there are cannot be told from the seed, so the model tells it, and `num_trees` with this number gives the same forest |
| **Formulas** | `YARF(price ~ ., data = cars)` | Choosing and transforming columns, as in most R packages. Interactions are left to the trees. Other languages will use what is usual there |
| **Hierarchical shrinkage** [11] | `YARF_shrink()` | Shrinks each leaf towards its ancestors, after fitting, with one penalty that is chosen out of bag. For regressions |
| **Adaptive pruning** [12, 13] | `prune_YARF_model(prune = "alpha")` | Alpha-trimming prunes more where there is little signal, and needs no new fit to tune. For regressions |
| **More trees, and merged forests** | `YARF_add_trees()`, `YARF_merge()` | Adds trees to a finished forest, with the same trees as if all had been fitted at once, or joins forests that were fitted apart on the same data, say on several computers |
| **More or fewer observations** [97, 106, 107, 108, 109, 110] | `YARF_update()`, `draws_by_node`, `stream_max_memory_cache` | The forest for the training data with new observations, without some, or both: the same as from `YARF()`, to the last bit. Regressions with `poisson_bootstrap = TRUE` and few special settings only change their trees where the data have, which is much faster for a few observations and takes as long as building from about 1% of new ones on. All others are built again. Boosted, offset, mixed and local linear models are refused. See `benchmarking/updates` |
| **SHAP values** [31] | `predict(type = "shap")` | How much each feature moved one prediction, exact for trees, with factors as one feature. For the classes of a classification, the probabilities are explained |
| **Monotone features** [15] | `monotone = c(age = 1)` | Predictions may only rise, or only fall, in a feature: those of every tree and so of the forest, for regressions and for the probabilities and votes of two classes, also after pruning and shrinking. The same trees as scikit-learn |
| **Interaction constraints** | `interaction_constraints = list(c("age", "income"), c("age", "region"))` | Only features of the same group may be split below one another, so the forest is a sum of functions of one group each. A feature in no group only meets itself, as in XGBoost |
| **Penalties for new features** [14] | `feature_penalty` | A feature that is not used yet must gain more, so that fewer are used. Trees know the features of the trees of earlier rounds, which double in size, so they still grow at the same time, and the forest does not depend on the number of cores. Compared with ranger |
| **Entropy** | `split_rule = "entropy"` | The split with the largest information gain, instead of the lowest Gini impurity, for classifications. The trees seldom differ much. The same splits as rpart, and forests as good as those of scikit-learn |
| **More split rules** [9, 10] | `split_rule = "poisson"`, `"absolute"`, `"rank"` | Poisson deviance for counts, absolute error with medians in the leaves for heavy tails, ranks (Wilcoxon) for outliers and mixed scales. Compared with rpart and ranger |
| **Splits on groups of categories** [7, 8] | `factors = "ordered"` | Levels are put in the order of the response and split as a number, so a factor is one feature, not one for each level. The order comes from the sample of each tree, so out-of-bag errors stay honest, and levels that a tree has not seen go where most observations go. Compared with ranger |
| **Extremely randomized trees** [6] | `split_rule = "extratrees"`, `num_random_splits` | Random split values instead of the best ones, without sorting. Faster, and the trees are more different from each other. Compared with ranger |
| **Better proximities** [36] | `YARF_proximity(type = "gap")`, and the usual ones | RF-GAP weights by who is in and out of bag, so that a proximity-weighted average gives exactly the out-of-bag prediction |
| **Outliers and maps from proximities** [21] | `YARF_outliers()`, `YARF_map()` | An observation that is far from all others of its class is an outlier. Multidimensional scaling of the proximities draws the observations as a map |
| **Class probabilities** [39] | `predict(type = "prob")`; `YARF_update_with_oob_results(probabilities = TRUE)` for log and Brier scores out of bag | The mean of the class frequencies in the leaves, weighted by the observations, not only the class with most votes. As good as those of ranger, see `benchmarking/reference_packages.R`. Trees should not be too deep for them |
| **Honest estimation** [51] | `honest = TRUE` | One half of the sample of each tree chooses the splits, the other one estimates the leaves, drawn without replacement as in the theory. Leaves without estimating observations are removed, and nodes without a gain are split until `nodesize`, as in grf. Whatever reads the leaves uses the estimating half, and custom functions work as they are. No bias from outliers, but errors of predictions are 14% (regressions) and 18% (classifications) larger than by default, and two standard errors around the prediction still miss the true mean too often: it was in 89% of them for a smooth function of two features, and in 35 to 40% for one of five. The same as grf. See `benchmarking/honest` |
| **Standard errors of the mean** [48, 49, 50] | `predict(se = TRUE)`, for regressions and for class probabilities | Infinitesimal jackknife: how much the prediction would differ with other training data, from the forest itself. Not an interval for a new response. With the correction for a finite number of trees, a warning if there are too few, and `NA` instead of a negative variance. Samples with and without replacement, of any size, clusters and honest trees are covered; settings that the theory does not cover are errors. Needs at least as many trees as observations, better five times as many. In simulations about right without replacement, and about 20% too small with bootstrap samples: see `benchmarking/calibration` |
| **Standard errors as in ranger** [48, 104, 105] | `se_method = "jack"`, `se_calibrate = TRUE` | The jackknife after bootstrap, for regressions, and an empirical Bayes calibration of the infinitesimal jackknife, with which the standard error of a row depends on the other rows. From the papers, not from the code of ranger. For the same trees and samples, those without the calibration are equal up to rounding, but the jackknife is also corrected for samples that do not have n observations; those with it are close, see `benchmarking/reference_packages.R` |
| **Out-of-bag prediction intervals** [42, 43] | `predict(interval = "oob", level = 0.95)`, for regressions | The prediction plus quantiles of the signed out-of-bag errors, with weights, clusters and custom aggregations. In simulations and on real data, intervals of level 0.9 had 88 to 90.5% of new responses in them, see `benchmarking/oob_intervals`. But this holds on average only: they have the same width everywhere, so where the noise is large they had 80%, and where it is small nearly 100%. The theorems are for many observations, and those of [43] for absolute errors. The same as a direct calculation; the package rfinterval was not there to compare with |
| **Local errors** [44] | `predict(interval = "local", level = 0.95)` and `predict(type = "local_error")`, for regressions | The out-of-bag errors of observations that are out of bag in the same leaves as the row: intervals of local width, the bias and the mean squared error. By the interval score 5% better than `interval = "oob"` on seven data sets, better on 10 of 15 and worse on 2 (up to 2%, with pure noise). Without the bias, predictions had a lower error on 13 of 15, by 2 to 35%, and a higher one with pure noise. Coverage is more even, but still 82 instead of 90% where the noise depends on a feature that the splits do not see. No guarantee: the proof is for a version with two forests from separate data, which is not built. The conditional misclassification rate of the paper is not there either. A direct calculation gives the same; the package forestError was not there to compare with. See `benchmarking/local_errors` |
| **Conformal intervals and sets** [45, 46, 47] | `predict(interval = "conformal", level = 0.95)` | Jackknife+-after-bootstrap: intervals, and for a classification sets of classes, from the trees without each observation. Coverage at least 1 - 2 alpha on average for any distribution, proved in full only for a random number of trees; the help says what holds for a fixed one. Whole clusters are left out and count the same. Sets are not random, never empty, and need no tuning, so they can cover more than the level. In 26 data sets the coverage was about the level or above. With some hundred observations the intervals are hardly different from simple quantiles of the out-of-bag errors, and with 30 only they reach the level; the coverage is an average, and lower where there is much noise and for rare classes. A direct calculation gives the same; the package coverforest was not there to compare with. See `benchmarking/conformal` |
| **Quantile regression forests** [41] | `predict(type = "quantiles", quantiles = )` | Quantiles of the training responses with the weights that make the prediction, so all observations of the sample in a leaf count, and not one drawn from each, as in quantregForest and ranger. A direct calculation gives the same, and with the same `mtry` the quantiles were at least as good as those of these packages. As intervals they adapt to noise that differs, but there is no guarantee: they are mostly too wide, and worse than out-of-bag errors where the noise is the same everywhere. See `benchmarking/quantile_forests` |
| **Extreme quantiles** [80] | `predict(type = "extreme", quantiles = c(0.99, 0.995, 0.999))` | Extremal random forests: a generalized Pareto distribution above the quantile for 0.8 of each row, fitted with the weights of the forest, with a penalty that draws the shapes to that of all rows. In 12 simulations closer to the truth than `type = "quantiles"` on 12, 11 and 7 for 0.99, 0.995 and 0.999 with `nodesize = 40`, and never worse; but one tail for all out-of-bag errors was better where the noise does not depend on the features, by 15 to 63%. With the penalty of the paper, 0.01, some quantiles were far too high, so it is 1. With the forests of grf, the same method had errors a quarter to a third lower. `honest = TRUE` with an `mtry` of all features has most of this; the rest is where only the noise depends on the features, as grf splits on differences of quantiles. The cross-validation of settings is not there. The package erf was not there to compare with. See `benchmarking/extreme_quantiles` |
| **Permutation importance** [21, 22, 23] | `YARF_importance(type = "permutation")`, for variables and groups of them | How much the out-of-bag loss of the forest rises when a variable is permuted, for every cost and aggregation, with standard errors from subsampling. The same ranking as in ranger and randomForest, and for a regression the same size, see `benchmarking/reference_packages.R` |
| **Importance under dependence** [25, 26] | `YARF_importance(type = "sobol")` | Permuting makes the forest extrapolate if features are correlated. The Sobol-MDA ignores the splits on a feature instead. About as much as the error rises without the feature, but without a new forest. A direct calculation of algorithm 3 of the paper gives the same; the package sobolMDA was not there to compare with |
| **Conditional permutation** [24, 25] | `YARF_importance(type = "conditional")`, `min_correlation`, `min_cell_size` | A feature is permuted only among observations that are alike in the features correlated with it. The cells of deep trees must not get too small, or nothing is left to permute. A direct calculation gives the same as with the grid of the paper; the package party, whose trees are others, has the same ranking |
| **Fast p-values** [27, 28] | `cov_importance_test(method = "exchange")` and `"negative"` | Two forests instead of one for each permutation: their trees are exchanged at random, or the importances that are negative by chance show what noise does. The p-values of noise are uniform, for the exchange only with the small samples of the paper. As good as those of ranger for hold-out importances |
| **Feature selection** [29, 30] | `YARF_select()` | Boruta: a feature is kept if it is more important than permuted copies of all features, significantly more often than by chance. Copies have the weights, penalties and constraints of their features. How it differs from the package Boruta is in its help page, and `benchmarking/competitors` compares them |
| **Interactions** [34, 35] | `YARF_interactions()` | Iterative random forests: forests whose features are weighted by their importance in the one before, then random intersection trees find sets of any size that often share a path, and bootstrap samples tell how stable they are. Features whose effects only add up are as stable as those that interact, and interactions without main effects are still hard to find |
| **MDI+** [32] | `YARF_importance(type = "mdi_plus")` | The impurity importance as what a regression on the splits explains, and a better regression: ridge, with the features themselves, and without the observation that is predicted. Best at ranking features in noisy data, and slow for more than some thousand observations. A direct calculation gives the same. Classes have squared errors, not a logistic regression |
| **Local MDI+** [33] | `predict(type = "mdi_plus")` | What each feature adds to a single observation by the regressions of MDI+, for training data and new data, as a matrix like that of `predict(type = "shap")`. The values add up to what the regressions predict, not to the prediction of the forest. A direct calculation gives the same; it was not compared with the package imodels of the authors. In our simulations it ranked the features of an observation as well as SHAP values, not better: 82% of the pairs for both. Faster than SHAP values for many observations, slower for few. Ridge regressions, where the paper has an elastic net, and squared errors for classes |
| **Rules** [37] | `YARF_rules()` | SIRUS: the rules that are in most trees of a forest of small trees, which split only at quantiles. Their weights are from a ridge regression without negative coefficients, and how often a rule must be there is chosen by cross-validation. For regressions and two classes. The package sirus was not there to compare with; the weights are those of glmnet |
| **Impurity importance, corrected** [17, 18, 19, 20] | `YARF_importance(type = "impurity_oob")`; the raw one is `type = "impurity"` | The decrease in impurity favors features with many values and deep trees. Measured out of bag, as MDI-oob [19] but with the means of each node out of bag, that of noise is 0 on average, and about as fast as a prediction. The raw one is as in ranger and randomForest |
| **Correlated features and weak signals** [38] | The help of `YARF_importance()` and of `predict(type = "shap")` warns of it | Independent noise can rank above correlated signal. In a simulation like that of the paper, this held for the raw impurity, for the size of SHAP values and a little for MDI+, but not out of bag, for `"permutation"` and `"impurity_oob"`. Subtracting the importance in 20 forests for permuted responses corrected the raw impurity, but `"impurity_oob"` is nearly as good without them, so there is no such option. The method of the paper, weights in each node, was not tried |
| **Limits for depth and leaf size** | `max_depth`, `min_leaf_size` | Small trees and leaves that are not too small, however splits are searched. Compared with ranger |
| **Feature weights** | `feature_weights`, `always_try` | Some features are tried more often than others, or at every split. Compared with ranger |
| **Class weights** | `class_weights`, with `"balanced"` for the inverse of the class sizes | Errors in one class count more than in another, while the out-of-bag errors stay comparable. Compared with ranger |
| **What is drawn comes from the engine** | `yarf_plots.h`: a function for each plot that returns its tables | Points, lines, bins, places, labels and limits are the same in every language, and are tested without looking at a picture |
| **Plots in ggplot2** | `YARF_convergence()`, `YARF_tune()`, `YARFROC()`, `calcAUC()`, `first_order_interaction_investigator()`, the permutation tests, which also return theirs, and `plot()` for `YARF_importance()` | One look for all plots but the drawings of trees. ROC curves join their points, without a smooth curve that suggests more detail than there is |
| **Tuning the size of the samples and of the trees** [1, 2, 3, 13] | `"sample_fraction"` and `"max_leaves"` in the `tune` of `YARF_tune()` | Tuning the size of the samples and of the trees too. Forests with samples of different sizes get as many trees as make their out-of-bag forests equally large, and random combinations are tried. The size of the samples helped a little with regressions and the leaves did not, so neither is a default: see `benchmarking/tuning` |
| **Tuning the depth and the smallest leaves** [1, 13] | `"max_depth"` and `"min_leaf_size"` in the `tune` of `YARF_tune()` | For experiments only: on 21 data sets, neither was clearly better on any, and the second made classifications slightly worse. So neither is a default: see `benchmarking/tuning` |
| **Richer drawings of trees** | `color_by`, `branch_width` in `illustrate_trees()` | Nodes colored by their prediction, and branches as wide as their share of the observations, as in rpart.plot. The boxes never overlap |
| **The path of one observation** | `observation = ` in `illustrate_trees()` | Its way through a tree, highlighted, with the rule and its own value at each split, as in dtreeviz |
| **Where a feature is split** | `plot_split_values()` | A histogram of its cutoffs over the forest, as in LightGBM, or a bar for each level of a factor |
| **How early a feature is used** | `plot_first_depths()` | How many trees split a feature first at each depth. Important features come early. As in randomForestExplainer, with a factor as one feature |
| **Diagnostics** | `plot()` for a regression | The actual responses and the residuals against the predictions, out of bag, as squares if there are many observations |
| **The confusion matrix as a picture** | `plot()` for a classification | Counts, and shares of the actual classes, out of bag |
| **Decision boundaries** | `plot_boundaries()` | What the forest predicts over a grid of two features, numbers or factors, with the others fixed, and the data on top, as in scikit-learn |
| **Calibrated probabilities** | `YARF_calibrate()`, `plot_calibration()` | Corrects probabilities that are too close to or too far from 0 and 1, by a logistic or a monotone regression on the out-of-bag ones, with the same curves as scikit-learn. The scores after it come from curves that did not see the observations. In simulations, the logistic one improves the log score in nearly all cases, and the monotone one often harms it: see `benchmarking/calibration` |
| **Regressions on a line** | `YARF_calibrate()` for a regression, undone by `method = "none"` | Least squares of the responses on the out-of-bag predictions, as `corr.bias` of randomForest, but with a slope of at least 0, and honest errors from lines without the observation or its cluster. 8% less RMSE on average on 22 data sets, clearly better on 17 and clearly worse on none, but on the 3 real ones -0.8%, -0.6% and +2.4%. A slope of at least 1, or the line only if it is clearly better, were no better. Whether it should be the default is a question for 3.0, after more real data: see `benchmarking/calibrate_regression` |
| **Threshold for rare classes** [40] | `YARF_threshold()`: a fitted model that predicts by the threshold, with its out-of-bag results, so that both agree | Predicts the class whose probability is the largest compared with its share of the data, or of the samples if these are balanced; also with shares of your own. For more than two classes this is an extension of the paper. Finds many more of the rare class, for more errors in total. Balanced samples did better where a class was very rare, and the threshold did better after `YARF_calibrate()`: see `benchmarking/rare_classes` |
| **One-step boosted forest** [66] | `YARF_boost_once()`, with other settings and custom functions for the second forest if wanted | A second forest on the out-of-bag residuals of the first. Less bias, more variance: far better for smooth signals with little noise (9 to 51% of the RMSE in 5 of 12 data sets), worse with much noise, and no difference seen on 3 real data sets. The out-of-bag predictions of the two forests do not add up to an honest one, so the error comes from fits without a part of the data. No standard errors, as the estimate of the paper was up to 2.3 times too large even with corrections: see `benchmarking/boost_once` |
| **Regression first, forest on the residuals** [61] | `YARF_offset()`, an object of its own class, so that no function for forests can forget the linear part | A ridge regression instead of the paper's lasso, as its predictions without an observation are known exactly, so that the out-of-bag errors of the sum can be honest. The penalty is chosen for the sum, as in the paper, but out of bag. On 14 data sets it was better than a forest on ten and never clearly worse for data like the training data. Outside of them it was much better where the line went on, and three times as bad where it ended. The lasso is far better if few of many features matter and there are few observations: see `benchmarking/offset` |
| **Causal forests** [51, 52, 53] | `YARF_causal()`, with `YARF_average_effect()` and `YARF_heterogeneity()` | The effect of a treatment (two arms or a number) for each observation: an honest forest for the residuals of two others, y~ / w~ with the weights w~^2, so the usual splits look for differences between slopes. No general engine was needed. Against grf on 9 simulations with 500 and 2000 observations, errors of the effects were 4% lower on average, 10 to 19% with 5% treated, and never clearly higher; intervals of the average effect held it in 95%; the test rejected in 3.4% of the cases without differences. Standard errors of single effects leave out the bias, as in grf. With 2000 observations and trees, 2 to 22% of them are missing, with a warning, and they held the truth a little less often than those of grf. Not tried with 8000. See `benchmarking/causal` |
| **Local linear forests** [55] | `YARF_local_linear()` on a fitted model, an object of its own class, so that its predictions and out-of-bag errors cannot disagree | A ridge regression at each new x with the weights of the forest. The penalty is chosen out of bag, with the plain forest among the candidates; the features are all numeric ones, those that you name, or a forward selection. With grf's weights, the same formula gives grf's predictions. On 14 data sets it was clearly better than the forest on five and never clearly worse; `YARF_offset()` was better more often. The paper's splits on the residuals of regressions and its standard errors are not there: see `benchmarking/local_linear` |
| **Ordered classes** [79, 102] | `YARF_ordinal()`, an object of its own class, so that no function for forests takes the scores for the response. `YARF()` still refuses an ordered factor | A regression forest for the scores 1, 2, 3, ..., whose predictions are cut where a chosen measure is best out of bag; or for scores of your own. Honest errors by folds. The cuts raised the quadratic kappa on 9 of 12 data sets against rounding, and on 9 against a classification. **The search for scores of ordinal forests [79] was tried and left out**: it was not better than these cuts for the kappa on any data set, and took 20 times as long: see `benchmarking/ordered_classes`. Not compared with the package ordinalForest, which was not installed |
| **Mixed effects** [81] | `YARF_mixed()`, with random intercepts and slopes | Alternates between a forest, whose out-of-bag predictions are taken, and EM steps for the effects of the clusters. As in the paper, but with many cheap EM steps for each forest, so that about 6 to 11 forests are enough. Errors for known and for new clusters by folds that repeat all steps. Much better for known clusters that differ; for new ones little is gained, and 7 to 9% are lost if features have one value for each cluster: see `benchmarking/mixed`. For a given forest, the same as lme4. MixRF was not there to compare with |
| **Counts** [9, 101] | `YARF_counts()`, an object of its own class | Two forests for data with many zeros, one for zero or not and one for the counts above zero, or a single one with the Poisson deviance; both with exposures, and with the Poisson deviance and the log score out of bag. The distribution without zeros is taken into account in the rates, by the likelihood, but the splits have the usual Poisson deviance: those of the paper changed the deviance by 0.2% at most. On 14 data sets, two forests predicted the mean hardly better than one (at most 2% of the deviance). The probability of zero was 34 to 68% closer to the truth where there were too many zeros, and 57 to 122% further from it where there were not. A hurdle regression was better for simple truths. The second part of the paper, rates that change with time, is not there; nor was it compared with ranger, whose Poisson splits take no exposures: see `benchmarking/counts` |
| **Isolation forests** [87] | `YARF_isolation()`, with `predict()` for new observations | Outliers without a response: observations that few random splits separate from the others. The extremely randomized trees of the engine on small samples, with out-of-bag scores, factors, missing values and custom functions for the splits. On the whole not better than simple distances: on 19 data sets, better than the distance to the 10th neighbor on 7 and worse on 7, and weak if only the combination of features is unusual: see `benchmarking/isolation`. isotree and scikit-learn were not there to compare with; the trees agree with the algorithm of the paper written in R |
| **Time series** [82] | `oob_gap`, with `clusters` made of blocks; `times` checks the order | Out of bag is only what is far enough from all that a tree has seen. This error was within 7% of the true one in simulations, where the usual one was 25 to 36% too low. With a trend no out-of-bag error is right. Sampling blocks (moving or circular, as in the paper) was built, tried and left out: on 11 series it made no prediction clearly better and some worse, and for the error, `clusters` with the gap do the same and go with honest trees and standard errors. See `benchmarking/time_series` |
| **Data inside the tree** | `show_data = TRUE` in `illustrate_trees()` | A small plot in each node: the responses of a regression against the feature with its cutoff, or a histogram of the classes along it, as in dtreeviz |
| **Importance and interactions in one picture** | `plot_importance_matrix()` | A heatmap of the features, with their importance on the diagonal and, beside it, how often they are split right below one another, as in vivid and bartMan |
| **Interactive trees** | `illustrate_trees(file_format = "html")` | One HTML file for a tree, written by the engine, which needs neither a server nor the internet. It can be zoomed, folded and asked about its nodes, also by keyboard, as in supertree |

What these do not do: custom functions cannot be written in R, `Xother` is not available for new observations, and there are no built-in versions of the methods
in the last column. Those that are planned are under PLANNED VERSIONS.

## REFERENCES

Years are those of the first publication, online or in print. "Preprint" means that only the preprint was checked, though a journal version may exist; many of these results are not peer-reviewed. Accuracy claims in the tables are those of
the authors, not of tests with YARF. For the theory, see Biau & Scornet (2016), A random forest guided tour, *TEST* 25, [doi:10.1007/s11749-016-0481-7](https://doi.org/10.1007/s11749-016-0481-7).

1. Probst, Wright & Boulesteix (2019). Hyperparameters and tuning strategies for random forest. *WIREs Data Mining and Knowledge Discovery* 9. [doi:10.1002/widm.1301](https://doi.org/10.1002/widm.1301)
2. Kaźmierczak & Mańdziuk (2024). Bootstrap sampling rate greater than 1.0 may improve random forest performance. Preprint. [arXiv:2410.04297](https://arxiv.org/abs/2410.04297)
3. Iwaniuk et al. (2025). The impact of bootstrap sampling rate on random forest performance in regression tasks. Preprint. [arXiv:2511.13952](https://arxiv.org/abs/2511.13952)
4. Chen, Liaw & Breiman (2004). Using random forest to learn imbalanced data. Technical report, University of California, Berkeley. (Cited from later papers, not checked at the source.)
5. Young & Bühlmann (2025). Clustered random forests with correlated data for optimal estimation and inference under potential covariate shift. Preprint. [arXiv:2503.12634](https://arxiv.org/abs/2503.12634)
6. Geurts, Ernst & Wehenkel (2006). Extremely randomized trees. *Machine Learning* 63. [doi:10.1007/s10994-006-6226-1](https://doi.org/10.1007/s10994-006-6226-1)
7. Wright & König (2019). Splitting on categorical predictors in random forests. *PeerJ* 7. [doi:10.7717/peerj.6339](https://doi.org/10.7717/peerj.6339)
8. Au (2018). Random forests, decision trees, and categorical predictors: the "absent levels" problem. *Journal of Machine Learning Research* 19. [arXiv:1706.03492](https://arxiv.org/abs/1706.03492)
9. scikit-learn: `RandomForestRegressor` (criteria "poisson" and "absolute_error"). [link](https://scikit-learn.org/stable/modules/generated/sklearn.ensemble.RandomForestRegressor.html)
10. Shi, Shepherd & Li (2026). Wilcoxon random forests for robust distributional prediction. Preprint. [arXiv:2609.31931](https://arxiv.org/abs/2609.31931)
11. Agarwal, Tan, Ronen, Singh & Yu (2022). Hierarchical shrinkage: improving the accuracy and interpretability of tree-based methods. *ICML*. [arXiv:2202.00858](https://arxiv.org/abs/2202.00858)
12. Surjanovic, Henrey & Loughin (2024). Alpha-trimming: locally adaptive tree pruning for random forests. Preprint. [arXiv:2408.07151](https://arxiv.org/abs/2408.07151)
13. Zhou & Mentch (2022). Trees, forests, chickens, and eggs: when and why to prune trees in a random forest. *Statistical Analysis and Data Mining* 16. [doi:10.1002/sam.11594](https://doi.org/10.1002/sam.11594)
14. Deng & Runger (2013). Gene selection with guided regularized random forest. *Pattern Recognition* 46. [doi:10.1016/j.patcog.2013.05.018](https://doi.org/10.1016/j.patcog.2013.05.018)
15. Bartley, Liu & Reynolds (2019). Enhanced random forest algorithms for partially monotone ordinal classification. *AAAI* 33. [doi:10.1609/aaai.v33i01.33013224](https://doi.org/10.1609/aaai.v33i01.33013224)
16. Probst & Boulesteix (2018). To tune or not to tune the number of trees in random forest. *Journal of Machine Learning Research* 18(181). [arXiv:1705.05654](https://arxiv.org/abs/1705.05654)
17. Strobl, Boulesteix, Zeileis & Hothorn (2007). Bias in random forest variable importance measures. *BMC Bioinformatics* 8. [doi:10.1186/1471-2105-8-25](https://doi.org/10.1186/1471-2105-8-25)
18. Nembrini, König & Wright (2018). The revival of the Gini importance? *Bioinformatics* 34. [doi:10.1093/bioinformatics/bty373](https://doi.org/10.1093/bioinformatics/bty373)
19. Li, Wang, Basu, Kumbier & Yu (2019). A debiased MDI feature importance measure for random forests. *NeurIPS*. [arXiv:1906.10845](https://arxiv.org/abs/1906.10845)
20. Loecher (2020). Unbiased variable importance for random forests. Preprint. [arXiv:2003.02106](https://arxiv.org/abs/2003.02106)
21. Breiman (2001). Random forests. *Machine Learning* 45. [doi:10.1023/A:1010933404324](https://doi.org/10.1023/A:1010933404324)
22. Ishwaran & Lu (2018). Standard errors and confidence intervals for variable importance in random forest regression, classification, and survival. *Statistics in Medicine* 38. [doi:10.1002/sim.7803](https://doi.org/10.1002/sim.7803)
23. Gregorutti, Michel & Saint-Pierre (2015). Grouped variable importance with random forests and application to multiple functional data analysis. *Computational Statistics & Data Analysis* 90. [doi:10.1016/j.csda.2015.04.002](https://doi.org/10.1016/j.csda.2015.04.002)
24. Strobl, Boulesteix, Kneib, Augustin & Zeileis (2008). Conditional variable importance for random forests. *BMC Bioinformatics* 9. [doi:10.1186/1471-2105-9-307](https://doi.org/10.1186/1471-2105-9-307)
25. Hooker, Mentch & Zhou (2021). Unrestricted permutation forces extrapolation. *Statistics and Computing* 31. [doi:10.1007/s11222-021-10057-z](https://doi.org/10.1007/s11222-021-10057-z)
26. Bénard, Da Veiga & Scornet (2022). Mean decrease accuracy for random forests: inconsistency, and a practical solution via the Sobol-MDA. *Biometrika* 109. [doi:10.1093/biomet/asac017](https://doi.org/10.1093/biomet/asac017)
27. Janitza, Celik & Boulesteix (2016). A computationally fast variable importance test for random forests for high-dimensional data. *Advances in Data Analysis and Classification* 12. [doi:10.1007/s11634-016-0276-4](https://doi.org/10.1007/s11634-016-0276-4)
28. Coleman, Peng & Mentch (2019). Scalable and efficient hypothesis testing with random forests. Preprint. [arXiv:1904.07830](https://arxiv.org/abs/1904.07830)
29. Kursa & Rudnicki (2010). Feature selection with the Boruta package. *Journal of Statistical Software* 36. [doi:10.18637/jss.v036.i11](https://doi.org/10.18637/jss.v036.i11)
30. Degenhardt, Seifert & Szymczak (2017). Evaluation of variable selection methods for random forests and omics data sets. *Briefings in Bioinformatics* 20. [doi:10.1093/bib/bbx124](https://doi.org/10.1093/bib/bbx124)
31. Lundberg et al. (2020). From local explanations to global understanding with explainable AI for trees. *Nature Machine Intelligence* 2. [doi:10.1038/s42256-019-0138-9](https://doi.org/10.1038/s42256-019-0138-9)
32. Agarwal, Kenney, Tan, Tang & Yu (2023). Integrating random forests and generalized linear models for improved accuracy and interpretability (first version: MDI+). Preprint. [arXiv:2307.01932](https://arxiv.org/abs/2307.01932)
33. Liang, Rewolinski, Agarwal, Tang & Yu (2026). Local MDI+: local feature importances for tree-based models. *Transactions on Machine Learning Research*. [arXiv:2506.08928](https://arxiv.org/abs/2506.08928)
34. Basu, Kumbier, Brown & Yu (2018). Iterative random forests to discover predictive and stable high-order interactions. *PNAS* 115. [doi:10.1073/pnas.1711236115](https://doi.org/10.1073/pnas.1711236115)
35. Blum, Hiabu, Mammen & Meyer (2024). Pure interaction effects unseen by random forests. Preprint. [arXiv:2406.15500](https://arxiv.org/abs/2406.15500)
36. Rhodes, Cutler & Moon (2023). Geometry- and accuracy-preserving random forest proximities. *IEEE TPAMI* 45. [doi:10.1109/TPAMI.2023.3263774](https://doi.org/10.1109/TPAMI.2023.3263774)
37. Bénard, Biau, Da Veiga & Scornet (2020). Interpretable random forests via rule extraction. Preprint. [arXiv:2004.14841](https://arxiv.org/abs/2004.14841)
38. Durst, Fröhlich & Behr (2026). When independent noise outranks correlated signal: max-selection bias in random forests. Preprint. [arXiv:2612.38959](https://arxiv.org/abs/2612.38959)
39. Barreñada, Dhiman, Timmerman, Boulesteix & Van Calster (2024). Understanding overfitting in random forest for probability estimation. *Diagnostic and Prognostic Research* 8. [arXiv:2402.18612](https://arxiv.org/abs/2402.18612)
40. O'Brien & Ishwaran (2019). A random forests quantile classifier for class imbalanced data. *Pattern Recognition* 90. [doi:10.1016/j.patcog.2019.01.036](https://doi.org/10.1016/j.patcog.2019.01.036)
41. Meinshausen (2006). Quantile regression forests. *Journal of Machine Learning Research* 7(35). [link](https://www.jmlr.org/papers/v7/meinshausen06a.html)
42. Zhang, Zimmerman, Nettleton & Nordman (2019). Random forest prediction intervals. *The American Statistician* 74. [doi:10.1080/00031305.2019.1585288](https://doi.org/10.1080/00031305.2019.1585288)
43. Wang, Wu & Nettleton (2023). Stability of random forests and coverage of random-forest prediction intervals. *NeurIPS*. [arXiv:2310.18814](https://arxiv.org/abs/2310.18814)
44. Lu & Hardin (2021). A unified framework for random forest prediction error estimation. *Journal of Machine Learning Research* 22(8). [arXiv:1912.07435](https://arxiv.org/abs/1912.07435)
45. Kim, Xu & Barber (2020). Predictive inference is free with the jackknife+-after-bootstrap. *NeurIPS*. [arXiv:2002.09025](https://arxiv.org/abs/2002.09025)
46. Gupta, Kuchibhotla & Ramdas (2022). Nested conformal prediction and quantile out-of-bag ensemble methods. *Pattern Recognition* 127. [doi:10.1016/j.patcog.2021.108496](https://doi.org/10.1016/j.patcog.2021.108496)
47. Meehinkong & Ponnoprat (2026). coverforest: conformal predictions with random forest in Python. *Neurocomputing* 668. [arXiv:2501.14570](https://arxiv.org/abs/2501.14570)
48. Wager, Hastie & Efron (2014). Confidence intervals for random forests: the jackknife and the infinitesimal jackknife. *Journal of Machine Learning Research* 15. [arXiv:1311.4555](https://arxiv.org/abs/1311.4555)
49. Mentch & Hooker (2014). Quantifying uncertainty in random forests via confidence intervals and hypothesis tests. *Journal of Machine Learning Research*. [arXiv:1404.6473](https://arxiv.org/abs/1404.6473)
50. Xu, Zhu & Shao (2024). On variance estimation of random forests with infinite-order U-statistics. *Electronic Journal of Statistics* 18. [doi:10.1214/24-EJS2247](https://doi.org/10.1214/24-EJS2247)
51. Wager & Athey (2018). Estimation and inference of heterogeneous treatment effects using random forests. *JASA* 113. [doi:10.1080/01621459.2017.1319839](https://doi.org/10.1080/01621459.2017.1319839)
52. Athey, Tibshirani & Wager (2019). Generalized random forests. *The Annals of Statistics* 47. [doi:10.1214/18-AOS1709](https://doi.org/10.1214/18-AOS1709)
53. Nie & Wager (2020). Quasi-oracle estimation of heterogeneous treatment effects. *Biometrika* 108. [doi:10.1093/biomet/asaa076](https://doi.org/10.1093/biomet/asaa076)
54. Fleischer, Stephens & Yang (2023). Generalized random forests using fixed-point trees. Preprint. [arXiv:2306.11908](https://arxiv.org/abs/2306.11908)
55. Friedberg, Tibshirani, Athey & Wager (2020). Local linear forests. *Journal of Computational and Graphical Statistics* 30. [doi:10.1080/10618600.2020.1831930](https://doi.org/10.1080/10618600.2020.1831930)
56. Ćevid, Michel, Näf, Bühlmann & Meinshausen (2022). Distributional random forests. *Journal of Machine Learning Research* 23(333). [arXiv:2005.14458](https://arxiv.org/abs/2005.14458)
57. Koemen (2026). Distributional split criteria for random forests: extensions, shrinkage, and the robustness of mean splitting. Preprint. [arXiv:2607.23721](https://arxiv.org/abs/2607.23721)
58. Künzel, Saarinen, Liu & Sekhon (2022). Linear aggregation in tree-based estimators. *Journal of Computational and Graphical Statistics* 31. [doi:10.1080/10618600.2022.2026780](https://doi.org/10.1080/10618600.2022.2026780)
59. Raymaekers, Rousseeuw, Servotte, Verdonck & Yao (2025). A powerful random forest featuring linear extensions (RaFFLE). Preprint. [arXiv:2502.10185](https://arxiv.org/abs/2502.10185)
60. Raymaekers, Rousseeuw, Verdonck & Yao (2024). Fast linear model trees by PILOT. *Machine Learning* 113. [doi:10.1007/s10994-024-06590-3](https://doi.org/10.1007/s10994-024-06590-3)
61. Zhang, Nettleton & Zhu (2017). Regression-enhanced random forests. *JSM Proceedings*. [arXiv:1904.10416](https://arxiv.org/abs/1904.10416)
62. Tomita et al. (2020). Sparse projection oblique randomer forests. *Journal of Machine Learning Research* 21(104). [arXiv:1506.03410](https://arxiv.org/abs/1506.03410)
63. Menze, Kelm, Splitthoff, Koethe & Hamprecht (2011). On oblique random forests. *ECML PKDD*. [doi:10.1007/978-3-642-23783-6_29](https://doi.org/10.1007/978-3-642-23783-6_29)
64. Rainforth & Wood (2015). Canonical correlation forests. Preprint. [arXiv:1507.05444](https://arxiv.org/abs/1507.05444)
65. Blaser & Fryzlewicz (2016). Random rotation ensembles. *Journal of Machine Learning Research* 17(4). [link](https://www.jmlr.org/papers/v17/blaser16a.html)
66. Ghosal & Hooker (2020). Boosting random forests to reduce bias; one-step boosted forest and its variance estimate. *Journal of Computational and Graphical Statistics* 30. [doi:10.1080/10618600.2020.1820345](https://doi.org/10.1080/10618600.2020.1820345)
67. Shang, Bannon, Haibe-Kains & Tibshirani (2025). Lassoed forests: random forests with adaptive lasso post-selection. Preprint. [arXiv:2511.06698](https://arxiv.org/abs/2511.06698)
68. Chen, Yu & Zhang (2023). Optimal weighted random forests. Preprint. [arXiv:2305.10042](https://arxiv.org/abs/2305.10042)
69. Gaïffas, Merad & Yu (2021). WildWood: a new random forest algorithm. Preprint. [arXiv:2109.08010](https://arxiv.org/abs/2109.08010)
70. Liu, Luong, Boley & Schmidt (2025). Improving random forests by smoothing. Preprint. [arXiv:2505.06852](https://arxiv.org/abs/2505.06852)
71. Mendonça dos Santos, Izbicki & Esteves (2025). DiNo and RanBu: lightweight predictions from shallow random forests. Preprint. [arXiv:2510.23624](https://arxiv.org/abs/2510.23624)
72. Ishwaran, Kogalur, Blackstone & Lauer (2008). Random survival forests. *The Annals of Applied Statistics* 2. [doi:10.1214/08-AOAS169](https://doi.org/10.1214/08-AOAS169)
73. Ishwaran et al. (2014). Random survival forests for competing risks. *Biostatistics* 15. [doi:10.1093/biostatistics/kxu010](https://doi.org/10.1093/biostatistics/kxu010)
74. Wright, Dankowski & Ziegler (2017). Unbiased split variable selection for random survival forests using maximally selected rank statistics. *Statistics in Medicine* 36. [doi:10.1002/sim.7212](https://doi.org/10.1002/sim.7212)
75. Yao, Frydman, Larocque & Simonoff (2022). Ensemble methods for survival function estimation with time-varying covariates. *Statistical Methods in Medical Research* 31. [doi:10.1177/09622802221111549](https://doi.org/10.1177/09622802221111549)
76. Jaeger et al. (2023). Accelerated and interpretable oblique random survival forests. *Journal of Computational and Graphical Statistics* 33. [doi:10.1080/10618600.2023.2231048](https://doi.org/10.1080/10618600.2023.2231048)
77. Cui, Kosorok, Sverdrup, Wager & Zhu (2023). Estimating heterogeneous treatment effects with right-censored data via causal survival forests. *JRSS B* 85. [doi:10.1093/jrsssb/qkac001](https://doi.org/10.1093/jrsssb/qkac001)
78. Segal & Xiao (2011). Multivariate random forests. *WIREs Data Mining and Knowledge Discovery* 1. [doi:10.1002/widm.12](https://doi.org/10.1002/widm.12)
79. Hornung (2019). Ordinal forests. *Journal of Classification* 37. [doi:10.1007/s00357-018-9302-x](https://doi.org/10.1007/s00357-018-9302-x)
80. Gnecco, Terefe & Engelke (2024). Extremal random forests. *JASA* 119. [doi:10.1080/01621459.2023.2300522](https://doi.org/10.1080/01621459.2023.2300522)
81. Hajjem, Bellavance & Larocque (2012). Mixed-effects random forest for clustered data. *Journal of Statistical Computation and Simulation* 84. [doi:10.1080/00949655.2012.741599](https://doi.org/10.1080/00949655.2012.741599)
82. Goehry (2020). Random forests for time-dependent processes. *ESAIM: Probability and Statistics* 24. [doi:10.1051/ps/2020015](https://doi.org/10.1051/ps/2020015). Goehry, Yan, Goude, Massart & Poggi (2023). Random forests for time series. *REVSTAT* 21(2). [Preprint](https://www.ine.pt/revstat/pdf/Randomforestsfortimeseries.pdf)
83. Saha, Basu & Datta (2021). Random forests for spatially dependent data. *JASA* 118. [doi:10.1080/01621459.2021.1950003](https://doi.org/10.1080/01621459.2021.1950003)
84. Lee, Davies, Savage, Twabi & Nliwasa (2026). Spatial prediction of environmental processes using random forests: how best to account for spatial dependence? Preprint. [arXiv:2606.18078](https://arxiv.org/abs/2606.18078)
85. Lakshminarayanan, Roy & Teh (2014). Mondrian forests: efficient online random forests. *NIPS*. [arXiv:1406.2673](https://arxiv.org/abs/1406.2673)
86. Mourtada, Gaïffas & Scornet (2021). AMF: aggregated Mondrian forests for online learning. *JRSS B* 83. [doi:10.1111/rssb.12425](https://doi.org/10.1111/rssb.12425)
87. Liu, Ting & Zhou (2008). Isolation forest. *IEEE ICDM*. [doi:10.1109/ICDM.2008.17](https://doi.org/10.1109/ICDM.2008.17)
88. Watson, Blesch, Kapar & Wright (2023). Adversarial random forests for density estimation and generative modeling. *AISTATS*. [arXiv:2205.09435](https://arxiv.org/abs/2205.09435)
89. Golchian, Kapar, Watson & Wright (2026). Missing value imputation with adversarial random forests: MissARF. *Statistics in Medicine* 45. [arXiv:2507.15681](https://arxiv.org/abs/2507.15681)
90. Capitaine, Bigot, Thiébaut & Genuer (2024). Fréchet random forests for metric space valued regression with non Euclidean predictors. *Journal of Machine Learning Research* 25. [arXiv:1906.01741](https://arxiv.org/abs/1906.01741)
91. Bulté & Sørensen (2023). Medoid splits for efficient random forests in metric spaces. Preprint. [arXiv:2306.17031](https://arxiv.org/abs/2306.17031)
92. Hornung & Hapfelmeier (2026). Unity forests: improving interaction modelling and interpretability in random forests. Preprint. [arXiv:2601.07003](https://arxiv.org/abs/2601.07003)
93. Zhou & Feng (2018). Deep forest. *National Science Review* 6. [doi:10.1093/nsr/nwy108](https://doi.org/10.1093/nsr/nwy108)
94. Swaminathan & Basu (2026). lightRF: accelerating random forests with continuous optimization. Preprint. [arXiv:2612.10101](https://arxiv.org/abs/2612.10101)
95. Lebeda, Erb, Cebere & Bellet (2026). Lumberjack: better differentially private random forests through heavy hitter detection in trees. Preprint. [arXiv:2605.22756](https://arxiv.org/abs/2605.22756)
96. Khellaf, Scornet, Bellet & Josse (2026). Principled federated random forests for heterogeneous data. Preprint. [arXiv:2602.03258](https://arxiv.org/abs/2602.03258)
97. Brophy & Lowd (2021). Machine unlearning for random forests. *ICML*. [arXiv:2009.05567](https://arxiv.org/abs/2009.05567)
98. Stekhoven & Bühlmann (2011). MissForest: non-parametric missing value imputation for mixed-type data. *Bioinformatics* 28. [doi:10.1093/bioinformatics/btr597](https://doi.org/10.1093/bioinformatics/btr597)
99. Twala, Jones & Hand (2008). Good methods for coping with missing data in decision trees. *Pattern Recognition Letters* 29. [doi:10.1016/j.patrec.2008.01.010](https://doi.org/10.1016/j.patrec.2008.01.010)
100. Josse, Chen, Prost, Varoquaux & Scornet (2024). On the consistency of supervised learning with missing values. *Statistical Papers* 65. [doi:10.1007/s00362-024-01550-4](https://doi.org/10.1007/s00362-024-01550-4)
101. Mathlouthi, Larocque & Fredette (2019). Random forests for homogeneous and non-homogeneous Poisson processes with excess zeros. *Statistical Methods in Medical Research* 29. [doi:10.1177/0962280219888741](https://doi.org/10.1177/0962280219888741)
102. Janitza, Tutz & Boulesteix (2016). Random forest for ordinal responses: prediction and variable selection. *Computational Statistics & Data Analysis* 96. [doi:10.1016/j.csda.2015.10.005](https://doi.org/10.1016/j.csda.2015.10.005)
103. Buri & Hothorn (2020). Model-based random forests for ordinal regression. *The International Journal of Biostatistics* 16. [doi:10.1515/ijb-2019-0063](https://doi.org/10.1515/ijb-2019-0063)
104. Efron (1992). Jackknife-after-bootstrap standard errors and influence functions. *Journal of the Royal Statistical Society: Series B* 54. [doi:10.1111/j.2517-6161.1992.tb01866.x](https://doi.org/10.1111/j.2517-6161.1992.tb01866.x)
105. Efron (2016). Empirical Bayes deconvolution estimates. *Biometrika* 103. [doi:10.1093/biomet/asv068](https://doi.org/10.1093/biomet/asv068)
106. Gehrke, Ganti, Ramakrishnan & Loh (1999). BOAT: optimistic decision tree construction. *ACM SIGMOD*. [doi:10.1145/304182.304197](https://doi.org/10.1145/304182.304197)
107. Alsabti, Ranka & Singh (1998). CLOUDS: a decision tree classifier for large datasets. *KDD*.
108. Jin & Agrawal (2003). Efficient decision tree construction on streaming data. *ACM SIGKDD*. [doi:10.1145/956750.956821](https://doi.org/10.1145/956750.956821)
109. Utgoff (1994). An improved algorithm for incremental induction of decision trees. *Machine Learning Proceedings*. [doi:10.1016/B978-1-55860-335-6.50046-5](https://doi.org/10.1016/B978-1-55860-335-6.50046-5)
110. Wang, Shen, Qiao, Zhang & Zhang (2025). DynFrs: an efficient framework for machine unlearning in random forest. *ICLR*. [arXiv:2410.01588](https://arxiv.org/abs/2410.01588)
