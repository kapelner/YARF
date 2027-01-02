<!-- only r -->
---
title: "YARF: Fully Customizable and Fully Featured Random Forests Software"
output:
  rmarkdown::html_vignette:
    toc: true
    toc_depth: 3
vignette: >
  %\VignetteIndexEntry{YARF: Fully Customizable and Fully Featured Random Forests Software}
  %\VignetteEngine{knitr::rmarkdown}
  %\VignetteEncoding{UTF-8}
---
<!-- end only -->

YARF is "Yet Another Random Forests" package. It fits the random forests of Breiman (2001) for regression and classification, in parallel, and four things set it apart:

- **Everything can be customized.** Nearly every step of the algorithm can be replaced by a short function of your own, in C++ or in JavaScript: how splits are proposed, scored and chosen, what a leaf predicts, how the trees are combined, what counts as an error, and when to stop. A forest for quantiles, survival times, treatment effects or a cost that only your business has is then a few dozen lines of code and not a new package.
- **Missing values are information.** Nothing is imputed and no row is dropped. With *missingness incorporated in attributes* (MIA), each split learns where missing values should go, and that a value is missing can itself be a split. New data may have missing values too, even where the training data had none. See [Missing values](#missing-values).
- **It knows when there are enough trees.** YARF can build trees in the background until the estimated distance to a forest of infinitely many trees is as small as you ask for. You need not guess the number of trees, and can watch, use or stop the forest at any time. See [How many trees?](#how-many-trees) and [Asynchronous Building](#asynchronous-building)
- **The ROC curve is yours to choose.** YARF traces the curve of any two of eight error rates against each other, such as precision against recall, by growing forests with different shares of the classes. So you can pick the balance between the two kinds of errors that your problem needs, and get the forest that has it. See [Classification](#classification).

Around these are the tools to check and explain a forest: honest out-of-bag errors with a separate validation and test part, standard errors and prediction intervals, honest trees, updates for new data, permutation tests for covariates and for the fit of any other model, interactions, proximities, drawings of the trees, and model files that do not depend on the language. And there are forests for other questions: the effect of a treatment, ordered classes, counts with many zeros, clusters, time series, and outliers.

One data set runs through all of it: [the homes that were sold in a town](#the-data-homes-in-a-town). Each section asks something else about the same homes, as one would with data of one's own.

This vignette has four parts:

- **Using YARF** fits, checks, explains and saves forests, without any code of your own.
- **Functions of your own** goes through every step that can be replaced. Each example is another question about the homes, with the function in both C++ and JavaScript. A second vignette, [Custom Functions](custom-functions.html), sets each of these functions against the default.
- **A bakeoff of split functions** is a simulation that asks when another split function pays off, by RMSE and MAE.
- **Comparison with other packages** sets the accuracy, speed and memory of the usual forest next to those of six other implementations.

The engine of YARF is one C++ library that does not depend on the language that calls it, and custom functions are given to it as text. So the functions in this vignette work unchanged from every language that YARF has a package for. This is the vignette for {{lang}}.

<!-- only r -->
```{r install, eval=FALSE}
install.packages("YARF", repos = c(kapelner = "https://kapelner.r-universe.dev", CRAN = "https://cloud.r-project.org"))
```
<!-- end only -->

The outputs below were made when this page was built: 4 cores, a C++ compiler for the functions in C++, and nothing but the package for those in JavaScript.

# How a random forest works, and where you can step in

## The algorithm

Let $\mathbf{x}_1, \ldots, \mathbf{x}_n$ be the observations of $p$ features and $y_1, \ldots, y_n$ their responses. Each of the $B$ trees is grown on its own bootstrap sample, $n$ observations drawn with replacement. At each node, `mtry` features are drawn at random. For each of them, each cutoff between two values that are there is tried, and the split with the lowest cost of the two daughters is made,

$$ \min_{j,\,c} \; \mathrm{cost}(\{i : x_{ij} \le c\}) + \mathrm{cost}(\{i : x_{ij} > c\}), \qquad \mathrm{cost}(S) = \sum_{i \in S} (y_i - \bar{y}_S)^2 $$

for a regression. For a classification, the cost is the Gini impurity $1 - \sum_k \hat{p}_k^2$, averaged over the daughters by their sizes. A node becomes a leaf when it has fewer observations than `nodesize` or when no split lowers the cost. A leaf predicts the mean of its responses, or their most frequent class, and the forest predicts the mean of the trees, or the class that most of them predict.

About 37% of the observations are not in the sample of a given tree: they are *out of bag* for it. Predicting each observation with only those trees gives an honest estimate of the error for new data, without a test set. YARF does this for every forest.

## The steps that can be replaced

| Step | Argument | Your function |
|---|---|---|
| Before a tree is grown | `prepare_tree_script` | `prepareTree` |
| Is this node a leaf? | `make_node_to_leaf_script` | `makeNodeIntoLeaf` |
| Which features are tried? | `mtry_script` | `tryVars` |
| Which cutoffs are tried? | `split_vals_script` | `tryVals` |
| Splits of another form | `split_candidates_script`, `split_direction_script` | `trySplits`, `goesRight` |
| Where do missing values go? | `missing_direction_script` | `missingDirection` |
| What does a node cost? | `cost_single_node_calc_script` | `nodeCost` |
| What does a split cost? | `cost_both_children_calc_script` | `totalChildrenCost` |
| Which split is made? | `choose_split_script` | `chooseSplit` |
| Which node is split next? | `split_priority_script` | `splitPriority` |
| Something to do for each new node | `after_node_birth_function_script` | `nodeAfterNodeBirth` |
| What does a leaf predict? | `node_assign_script` | `assignYhatToNode` |
| ... for this observation? | `leaf_predict_script` | `predictAtLeaf` |
| How are the trees combined? | `aggregation_script` | `aggregateYhatsIntoOneYhat` |
| What does an error cost? | `oob_cost_calculation_script` | `oobCost` |
| Are there enough trees? | `convergence_script` | `hasConverged` |
| Which trees predict? | `predict_if_script` | `predictIf` |
| Which splits are undone? | `prune_if_script` | `pruneIf` |
| The value of a node on a path | `prox_single_node_calc_script` | `proxNodeCost` |
| What do drawings say? | `print_at_split_node_script`, `print_at_leaf_script` | `printAtSplitNode`, `printAtLeaf` |

Code that several of your functions need goes into `shared_scripts`.

Is it worth it? The vignette [Custom Functions](custom-functions.html){{r:  (`vignette("custom-functions", package = "YARF")`)}} takes these steps one at a time. For each it has a situation where the usual forest misses something, a small data set, and a comparison of the default with a custom function: which one is better, and why.

# Using YARF

## The data: homes in a town
<!-- part homes -->

An estate agency has the records of 1,000 homes that were sold, or at least offered, in a town within a year. For each home it knows nine features:

| Feature | |
|---|---|
| `size`, `rooms`, `built` | in square meters, their number, and the year |
| `distance` | to the station, in km |
| `energy` | what it needs for heating, in kWh per square meter and year. This is from a certificate, and many homes have none |
| `garden`, `staged` | yes (1) or no (0). Staged homes were furnished for the visitors, for every other home by the toss of a coin |
| `photos` | in the advertisement |
| `area` | center, harbor, hills or suburb |

and five outcomes: the `price` (in thousand dollars), the monthly `rent` that it would bring (in dollars), whether it went `above` the asking price, the `weeks` that it was offered, and whether it was `sold` by then.

The data are simulated, so that we can compare the forests with the truth. `value()` is the price of a home that has no hidden faults, and `pace()` how fast it finds a buyer. One home in five is damp. That lowers its price by 60, but the seller does not mention it, and usually "cannot find" the certificate.

<!-- only r -->
```{r homes}
value = function(h) {
  per_meter = c(center = 5.5, harbor = 4.5, hills = 3.5, suburb = 2.5)[as.character(h$area)]
  unname(40 + per_meter * h$size + 25 * h$garden - 6 * h$distance - 0.4 * pmax(1970 - h$built, 0) +
    h$staged * ifelse(h$size < 80, 40, 5))
}
pace = function(h) 0.06 * exp((h$area == "center") - 0.15 * h$distance)

make_homes = function(n) {
  area = factor(sample(c("center", "harbor", "hills", "suburb"), n, replace = TRUE, prob = c(0.2, 0.15, 0.25, 0.4)))
  size = round(rlnorm(n, log(90), 0.35))
  built = round(runif(n, 1900, 2022))
  homes = data.frame(size, rooms = pmax(1, round(size / 25 + rnorm(n, sd = 0.9))), built, distance = round(rexp(n, 1 / 2), 1),
    energy = round(pmax(30, 260 - 1.6 * (built - 1900) + rnorm(n, sd = 30))), garden = rbinom(n, 1, ifelse(area == "center", 0.1, 0.6)),
    photos = sample(3:30, n, replace = TRUE), staged = rbinom(n, 1, 0.5), area)
  damp = rbinom(n, 1, 0.2)
  homes$energy[runif(n) < ifelse(damp == 1, 0.9, 0.1)] = NA

  homes$price = round(value(homes) - 60 * damp + rnorm(n, sd = 20))
  homes$rent = round(300 + size * c(center = 13, harbor = 12, hills = 8, suburb = 7)[as.character(area)] + 100 * homes$garden + rnorm(n, sd = 80))
  homes$above = factor(ifelse(runif(n) < plogis((size / homes$rooms - 32) / 2), "above", "below"))
  needed = ceiling(rexp(n, pace(homes)))               # the weeks until somebody buys it
  offered = pmin(sample(4:40, n, replace = TRUE), 26)  # the weeks that the seller waits. Our records end after 26
  homes$weeks = pmin(needed, offered)
  homes$sold = as.numeric(needed <= offered)
  homes
}

set.seed(1)
homes = make_homes(1000)
new_homes = make_homes(2000)      # of the next year: we pretend not to know their outcomes yet
X = homes[, 1:9]
new = new_homes[, 1:9]
rmse = function(model) sqrt(mean((predict(model, new) - new_homes$price)^2))   # the error of a forest for them
head(homes, 3)
```
<!-- end only -->
<!-- data homes -->
<!-- data new_homes -->

The sections below use `homes`, `X`, `new_homes`, `new` and `rmse()`, but nothing of each other. So run this block and the first two lines of the next one, and then the section that you want.

## Fitting a regression forest
<!-- part regression -->

What is a home worth? The features have a factor and missing values, and need no preparation for either.

<!-- only r -->
```{r fit}
library(YARF)
set_YARF_num_cores(4)

fit = YARF(X, homes$price, num_trees = 500, seed = 1, verbose = FALSE)
fit
```
<!-- end only -->

The errors are out of bag. {{r: The model is a list, and the errors and out-of-bag predictions are components of it. `summary(fit)` prints the same as `fit`.}} A prediction needs {{r: a data frame with the columns of the training data}}:

<!-- only r -->
```{r predict}
c(rmse = fit$rmse_oob, mae = fit$mae_oob, r_squared = fit$pseudo_rsq_oob)
rmse(fit)                         # the error for the homes of the next year
round(predict(fit, X[1:4, ]))     # these homes were in the training data, so this looks too good
round(fit$y_oob[1:4])             # the same homes, only by trees that did not see them
homes$price[1:4]
```
<!-- end only -->

Do not judge a forest by its predictions for the data that it was trained on. The out-of-bag error is an honest one, and close to that for new homes.

### Settings

- `num_trees` is the number of trees, `mtry` the number of features tried at each node (`"all"` for all of them), and `nodesize` the smallest node that is still split.
- `max_leaves` limits the size of the trees. The splits that help most are made first. `max_depth` limits their depth, where the root has depth 1, and `min_leaf_size` is the smallest number of observations in a leaf.
- `feature_weights` say how likely each feature is to be among the `mtry` that are tried, and the features in `always_try` are tried at every node besides them.
- `redraw_constant = TRUE` is for data with many factors or 0/1 columns. If all features that were drawn at a node are constant in it, others are drawn until one varies. By default the node becomes a leaf. A larger `mtry` usually helps more.
- `sample_fraction` is the size of the sample of each tree, as a share of the observations. It may be above 1, unless `replace = FALSE` draws no observation twice. `n_max_per_tree` is the same as a number, and `bootstrap_indices` gives the samples of all trees yourself. With `poisson_bootstrap = TRUE`, how often a home is in a sample is a Poisson random number, independent of the other homes, so the size of the samples is random (Oza and Russell, 2001).
- `strata` and `sample_sizes` say how many observations of each group a tree gets: see [Classification](#classification). `clusters` are for observations that belong together, such as several sales of the same home. They are in or out of bag together, as otherwise the out-of-bag error is too good.
- `oob_gap` is for observations in the order of time: one is out of bag only if the tree has not seen its neighbors either. It goes with `clusters` made of blocks of the series. Otherwise the out-of-bag error is too good: see [Days that follow each other](#days-that-follow-each-other). `times` checks the order.
- `max_seconds` ends the building after some time, with the trees that there are.
- `weights` are the weights of the observations in costs, predictions and out-of-bag errors. `class_weights` are for a classification: see [below](#classification).
- `honest = TRUE` lets one half of the sample of a tree choose the splits and the other half estimate the leaves: see [Honest trees](#honest-trees).
- `seed` makes the forest reproducible. The result does not depend on the number of cores or on the computer. {{r: Without it, `set.seed()` works too.}}

Data can also come as one table whose last column is the response{{r:, the argument `Xy`, or with a formula, which can also transform columns, as in `log(price) ~ size + I(size / rooms)`}}. Two special cases have functions of their own: {{bag}} tries all features at every node, which is bagging, and {{cart}} grows a single tree on all the data.

<!-- only r -->
```{r special}
prices = cbind(X, price = homes$price)
bag = YARFBAG(Xy = prices, num_trees = 500, seed = 1, verbose = FALSE)
small = YARF(X, homes$price, num_trees = 500, max_leaves = 8, seed = 1, verbose = FALSE)
new_ones_count_more = YARF(X, homes$price, num_trees = 500, n_max_per_tree = 500, mtry = 6, nodesize = 3, seed = 1,
  weights = ifelse(X$built > 1970, 2, 1), verbose = FALSE)
size_and_area = YARF(X, homes$price, num_trees = 500, always_try = c("size", "area"), seed = 1, verbose = FALSE)
no_photos = YARF(price ~ . - photos, data = prices, num_trees = 500, seed = 1, verbose = FALSE)
limited = YARF(X, homes$price, num_trees = 500, feature_weights = c(photos = 0), min_leaf_size = 3, max_depth = 12, seed = 1, verbose = FALSE)
c(forest = fit$rmse_oob, bagging = bag$rmse_oob, eight_leaves = small$rmse_oob, size_and_area = size_and_area$rmse_oob, no_photos = no_photos$rmse_oob, limited = limited$rmse_oob)

tree = YARFCART(Xy = prices, seed = 1, calculate_oob_error = FALSE, verbose = FALSE)
get_tree_num_nodes_leaves_max_depths(tree)
```
<!-- end only -->

Bagging is better here, as only a few of the features matter much: [Tuning the forest](#tuning-the-forest) comes back to this. To try the size and the area at every node, besides those that are drawn, does as well. The photos do not matter, but leaving them out does not help either: with 11 instead of 12 columns, the default tries 3 instead of 4 of them at each node. (The error of `new_ones_count_more` is weighted, so it cannot be compared with the others.)

### Other ways to split

By default, a node tries every value between two neighbors, for each feature that it draws, and makes the split with the lowest squared errors (or the lowest Gini impurity, for classes). Each level of a factor is a feature of its own, so one split can take only one level from the others. Three settings change this:

- `factors = "ordered"` splits the levels of a factor into two groups. They are put in the order of their mean response, once for each tree and only with its own sample, and then split like numbers (Wright and König, 2019). This helps factors with many levels, and makes little difference for a few.
- `split_rule = "extratrees"` tries only `num_random_splits` random values of each feature (Geurts et al., 2006). The trees are more different from each other, and nothing needs to be sorted.
- `split_rule` can also be `"poisson"`, for counts, `"absolute"`, for absolute errors and leaves that predict medians, or `"rank"`, which looks only at the order of the responses in a node. These are for regressions.
- `split_rule = "entropy"` is for classifications: the split with the largest information gain, instead of the lowest Gini impurity. The two seldom differ much.

<!-- only r -->
```{r other-splits}
prices_by = function(...) rmse(YARF(X, homes$price, num_trees = 500, seed = 1, verbose = FALSE, ...))
c(usual = prices_by(), groups = prices_by(factors = "ordered"), random = prices_by(split_rule = "extratrees"),
  best_of_5 = prices_by(split_rule = "extratrees", num_random_splits = 5))
```
<!-- end only -->

With four areas and many numbers, none of them matters much here. The costs matter when the responses are not well behaved. Suppose that somebody typed a zero too many in 2% of the prices:

<!-- only r -->
```{r typing-errors}
set.seed(2)
typed = homes$price * ifelse(runif(1000) < 0.02, 10, 1)
typed_by = function(...) rmse(YARF(X, typed, num_trees = 500, seed = 1, verbose = FALSE, ...))
c(usual = typed_by(), usual_large_leaves = typed_by(min_leaf_size = 10), absolute = typed_by(split_rule = "absolute", min_leaf_size = 10))
```
<!-- end only -->

The medians hardly notice the wrong prices, as long as a leaf has enough right ones: this is why `min_leaf_size` is 10. Absolute errors take longer to compute than squared ones, many times as long for large data.

### Rules that a forest must keep

A forest knows only the data, and sometimes you know more, or need a forest that you can defend. Three settings restrict the splits:

- `monotone` says in which features the predictions may only rise (1) or only fall (-1). This holds for each tree, for the forest, and for the probabilities of two classes, not only on average.
- `interaction_constraints` has groups of features. Only features of the same group are split below one another, so the forest is a sum of functions of one group each.
- `feature_penalty` makes splits of features that the forest does not use yet count less (Deng and Runger, 2013). For data with hundreds of features this leaves a few that suffice. Of the nine here, all would still be used.

No agent can explain to a seller why the forest would pay more for the same home if it were 1 km farther from the station:

<!-- only r -->
```{r monotone}
priced = function(...) YARF(X, homes$price, num_trees = 500, seed = 1, verbose = FALSE, ...)
farther = transform(new, distance = distance + 1)
judge = function(model) c(error = rmse(model), dearer_farther_away = mean(predict(model, farther) > predict(model, new)))
rbind(usual = judge(priced()), monotone = judge(priced(monotone = c(garden = 1, distance = -1))),
  size_too = judge(priced(monotone = c(garden = 1, distance = -1, size = 1))))
```
<!-- end only -->

The usual forest does so for almost one in five homes, and the monotone one never does. The rule has a price: the error rises a little, although the rule is true. With `size`, whose effect depends much on the area, it rises more. This is because a split of such a feature sets a bound
between its two sides, which no leaf below may cross, whatever the other features say. If the data are noisy and few other features matter, the error falls instead. So compare, and ask only for what must be. The same holds for groups of features: each
tree then knows only one of the groups, so the error usually rises.

### Validation and test

If you compare many models by their out-of-bag errors and keep the best one, its error looks better than it is. YARF can set aside observations for this: compare models on the validation part, and look at the test part once, for the model that you have chosen.

<!-- only r -->
```{r validation}
candidate = YARF(X, homes$price, num_trees = 500, mtry = 6, seed = 1, verbose = FALSE)
candidate = YARF_update_with_oob_validation_results(candidate, validation_proportion = 0.7)
candidate = YARF_update_with_oob_test_results(candidate)
```
<!-- end only -->

### Every tree's own prediction

The predictions of the single trees, for new data and out of bag, are there for anything that you want to compute from them.

<!-- only r -->
```{r all-trees}
each = YARF_predict_all_trees(fit, X[1:3, ])
dim(each)
round(apply(each, 1, sd))          # how much the trees disagree about each home
out_of_bag = YARF_all_oob_results_matrix(fit)
round(mean(!is.na(out_of_bag)), 3) # the share of trees for which a home is out of bag
```
<!-- end only -->

## How many trees?
<!-- part trees -->

More trees never hurt, but at some point they no longer help. The mean of $B$ trees has the expected squared error of infinitely many trees plus $V / B$, where $V$ is the variance between the trees for the same observation. YARF estimates $V$ out of bag. With {{until_convergence}} it builds trees until this gap is at most `tolerance`, in units of $R^2$. For a classification, it resamples the trees instead (Lopes, 2019).

Such a forest is built in the background, while you go on working. [Asynchronous Building](#asynchronous-building) shows how to follow, use and stop it.

<!-- only r -->
```{r convergence, fig.show="hide"}
until_good = YARF(X, homes$price, fit_until_convergence = TRUE, tolerance = 0.001, seed = 1, verbose = FALSE)
errors = YARF_convergence(until_good, time_delay_in_seconds = 0.5)   # plots the error until the forest has converged
YARF_progress(until_good, console_message = FALSE)$gap <= 0.001
```

```{r convergence-plot, fig.width=7, fig.height=3.5, fig.alt="The out-of-bag error against the number of trees. It falls quickly over the first trees and is then nearly flat."}
library(ggplot2)
ggplot(as.data.frame(errors), aes(num_trees, oob_cost_by_iteration)) +
  geom_line(color = "#2a78d6") + theme_minimal() + labs(x = "trees", y = "1 - R^2, out of bag")
```
<!-- end only -->

A rule of your own for when to stop is in [Enough trees](#enough-trees).

{{r: If a forest turns out to have too few trees, `YARF_add_trees()` builds more, and `YARF_merge()` joins forests for the same data that were built apart, such as on several computers. Added trees are the same as if all had been built at once.}}

<!-- only r -->
```{r more-trees}
few = YARF(X, homes$price, num_trees = 100, seed = 1, verbose = FALSE)
more = YARF_add_trees(few, 100)
other = YARF(X, homes$price, num_trees = 100, seed = 2, verbose = FALSE)
merged = YARF_merge(more, other)
c(few = few$rmse_oob, more = more$rmse_oob, merged = merged$rmse_oob)
merged$num_trees
```
<!-- end only -->

## Homes that come and go
<!-- part updating -->

{{r: Homes are sold all the time. `YARF_update()` adds them to the training data of a forest, takes others out with `remove`, or does both. The result is not an approximation: if homes are only added, it is the forest that `YARF()` would have built for all of them at once.}}

<!-- only r -->
```{r updating}
known = setdiff(names(X), "energy")   # the only column with missing values
fit = YARF(X[known], homes$price, poisson_bootstrap = TRUE, seed = 1, verbose = FALSE)
later = YARF_update(fit, new[1:20, known], new_homes$price[1:20])   # 20 more were sold
at_once = YARF(rbind(X, new[1:20, ])[known], c(homes$price, new_homes$price[1:20]), poisson_bootstrap = TRUE, seed = 1, verbose = FALSE)
identical(later$y_oob, at_once$y_oob)
recent = YARF_update(later, remove = 1:20)   # and the 20 oldest are forgotten
c(fit = fit$n, later = later$n, recent = recent$n)
```
<!-- end only -->

{{r: In general the forest is built again, which takes as long as before. But a regression with `poisson_bootstrap = TRUE`, without missing values and most special settings, as here, only changes its trees where the data have changed. For one new home in many thousands this takes a small part of the time; if more than about one in a hundred is new, little of it is saved. It works because the random numbers of a node then depend on where the node is and not on the nodes before it. This is `draws_by_node = TRUE`, the default with `poisson_bootstrap = TRUE`. To be faster the next time, the model keeps up to 2 gigabytes in memory. `stream_max_memory_cache` is this limit, in gigabytes, and changes only the time. Models of `YARF_boost_once()`, `YARF_offset()`, `YARF_mixed()` and `YARF_local_linear()` cannot be updated yet.}}

## Asynchronous Building
<!-- part asynchronous -->

A large forest can take minutes or hours. The engine builds it with threads of its own, so {{lang}} need not wait for it. You can look at the first trees after a few seconds, stop when they are good enough, or do something else in the meantime. {{r: As far as we know, no other random forest package for R can do this.}} Of the packages in the [comparison](#comparison-with-other-packages) below, only H2O also builds forests in the background: from Python, on a server of its own.

These are the functions for it, in the order in which you may need them:

| Function | What it does |
|---|---|
| {{no_wait}} | starts a forest and gives it to you at once |
| {{progress}} | tells how many trees there are and how long the rest will take |
| {{predict}} | predicts with the trees that there are |
| {{update_oob}} | calculates the out-of-bag errors of the trees that there are |
| {{stop}} | halts the forest and keeps its trees |
| {{wait_for}} | waits until the forest is complete |
| {{convergence}} | waits too, and plots how the error falls in the meantime |

We build the same forest twice: once we let it end by itself, and once we stop it by hand. It is to be a very exact one, with a gap to infinitely many trees of at most 0.00001 in $R^2$. That is far more than anybody needs, and gives us some seconds to watch.

### A natural end

**Start.** The forest comes back after a moment, long before its trees are built:

<!-- only r -->
```{r async-start}
start = function() YARF(X, homes$price, fit_until_convergence = TRUE, tolerance = 0.00001, num_trees = 1e6, seed = 1, verbose = FALSE)
seconds = system.time({natural = start()})
seconds[["elapsed"]] < 5
```
<!-- end only -->

**Look at the progress.** {{progress}} can be called at any time. It prints a message and also returns the numbers. Here we look every second, until the gap is small enough. No one stops this forest: it ends by itself.

<!-- only r -->
```{r async-progress}
repeat {
  Sys.sleep(1)                    # ... do something else ...
  progress = YARF_progress(natural)
  if (isTRUE(progress$gap <= 0.00001)) break
}
```
<!-- end only -->

**Wait.** Instead of looking again and again, {{wait_for}} returns when the forest is there, and adds its out-of-bag errors. As ours has converged already, it does only the latter. If you interrupt it, only the waiting ends: the forest is still built.

<!-- only r -->
```{r async-wait}
natural = YARF_wait(natural)
```
<!-- end only -->

### A manual stop

**Use the trees that there are.** The same forest again, but now we do not have the patience. The functions that use a forest work with its completed trees. Each call may find some more of them, so the predictions still change a little:

<!-- only r -->
```{r async-predict}
manual = start()
Sys.sleep(1)
progress = YARF_progress(manual)
rbind(predicted = round(predict(manual, new[1:5, ])), price = new_homes$price[1:5])
```
<!-- end only -->

**How good is it so far?** The out-of-bag errors are not calculated in the background, as they would soon be out of date. {{update_oob}} does it when you ask, for the trees of that moment. Assign the result:

<!-- only r -->
```{r async-oob}
manual = YARF_update_with_oob_results(manual)
round(manual$rmse_oob, 1)
```
<!-- end only -->

**Stop.** That is good enough. {{stop}} halts the forest. The completed trees stay, and it is a forest like any other from then on:

<!-- only r -->
```{r async-stop}
YARF_stop(manual)
YARF_stop(manual, verbose = FALSE)          # without the message. To stop twice does no harm
manual = YARF_update_with_oob_results(manual)
```
<!-- end only -->

### The two forests

<!-- only r -->
```{r async-compare}
trees = function(model) YARF_progress(model, console_message = FALSE)$num_trees_completed
data.frame(forest = c("natural end", "manual stop"), trees = c(trees(natural), trees(manual)),
  out_of_bag_rmse = round(c(natural$rmse_oob, manual$rmse_oob), 1), rmse_next_year = round(c(rmse(natural), rmse(manual)), 1))
trees(manual) < trees(natural)
```
<!-- end only -->

The one that we stopped has only a part of the trees, and predicts just as well. The number of trees at the natural end is always the same, for this seed and on any computer. The number at a manual stop is not: it depends on how fast the computer is and on when you stop. So only the first forest can be reproduced from its seed.

{{r: `YARF_convergence()` waits too, but draws the out-of-bag error after each tree in the meantime, every few seconds. [How many trees?](#how-many-trees) has an example.}}

Three more things are good to know:

- A custom function that fails in the background cannot tell you at once. {{progress}} then gives a warning with the message, and {{wait_for}} an error.
- A forest can be saved when it is complete or stopped, not while it is built.
- The threads of the forest are those of {{set_cores}}. Leave one or two cores free if you want to go on working in the meantime.

## Tuning the forest
<!-- part tuning -->

The usual forest is good for most data without any choice of yours. But sometimes other settings are better, above all when only a few of many features matter. Then a split often gets no useful feature to choose from, and a larger `mtry` helps. With noisy responses, a larger `nodesize` can help.

{{tune}} looks for good values. It takes any of eight settings: `mtry`, `nodesize` and the number of trees, which matter most, and also the size of the bootstrap samples, the largest number of leaves, `max_depth`, `min_leaf_size` and `redraw_constant`. There is no cross-validation, as every tree already has observations that it has not seen. The search is a race (successive halving: Jamieson and Talwalkar, 2016): a small forest is built for each combination, the worse half drops out, the others get twice as many trees, and so on. The best one grows to its full size.

For the homes, size and area matter most, while the photos do not matter at all.

<!-- only r -->
```{r tuning}
tuned = YARF_tune(X = X, y = homes$price, tune = c("mtry", "nodesize"), num_trees = 500, seed = 1)
tuned
```
<!-- end only -->

The best of many combinations was also lucky, so its error looks a little too good. For the corrected error, one half of the observations chooses and the other half judges, and the other way round. It leans to the cautious side. Errors in the table can be compared only between forests with the same number of trees. The plot has the first round, where all have 25:

<!-- only r -->
```{r tuning-plot, fig.width=7, fig.height=3.5, fig.alt="The out-of-bag RMSE with 25 trees against mtry, a line for each nodesize. It falls steeply for small mtry and is nearly flat from there. Large nodesizes are worse."}
plot(tuned)
```
<!-- end only -->

The result has the forest itself, ready to use. This is how both do for the homes of the next year:

<!-- only r -->
```{r tuning-check}
usual = YARF(X, homes$price, num_trees = 500, seed = 1, verbose = FALSE)
c(usual = rmse(usual), tuned = rmse(tuned$model))
```
<!-- end only -->

The first three settings can be tuned in one go. The number of trees is not a part of the race, because more trees do not make a forest worse on average. Instead, the best forest grows until it has converged, as in [How many trees?](#how-many-trees)

<!-- only r -->
```{r tuning-all}
all_three = YARF_tune(X = X, y = homes$price, tune = c("mtry", "nodesize", "num_trees"), seed = 1, verbose = FALSE)
unlist(all_three$best)
```
<!-- end only -->

The size of the samples (`"sample_fraction"`, as a part of the number of observations, which may exceed 1) and the largest number of leaves (`"max_leaves"`) can be tuned too. All combinations of four settings would be about 1,000, so 60 of them (`num_combinations`) are drawn at random (Bergstra and Bengio, 2012), and the usual forest is always among them. The larger the samples, the fewer trees have not seen an observation. For a fair comparison, forests with larger samples get more trees in the race, so that all predictions out of bag come from equally many.

<!-- only r -->
```{r tuning-more}
more = YARF_tune(X = X, y = homes$price, tune = c("mtry", "nodesize", "sample_fraction", "max_leaves"),
  num_trees = 500, seed = 1, verbose = FALSE)
more
c(tuned = rmse(tuned$model), more = rmse(more$model))
```
<!-- end only -->

Here the two settings gain nothing, and this is so for most data. On the data sets of the benchmark below, tuning the size of the samples lowered the RMSE of regressions by another half a percent on average, in twice the time, and made no clear difference for classifications. Tuning the number of leaves did not help, probably because `nodesize` already limits the size of the trees. Nor did tuning `max_depth` or `min_leaf_size`, and `redraw_constant` made no clear difference on data with many factors. This is why {{tune}} tunes none of these unless you ask for it.

Is it worth it? In [a benchmark](https://github.com/kapelner/YARF/tree/master/benchmarking/tuning) on 21 simulated and real data sets, tuning all three was clearly better than the usual forest on seven, clearly worse on none, and took about 10 to 15 times as long. The gains were between nearly nothing and 5% of the RMSE, or 3 percentage points of the misclassification rate. This is why the usual settings win unless others are better by more than one standard error.

<!-- only r -->
## A line through the predictions
<!-- part line -->

An average draws predictions towards the middle, so a forest is too low for expensive homes and too high for cheap ones. The cheapest remedy takes no second fit: `YARF_calibrate()` puts the predictions on the straight line that fits the prices best, given the out-of-bag predictions, and `predict()` uses it from then on.

```{r line}
usual = YARF(X, homes$price, num_trees = 500, seed = 1, verbose = FALSE)
on_line = YARF_calibrate(usual)
on_line$calibration$line
on_line$calibration$scores                          # out of bag
c(usual = rmse(usual), on_line = rmse(on_line))     # for the homes of the next year
```

The slope of 1.08 stretches the predictions away from the middle. For the most expensive homes, one in twenty, the forest is 71 too low on average, and 38 on the line. The errors after the correction are honest: each home is judged by the line that was fitted without it. On 22 simulated and real data sets, the line was clearly better than the forest on 17 and clearly worse on none, see [the benchmark](https://github.com/kapelner/YARF/tree/master/benchmarking/calibrate_regression). Two things to know: a line can leave the range of the prices, even below zero, and there are no standard errors or conformal intervals for the corrected predictions.
<!-- end only -->

<!-- only r -->
## A second forest for what the first one misses
<!-- part boosted -->

The line of the last section can only stretch all predictions alike. What the forest gets wrong again and again, another forest can learn. `YARF_boost_once()` fits a second forest to the out-of-bag residuals of the first and adds the two predictions (Ghosal and Hooker, 2020):

```{r boosted-once}
boosted = YARF_boost_once(X, homes$price, num_trees = 500, seed = 1, verbose = FALSE)
boosted
c(one = rmse(boosted$forests$first), both = rmse(boosted))   # for the homes of the next year
expensive = new_homes$price > quantile(new_homes$price, 0.95)
c(one = mean((predict(boosted$forests$first, new) - new_homes$price)[expensive]), both = mean((predict(boosted, new) - new_homes$price)[expensive]))
```

For the most expensive homes, one in twenty, the first forest is 71 too low on average, and both together are 34 too low. The errors in the table come from forests that had not seen the homes. Adding the out-of-bag predictions of the two forests would not give an honest error, as the residuals of the second one know the prices through the first. So both forests are fitted again without each fifth of the homes, which takes most of the time.

This is not for every data set: the second forest removes bias and adds variance. Where the noise is much larger than the signal, it makes predictions worse. The table tells, so look at it before you use the model. The second forest can have settings of its own, as in `second = list(nodesize = 20)`, and `predict(boosted, new, interval = "oob")` gives [ranges](#a-range-for-the-price) for the sum.
<!-- end only -->

## A line first, and a forest for the rest
<!-- part offset -->

A forest predicts means of prices that it has seen. So a home that is larger than all of these is worth no more to it than a large one. `YARF_offset()` first fits a ridge regression, which takes all that is a line in the features, then a forest to what the regression leaves over, and adds both (Zhang, Nettleton and Zhu, 2017).

<!-- only r -->
```{r offset}
usual = YARF(X, homes$price, num_trees = 500, seed = 1, verbose = FALSE)
with_line = YARF_offset(X, homes$price, num_trees = 500, seed = 1, verbose = FALSE)
with_line
c(usual = rmse(usual), with_line = rmse(with_line))     # for the homes of the next year

max(homes$size)
villa = data.frame(size = 400, rooms = 14, built = 2010, distance = 1, energy = 80, garden = 1, photos = 20, staged = 0,
  area = factor("center", levels(homes$area)))          # larger than all homes that were sold
round(c(usual = predict(usual, villa), with_line = predict(with_line, villa), truth = value(villa)))
```
<!-- end only -->

The penalty of the regression is the one with the lowest out-of-bag error of the sum, and these errors come from regressions and trees that have not seen the home. But they are for homes like those that were sold. For the villa, it all depends on whether the line goes on, and **no data can tell**: if the truth bends where the data end, the line is wrong without a limit, and the forest is the safer choice. Here it does go on. The prediction is still too low, as the regression has one price of a square meter for all areas, and it is higher in the center.{{r:  `predict()` with `type = "linear"` or `type = "forest"` gives the two parts of the sum, and with `interval = "oob"` a [range](#a-range-for-the-price).}}

## Homes that belong together
<!-- part clusters -->

<!-- only r -->
Every home is sold by one of 40 agents, and some agents get higher prices than others for the same home. A forest cannot know this from the features of the homes. `YARF_mixed()` adds a random effect for each agent to the forest (Hajjem et al., 2014). It fits several forests, each to the prices without the effects of the agents that are known so far, and estimates these from the out-of-bag errors. `random` can name features with a slope of its own for each cluster.

```{r clusters}
agent = sample(1:40, 1000, replace = TRUE)
more = rnorm(40, sd = 40)                         # what each agent gets more, or less
price = homes$price + more[agent]
fit = YARF_mixed(X, price, clusters = agent, num_trees = 300, seed = 1, verbose = FALSE)
fit
round(cor(fit$random_effects[, 1], more), 2)      # are the agents recognized?

new_agent = sample(1:40, 2000, replace = TRUE)
new_price = new_homes$price + more[new_agent]
plain = YARF(X, price, num_trees = 300, seed = 1, verbose = FALSE)
error = function(predicted) round(sqrt(mean((predicted - new_price)^2)), 1)
c(plain = error(predict(plain, new)), mixed = error(predict(fit, new, clusters = new_agent)),
  agents_unknown = error(predict(fit, new, clusters = NA)))
```

There are two errors, as homes of an agent that we know can be predicted better than those of a new one. Both are of models that did not see the home. They are a little too large, as each of these models has only about 60% of the homes. For new agents, such a model has no advantage over a plain forest. `predict()` with `random_effects = FALSE` gives the price with a typical agent. The `clusters` of `YARF()` are something else: they only keep the homes of an agent together, in or out of bag.
<!-- end only -->

## Days that follow each other
<!-- part time -->

The agency also counts the visitors of its web site. They depend on the season, the day of the week and the weather, and on things that nobody has written down and that last for some days, such as an article in the newspaper. So the days are not independent, and the out-of-bag error is too good: a tree that has not seen a day has seen the one before and the one after.

Two settings mend this. With `clusters` made of blocks of days, a tree gets whole blocks or nothing of them. With `oob_gap`, a day is out of bag only if the tree has not seen the days close to its block either. To see whether the errors are right, we look at other years of the same town, for five series of two years:

<!-- only r -->
```{r time-series}
make_days = function(n) {
  days = data.frame(season = 1:n %% 365, weekday = 1:n %% 7, temperature = 10 - 12 * cos(2 * pi * 1:n / 365) + rnorm(n, sd = 3))
  unknown = as.numeric(arima.sim(list(ar = 0.9), n, sd = 8))          # what lasts for some days
  days$visitors = 100 + 2 * days$temperature + 30 * (days$weekday >= 5) + unknown
  days
}
blocks = (1:730 - 1) %/% 28                                           # of four weeks
errors = sapply(1:5, function(k) {
  set.seed(k)
  days = make_days(730)
  other_years = do.call(rbind, replicate(10, make_days(730), simplify = FALSE))
  plain = YARF(days[1:3], days$visitors, num_trees = 1000, seed = 1, verbose = FALSE)
  in_blocks = YARF(days[1:3], days$visitors, num_trees = 1000, clusters = blocks, oob_gap = 27, times = 1:730, seed = 1, verbose = FALSE)
  c(out_of_bag = plain$rmse_oob, with_blocks_and_gap = in_blocks$rmse_oob,
    real = sqrt(mean((predict(plain, other_years[1:3]) - other_years$visitors)^2)))
})
round(cbind(errors, mean = rowMeans(errors)), 1)
```
<!-- end only -->

The usual out-of-bag error is too low for each of the five series. With blocks and a gap it is about right on average, though a single series can still mislead. Use this for the error, not for better predictions, and take 1,000 trees or more, as only about 5% of them judge a day. If there is a *trend*, no out-of-bag error is right, as a forest cannot go on beyond what it has seen: hold out the end of the series instead.

## A line for each home
<!-- part local_linear -->

One line for all homes is a strong assumption. `YARF_local_linear()` makes a weaker one: around each home, the price is about a line. It takes a forest that is there already and asks it which homes are alike: those that are often in the same leaf. For each prediction, a ridge regression is fitted with these weights, where a forest takes their mean (Friedberg, Tibshirani, Athey and Wager, 2020).

<!-- only r -->
```{r local_linear}
usual = YARF(X, homes$price, num_trees = 500, seed = 1, verbose = FALSE)
local_lines = YARF_local_linear(usual)
local_lines
c(usual = rmse(usual), local_lines = rmse(local_lines))     # for the homes of the next year

round(predict(local_lines, X[1:3, ], type = "slopes")[, c("size", "distance", "energy")], 2)     # what a square meter, a kilometer and a unit of energy more are worth there
```
<!-- end only -->

The penalty is the one with the lowest out-of-bag error, and one of the candidates is infinite, which leaves the forest as it is. Here the gain is small, and smaller than the correction for the choice of the penalty, so it may be none; `YARF_offset()` [did far better](#a-line-first-and-a-forest-for-the-rest): all homes together tell what its one line is, and its forest then finds where a square meter is worth more. Here, each line has only the homes around it. The slopes are different for each home, as they are for those around it. Far outside of the data, the line goes on as it does with `YARF_offset()`, and can be as wrong.

## Counts with many zeros
<!-- part counts -->

<!-- only r -->
How many offers does a home get? Many get none, and some get several. A Poisson distribution, the usual one for counts, has too few zeros for this. `YARF_counts()` fits two forests: one for zero or not, and one for the counts above zero (Mathlouthi et al., 2019). The `exposure` is the time in which was counted: a home that was offered for longer gets more offers.

```{r counts}
offers = function(h) ifelse(runif(nrow(h)) < ifelse(h$photos < 12, 0.7, 0.2), 0, rpois(nrow(h), 6 * pace(h) * h$weeks))
number = offers(homes)
two = YARF_counts(X, number, exposure = homes$weeks, num_trees = 300, nodesize = 30, seed = 1, verbose = FALSE)
two
one = YARF_counts(X, number, exposure = homes$weeks, zero_forest = FALSE, num_trees = 600, nodesize = 30, seed = 1, verbose = FALSE)
c(two = two$log_score_oob, one = one$log_score_oob)

home = data.frame(X[1, setdiff(names(X), "photos")], photos = c(5, 25))
round(cbind(mean = predict(two, home, exposure = 10), zero = predict(two, home, exposure = 10, type = "zero")), 2)
```

The Poisson deviance judges the predicted mean, and the log score the probability of every count, zero included. Lower is better. In [a benchmark](https://github.com/kapelner/YARF/tree/master/benchmarking/counts), two forests gave much better probabilities where there were too many zeros, and worse ones where there were not. The mean was predicted nearly as well by a single forest. So compare the log scores, as above. A single forest with an `exposure` is also the way to model rates without many zeros.
<!-- end only -->

## Missing values
<!-- part missing -->

YARF does not impute. For each split, missing values are tried on both sides, and whether the value is missing is tried as a split of its own: *missingness incorporated in attributes* (Twala et al., 2008; Kapelner and Bleich, 2015). So a value that is missing for a reason helps to predict.

Sellers of damp homes have such a reason to leave out the energy certificate. We compare three forests: one that uses the missingness, one for which the missing values are replaced by the mean, and one without the energy at all.

<!-- only r -->
```{r missing}
colSums(is.na(X))
inside = YARF(X, homes$price, num_trees = 500, seed = 1, verbose = FALSE)
imputed = YARF(X, homes$price, num_trees = 500, seed = 1, verbose = FALSE, replace_missing_data_with_x_j_bar = TRUE)
left_out = YARF(subset(X, select = -energy), homes$price, num_trees = 500, seed = 1, verbose = FALSE)
c(missingness_used = inside$rmse_oob, mean_filled_in = imputed$rmse_oob, left_out = left_out$rmse_oob)

# the same home with and without a certificate
one = X[c(1, 1), ]
one$energy = c(100, NA)
round(predict(inside, one))
```
<!-- end only -->

The forest has found out by itself that no certificate is bad news. Filling in the mean does not lose all of this, but only because so many values that are equal to the last digit give themselves away: the trees find them. The forest that uses the missingness needs no such luck.

A new observation can have a missing value where no training observation had one. Then the node was given a direction at random when the tree was grown, or, with `no_missing_data_split_rule = "CONDITIONAL_ON_QUANTILE"`, left with the probability that the training data went left. `use_missing_data = FALSE` makes missing values an error. Responses must be known, unless you set `allow_missingness_in_y` and all of your own functions can handle it.

## Classification
<!-- part classification -->

A response with classes gives a classification. Which homes will be sold for more than the seller asks?

<!-- only r -->
```{r classification}
table(homes$above)
fit = YARF(X, homes$above, num_trees = 500, seed = 1, verbose = FALSE)
fit$confusion_matrix
```
<!-- end only -->

The accuracy is high, but that is easy, as most homes stay below. The rows tell more: the forest misses many of the homes that go above, and is seldom wrong about the others. If a missed chance is worse than a false hope, let each tree see as many homes of one kind as of the other:

<!-- only r -->
```{r balanced}
fit_balanced = YARF(X, homes$above, num_trees = 500, sample_sizes = "balanced", seed = 1, verbose = FALSE)
fit_balanced$confusion_matrix
```
<!-- end only -->

Weights of the classes do much the same without another sample: a home that goes above counts four times here, and `"balanced"` gives both classes the same weight in total. This works best if the leaves are not too small, as in a leaf with one class only, weights change nothing. The out-of-bag errors do not have these weights, so they can be compared with those above.

<!-- only r -->
```{r class-weights}
weighted = YARF(X, homes$above, num_trees = 500, class_weights = c(above = 4), min_leaf_size = 5, seed = 1, verbose = FALSE)
weighted$confusion_matrix
even = YARF(X, homes$above, num_trees = 500, class_weights = "balanced", min_leaf_size = 5, seed = 1, verbose = FALSE)
even$confusion_matrix
```
<!-- end only -->

{{roc}} does this for many proportions and so traces the whole curve of one error rate against another, here the ROC curve, and {{auc}} gives the area under it. The area is only over the rates that the curve reaches, so one that ends at a false positive rate of 0.9 has an area of at most 0.9. The rates can also be others, such as precision against recall{{r:, with `x_axis = "tpr"` and `y_axis = "ppv"`}}.

<!-- only r -->
```{r roc, fig.width=4.5, fig.height=4.5, fig.alt="The ROC curve of the forest for homes that go above the asking price, far above the diagonal."}
roc = YARFROC(X, homes$above, num_trees = 200, desired_interval = 0.1, seed = 1, plot = FALSE, verbose = FALSE)
roc[seq(1, nrow(roc), length.out = 5), ]
calcAUC(roc, plot = FALSE)
library(ggplot2)
ggplot(roc, aes(fpr, tpr)) +
  geom_abline(color = "grey70") + geom_line(color = "#2a78d6") + geom_point(color = "#2a78d6") +
  coord_equal(xlim = 0:1, ylim = 0:1) + theme_minimal() +
  labs(x = "homes below, called above", y = "homes above, found")
```
<!-- end only -->

The votes of the trees say how sure the forest is:

<!-- only r -->
```{r votes}
some = c(1:3, which(new_homes$above == "above")[1:3])
votes = YARF_predict_all_trees(fit, new[some, ])
data.frame(votes_for_above = rowMeans(matrix(as.character(votes), nrow(votes)) == "above"), truth = new_homes$above[some])
```
<!-- end only -->

Probabilities say more: how likely is it that a home goes above? Each tree gives the shares of both classes in the leaf of the home, and the forest averages them. A leaf with a single home can only say 0 or 1, so larger leaves are often better for this. The Brier score, the mean squared distance of the probabilities from what happened, tells whether they are. It is out of bag, like all errors, and lower is better.

<!-- only r -->
```{r probabilities}
small_leaves = YARF(X, homes$above, num_trees = 500, mtry = "all", nodesize = 1, seed = 1, verbose = FALSE)
large_leaves = YARF(X, homes$above, num_trees = 500, mtry = "all", nodesize = 20, seed = 1, verbose = FALSE)
round(predict(large_leaves, new[some, ], type = "prob"), 2)

scores = function(model) {
  model = YARF_update_with_oob_results(model, probabilities = TRUE)
  c(brier = model$brier_score_oob, log = model$log_score_oob, called_impossible = model$num_zero_prob_oob)
}
round(rbind(small_leaves = scores(small_leaves), large_leaves = scores(large_leaves)), 3)

# how far are the probabilities from the truth of our simulation?
truth = plogis((new$size / new$rooms - 32) / 2)
distance = function(model) sqrt(mean((predict(model, new, type = "prob")[, "above"] - truth)^2))
round(c(small_leaves = distance(small_leaves), large_leaves = distance(large_leaves)), 3)
```
<!-- end only -->

The large leaves win. The log score punishes the most confident mistakes hardest: it is infinite for a home that went above after the forest had called that impossible. So YARF counts a probability of 0 as a tiny number, and tells how many there were.

<!-- only r -->
Or correct the probabilities. `YARF_calibrate()` fits a curve to the out-of-bag probabilities, and `predict()` uses it from then on. The out-of-bag scores after the correction come from curves that did not see the home:

```{r calibrate}
corrected = YARF_calibrate(small_leaves)
round(corrected$calibration$scores, 3)
round(c(before = distance(small_leaves), after = distance(corrected)), 3)
```

The log score is much better, as no home is called impossible any more. But the probabilities are no closer to the truth: a curve can only move them all together, while larger leaves make each of them better. So a correction does not replace good settings. The curve is a logistic one. With a thousand observations or more, `method = "isotonic"` can fit any curve that does not fall.

`plot_calibration(corrected)` draws how often homes go above against how likely the forest says it is.

Such probabilities can also decide which class is predicted. `YARF_threshold()` changes a finished model, so that it predicts the class that is the likeliest compared with its share of the data (O'Brien and Ishwaran, 2019). It calls a home above as soon as that is more likely than for homes in general, not only if it is more likely than staying below:

```{r threshold}
YARF_update_with_oob_results(corrected)$confusion_matrix
YARF_threshold(corrected)$confusion_matrix
```

More of the homes that go above are found, for more false hopes, and no tree was built again. With `threshold = c(above = 0.2)` you decide yourself how likely is likely enough: 0.2 is best if a missed chance costs four times as much as a false hope.
<!-- end only -->

### Classes with an order
<!-- part ordered -->

The agency prints four catalogs, from cheap to luxury. A home in the wrong one is a mistake, and the further away, the worse. A classification does not know that. `YARF_ordinal()` takes an ordered factor, fits a regression forest to the numbers 1 to 4, and cuts its predictions into classes again:

<!-- only r -->
```{r ordered}
catalog = function(h) cut(h$price, c(0, 200, 400, 600, Inf), labels = c("cheap", "usual", "good", "luxury"), ordered_result = TRUE)
ordered_fit = YARF_ordinal(X, catalog(homes), num_trees = 500, seed = 1, verbose = FALSE)
ordered_fit
table(predicted = predict(ordered_fit, new), actual = catalog(new_homes))
```
<!-- end only -->

Predictions of a forest are too close to the middle. So they are not rounded, but cut where a measure of your choice is the best out of bag: here it is the weighted kappa, which is 1 for perfect classes and 0 for guesses. The printed values come from cuts that were chosen without the home. `predict()` with `type = "prob"` gives the probabilities of the classes, and with `type = "cumulative"` those of each class or a lower one.

## How sure is a prediction?
<!-- part sureness -->

The agency sees one year of sales. With the homes of another year, the forest would be another one, and so would its predictions. How much would they differ? {{r: `predict()` with `se = TRUE`}} estimates this from the one forest that there is, as a standard error for each prediction.

The idea is that each tree saw other homes. If the prediction of the trees for a home depends much on whether they saw this or that sale, it would also change much with other sales. This is the *infinitesimal jackknife* (Wager, Hastie and Efron, 2014). It needs many more trees than the prediction itself, better five for each observation, and works best if each tree gets a part of the homes, none of them twice:

<!-- only r -->
```{r se}
fit = YARF(X, homes$price, num_trees = 5000, replace = FALSE, sample_fraction = 0.5, seed = 1, verbose = FALSE)
some = 1:300                             # of the homes of the next year
sure = predict(fit, new[some, ], se = TRUE)
cbind(new[1:4, c("size", "area")], price = round(sure$fit[1:4]), se = round(sure$se.fit[1:4], 1))
```
<!-- end only -->

Is this right? As the town is simulated, we can do what the agency cannot: live through 30 other years, build a forest for each, and look how much the predictions for the same homes really vary.

<!-- only r -->
```{r se-check}
set.seed(2)
others = replicate(30, {
  h = make_homes(1000)
  predict(YARF(h[, 1:9], h$price, num_trees = 500, replace = FALSE, sample_fraction = 0.5, seed = 1, verbose = FALSE), new[some, ])
})
spread = apply(others, 1, sd)
quarter = cut(rank(sure$se.fit), 4, labels = c("most sure", "sure", "less sure", "least sure"))
round(cbind(se = tapply(sure$se.fit, quarter, mean, na.rm = TRUE), spread = tapply(spread, quarter, mean)), 1)
```
<!-- end only -->

On average, the standard errors are as large as the real spread, and they know which predictions to trust less: those for large homes, and for the center and the harbor, where a square meter costs most. They are noisy themselves, so the smallest are too small and the largest too large. (The forests of the other years have only 500 trees, which adds a little to the spread.)

**A standard error is not a price range.** It tells how much the *prediction* would vary, not how far the price is from it:

<!-- only r -->
```{r se-inside}
inside = function(what) round(mean(abs(what - sure$fit) <= 2 * sure$se.fit, na.rm = TRUE), 2)
damp = ifelse(is.na(new$energy), 0.69, 0.03)     # how likely a home is damp, with and without a certificate
c(mean_prediction = inside(rowMeans(others)), true_mean = inside((value(new_homes) - 60 * damp)[some]), price = inside(new_homes$price[some]))
```
<!-- end only -->

Two standard errors to each side hold the average prediction of the other years for most homes. They hold the true mean price less often, as a forest is also *biased*: it makes expensive homes too cheap and cheap ones too expensive, and it would do so again with other sales. And they hold only half of the prices, which also depend on hidden faults and on luck. So do not use them as confidence or prediction intervals. For a range of prices, see [below](#a-range-for-the-price).

With too few trees, the standard errors are mostly noise. There is a warning, and where the estimated variance is negative, the standard error is `NA`:

<!-- only r -->
```{r se-few}
few = YARF(X, homes$price, num_trees = 500, replace = FALSE, sample_fraction = 0.5, seed = 1, verbose = FALSE)
noisy = predict(few, new[some, ], se = TRUE)$se.fit
calibrated = predict(few, new[some, ], se = TRUE, se_calibrate = TRUE)$se.fit
mean(is.na(noisy))
round(sapply(list(trees_5000 = sure$se.fit, trees_500 = noisy, calibrated = calibrated), quantile, c(0.1, 0.5, 0.9), na.rm = TRUE), 1)
```
<!-- end only -->

A third of the standard errors are missing, and those that are left are too large. More trees are the remedy{{r:, and `YARF_add_trees()` adds them to a finished forest}}. If that takes too long, {{r: `se_calibrate = TRUE`}} estimates the noise and takes it out of all standard errors together. The typical size is then right, and none is missing. But they are now nearly the same for most homes, and each depends on which other homes are predicted with it.

{{r: `se_method = "jack"` is the jackknife after bootstrap (Efron, 1992), for regressions only. Both methods and the calibration are also in the package ranger, whose standard errors are calibrated unless there are 20 rows or fewer. For other samples than full bootstrap samples, such as the halves above, the jackknife of YARF differs from that of ranger on purpose, as its correction for the number of trees fits the size of the samples.}} For a classification, {{r: `type = "prob"` with `se = TRUE`}} gives the standard errors of the probabilities.

### A range for the price

A seller asks between which two prices the home will be sold. There are four ways to answer, all from a forest that is built already:

- `interval = "oob"` adds the quantiles of the out-of-bag errors to the prediction (Zhang et al., 2020). This is the simplest, and all ranges have the same width.
- `interval = "local"` does the same with the errors of similar homes only (Lu and Hardin, 2021). An error counts more, the more often its home was out of bag in the same leaf as the new one. So each home has a range of its own width, which also moves up or down where the forest is mostly too low or too high.
- `interval = "conformal"` compares the predictions for a home with those that the trees make for each home that they have not seen (Kim, Xu and Barber, 2020). It has a guarantee that does not depend on the distribution of the data, and suits few observations. For a classification it gives a set of classes: more than one if the forest is not sure.
- `type = "quantiles"` takes the quantiles of the prices of the homes that share leaves with the new one (Meinshausen, 2006). These ranges are wider where the prices vary more.

<!-- only r -->
```{r intervals}
forest = YARF(X, homes$price, num_trees = 500, seed = 1, verbose = FALSE)
quantiles = predict(forest, new, type = "quantiles", quantiles = c(0.05, 0.95))
ranges = list(oob = predict(forest, new, interval = "oob", level = 0.9),
  local = predict(forest, new, interval = "local", level = 0.9),
  conformal = predict(forest, new, interval = "conformal", level = 0.9),
  quantiles = cbind(lwr = quantiles[, 1], upr = quantiles[, 2]))
round(ranges$oob[1:3, ])
round(ranges$local[1:3, ])

large = new$size > 120
t(sapply(ranges, function(range) {
  inside = new_homes$price >= range[, "lwr"] & new_homes$price <= range[, "upr"]
  width = range[, "upr"] - range[, "lwr"]
  round(c(inside = mean(inside), inside_large_homes = mean(inside[large]), width = mean(width), width_large_homes = mean(width[large])), 2)
}))
```
<!-- end only -->

All were asked for 90%. The ranges from all out-of-bag errors and the conformal ones hold it on average over all homes, but not for each kind of home: the prices of large homes are harder to tell, and only 84% of them are inside. The local ranges are wider for these homes and hold 91% of them, and they are a little narrower on average than the first ones. The quantiles hold the large homes too, but are much wider than needed, as homes that share a leaf do not all have the same mean price.

**This is not so for all data.** The local ranges have no guarantee. The trees look for differences of the mean price, so if the noise depends on something that the mean does not depend on, similar homes are not similar in their noise, and the ranges do not find it. They also need enough similar homes: there is a warning if some rows have too few. In [a benchmark](https://github.com/kapelner/YARF/tree/master/benchmarking/local_errors) on 15 simulated and real data sets, they were better than `interval = "oob"` on ten, counting both the width and the misses, and 1 to 2% worse on two where there was little to learn. So which one?

- `"local"` if the errors may differ between observations, as here.
- `"oob"` if there is much noise that is the same everywhere, or if one width for all is wanted.
- `"conformal"` for few observations, if a guarantee is needed, for observations that belong together, and for sets of classes.
- The quantiles if the whole distribution matters, not only a range.

The same errors tell how good each prediction is. `type = "local_error"` gives the `bias`, by how much the predictions for similar homes are too high on average, and `mse`, the mean of their squared errors:

<!-- only r -->
```{r local-error}
errors = predict(forest, new, type = "local_error")
round(errors[1:3, ], 1)

wrong = errors[, "fit"] - new_homes$price         # what the agency learns a year later
kind = ifelse(large, "large homes", "other homes")
root_mean = function(squares) sqrt(tapply(squares, kind, mean))
round(cbind(bias = tapply(errors[, "bias"], kind, mean), real_bias = tapply(wrong, kind, mean),
  error = root_mean(errors[, "mse"]), real_error = root_mean(wrong^2)), 1)
round(c(fit = sqrt(mean(wrong^2)), without_bias = sqrt(mean((wrong - errors[, "bias"])^2))), 1)
```
<!-- end only -->

The forest knows that it errs more for large homes, and that it makes them too cheap. But it finds only a part of this: their real error is 66 and not 55, and their real bias -19 and not -12. Without the bias, the predictions are better here, with an error of 39 instead of 44. In the benchmark, this was so on 13 of the 15 data sets, but it was worse for pure noise. So try it with new data, not with the homes that the forest was built from: these are similar to themselves, so their own errors count too much.

Both are for regressions only.

What is a price that only one home in a hundred, or in a thousand, would exceed? Few or none of the similar homes were that expensive, so their prices alone cannot tell. `type = "extreme"` takes those above a high quantile, fits a curve to them for each home, and follows it beyond the data (Gnecco et al., 2024). As the town is simulated, we know the truth:

<!-- only r -->
```{r extreme}
rare = c(0.99, 0.999)
truth = sapply(rare, function(level) value(new_homes) + 20 * qnorm(1 - (1 - level) / (1 - damp)))     # hardly a damp home is so expensive
distance = function(type) sqrt(colMeans((predict(forest, new, type = type, quantiles = rare) - truth)^2))
round(rbind(quantiles = distance("quantiles"), extreme = distance("extreme")))
```
<!-- end only -->

The curves are less than half as far from the truth as the quantiles, but still far. Nothing in the data tells whether a curve goes on beyond them, so take such numbers as a rough idea.{{r:  The help of `predict()` says when something simpler is better.}}

An aggregation of your own can give ranges too: see [Another aggregation](#another-aggregation-price-ranges-instead-of-prices).

## Honest trees
<!-- part honest -->

An ordinary tree uses each price twice: to choose its splits and to predict in its leaves. So it splits off a lucky sale because it was lucky, and then predicts that luck for others. With `honest = TRUE`, one half of the sample of a tree chooses the splits, and the other half estimates the leaves (Wager and Athey, 2018). The samples are then drawn without replacement, by default half of the observations.

Suppose that each buyer leaves a tip, and that one in twenty leaves 20 more, by pure luck. The mean tip is 1 for every home, whatever its features:

<!-- only r -->
```{r honest}
set.seed(2)
tip = rnorm(1000) + ifelse(runif(1000) < 0.05, 20, 0)
tips = function(...) {
  predicted = predict(YARF(X, tip, num_trees = 500, mtry = "all", seed = 1, verbose = FALSE, ...), new)
  c(error = sqrt(mean((predicted - 1)^2)), highest = max(predicted))
}
round(rbind(usual = tips(), same_samples = tips(replace = FALSE, sample_fraction = 0.5), honest = tips(honest = TRUE)), 2)
```
<!-- end only -->

The usual forest believes that some homes bring large tips. The honest one comes much closer to the truth, and this is not because of its smaller samples, as the second row shows.

**Honest trees are not for the best predictions.** Each tree has only a quarter of the homes for its splits and a quarter for its leaves. Where the features do matter, as for the prices, this costs more than it gains:

<!-- only r -->
```{r honest-prices}
prices = function(...) rmse(YARF(X, homes$price, num_trees = 500, mtry = "all", seed = 1, verbose = FALSE, ...))
c(usual = prices(), honest = prices(honest = TRUE))
```
<!-- end only -->

So use them if the true mean itself is the question, above all with outliers or much noise. Nor do they turn two standard errors into a confidence interval by themselves: the bias of leaves that are too wide remains. Everything that reads the leaves uses the estimating half, such as probabilities, quantiles, SHAP values and importance. So do functions of your own for the leaves, without a change.

## What does staging add to the price?
<!-- part causal -->

All questions so far were about prices. This one is about a *change*: furniture for the visitors costs money, so how much more does a home bring if it is staged? No home shows this, as each was sold either with or without. The agency staged every other home, by the toss of a coin, which makes the two halves comparable.

`YARF_causal()` fits a causal forest (Athey et al., 2019). Two forests first take out what the features say about the price and about who was staged. A third one, with honest trees, then looks for homes for which the staging makes another difference than for others. Nobody has to tell it which ones. As the coin is known, so is the `propensity`:

<!-- only r -->
```{r causal}
features = subset(X, select = -staged)
effects = YARF_causal(features, homes$price, homes$staged, propensity = 0.5, seed = 1, verbose = FALSE)
effects
```
<!-- end only -->

On average, staging adds about 14 (thousand), and the interval says that it could be 9 to 20. Is it the same for all homes? A causal forest always finds some differences, so there is a test. It fits forests to a part of the homes, and looks whether the homes for which they promise more do gain more among those that they have not seen:

<!-- only r -->
```{r causal-test}
YARF_heterogeneity(effects, c("size", "rooms", "distance"))
small = effects$effects_oob[homes$size < 80]
c(under_80_square_meters = mean(small), larger = mean(effects$effects_oob[homes$size >= 80]))
predict(effects, new[1:3, ], se = TRUE)
```
<!-- end only -->

The true effects in our simulation are 40 for homes under 80 square meters, and 5 for the others. The forest found which homes gain most, but draws both groups towards each other, as every causal forest does. `YARF_average_effect()` has the average alone, with its confidence interval, also for a part of the homes: `target = "treated"` is for the staged ones only. That interval can be trusted more than a standard error of a single effect, which leaves out that forests draw the effects towards each other.

**Without a coin** it is harder. If agents had staged the homes they had most hopes for, the features must tell all that the agents looked at. The second forest then estimates who was staged, and the output shows whether similar homes are in both groups. [Further down](#another-split-function-which-homes-gain-from-staging), functions of your own answer the same question.

## Understanding a forest
<!-- part understanding -->

### Which variables does it use?

<!-- only r -->
```{r counts}
fit = YARF(X, homes$price, num_trees = 200, seed = 1, verbose = FALSE)
head(sort(query_variable_counts(fit), decreasing = TRUE), 5)
round(head(sort(query_variable_proportions_across_trees(fit), decreasing = TRUE), 5), 2)
```
<!-- end only -->

Counts say what a forest uses, not what matters: the photos are split often, only because they have many values and so offer many splits. They have nothing to do with the price. (A factor has a feature for each of its levels.) Two variables of which one is often split below the other *may* interact. Shallow trees show this best:

<!-- only r -->
```{r interactions}
shallow = YARF(X, homes$price, num_trees = 200, mtry = "all", max_leaves = 5, seed = 1, verbose = FALSE)
pairs = first_order_interaction_investigator(shallow, plot = FALSE, only_non_self_interactions = TRUE, num_var_plot = 4)
pairs$sorted_counts
```
<!-- end only -->

This is right: a square meter costs more in the center than in the suburbs.

{{interactions}} looks for sets of any size that often share a path in the trees, and tells how *stable* each is: in what share of forests for other samples of the homes it is found (iterative random forests: Basu et al., 2018).

<!-- only r -->
```{r stable-interactions}
print(YARF_interactions(shallow, seed = 1), num_rows = 4)
```
<!-- end only -->

A stable set is a hint, not a proof. Variables whose effects only add up share paths too, if they matter much.

### How much does each variable matter?

{{importance}} permutes one variable after the other among the homes and tells how much the error of the forest rises. The error is out of bag, and the forest is not built again. The rise is in the units of the squared error, so its root is in thousand dollars.

<!-- only r -->
```{r permutation-importance, fig.width=7, fig.height=3.5, fig.alt="Bars for the importance of the nine variables with lines for their standard errors: long ones for the area and the size, a short one for the rooms, and nearly none for the others."}
importance = YARF_importance(fit, num_subsamples = 50)
print(importance, num_rows = 9)
sqrt(importance$table$importance[1:3])
plot(importance)
```
<!-- end only -->

The area and the size matter by far the most, and the photos do not matter, as we know that they should not: their importance is well within its standard error. The standard errors come from 50 forests on parts of the data, and tell how much the importance would change with other homes from the same town. In the plot, a line goes two of them to each side. The rooms are a warning: our formula for the price does not have them. But they stand in for the size, as large homes have many of them, and a forest that knows both uses both. Permuting also makes homes that cannot exist, such as 40 square meters with eight rooms, and the errors for these count too. If variables belong together, permute them together:

<!-- only r -->
```{r importance-groups}
YARF_importance(fit, covariates = list(space = c("size", "rooms"), place = c("area", "distance"), age = c("built", "energy")))
```
<!-- end only -->

#### Other kinds of importance

The *decrease in impurity*, or Gini importance, is what most packages show: how much the splits on a variable lower the squared error, or the Gini impurity of the classes. It comes for free with the trees, but it is measured on the homes that the splits were chosen for. So even a variable that tells nothing looks important, the more so the more values it has. The type `"impurity_oob"` measures the same on the homes that are out of bag (Li et al., 2019), where splits on noise are as often wrong as right.

<!-- only r -->
```{r importance-types}
of_type = function(type) with(YARF_importance(fit, type = type)$table, setNames(importance, name)[names(fit$X)])
signif(sapply(c("impurity", "impurity_oob", "permutation", "conditional", "sobol"), of_type), 2)
```
<!-- end only -->

By the usual impurity, the number of photos is as important as other variables that tell something. Out of bag, it is not. All are in the units of the squared error, but they answer different questions: the impurity tells how much of the variance the splits on a variable explain, and the permutation how much worse the predictions get if the variable tells nothing any more.

The last two are for correlated variables. The type `"conditional"` permutes a variable only among homes that are alike in the variables that go with it, so that no large home gets one room (Strobl et al., 2008). The type `"sobol"` asks what the forest loses without the variable if it may use all others: its trees ignore the splits on it (Bénard et al., 2022). The rooms are the case for it. They look important to the first three, but they tell only what the size tells better, so without them the forest is as good. It is nearly what we would get by building the forest again without the variable.

There is one more type, `"mdi_plus"`, for small and noisy data (Agarwal et al., 2023). It sees a tree as a regression on its splits, and measures what each variable explains in a better regression. It ranks useful variables above useless ones more reliably, but takes long for thousands of observations.

<!-- only r -->
### More pictures

`plot(fit)` shows the out-of-bag predictions and residuals of a regression, or the confusion matrix of a classification. `plot_split_values(fit, "size")` shows where the trees split a variable, `plot_first_depths(fit)` how early they split each, and `plot_importance_matrix(fit)` the importance together with the
pairs that are split below one another. `plot_boundaries()` draws the predictions for two variables, with all others at their median or most frequent level, and the homes with their prices on top:

```{r boundaries, fig.width=7, fig.height=3.5, fig.alt="The predicted price as a color, over the size and the distance to the center: it rises with the size, and a little towards the center."}
plot_boundaries(fit, c("size", "distance"), num_cells = 40, num_points = 200)
```
<!-- end only -->

### What moved a prediction?

SHAP values divide each prediction up among the features (Lundberg et al., 2020): how much more or less is this home worth than the average one, and why? The average, the baseline, and the values add up to the prediction.

<!-- only r -->
```{r shap}
shap = predict(fit, new[1:3, ], type = "shap")
round(cbind(baseline = attr(shap, "baseline"), shap, prediction = predict(fit, new[1:3, ])))
new[1:3, ]
```
<!-- end only -->

With `type = "mdi_plus"`, the values come from the regressions of [MDI+](#other-kinds-of-importance) instead (Liang et al., 2026). They have the same form, but add up to what these regressions predict, not to the prediction of the forest. They can rank the variables better where effects are linear, variables are correlated and there is little noise. The time depends on the number of leaves and hardly on that of the homes, so this forest has larger leaves and fewer trees:

<!-- only r -->
```{r local-mdi-plus}
larger = YARF(X, homes$price, num_trees = 100, mtry = "all", min_leaf_size = 10, seed = 1, verbose = FALSE)
local = predict(larger, new[1:3, ], type = "mdi_plus")
baseline = attr(local, "baseline")
round(cbind(baseline, local, sum = baseline + rowSums(local), forest = predict(larger, new[1:3, ])))
```
<!-- end only -->

Both methods agree on what matters most: the area for the first and the third home, and the size for the second. The last two columns are close, but not the same.

### Does a variable matter?

{{importance_test}} answers this with a permutation test. It shuffles the variable, builds the forest again, and repeats this. If the variable matters, the real forest beats nearly all of the shuffled ones. Several variables can be shuffled as one block, and without any the test is about all of them together.

<!-- only r -->
```{r importance, fig.width=8, fig.height=3.2, fig.alt="A histogram of the R squared of forests with shuffled distance and garden, all below that of the real forest, a blue line."}
cov_importance_test(fit, c("distance", "garden"), num_permutation_samples = 100)
cov_importance_test(fit, "photos", num_permutation_samples = 100, plot = FALSE)
cov_importance_test(fit, "photos", method = "exchange")
```
<!-- end only -->

The first $p$-value is the smallest that 100 permutations can give. It says that the distance and the garden help to predict, not by how much: how far the blue line is from most of the histogram shows that. The photos do not help, in spite of all their splits.

The last test needs two small forests instead of a hundred large ones, one with the real photos and one with shuffled ones. If the photos do not matter, their trees can be exchanged without making a difference (Coleman et al., 2019). With hundreds of variables, the method `"negative"` tests all of them at once.

### Which variables matter at all?

{{select}} compares each variable with *shadows*, copies of all variables whose rows are shuffled (Boruta: Kursa and Rudnicki, 2010). It builds one forest after the other, each with new shadows. A variable that beats all shadows significantly more often than by chance is confirmed, and one that does so less often is rejected. The method is that of the R package Boruta, but the forests are those of your model, and importance is how much the error of the whole forest rises, not a Z-score over the trees. So the two can disagree about weak variables.

<!-- only r -->
```{r select}
YARF_select(fit, type = "impurity_oob", max_rounds = 50)
```
<!-- end only -->

It looks for *all* variables that are related to the price, so it also keeps those that only stand in for others. Do not judge a forest with the confirmed variables by its out-of-bag error: the same homes have chosen them.

### Can a person read it?

{{rules}} replaces the forest by a few rules (SIRUS: Bénard et al., 2021). It keeps the rules that are in most trees of a forest of small trees, and chooses how many by cross-validation, so that they predict well and are nearly the same for other samples of the homes.

<!-- only r -->
```{r rules}
rules = YARF_rules(fit, max_rules = 8)
rules
```
<!-- end only -->

The prediction for a home is the constant plus, for each rule, its weight times the value after `then` or `else`. So it can be worked out by hand, and is less exact than that of the forest. `predict()` does it for you.

### Is a simpler model enough?

{{fit_test}} builds a forest for the residuals of *your* model and tests whether anything is left that the covariates predict. If the $p$-value is small, your model misses something.

<!-- only r -->
```{r model-fit}
known = subset(X, select = -energy)               # a linear model cannot use missing values
linear = lm(homes$price ~ ., known)
summary(linear)$r.squared
model_fit_test(known, homes$price, linear, num_permutation_samples = 100, plot = FALSE,
  num_trees = 100, seed = 1, verbose = FALSE)
```
<!-- end only -->

The linear model explains a lot, but it leaves something out: that the price of a square meter depends on the area.

### Looking at trees and nodes

{{illustrate}} draws trees into image files. A line of your own can be added to each node: see [After the fit](#after-the-fit). The nodes are also there as data: {{nodes}} gives, for each observation and tree, the leaf, and from it the way up to the root and the training observations in it.

<!-- only r -->
The drawings can say more: `color_by = "prediction"` colors the nodes, `branch_width` makes branches as wide as their share of the homes, `observation = 1` marks the way of the first home, and `show_data = TRUE` puts a small plot of the homes into each node. With `file_format = "html"`, a tree becomes a page that can be zoomed, folded and asked about its nodes, and needs no internet.
<!-- end only -->

<!-- only r -->
```{r nodes}
sizes = get_tree_num_nodes_leaves_max_depths(fit)
c(leaves = median(sizes$num_leaves), depth = median(sizes$max_depths))

larger_leaves = YARF(X, homes$price, num_trees = 200, mtry = 6, nodesize = 20, seed = 1, verbose = FALSE)
leaf = prediction_nodes(larger_leaves, X[1, ])[[1]][[1]]    # the first home in the first tree
c(leaf$location, leaf$size)
unique(leaf$indices)                              # the homes that share its leaf
```
<!-- end only -->

### Which observations are alike?

Two homes are alike, for the forest, if they often share a leaf. The proportion of trees where they do is their *proximity* (Shi and Horvath, 2006).

<!-- only r -->
```{r proximity}
# the homes that are most like the first one: what an agent would call the comparables
raw = compute_raw_proximity_info(larger_leaves, X[1, ], X[-1, ], verbose = FALSE)
raw[[1]][[1]][[1]]$shared_node_location       # where it parts from the second home in the first tree ("P" is the root)
average = tree_average_proximity_info(raw)
others = cbind(homes[-1, c("size", "rooms", "built", "area", "price")], proximity = sapply(average[[1]], function(pair) pair$same_node))
rbind(this_home = cbind(homes[1, names(others)[1:5]], proximity = 1), head(others[order(-others$proximity), ], 4))
```

`proximity_info()` gives the way of each observation through each tree, with a value for every node on it, for proximities of your own.

`YARF_proximity()` gives all proximities at once, as a matrix. With `type = "gap"`, a row tells how much each home of the training data counts for a prediction (Rhodes et al., 2023), so the average price with these weights is the prediction:

```{r proximity-matrix}
gap = YARF_proximity(larger_leaves, new[1, ], type = "gap")
c(weighted = sum(gap * homes$price), predicted = predict(larger_leaves, new[1, ]))
```

`YARF_outliers()` finds the observations that are unlike all others, and `YARF_map()` gives each a place on a map, where those that are alike are neighbors:

```{r outliers}
homes[head(order(YARF_outliers(larger_leaves), decreasing = TRUE), 3), c("size", "rooms", "built", "area", "price")]
map = YARF_map(larger_leaves)
head(map$points, 3)
```
<!-- end only -->

## Homes that are unlike all others
<!-- part isolation -->

Some records are wrong, and nobody has marked them. `YARF_isolation()` needs no response: its trees divide small samples of the homes at random, and a home that is soon alone is unlike the others (Liu et al., 2008). Let us spoil five homes, and look for them:

<!-- only r -->
```{r isolation}
records = X
wrong = c(100, 300, 500, 700, 900)
records$size[wrong] = 10 * records$size[wrong]    # one digit too many
fit = YARF_isolation(records, seed = 1, verbose = FALSE)
rank(-fit$score_oob)[wrong]                       # the places of the five: 1 stands out most
numbers = records[, c("size", "rooms", "built", "distance", "photos")]
rank(-mahalanobis(numbers, colMeans(numbers), cov(numbers)))[wrong]  # the same for a simple distance
round(predict(fit, new[1:3, ]), 2)                # new homes: near 1 is an outlier, usual is 0.5 or less
```
<!-- end only -->

All five are among the 5% of the homes that stand out most. But here a simple distance does better: a random split looks at one of nine features, and only one of them is wrong. So compare the two. In [a benchmark](https://github.com/kapelner/YARF/tree/master/benchmarking/isolation), neither was better on the whole. No score says how many homes are wrong: it puts them in an order, for somebody to look at.

## Saving, copying and reproducing
<!-- part saving -->

{{export}} writes everything about a model to one file: data, settings, trees and the text of your functions. The file does not depend on {{lang}}, so another language can read it.

<!-- only r -->
```{r saving}
fit = YARF(X, homes$price, num_trees = 100, seed = 1, verbose = FALSE)
file = tempfile(fileext = ".yarf")
YARF_export(fit, file)
again = YARF_import(file)
identical(predict(again, new), predict(fit, new))
```

The usual `saveRDS()` and `save()` work after `YARF_serialize(fit)`, or with `YARF(..., serialize = TRUE)`: the trees live in C++, and this puts a copy of them into the R object.

`yarf_duplicate()` builds a model again with the same settings, samples and functions, if you like for other data. Here the information in one variable is taken away:

```{r duplicate}
shuffled = X
set.seed(1)
shuffled$size = sample(shuffled$size)
c(original = fit$rmse_oob, shuffled = yarf_duplicate(fit, X = shuffled)$rmse_oob)
```
<!-- end only -->

If a file has functions of a model, they are only run if you say {{allow_functions}}. C++ code can do anything that you can, so say it only for files that you trust.

### Speed

{{set_cores}} says how many cores are used, for building, predicting and everything else. {{build_info}} tells how the package was compiled. If you install it from source for one computer only, the environment variable `YARF_PORTABLE=0` tunes it to that computer.

<!-- only r -->
```{r build-info}
YARF_build_info()$kernels
```
<!-- end only -->

# Functions of your own

## How it works

Write the function with the name and arguments of the table above, as text or in a file, and pass it to the argument for that step. A file may hold several functions: give its path to each of the arguments. This vignette does so, and each file is shown in full.

| | C++ | JavaScript |
|---|---|---|
| Give it as | code, or a file `.cpp`, `.cc`, `.cxx`, `.h`, `.hpp` | {{js_mark}}, with code or a file `.js`, `.mjs` |
| Needs | a C++ compiler | nothing |
| Speed | that of the built-in steps | about the same for steps done once for each node, but about 20 times slower for the cost of every possible split |
| First use | some seconds to compile, and the result is kept for later sessions | at once |
| Can reach | anything that you can | only what YARF hands to it |

A good way to work is to try an idea in JavaScript on few trees, and to write it in C++ if it becomes slow. One model can have both.

What a function gets is a `node`: its responses `node.node_ys()`, features `node.node_Xs_by_feature(j)`, `node.node_X_others()` for further columns that trees never split on{{r:  (the argument `Xother`)}}, `node.weights()`, `node.nodeSize()`, `node.depth`, `node.parent`, random numbers `node.rng()`, and more. {{r: `?YARF_custom_functions` lists all of it.}} Features, rows and trees are counted from 0, and classes from 1. In both languages, the names are the same. The functions run on several threads at once, so they must not change global variables.

The examples here combine several functions to answer one question. For one function at a time, and what each gains over the default, see the vignette [Custom Functions](custom-functions.html).

In what follows, every model is built twice, once with each language, and the output checks that both give the same predictions. The numbers are the same on every system. Only `log()`, `exp()` and the like come from the system, and may differ in the last digit.

## A cost of your own: what should we offer?
<!-- part offer -->

*`cost_single_node_calc_script`, `node_assign_script`, `oob_cost_calculation_script`, `shared_scripts`*

The agency also buys homes itself, to sell them again. If it offers less than the price, somebody else gets the home, and it loses a little business. If it offers more, it has paid too much, which hurts three times as much. The mean price is the wrong offer then: the best one is the 25th percentile, and the forest should look for homes that are alike *in this cost*. The cost of one offer is shared by the split function and the out-of-bag error:

<!-- custom offer_shared offer -->

<!-- only r -->
```{r offer-fit}
usual = YARF(X, homes$price, num_trees = 200, nodesize = 20, seed = 1, verbose = FALSE)
offers = function(shared, file) YARF(X, homes$price, num_trees = 200, nodesize = 20, seed = 1, verbose = FALSE,
  shared_scripts = shared, cost_single_node_calc_script = file, node_assign_script = file, oob_cost_calculation_script = file)
in_cpp = offers("offer_shared.cpp", "offer.cpp")
in_js = offers(js("offer_shared.js"), js("offer.js"))
in_cpp

# what the offers for the homes of the next year would cost, on average
cost = function(offer, price) mean(ifelse(offer > price, 3 * (offer - price), price - offer))
round(c(usual_forest = cost(predict(usual, new), new_homes$price), offer_forest = cost(predict(in_cpp, new), new_homes$price)), 1)
all.equal(predict(in_cpp, new), predict(in_js, new))
```
<!-- end only -->

The out-of-bag cost is now in the agency's own money. `cost_single_node_calc_script` should return a total over the observations of the node, not a mean, as the costs of the two daughters are added up.

## Another aggregation: price ranges instead of prices
<!-- part ranges -->

*`aggregation_script`*

A seller wants to hear a range, not a number. A quantile regression forest (Meinshausen, 2006) looks at the *training observations* that share leaves with the new home. Each gets a weight, `query.weights()`, and the quantiles are those of the training prices with these weights. The trees themselves are the usual ones.{{r:  `predict()` has this built in, with `type = "quantiles"`. It is a good example of a function of your own:}}

<!-- custom price_range -->

<!-- only r -->
```{r ranges-fit}
in_cpp = YARF(X, homes$price, num_trees = 500, nodesize = 10, seed = 1, verbose = FALSE, aggregation_script = "price_range.cpp")
range = predict(in_cpp, new)                      # a matrix with a column for each quantile
colnames(range) = c("low", "median", "high")
cbind(round(range[1:4, ]), price = new_homes$price[1:4])
mean(new_homes$price >= range[, "low"] & new_homes$price <= range[, "high"])

in_js = YARF(X, homes$price, num_trees = 500, nodesize = 10, seed = 1, verbose = FALSE)
YARF_set_aggregation_method(in_js, js("price_range.js"))
all.equal(predict(in_cpp, new), predict(in_js, new))
```
<!-- end only -->

The ranges are made to hold 80% of the prices. They hold more, so they are on the safe side here. Note the last lines: {{set_aggregation}} changes the aggregation of a forest that is built already.

## Another split function: which homes gain from staging?
<!-- part staging -->

*`cost_both_children_calc_script`, `choose_split_script`, `other_indices`, `Xother`*

Furniture for the visitors costs money. The agency staged every other home, by the toss of a coin. The question is not which homes are expensive, but for which the *difference* between staged and not is large. No home shows this difference, so there is nothing to compute a squared error with. But a split can be scored by how far apart the effects in its two daughters are.

Two more things are needed. The price depends on much else, which would drown the effect. So a first forest predicts the price without knowing about the staging, and we look at what it leaves over, out of bag. And if the same homes choose the splits and estimate the effects, the leaves with the largest effects are those with the luckiest noise. *[Honest](#honest-trees)* trees (Wager and Athey, 2018) use one half of a sample for the splits and the other half, the `other_indices`, for the leaves.

<!-- custom staging -->

<!-- only r -->
```{r staging-fit}
features = subset(X, select = -staged)
first = YARF(features, homes$price, num_trees = 500, seed = 1, verbose = FALSE)
left_over = homes$price - first$y_oob

set.seed(1)
samples = lapply(1:200, function(t) sample(1000, 700))
arguments = list(X = features, y = left_over, Xother = homes["staged"], num_trees = 200, mtry = 4, seed = 1, verbose = FALSE,
  bootstrap_indices = lapply(samples, function(rows) rows[1:350]),
  other_indices = lapply(samples, function(rows) rows[351:700]), calculate_oob_error = FALSE)
in_cpp = do.call(YARF, c(arguments, cost_both_children_calc_script = "staging.cpp",
  choose_split_script = "staging.cpp", node_assign_script = "staging.cpp"))
effect = predict(in_cpp, features)
round(tapply(effect, ifelse(homes$size < 80, "under 80 square meters", "larger"), mean))

# what does the first split of each tree use?
first_split = sapply(prediction_nodes(in_cpp, features[1, ])[[1]], function(node) {
  while (!is.null(node$parent)) node = node$parent
  node$split_attribute
})
head(sort(table(in_cpp$training_data_features[first_split]), decreasing = TRUE), 3)

in_js = do.call(YARF, c(arguments, cost_both_children_calc_script = js("staging.js"),
  choose_split_script = js("staging.js"), node_assign_script = js("staging.js")))
all.equal(effect, predict(in_js, features))
```
<!-- end only -->

{{r: This is how close both come to the truth, next to `YARF_causal()` with the same homes:}}

<!-- only r -->
```{r staging-compare}
truth = ifelse(homes$size < 80, 40, 5)
built_in = YARF_causal(features, homes$price, homes$staged, propensity = 0.5, seed = 1, verbose = FALSE)
c(by_hand = sqrt(mean((effect - truth)^2)), YARF_causal = sqrt(mean((built_in$effects_oob - truth)^2)))
```
<!-- end only -->

The true effects are 40 for homes under 80 square meters and 5 for the others. The forest was never told that the size matters for this, but uses it most often for the first split. The averages are pulled towards each other, as leaves near the cutoff mix both kinds of homes, and only one split in three may use the size.

## Curves instead of numbers: how long until it is sold?
<!-- part weeks -->

*`cost_both_children_calc_script`, `choose_split_script`, `node_assign_script` with several numbers, `output_names`*

Some homes found no buyer before their seller gave up or our records ended. They are *censored*: we only know that it takes at least so long. Leaving them out would make the town look faster than it is. A random survival forest (Ishwaran et al., 2008) splits where the log-rank test finds the largest difference between the times on both sides, and each leaf predicts a Kaplan-Meier curve.

<!-- custom time_to_sell -->

<!-- only r -->
```{r weeks-fit}
mean(homes$sold)                                  # the others are censored
arguments = list(X = X, y = homes$weeks, Xother = homes["sold"], num_trees = 100, mtry = 4, nodesize = 80,
  output_names = c("4 weeks", "13 weeks", "26 weeks"), seed = 1, verbose = FALSE)
in_cpp = do.call(YARF, c(arguments, cost_both_children_calc_script = "time_to_sell.cpp",
  choose_split_script = "time_to_sell.cpp", node_assign_script = "time_to_sell.cpp"))
three = X[c(1, 1, 1), ]                           # one home in three places
three$area[] = c("center", "suburb", "suburb")
three$distance = c(0.5, 0.5, 6)
cbind(three[, c("area", "distance")], round(predict(in_cpp, three), 2))
round(exp(-pace(three) %o% c(4, 13, 26)), 2)      # the truth

in_js = do.call(YARF, c(arguments, cost_both_children_calc_script = js("time_to_sell.js"),
  choose_split_script = js("time_to_sell.js"), node_assign_script = js("time_to_sell.js")))
all.equal(predict(in_cpp, new), predict(in_js, new))
```
<!-- end only -->

The numbers are the shares of homes that are still for sale. If the leaves return several numbers, predictions are a matrix with a column for each.

## Two outcomes at once: price and rent
<!-- part rent -->

*`cost_single_node_calc_script`, `node_assign_script`, and `oob_cost_calculation_script` with the row and the data*

Sell it or let it? One forest for both the price and the rent finds homes that are alike in both, so that the two numbers come from the same comparable homes. The second outcome comes in `Xother`, where functions can see it but trees cannot split on it.

<!-- custom price_and_rent -->

<!-- only r -->
```{r rent-fit}
arguments = list(X = X, y = homes$price, Xother = homes["rent"], num_trees = 50, nodesize = 20,
  output_names = c("price", "rent"), seed = 1, verbose = FALSE)
in_cpp = do.call(YARF, c(arguments, cost_single_node_calc_script = "price_and_rent.cpp", node_assign_script = "price_and_rent.cpp",
  oob_cost_calculation_script = "price_and_rent.cpp"))
both = predict(in_cpp, new)
head(cbind(round(both), new_homes[, c("price", "rent")]), 3)
in_cpp$y_oob_average_cost
c(price = cor(both[, 1], new_homes$price)^2, rent = cor(both[, 2], new_homes$rent)^2)

in_js = do.call(YARF, c(arguments, cost_single_node_calc_script = js("price_and_rent.js"), node_assign_script = js("price_and_rent.js"),
  oob_cost_calculation_script = js("price_and_rent.js")))
all.equal(predict(in_cpp, new), predict(in_js, new))
```
<!-- end only -->

## Lines in the leaves: the price of a square meter
<!-- part meter -->

*`cost_single_node_calc_script`, `node_assign_script`, `leaf_predict_script`*

The larger a home, the more it costs, in a straight line. How steep the line is depends on the area: this is the price of a square meter. A tree has to draw this line as a staircase, and for a home that is larger than all that it has seen, it is flat. So let each leaf keep a line instead of a mean: `assignYhatToNode` fits it and stores it with the node, and `predictAtLeaf` uses it for each observation.

The split function should know about this. The usual one looks for daughters whose *means* fit well, and so spends its splits on the size. This one looks for daughters where a *line* fits well, and so can split on what changes the line, such as the area.

<!-- custom price_per_meter -->

<!-- only r -->
```{r meter-fit}
usual = YARF(X, homes$price, num_trees = 200, mtry = 6, seed = 1, verbose = FALSE)
lines = function(file) YARF(X, homes$price, num_trees = 50, mtry = 6, nodesize = 40, seed = 1, verbose = FALSE,
  cost_single_node_calc_script = file, node_assign_script = file, leaf_predict_script = file)
in_cpp = lines("price_per_meter.cpp")
in_js = lines(js("price_per_meter.js"))
c(means = rmse(usual), lines = rmse(in_cpp))

max(homes$size)
villa = data.frame(size = 300, rooms = 10, built = 2010, distance = 1, energy = 80, garden = 1, photos = 20, staged = 0,
  area = factor("center", levels(homes$area)))    # larger than all homes that were sold
round(c(means = predict(usual, villa), lines = predict(in_cpp, villa), truth = value(villa)))
all.equal(predict(in_cpp, new), predict(in_js, new))
```
<!-- end only -->

With fewer trees and larger leaves, the lines are far better. Whether such a split function pays off in general is the question of [the bakeoff](#a-bakeoff-of-split-functions).

## Splits of another form: space per room
<!-- part space -->

*`split_candidates_script`, `split_direction_script`, `mtry = 0`*

Which homes go above the asking price? Buyers love large rooms. This is not about the size or the number of rooms, but about their ratio. A tree that splits on one of them at a time has to approximate the slanted border with many small steps. With `trySplits`, YARF also tries splits on the ratio, and they compete with the usual ones. `goesRight` says on which side an observation belongs, in training and in prediction. (With `mtry = 0`, only your own splits are tried.)

<!-- custom space_per_room -->

<!-- only r -->
```{r space-fit}
arguments = list(X = X, y = homes$above, num_trees = 300, nodesize = 10, seed = 1, verbose = FALSE)
usual = do.call(YARF, arguments)
in_cpp = do.call(YARF, c(arguments, split_candidates_script = "space_per_room.cpp", split_direction_script = "space_per_room.cpp"))
in_js = do.call(YARF, c(arguments, split_candidates_script = js("space_per_room.js"), split_direction_script = js("space_per_room.js")))
wrong = function(model) mean(predict(model, new) != new_homes$above)
true_border = ifelse(new$size / new$rooms > 32, "above", "below")
round(c(usual_splits = wrong(usual), with_ratios = wrong(in_cpp), true_border = mean(true_border != new_homes$above)), 3)
all.equal(predict(in_cpp, new), predict(in_js, new))
```
<!-- end only -->

`true_border` is the error of someone who knows the chances of each home and still cannot foresee its luck. The ratios close most of the distance to it.

## What is tried, and where: an appraiser's rules
<!-- part appraiser -->

*`mtry_script`, `split_vals_script`, `make_node_to_leaf_script`, `missing_direction_script`, `after_node_birth_function_script`*

A bank wants the price too, but its appraisers have to defend every number. So the forest has to follow their rules:

- What anybody can see may always be used. The energy certificate costs money, so the trees should rely on it less. The photos and the staging are only a show, and must not count.
- Cutoffs should be those that appraisers use, such as 100 square meters or the year 1945, and not 97.5 or 1943.5.
- A leaf should not be split if it stands for fewer than 10 different homes.
- Who does not show the certificate has a reason, so a missing value belongs with the high ones.

<!-- custom appraiser -->

<!-- only r -->
```{r appraiser-fit}
rules = function(file) list(mtry_script = file, split_vals_script = file, make_node_to_leaf_script = file,
  missing_direction_script = file, after_node_birth_function_script = file)
arguments = list(X = X, y = homes$price, num_trees = 200, seed = 1, verbose = FALSE)
usual = do.call(YARF, arguments)
in_cpp = do.call(YARF, c(arguments, rules("appraiser.cpp")))
in_js = do.call(YARF, c(arguments, rules(js("appraiser.js"))))
c(usual = rmse(usual), with_rules = rmse(in_cpp))

# every cutoff that the forest uses for the year (column 3)
cutoffs = function(model) {
  nodes = unlist(lapply(prediction_nodes(model, X[1:20, ]), function(trees) lapply(trees, function(leaf) leaf$parent)), recursive = FALSE)
  sort(unique(unlist(lapply(nodes, function(node) if (isTRUE(node$split_attribute == 3)) node$split_value))))
}
cutoffs(in_cpp)
length(cutoffs(usual))
all.equal(predict(in_cpp, new), predict(in_js, new))
```
<!-- end only -->

The rules cost some accuracy, and every number can be explained. What `nodeAfterNodeBirth` stored with the nodes can be used by functions that run later. Here, only trees that put a home into a leaf where the prices are close to each other may predict:

<!-- only r -->
```{r appraiser-info}
round(predict_if(in_cpp, new[1:3, ], "bool predictIf(Node& leaf) { return leaf.other_info.at(\"sd\")[0] < 30; }"))
round(predict_if(in_js, new[1:3, ], js("function predictIf(leaf) { return leaf.get_other_info('sd')[0] < 30; }")))
```
<!-- end only -->

## The order of growth: short rules
<!-- part priority -->

*`split_priority_script`, `max_leaves`*

With `max_leaves`, a tree is a short list of rules, and the order in which nodes are split decides which ones. By default, the split that saves most comes first, which can give one long chain of conditions. If somebody has to read the rules, short ones are better. This priority halves what a split saves with each level:

<!-- custom short_rules -->

<!-- only r -->
```{r priority-fit}
arguments = list(X = X, y = homes$price, num_trees = 200, max_leaves = 12, seed = 1, verbose = FALSE)
usual = do.call(YARF, arguments)
in_cpp = do.call(YARF, c(arguments, split_priority_script = "short_rules.cpp"))
in_js = do.call(YARF, c(arguments, split_priority_script = js("short_rules.js")))
depth = function(model) mean(get_tree_num_nodes_leaves_max_depths(model)$max_depths)
rbind(usual = c(depth = depth(usual), rmse = rmse(usual)), short_rules = c(depth(in_cpp), rmse(in_cpp)))
all.equal(predict(in_cpp, new), predict(in_js, new))
```
<!-- end only -->

## Trees that learn from each other: boosting
<!-- part boosting -->

*`prepare_tree_script`, `trees_per_round`, `aggregation_script`*

The trees of a random forest do not know of each other. `prepareTree` is called before each tree is grown, when the trees before it are complete, and may change the responses, weights and samples of the new one. If each small tree is fitted to what the trees before it have left over, and the forest predicts the sum, this is gradient boosting (Friedman, 2001).

<!-- custom boosting -->

<!-- only r -->
```{r boosting-fit}
arguments = list(X = X, y = homes$price, num_trees = 200, max_leaves = 6, seed = 1, verbose = FALSE,
  bootstrap_indices = rep(list(1:1000), 200), calculate_oob_error = FALSE)    # each tree sees all, so nothing is out of bag
in_cpp = do.call(YARF, c(arguments, prepare_tree_script = "boosting.cpp", aggregation_script = "boosting.cpp"))
in_js = do.call(YARF, c(arguments, prepare_tree_script = js("boosting.js"), aggregation_script = js("boosting.js")))
averaged = do.call(YARF, arguments)
usual = YARF(X, homes$price, num_trees = 200, seed = 1, verbose = FALSE)
c(small_trees_averaged = rmse(averaged), small_trees_boosted = rmse(in_cpp), usual_forest = rmse(usual))
all.equal(predict(in_cpp, new), predict(in_js, new))
```
<!-- end only -->

The same small trees are of much more use when they build on each other. `trees_per_round` prepares several trees at once, which can then be built on several cores but cannot learn from each other.

## Enough trees
<!-- part patience -->

*`convergence_script`*

With {{until_convergence}}, your own rule can decide when to stop. This one has patience for 50 trees:

<!-- custom patience -->

<!-- only r -->
```{r patience-fit}
finish = function(rule) {
  model = YARF_wait(YARF(X, homes$price, fit_until_convergence = TRUE, convergence_script = rule, seed = 1, verbose = FALSE))
  c(trees = YARF_progress(model, console_message = FALSE)$num_trees_completed, rmse = model$rmse_oob)
}
rbind(in_cpp = finish("patience.cpp"), in_js = finish(js("patience.js")))
```
<!-- end only -->

## After the fit
<!-- part after -->

*`predict_if_script`, `prune_if_script`, `prox_single_node_calc_script`, `print_at_split_node_script`, `print_at_leaf_script`*

Some functions work on a forest that is built already. Here are five for the prices, all in one file:

<!-- custom after_the_fit -->

<!-- only r -->
```{r after-fit}
grow = function(...) YARF(X, homes$price, num_trees = 200, seed = 1, verbose = FALSE, ...)
fit = grow()

# only trees where the home is among at least 8 others
large_leaves = grow(nodesize = 20)
round(predict_if(large_leaves, new[1:3, ], "after_the_fit.cpp"))
round(predict_if(large_leaves, new[1:3, ], js("after_the_fit.js")))

# how the spread of prices falls on the way of the first home through the first tree
way = proximity_info(fit, X[1, ], "after_the_fit.cpp")
way$path[, 1]
round(way$vals[[1]][[1]])
all.equal(way, proximity_info(fit, X[1, ], js("after_the_fit.js")))
```
<!-- end only -->

Pruning changes the model itself, and all copies of it. {{r: `yarf_duplicate()` makes a model that is independent of the first.}}

<!-- only r -->
```{r prune}
leaves = function(model) mean(get_tree_num_nodes_leaves_max_depths(model)$num_leaves)
pruned = grow()
prune_YARF_model(pruned, "after_the_fit.cpp")
rbind(full = c(leaves = leaves(fit), rmse = rmse(fit)), pruned = c(leaves(pruned), rmse(pruned)))
pruned_js = grow()
prune_YARF_model(pruned_js, js("after_the_fit.js"))
all.equal(predict(pruned, new), predict(pruned_js, new))
```

The pruned trees are easier to read, but the forest has become worse: the average of many trees gains from trees that go into detail.

Two methods need no function. `prune = "alpha"` prunes a tree only where the data show little signal (Surjanovic et al., 2024), and `YARF_shrink()` keeps the trees and moves the predictions of small leaves towards those of the nodes above them (Agarwal et al., 2022). Both choose
how much by the out-of-bag error, and leave the forest as it is if nothing helps. They are for noisy data. In our town the features explain the rent well, so there is hardly anything to gain:

```{r shrink}
rent = YARF(X, homes$rent, num_trees = 200, seed = 1, verbose = FALSE)
trimmed = prune_YARF_model(yarf_duplicate(rent), prune = "alpha")
shrunk = YARF_shrink(yarf_duplicate(rent))
c(alpha = trimmed$pruning$alpha, lambda = shrunk$shrinkage$lambda)
c(rent = rent$rmse_oob, trimmed = trimmed$rmse_oob, shrunk = shrunk$rmse_oob)
```

And a drawing of a tree, with the prices at the leaves and what each split explains:

```{r draw}
small = YARFCART(X, homes$price, max_leaves = 6, seed = 1, calculate_oob_error = FALSE, verbose = FALSE)
illustrate_trees(small, trees = 1, title = "home_tree", font_family = "sans", length_in_px_per_half_split = 45,
  print_at_split_node_script = js("after_the_fit.js"), print_at_leaf_script = js("after_the_fit.js"))
```
<!-- end only -->
<!-- figure home_tree A regression tree for the price of a home, with six leaves. Each split shows its rule and how much it explains, and each leaf a price in thousand dollars. -->

# A bakeoff of split functions
<!-- part bakeoff -->

Does it pay to replace the split function? That depends on the data, so here are three split functions and three kinds of data. The split functions are

- *squared error*, the usual one: daughters whose means fit well;
- *line*: daughters where a line on the size fits well, with lines in the leaves. This is [the file for the price of a square meter](#lines-in-the-leaves-the-price-of-a-square-meter), unchanged;
- *absolute error*: daughters whose medians fit well, in the sum of the absolute errors, with medians in the leaves. One wild response then counts by its distance and not by the square of it.

<!-- custom absolute_error -->

A fourth forest has lines in its leaves but the usual split function. It tells what is due to the splits and what to the leaves.

In each replication, all forests get the features of the same 300 new homes and the same random numbers. Three towns set their prices in different ways:

- *lines*: our town, where the price is a line on the size, whose slope depends on the area;
- *steps*: a town with a price list. All homes of a class cost the same, so that there is no line at all;
- *bad records*: our town, but one price in twenty was typed in wrongly, with an error of standard deviation 600.

Each forest chooses its `nodesize`, 5 or 30, by its own out-of-bag error, as one would do with real data. The errors are those from the true prices of 1,000 other homes.

<!-- only r -->
```{r bakeoff-code}
price_list = function(h) 200 + 120 * (h$size >= 75) + 150 * (h$size >= 110) + 150 * (h$size >= 75 & h$area == "center")
towns = list(
  "lines" = list(price = value, noise = function(n) rnorm(n, sd = 25)),
  "steps" = list(price = price_list, noise = function(n) rnorm(n, sd = 25)),
  "bad records" = list(price = value, noise = function(n) rnorm(n, sd = 25) + rbinom(n, 1, 0.05) * rnorm(n, sd = 600)))

line_leaves = list(node_assign_script = "price_per_meter.cpp", leaf_predict_script = "price_per_meter.cpp")
forests = list(
  "squared error (usual)" = list(),
  "squared error, line leaves" = line_leaves,
  "line" = c(line_leaves, cost_single_node_calc_script = "price_per_meter.cpp"),
  "absolute error" = list(cost_single_node_calc_script = "absolute_error.cpp", node_assign_script = "absolute_error.cpp"))

one_replication = function(r, town) {
  set.seed(r)
  X = make_homes(300)[, 1:9]
  y = towns[[town]]$price(X) + towns[[town]]$noise(300)
  others = make_homes(1000)[, 1:9]
  do.call(rbind, lapply(names(forests), function(name) {
    fits = lapply(c(5, 30), function(nodesize) do.call(YARF, c(list(X = X, y = y, num_trees = 100, mtry = 6,
      nodesize = nodesize, seed = r, verbose = FALSE), forests[[name]])))
    best = fits[[which.min(sapply(fits, function(fit) fit$rmse_oob))]]
    off = predict(best, others) - towns[[town]]$price(others)
    data.frame(r, town, forest = name, RMSE = sqrt(mean(off^2)), MAE = mean(abs(off)))
  }))
}
results = do.call(rbind, lapply(names(towns), function(town) do.call(rbind, lapply(1:25, one_replication, town = town))))
```

The means over 25 replications:

```{r bakeoff-table, results="asis"}
results$town = factor(results$town, names(towns))
results$forest = factor(results$forest, names(forests))
table_of = function(measure) knitr::kable(tapply(results[[measure]], results[c("forest", "town")], mean), digits = 2, caption = measure)
table_of("RMSE")
table_of("MAE")
```

All forests see the same data, so they can be compared within each replication. This is how much larger or smaller the error is than that of the usual forest, in percent, with two standard errors:

```{r bakeoff-difference, results="asis"}
change = function(measure) {
  error = tapply(results[[measure]], results[c("r", "forest", "town")], mean)
  percent = 100 * (error[, -1, ] / error[, c(1, 1, 1), ] - 1)
  text = sprintf("%+.0f ± %.0f", round(apply(percent, 2:3, mean)) + 0, 2 * apply(percent, 2:3, sd) / sqrt(nrow(percent)))
  knitr::kable(matrix(text, 3, dimnames = dimnames(percent)[2:3]), align = "r", caption = paste("Change of the", measure, "in percent"))
}
change("RMSE")
change("MAE")
```

```{r bakeoff-plot, echo=FALSE, fig.width=7.5, fig.height=5, fig.alt="The errors of the four forests in the 25 replications, for lines, steps and bad records. The tables above have their means."}
long = rbind(data.frame(results[c("town", "forest")], measure = "RMSE", error = results$RMSE),
  data.frame(results[c("town", "forest")], measure = "MAE", error = results$MAE))
long$measure = factor(long$measure, c("RMSE", "MAE"))
ggplot2::ggplot(long, ggplot2::aes(forest, error, fill = forest)) +
  ggplot2::geom_boxplot(outlier.size = 0.6, linewidth = 0.3) +
  ggplot2::facet_grid(measure ~ town, scales = "free_y") +
  ggplot2::scale_fill_manual(values = c("#2a78d6", "#a9cbf2", "#1baf7a", "#eb6834"), name = NULL) +
  ggplot2::guides(fill = ggplot2::guide_legend(nrow = 1)) +
  ggplot2::expand_limits(y = 0) +
  ggplot2::labs(x = NULL, y = "error (thousand dollars)") +
  ggplot2::theme_minimal() +
  ggplot2::theme(axis.text.x = ggplot2::element_blank(), panel.grid.major.x = ggplot2::element_blank(), legend.position = "bottom")
```
<!-- end only -->

What the bakeoff says:

- **Where the data have the shape that a split function looks for, it pays off well.** With lines, the line split function halves the RMSE and lowers the MAE by 40%. Most of this is due to the splits and not to the leaves: lines in the leaves with the usual splits lower the RMSE by only 10%.
- **Where that shape is missing, it costs something.** With the price list, the line forest has an RMSE that is 8% higher.
- **It also helps with bad records**, as its larger leaves dilute them: the errors are about a quarter lower.
- **Absolute errors hardly matter here.** They are made for wild responses, and with one bad record in twenty they lower the MAE by 7%. The RMSE is not clearly different, and nor is anything without bad records.

This is one kind of problem at one sample size. The code above is all that it takes to run the bakeoff for yours: put in your own data and your own split function.

# Comparison with other packages

<!-- part comparison -->

Freedom is worth little if the usual forest suffers for it. So the repository has a [benchmark](https://github.com/kapelner/YARF/tree/master/benchmarking/ci) that compares YARF without custom functions with six other implementations: does it predict as well, how long does it take and how much memory does it need?

## The packages compared

Three packages fit the same model as YARF, with exact splits and bootstrap samples:

- [ranger](https://cran.r-project.org/package=ranger) (Wright and Ziegler 2017) is a fast implementation in C++ for R.
- [randomForestSRC](https://cran.r-project.org/package=randomForestSRC) (Ishwaran et al. 2008) covers survival times and many other responses.
- [scikit-learn](https://scikit-learn.org) (Pedregosa et al. 2011) is the usual choice in Python.

They are the references for the accuracy. Three more do similar, but not the same, work:

- [YDF](https://ydf.readthedocs.io) (Guillame-Bert et al. 2023), by Google, also has exact splits, but for a classification it uses the entropy instead of the Gini impurity.
- [LightGBM](https://lightgbm.readthedocs.io) (Ke et al. 2017) is made for boosting and has a mode for random forests.
- [H2O](https://h2o.ai) runs on Java and is made for clusters of computers.

The last two put the values of each feature into 255 bins, and draw 63.2% of the observations without replacement for each tree.

## Design

- **Data.** The function of Friedman (1991) of 5 uniform features, with noise of variance 1. The other features have no effect. For the classification, one of two classes is drawn with a probability that grows with the same function. The sample sizes are 1,000, 10,000 and 100,000, with 10 or 100 features. Each forest predicts 10,000 new observations.
- **Settings.** All packages have the same number of trees: 500, but 50 for 100,000 observations. They try the same number of features at each split, a third of them for the regression and the square root for the classification. The trees are not limited in depth, and the smallest nodes were matched by the number of leaves. Out-of-bag errors and importances are turned off.
- **Measurements.** Each fit runs in a new process, three times each with 1, 2 and 4 threads, and the numbers are medians. The time to fit starts when the data are in the form that the package wants. The memory is the peak during the fit minus what was in use before it, so the data that are given to the package do not count, but its own copies do.
- **Versions.** The numbers are from [the run of December 26, 2026](https://github.com/kapelner/YARF/actions/runs/51984547774) on GitHub's Linux machines, with YARF 2.0.0 (commit `3fa5cd1`), ranger 0.18.0, randomForestSRC 3.10.0, scikit-learn 1.10.0, YDF 0.17.0, LightGBM 4.7.0 and H2O 3.46.0.12.

## Results

### Accuracy

**YARF predicts as well as the packages that fit the same model.** Compared with the mean error of ranger, randomForestSRC and scikit-learn on the same data, its error is between 1.2% lower and 0.3% higher. The benchmark fails if this difference is ever more than 5%. The error is the RMSE for the regression, where even the true function has one of 1 because of the noise, and the share of wrong classes for the classification:

| Data | YARF | ranger | randomForestSRC | scikit-learn | YDF | LightGBM | H2O |
|---|---:|---:|---:|---:|---:|---:|---:|
| regression, n = 1,000, p = 10 | 2.070 | 2.062 | 2.092 | 2.058 | 2.063 | 2.135 | 2.083 |
| regression, n = 1,000, p = 100 | 2.468 | 2.468 | 2.470 | 2.475 | 2.473 | 2.441 | 2.461 |
| regression, n = 10,000, p = 10 | 1.537 | 1.541 | 1.545 | 1.543 | 1.539 | 1.603 | 1.548 |
| regression, n = 10,000, p = 100 | 1.797 | 1.794 | 1.795 | 1.792 | 1.793 | 1.789 | 1.794 |
| regression, n = 100,000, p = 10 | 1.265 | 1.270 | 1.267 | 1.264 | 1.255 | 1.313 | 1.273 |
| regression, n = 100,000, p = 100 | 1.426 | 1.420 | 1.416 | 1.420 | 1.418 | 1.440 | 1.431 |
| classification, n = 1,000, p = 10 | 0.151 | 0.148 | 0.149 | 0.149 | 0.150 | 0.153 | 0.152 |
| classification, n = 1,000, p = 100 | 0.177 | 0.176 | 0.176 | 0.178 | 0.174 | 0.203 | 0.178 |
| classification, n = 10,000, p = 10 | 0.126 | 0.127 | 0.127 | 0.126 | 0.126 | 0.128 | 0.127 |
| classification, n = 10,000, p = 100 | 0.141 | 0.142 | 0.144 | 0.141 | 0.144 | 0.164 | 0.142 |
| classification, n = 100,000, p = 10 | 0.115 | 0.115 | 0.115 | 0.115 | 0.115 | 0.117 | 0.114 |
| classification, n = 100,000, p = 100 | 0.140 | 0.140 | 0.139 | 0.140 | 0.139 | 0.167 | 0.140 |

YDF and H2O are as accurate as well. LightGBM has larger errors for the classification, by up to 19%. For one data set, YDF failed to predict in two of three repetitions, as its trees were too large.

### Speed

**YARF was the fastest to fit and to predict on all 12 data sets with 4 threads.** The table has geometric means over the data sets, with the smallest and the largest ratio in parentheses:

| Package | Time to fit, times that of YARF | Time to predict, times that of YARF | Speedup of fitting with 4 threads |
|---|---:|---:|---:|
| YARF | 1 | 1 | 2.8 |
| ranger | 2.6 (1.3 to 5.1) | 3.5 (2.0 to 6.0) | 2.8 |
| randomForestSRC | 5.1 (4.0 to 6.9) | 14.3 (5.6 to 49) | 3.0 |
| scikit-learn | 3.0 (1.9 to 7.5) | 1.6 (1.1 to 2.1) | 2.9 |
| YDF | 1.6 (1.1 to 2.2) | 6.8 (1.3 to 37) | 2.5 |
| LightGBM | 17.3 (9.2 to 144) | 2.3 (1.3 to 4.7) | 2.1 |
| H2O | 25 (7.9 to 65) | 11.0 (6.4 to 16.7) | 1.4 |

The closest is YDF. With 1 thread it took 8% less time than YARF for one data set, the regression with 1,000 observations and 100 features. scikit-learn took 26% less time to predict for one, also with 1 thread.

**Four threads fit a forest nearly three times as fast as one,** as for the other packages with exact splits. Two threads are nearly twice as fast. The machines have 4 virtual processors, which share the parts of fewer real ones, so four times is out of reach there. These are the seconds to fit:

| Data | YARF, 1 thread | YARF, 4 threads | ranger, 4 threads | scikit-learn, 4 threads |
|---|---:|---:|---:|---:|
| regression, n = 1,000, p = 10 | 0.32 | 0.11 | 0.18 | 0.48 |
| regression, n = 1,000, p = 100 | 2.31 | 0.79 | 1.35 | 1.67 |
| regression, n = 10,000, p = 10 | 2.86 | 0.98 | 2.84 | 2.20 |
| regression, n = 10,000, p = 100 | 25.9 | 9.05 | 30.2 | 22.9 |
| regression, n = 100,000, p = 10 | 5.30 | 1.96 | 6.36 | 3.66 |
| regression, n = 100,000, p = 100 | 33.4 | 12.1 | 61.1 | 30.7 |
| classification, n = 1,000, p = 10 | 0.18 | 0.07 | 0.09 | 0.49 |
| classification, n = 1,000, p = 100 | 0.68 | 0.24 | 0.36 | 0.97 |
| classification, n = 10,000, p = 10 | 3.56 | 1.26 | 3.00 | 3.53 |
| classification, n = 10,000, p = 100 | 9.06 | 3.24 | 10.0 | 11.2 |
| classification, n = 100,000, p = 10 | 2.83 | 1.14 | 4.70 | 3.45 |
| classification, n = 100,000, p = 100 | 12.9 | 5.38 | 23.0 | 15.0 |

### Memory

**YARF needs about as much memory as ranger and scikit-learn, and often less.** On average over the data sets, ranger needs 22% more than YARF and scikit-learn 24% more. YARF needs the least of all seven packages on 7 of the 12 data sets. This is the memory to fit in MB, with 4 threads and the lowest of the three packages in bold:

| Data | YARF before | YARF now | ranger | scikit-learn |
|---|---:|---:|---:|---:|
| regression, n = 1,000, p = 10 | 97 | **18** | 30 | 34 |
| regression, n = 1,000, p = 100 | 96 | **19** | 28 | 33 |
| regression, n = 10,000, p = 10 | 978 | **169** | 313 | 329 |
| regression, n = 10,000, p = 100 | 953 | **181** | 314 | 311 |
| regression, n = 100,000, p = 10 | 1,051 | **271** | 382 | 341 |
| regression, n = 100,000, p = 100 | 1,286 | 446 | 529 | **354** |
| classification, n = 1,000, p = 10 | 35 | 10 | **10** | 15 |
| classification, n = 1,000, p = 100 | 37 | 12 | **9** | 15 |
| classification, n = 10,000, p = 10 | 334 | **84** | 94 | 112 |
| classification, n = 10,000, p = 100 | 367 | **103** | 115 | 117 |
| classification, n = 100,000, p = 10 | 342 | 143 | **117** | 122 |
| classification, n = 100,000, p = 100 | 683 | 322 | 367 | **165** |

"Before" is the development version of the day before (commit `5750818`), which kept every node of every tree as an object of its own. Now a finished tree is stored in a compact form, which takes about a quarter of the memory on average. The forests are the same: all errors above are identical to those of that version.

**Custom functions change this.** They can look at any node of any tree, and may keep something of their own there. So a forest with a custom function keeps all its nodes as they are, and needs as much memory as before. For a regression with 10,000 observations and 10 features, measured apart from the benchmark on another computer, a fit took 950 MB instead of 170 MB once a function in JavaScript computed the means of the leaves. If memory is short, fewer trees help, or larger leaves (`nodesize`).

### Limitations

- The data are simulated, from one function with independent features. On real data the packages can differ more, in accuracy and in speed.
- GitHub's machines are shared, and the data sets ran on different processors. So the ratios within a data set can be compared, but not the seconds of different data sets.
- YARF is not the best everywhere. For the classification with 100,000 observations and 100 features, it needs twice as much memory as scikit-learn.
- LightGBM and H2O are not made for such deep trees. Their times here say little about the work that they are usually used for.
- The memory above is only what fitting adds. Together with R or Python, the package and the data, the peak of YARF is on average about that of scikit-learn, and 19% below that of ranger.

The benchmark can be run on your own computer: see its [README](https://github.com/kapelner/YARF/blob/master/benchmarking/ci/README.md).

# Discussion

Everything here is the same algorithm with some steps exchanged. That is the idea of YARF: when a problem does not fit the usual forest, change the step that does not fit and keep the rest, with its out-of-bag errors, missing values, parallel trees, tests and drawings. The files of all functions of this vignette are in the folder [`bindings/vignette/custom`](https://github.com/kapelner/YARF/tree/master/bindings/vignette/custom) of the repository, as starting points for your own.

The homes were made up. {{r: For real data to try things on, the package has `automobile`, with the prices of 201 cars, and `benchmark_datasets`.}}

{{r: The help pages of each function have more examples and all details.}} If you write a function that others could use, or miss a step that cannot be replaced, please open an [issue](https://github.com/kapelner/YARF/issues).

# References

- Agarwal, A., Kenney, A. M., Tan, Y. S., Tang, T. M. and Yu, B. (2023). Integrating random forests and generalized linear models for improved accuracy and interpretability. Preprint. [arXiv:2307.01932](https://arxiv.org/abs/2307.01932)
- Agarwal, A., Tan, Y. S., Ronen, O., Singh, C. and Yu, B. (2022). Hierarchical shrinkage: improving the accuracy and interpretability of tree-based models. *ICML*. [arXiv:2202.00858](https://arxiv.org/abs/2202.00858)
- Athey, S., Tibshirani, J. and Wager, S. (2019). Generalized random forests. *The Annals of Statistics* 47(2), 1148-1178. [doi:10.1214/18-AOS1709](https://doi.org/10.1214/18-AOS1709)
- Basu, S., Kumbier, K., Brown, J. B. and Yu, B. (2018). Iterative random forests to discover predictive and stable high-order interactions. *Proceedings of the National Academy of Sciences* 115(8), 1943-1948. [doi:10.1073/pnas.1711236115](https://doi.org/10.1073/pnas.1711236115)
- Bénard, C., Biau, G., Da Veiga, S. and Scornet, E. (2021). Interpretable random forests via rule extraction. *Proceedings of the 24th International Conference on Artificial Intelligence and Statistics*, PMLR 130, 937-945. [arXiv:2004.14841](https://arxiv.org/abs/2004.14841)
- Bénard, C., Da Veiga, S. and Scornet, E. (2022). Mean decrease accuracy for random forests: inconsistency, and a practical solution via the Sobol-MDA. *Biometrika* 109(4), 881-900. [doi:10.1093/biomet/asac017](https://doi.org/10.1093/biomet/asac017)
- Bergstra, J. and Bengio, Y. (2012). Random search for hyper-parameter optimization. *Journal of Machine Learning Research* 13(10), 281-305. [jmlr.org](https://jmlr.org/papers/v13/bergstra12a.html)
- Breiman, L. (2001). Random forests. *Machine Learning* 45(1), 5-32. [doi:10.1023/A:1010933404324](https://doi.org/10.1023/A:1010933404324)
- Coleman, T., Peng, W. and Mentch, L. (2019). Scalable and efficient hypothesis testing with random forests. Preprint. [arXiv:1904.07830](https://arxiv.org/abs/1904.07830)
- Deng, H. and Runger, G. (2013). Gene selection with guided regularized random forest. *Pattern Recognition* 46(12), 3483-3489. [doi:10.1016/j.patcog.2013.05.018](https://doi.org/10.1016/j.patcog.2013.05.018)
- Efron, B. (1992). Jackknife-after-bootstrap standard errors and influence functions. *Journal of the Royal Statistical Society: Series B* 54(1), 83-111. [doi:10.1111/j.2517-6161.1992.tb01866.x](https://doi.org/10.1111/j.2517-6161.1992.tb01866.x)
- Friedberg, R., Tibshirani, J., Athey, S. and Wager, S. (2020). Local linear forests. *Journal of Computational and Graphical Statistics* 30(2), 503-517. [doi:10.1080/10618600.2020.1831930](https://doi.org/10.1080/10618600.2020.1831930)
- Friedman, J. H. (1991). Multivariate adaptive regression splines. *The Annals of Statistics* 19(1), 1-67. [doi:10.1214/aos/1176347963](https://doi.org/10.1214/aos/1176347963)
- Friedman, J. H. (2001). Greedy function approximation: a gradient boosting machine. *The Annals of Statistics* 29(5), 1189-1232. [doi:10.1214/aos/1013203451](https://doi.org/10.1214/aos/1013203451)
- Geurts, P., Ernst, D. and Wehenkel, L. (2006). Extremely randomized trees. *Machine Learning* 63(1), 3-42. [doi:10.1007/s10994-006-6226-1](https://doi.org/10.1007/s10994-006-6226-1)
- Ghosal, I. and Hooker, G. (2020). Boosting random forests to reduce bias; one-step boosted forest and its variance estimate. *Journal of Computational and Graphical Statistics* 30(2), 493-502. [doi:10.1080/10618600.2020.1820345](https://doi.org/10.1080/10618600.2020.1820345)
- Gnecco, N., Terefe, E. M. and Engelke, S. (2024). Extremal random forests. *Journal of the American Statistical Association* 119(548), 3059-3072. [doi:10.1080/01621459.2023.2300522](https://doi.org/10.1080/01621459.2023.2300522)
- Guillame-Bert, M., Bruch, S., Stotz, R. and Pfeifer, J. (2023). Yggdrasil decision forests: a fast and extensible decision forests library. *Proceedings of the 29th ACM SIGKDD Conference on Knowledge Discovery and Data Mining*, 4068-4077. [doi:10.1145/3580305.3599933](https://doi.org/10.1145/3580305.3599933)
- Hajjem, A., Bellavance, F. and Larocque, D. (2014). Mixed-effects random forest for clustered data. *Journal of Statistical Computation and Simulation* 84, 1313-1328. [doi:10.1080/00949655.2012.741599](https://doi.org/10.1080/00949655.2012.741599)
- Ishwaran, H., Kogalur, U. B., Blackstone, E. H. and Lauer, M. S. (2008). Random survival forests. *The Annals of Applied Statistics* 2(3), 841-860. [doi:10.1214/08-AOAS169](https://doi.org/10.1214/08-AOAS169)
- Jamieson, K. and Talwalkar, A. (2016). Non-stochastic best arm identification and hyperparameter optimization. *Proceedings of the 19th International Conference on Artificial Intelligence and Statistics*, PMLR 51, 240-248. [proceedings.mlr.press](https://proceedings.mlr.press/v51/jamieson16.html)
- Kapelner, A. and Bleich, J. (2015). Prediction with missing data via Bayesian additive regression trees. *Canadian Journal of Statistics* 43(2), 224-239. [doi:10.1002/cjs.11248](https://doi.org/10.1002/cjs.11248)
- Ke, G., Meng, Q., Finley, T., Wang, T., Chen, W., Ma, W., Ye, Q. and Liu, T.-Y. (2017). LightGBM: a highly efficient gradient boosting decision tree. *Advances in Neural Information Processing Systems* 30, 3146-3154.
- Kim, B., Xu, C. and Barber, R. F. (2020). Predictive inference is free with the jackknife+-after-bootstrap. *Advances in Neural Information Processing Systems* 33. [arXiv:2002.09025](https://arxiv.org/abs/2002.09025)
- Kursa, M. B. and Rudnicki, W. R. (2010). Feature selection with the Boruta package. *Journal of Statistical Software* 36(11), 1-13. [doi:10.18637/jss.v036.i11](https://doi.org/10.18637/jss.v036.i11)
- Li, X., Wang, Y., Basu, S., Kumbier, K. and Yu, B. (2019). A debiased MDI feature importance measure for random forests. *Advances in Neural Information Processing Systems* 32. [arXiv:1906.10845](https://arxiv.org/abs/1906.10845)
- Liang, Z., Rewolinski, Z. T., Agarwal, A., Tang, T. M. and Yu, B. (2026). Local MDI+: local feature importances for tree-based models. *Transactions on Machine Learning Research*. [arXiv:2506.08928](https://arxiv.org/abs/2506.08928)
- Liu, F. T., Ting, K. M. and Zhou, Z.-H. (2008). Isolation forest. *Eighth IEEE International Conference on Data Mining*, 413-422. [doi:10.1109/ICDM.2008.17](https://doi.org/10.1109/ICDM.2008.17)
- Lopes, M. E. (2019). Estimating the algorithmic variance of randomized ensembles via the bootstrap. *The Annals of Statistics* 47(2), 1088-1112. [doi:10.1214/18-AOS1707](https://doi.org/10.1214/18-AOS1707)
- Lu, B. and Hardin, J. (2021). A unified framework for random forest prediction error estimation. *Journal of Machine Learning Research* 22(8), 1-41. [arXiv:1912.07435](https://arxiv.org/abs/1912.07435)
- Lundberg, S. M. et al. (2020). From local explanations to global understanding with explainable AI for trees. *Nature Machine Intelligence* 2, 56-67. [doi:10.1038/s42256-019-0138-9](https://doi.org/10.1038/s42256-019-0138-9)
- Mathlouthi, W., Larocque, D. and Fredette, M. (2019). Random forests for homogeneous and non-homogeneous Poisson processes with excess zeros. *Statistical Methods in Medical Research* 29(8), 2217-2237. [doi:10.1177/0962280219888741](https://doi.org/10.1177/0962280219888741)
- Meinshausen, N. (2006). Quantile regression forests. *Journal of Machine Learning Research* 7(35), 983-999. [jmlr.org](https://www.jmlr.org/papers/v7/meinshausen06a.html)
- O'Brien, R. and Ishwaran, H. (2019). A random forests quantile classifier for class imbalanced data. *Pattern Recognition* 90, 232-249. [doi:10.1016/j.patcog.2019.01.036](https://doi.org/10.1016/j.patcog.2019.01.036)
- Oza, N. C. and Russell, S. (2001). Online bagging and boosting. *Proceedings of the Eighth International Workshop on Artificial Intelligence and Statistics*, PMLR R3, 229-236. [proceedings.mlr.press](https://proceedings.mlr.press/r3/oza01a.html)
- Pedregosa, F. et al. (2011). Scikit-learn: machine learning in Python. *Journal of Machine Learning Research* 12, 2825-2830.
- Rhodes, J. S., Cutler, A. and Moon, K. R. (2023). Geometry- and accuracy-preserving random forest proximities. *IEEE Transactions on Pattern Analysis and Machine Intelligence* 45(9), 10947-10959. [doi:10.1109/TPAMI.2023.3263774](https://doi.org/10.1109/TPAMI.2023.3263774)
- Shi, T. and Horvath, S. (2006). Unsupervised learning with random forest predictors. *Journal of Computational and Graphical Statistics* 15(1), 118-138. [doi:10.1198/106186006X94072](https://doi.org/10.1198/106186006X94072)
- Strobl, C., Boulesteix, A.-L., Kneib, T., Augustin, T. and Zeileis, A. (2008). Conditional variable importance for random forests. *BMC Bioinformatics* 9, 307. [doi:10.1186/1471-2105-9-307](https://doi.org/10.1186/1471-2105-9-307)
- Surjanovic, N., Henrey, A. and Loughin, T. M. (2024). Alpha-trimming: locally adaptive tree pruning for random forests. Preprint. [arXiv:2408.07151](https://arxiv.org/abs/2408.07151)
- Twala, B. E. T. H., Jones, M. C. and Hand, D. J. (2008). Good methods for coping with missing data in decision trees. *Pattern Recognition Letters* 29(7), 950-956. [doi:10.1016/j.patrec.2008.01.010](https://doi.org/10.1016/j.patrec.2008.01.010)
- Wager, S. and Athey, S. (2018). Estimation and inference of heterogeneous treatment effects using random forests. *Journal of the American Statistical Association* 113(523), 1228-1242. [doi:10.1080/01621459.2017.1319839](https://doi.org/10.1080/01621459.2017.1319839)
- Wager, S., Hastie, T. and Efron, B. (2014). Confidence intervals for random forests: the jackknife and the infinitesimal jackknife. *Journal of Machine Learning Research* 15, 1625-1651. [jmlr.org](https://www.jmlr.org/papers/v15/wager14a.html)
- Wright, M. N. and König, I. R. (2019). Splitting on categorical predictors in random forests. *PeerJ* 7, e6339. [doi:10.7717/peerj.6339](https://doi.org/10.7717/peerj.6339)
- Wright, M. N. and Ziegler, A. (2017). ranger: a fast implementation of random forests for high dimensional data in C++ and R. *Journal of Statistical Software* 77(1), 1-17. [doi:10.18637/jss.v077.i01](https://doi.org/10.18637/jss.v077.i01)
- Zhang, H., Nettleton, D. and Zhu, Z. (2017). Regression-enhanced random forests. *JSM Proceedings*, Section on Statistical Learning and Data Science. [arXiv:1904.10416](https://arxiv.org/abs/1904.10416)
- Zhang, H., Zimmerman, J., Nettleton, D. and Nordman, D. J. (2020). Random forest prediction intervals. *The American Statistician* 74(4), 392-406. [doi:10.1080/00031305.2019.1585288](https://doi.org/10.1080/00031305.2019.1585288)
