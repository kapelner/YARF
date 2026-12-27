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

Around these are the tools to check and explain a forest: honest out-of-bag errors with a separate validation and test part, permutation tests for covariates and for the fit of any other model, interactions, proximities, drawings of the trees, and model files that do not depend on the language.

This vignette has four parts:

- **Using YARF** fits, checks, explains and saves forests for real data, without any code of your own.
- **Functions of your own** goes through every step that can be replaced. Each example is a small data problem, with the function in both C++ and JavaScript.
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

# Using YARF

The examples of each section stand by themselves: run the first two lines below, and then the section that you want.

## Fitting a regression forest
<!-- part regression -->

`automobile` has the specifications of 201 cars of 1985 and the logarithm of their price in dollars. It has factors and 49 missing values, and needs no preparation for either.

<!-- only r -->
```{r fit}
library(YARF)
set_YARF_num_cores(4)
data(automobile)

X = subset(automobile, select = -log_price)
y = automobile$log_price
fit = YARF(X, y, num_trees = 500, seed = 1, verbose = FALSE)
fit
```
<!-- end only -->

The errors are out of bag. {{r: The model is a list, and the errors and out-of-bag predictions are components of it. `summary(fit)` prints the same as `fit`.}} A prediction needs {{r: a data frame with the columns of the training data}}:

<!-- only r -->
```{r predict}
c(rmse = fit$rmse_oob, mae = fit$mae_oob, r_squared = fit$pseudo_rsq_oob)
exp(predict(fit, X[1:4, ]))       # dollars; these cars were in the training data, so this looks too good
exp(fit$y_oob[1:4])               # the same cars, only by trees that did not see them
exp(y[1:4])                       # their prices
```
<!-- end only -->

Do not judge a forest by its predictions for the data that it was trained on. Use the out-of-bag ones, as here.

### Settings

- `num_trees` is the number of trees, `mtry` the number of features tried at each node (`"all"` for all of them), and `nodesize` the smallest node that is still split.
- `max_leaves` limits the size of the trees. The splits that help most are made first.
- `n_max_per_tree` draws fewer observations for each tree, and `bootstrap_indices` gives the samples of all trees yourself.
- `weights` are the weights of the observations in costs, predictions and out-of-bag errors.
- `seed` makes the forest reproducible. The result does not depend on the number of cores or on the computer. {{r: Without it, `set.seed()` works too.}}

Data can also come as one table whose last column is the response{{r:, the argument `Xy`}}. Two special cases have functions of their own: {{bag}} tries all features at every node, which is bagging, and {{cart}} grows a single tree on all the data.

<!-- only r -->
```{r special}
bag = YARFBAG(Xy = automobile, num_trees = 500, seed = 1, verbose = FALSE)
small = YARF(X, y, num_trees = 500, max_leaves = 8, seed = 1, verbose = FALSE)
recent = YARF(X, y, num_trees = 500, n_max_per_tree = 100, mtry = 12, nodesize = 3, seed = 1,
  weights = ifelse(X$fuel_type == "gas", 1, 2), verbose = FALSE)
c(forest = fit$rmse_oob, bagging = bag$rmse_oob, eight_leaves = small$rmse_oob)

tree = YARFCART(Xy = automobile, seed = 1, calculate_oob_error = FALSE, verbose = FALSE)
get_tree_num_nodes_leaves_max_depths(tree)
```
<!-- end only -->

(The error of `recent` is weighted, so it cannot be compared with the others.)

<!-- data automobile -->

### Validation and test

If you compare many models by their out-of-bag errors and keep the best one, its error looks better than it is. YARF can set aside observations for this: compare models on the validation part, and look at the test part once, for the model that you have chosen.

<!-- only r -->
```{r validation}
candidate = YARF(X, y, num_trees = 500, mtry = 12, seed = 1, verbose = FALSE)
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
round(apply(each, 1, sd), 3)      # how much the trees disagree about each car
out_of_bag = YARF_all_oob_results_matrix(fit)
round(mean(!is.na(out_of_bag)), 3) # the share of trees for which a car is out of bag
```
<!-- end only -->

## How many trees?
<!-- part trees -->

More trees never hurt, but at some point they no longer help. The mean of $B$ trees has the expected squared error of infinitely many trees plus $V / B$, where $V$ is the variance between the trees for the same observation. YARF estimates $V$ out of bag. With {{until_convergence}} it builds trees until this gap is at most `tolerance`, in units of $R^2$. For a classification, it resamples the trees instead (Lopes, 2019).

Such a forest is built in the background, while you go on working. [Asynchronous Building](#asynchronous-building) shows how to follow, use and stop it.

<!-- only r -->
```{r convergence, fig.show="hide"}
data(automobile)
until_good = YARF(Xy = automobile, fit_until_convergence = TRUE, tolerance = 0.001, seed = 1, verbose = FALSE)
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

**Start.** With {{no_wait}} the forest comes back after a moment, long before its trees are built. The same holds for {{until_convergence}}. Here are 20,000 observations and more trees than we want to wait for:

<!-- only r -->
```{r async-start}
set.seed(1)
n = 20000
houses = as.data.frame(matrix(runif(n * 6), n))
names(houses) = c("size", "light", "age", "garden", "distance", "noise")
price = function(h) with(h, 100 + 60 * sin(pi * size * light) + 80 * (age - 0.5)^2 + 40 * garden - 20 * distance)
houses$price = price(houses) + rnorm(n, sd = 6)

seconds = system.time({forest = YARF(Xy = houses, num_trees = 50000, wait = FALSE, seed = 1, verbose = FALSE)})
seconds[["elapsed"]] < 1
```
<!-- end only -->

**Look at the progress.** {{progress}} can be called at any time. It prints a message and also returns the numbers, for example to decide in your own code what to do next:

<!-- only r -->
```{r async-progress}
Sys.sleep(2)                                # ... do something else ...
progress = YARF_progress(forest)
progress$done
```
<!-- end only -->

**Use the trees that there are.** The functions that use a forest work with its completed trees. Each call may find some more of them, so the predictions still change a little:

<!-- only r -->
```{r async-predict}
new_houses = data.frame(size = c(0.3, 0.9), light = 0.5, age = 0.5, garden = c(0, 1), distance = 0.2, noise = 0.5)
round(predict(forest, new_houses))
round(price(new_houses))                    # the true values
```
<!-- end only -->

**How good is it so far?** The out-of-bag errors are not calculated in the background, as they would soon be out of date. {{update_oob}} does it when you ask, for the trees of that moment. Assign the result:

<!-- only r -->
```{r async-oob}
forest = YARF_update_with_oob_results(forest)
round(forest$rmse_oob, 1)                   # the noise alone has 6
```
<!-- end only -->

**Stop.** When that is good enough, {{stop}} halts the forest. The completed trees stay, and it is a forest like any other from then on:

<!-- only r -->
```{r async-stop}
YARF_stop(forest)
YARF_stop(forest, verbose = FALSE)          # without the message. To stop twice does no harm
forest = YARF_update_with_oob_results(forest)
round(forest$rmse_oob, 1)
```
<!-- end only -->

**Wait.** If you have done everything else and need the complete forest now, {{wait_for}} returns when it is there, with its out-of-bag errors. It is the same forest, tree by tree, that you get without {{no_wait}}:

<!-- only r -->
```{r async-wait}
smaller = YARF(Xy = houses, num_trees = 100, wait = FALSE, seed = 1, verbose = FALSE)
                                            # ... do something else ...
smaller = YARF_wait(smaller)
at_once = YARF(Xy = houses, num_trees = 100, seed = 1, verbose = FALSE)
identical(predict(smaller, new_houses), predict(at_once, new_houses))
```
<!-- end only -->

If you interrupt it, only the waiting ends. The forest is still built until you stop it.

**Watch it converge.** {{convergence}} waits too, but draws the out-of-bag error after each tree in the meantime, every few seconds. It is best with {{until_convergence}}, where these errors are known for all trees:

<!-- only r -->
```{r async-convergence, fig.show="hide", results="hide"}
until_good = YARF(Xy = houses, fit_until_convergence = TRUE, tolerance = 0.001, seed = 1, verbose = FALSE)
errors = YARF_convergence(until_good, time_delay_in_seconds = 1)
```

```{r async-errors}
round(errors$oob_cost_by_iteration[c(1, 10, 50)], 3)    # 1 - R^2 after 1, 10 and 50 trees
length(errors$oob_cost_by_iteration)        # it converged with this many trees
until_good = YARF_wait(until_good)          # it has converged, so this only adds the out-of-bag errors
```
<!-- end only -->

Three more things are good to know:

- A custom function that fails in the background cannot tell you at once. {{progress}} then gives a warning with the message, and {{wait_for}} an error.
- A forest can be saved when it is complete or stopped, not while it is built.
- The threads of the forest are those of {{set_cores}}. Leave one or two cores free if you want to go on working in the meantime.

## Tuning the forest
<!-- part tuning -->

The usual forest is good for most data without any choice of yours. But sometimes other settings are better, above all when only a few of many features matter. Then a split often gets no useful feature to choose from, and a larger `mtry` helps. With noisy responses, a larger `nodesize` can help.

{{tune}} looks for good values. It takes any of three settings: `mtry`, `nodesize` and the number of trees. There is no cross-validation, as every tree already has observations that it has not seen. The search is a race (successive halving: Jamieson and Talwalkar, 2016): a small forest is built for each combination, the worse half drops out, the others get twice as many trees, and so on. The best one grows to its full size.

Here, 500 apartments are described by five features that matter for their price and 15 sensors that do not.

<!-- only r -->
```{r tuning}
set.seed(1)
n = 500
apartments = as.data.frame(matrix(round(runif(n * 20), 3), n))
names(apartments) = c("size", "light", "age", "garden", "distance", paste0("sensor_", 1:15))
value = function(h) with(h, 100 + 60 * sin(pi * size * light) + 80 * (age - 0.5)^2 + 40 * garden - 20 * distance)
apartments$price = round(value(apartments) + rnorm(n, sd = 6), 1)

tuned = YARF_tune(Xy = apartments, tune = c("mtry", "nodesize"), num_trees = 500, seed = 1)
tuned
```
<!-- data apartments -->
<!-- end only -->

The best of many combinations was also lucky, so its error looks a little too good. For the corrected error, one half of the observations chooses and the other half judges, and the other way round. It leans to the cautious side. Errors in the table can be compared only between forests with the same number of trees. The plot has the first round, where all have 25:

<!-- only r -->
```{r tuning-plot, fig.width=7, fig.height=3.5, fig.alt="The out-of-bag RMSE with 25 trees against mtry, a line for each nodesize. It falls steeply from mtry 2 to about 10 and is flat from there. Large nodesizes are worse."}
plot(tuned)
```
<!-- end only -->

The result has the forest itself, ready to use. As these apartments are simulated, we can check it against the true values of 1,000 new ones:

<!-- only r -->
```{r tuning-check}
new_apartments = as.data.frame(matrix(round(runif(1000 * 20), 3), 1000))
names(new_apartments) = names(apartments)[1:20]
usual = YARF(Xy = apartments, num_trees = 500, seed = 1, verbose = FALSE)
distance_to_truth = function(forest) sqrt(mean((predict(forest, new_apartments) - value(new_apartments))^2))
c(usual = distance_to_truth(usual), tuned = distance_to_truth(tuned$model))
```
<!-- data new_apartments -->
<!-- end only -->

All three settings can be tuned in one go. The number of trees is not a part of the race, because more trees do not make a forest worse on average. Instead, the best forest grows until it has converged, as in [How many trees?](#how-many-trees)

<!-- only r -->
```{r tuning-all}
all_three = YARF_tune(Xy = apartments, tune = c("mtry", "nodesize", "num_trees"), seed = 1, verbose = FALSE)
unlist(all_three$best)
```
<!-- end only -->

Is it worth it? In [a benchmark](https://github.com/kapelner/YARF/tree/master/benchmarking/tuning) on 21 simulated and real data sets, tuning all three was clearly better than the usual forest on seven, clearly worse on none, and took about 10 to 15 times as long. The gains were between nearly nothing and 5% of the RMSE, or 3 percentage points of the misclassification rate. This is why the usual settings win unless others are better by more than one standard error.

## Missing values
<!-- part missing -->

YARF does not impute. For each split, missing values are tried on both sides, and whether the value is missing is tried as a split of its own: *missingness incorporated in attributes* (Twala et al., 2008; Kapelner and Bleich, 2015). So a value that is missing for a reason helps to predict.

Here is such a reason. In these simulated loan applications, people with irregular income tend to leave out their income, and they fall behind with payments more often.

<!-- only r -->
```{r missing}
set.seed(1)
n = 600
irregular = rbinom(n, 1, 0.3)
applications = data.frame(income = rlnorm(n, 10.5, 0.4), age = round(runif(n, 21, 70)))
days_late = 20 + 25 * irregular - 8 * log(applications$income / 36000) - 0.1 * applications$age + rnorm(n, sd = 5)
applications$income[irregular == 1 & runif(n) < 0.8] = NA
colSums(is.na(applications))

inside = YARF(applications, days_late, num_trees = 300, seed = 1, verbose = FALSE)
imputed = YARF(applications, days_late, num_trees = 300, seed = 1, verbose = FALSE,
  replace_missing_data_with_x_j_bar = TRUE)
c(missingness_used = inside$rmse_oob, mean_filled_in = imputed$rmse_oob)
predict(inside, data.frame(income = c(30000, NA), age = 40))
```
<!-- end only -->
<!-- data applications days_late -->

Filling in the mean does nearly as well here, but only because so many incomes that are equal to the last digit give themselves away: the trees find them. The forest that uses the missingness needs no such luck.

A new observation can have a missing value where no training observation had one. Then the node was given a direction at random when the tree was grown, or, with `no_missing_data_split_rule = "CONDITIONAL_ON_QUANTILE"`, left with the probability that the training data went left. `use_missing_data = FALSE` makes missing values an error. Responses must be known, unless you set `allow_missingness_in_y` and all of your own functions can handle it.

## Classification
<!-- part classification -->

A response with classes gives a classification. Of the 1,599 red wines of `wine.red`, tasters gave 217 a grade of 7 or more. Which ones?

<!-- only r -->
```{r classification}
data(benchmark_datasets)
wine = subset(wine.red, select = -quality)
good = factor(ifelse(wine.red$quality >= 7, "good", "other"))
fit = YARF(wine, good, num_trees = 500, seed = 1, verbose = FALSE)
fit$confusion_matrix
```
<!-- end only -->
<!-- data wine.red -->

The accuracy is high, but only because most wines are not good: more than two in five of the good ones are missed. If a missed good wine is worse than a false hope, let each tree see as many good wines as others. The samples of the trees are yours to give.

<!-- only r -->
```{r balanced}
set.seed(1)
balanced = lapply(1:500, function(t) c(sample(which(good == "good"), 200, replace = TRUE),
  sample(which(good == "other"), 200, replace = TRUE)))
fit_balanced = YARF(wine, good, num_trees = 500, bootstrap_indices = balanced, seed = 1, verbose = FALSE)
fit_balanced$confusion_matrix
```
<!-- end only -->

{{roc}} does this for many proportions and so traces the whole curve of one error rate against another, here the ROC curve, and {{auc}} gives the area under it. The area is only over the rates that the curve reaches, so one that ends at a false positive rate of 0.54 has an area of at most 0.54. The rates can also be others, such as precision (`"ppv"`) against recall (`"tpr"`).

<!-- only r -->
```{r roc, fig.width=4.5, fig.height=4.5, fig.alt="The ROC curve of the forest for good red wines, far above the diagonal."}
set.seed(1)
roc = YARFROC(wine, good, num_trees = 200, desired_interval = 0.1, plot = FALSE, verbose = FALSE)
roc[seq(1, nrow(roc), length.out = 5), ]
calcAUC(roc, plot = FALSE)
library(ggplot2)
ggplot(roc, aes(fpr, tpr)) +
  geom_abline(color = "grey70") + geom_line(color = "#2a78d6") + geom_point(color = "#2a78d6") +
  coord_equal(xlim = 0:1, ylim = 0:1) + theme_minimal() +
  labs(x = "other wines called good", y = "good wines found")
```
<!-- end only -->

The votes of the trees say how sure the forest is:

<!-- only r -->
```{r votes}
votes = YARF_predict_all_trees(fit, wine[c(8, 9, 1), ])
rowMeans(matrix(as.character(votes), nrow(votes)) == "good")
```
<!-- end only -->

## Understanding a forest
<!-- part understanding -->

### Which variables does it use?

<!-- only r -->
```{r counts}
data(automobile)
X = subset(automobile, select = -log_price)
y = automobile$log_price
fit = YARF(X, y, num_trees = 200, seed = 1, verbose = FALSE)
head(sort(query_variable_counts(fit), decreasing = TRUE), 5)
head(sort(query_variable_proportions_across_trees(fit, type = "trees"), decreasing = TRUE), 5)
```
<!-- end only -->

Counts say what a forest uses, not what matters: a variable with many values offers more splits. (A factor has a feature for each of its levels.) Two variables of which one is often split below the other *may* interact. Shallow trees show this best:

<!-- only r -->
```{r interactions}
shallow = YARF(X, y, num_trees = 200, max_leaves = 5, seed = 1, verbose = FALSE)
pairs = first_order_interaction_investigator(shallow, plot = FALSE, only_non_self_interactions = TRUE, num_var_plot = 4)
pairs$sorted_counts
```
<!-- end only -->

### Does a variable matter?

{{importance_test}} answers this with a permutation test. It shuffles the variable, builds the forest again, and repeats this. If the variable matters, the real forest beats nearly all of the shuffled ones. Several variables can be shuffled as one block, and without any the test is about all of them together.

<!-- only r -->
```{r importance, fig.width=8, fig.height=3.2, fig.alt="A histogram of the R squared of forests with shuffled width and horsepower, all below that of the real forest, a blue line."}
cov_importance_test(fit, c("width", "horsepower"), num_permutation_samples = 100)
```
<!-- end only -->

The $p$-value is the smallest that 100 permutations can give. It says that these variables help to predict, not by how much: how far the blue line is from most of the histogram shows that.

### Is a simpler model enough?

{{fit_test}} builds a forest for the residuals of *your* model and tests whether anything is left that the covariates predict. If the $p$-value is small, your model misses something.

<!-- only r -->
```{r model-fit}
complete = na.omit(automobile[, c("horsepower", "curb_weight", "width", "log_price")])
covariates = complete[, 1:3]
model_fit_test(covariates, complete$log_price, num_permutation_samples = 100, plot = FALSE,
  num_trees = 100, seed = 1, verbose = FALSE)
```
<!-- end only -->

So a linear model of these three variables leaves something out.

### Looking at trees and nodes

{{illustrate}} draws trees into image files. A line of your own can be added to each node: see [After the fit](#after-the-fit). The nodes are also there as data: {{nodes}} gives, for each observation and tree, the leaf, and from it the way up to the root and the training observations in it.

<!-- only r -->
```{r nodes}
sizes = get_tree_num_nodes_leaves_max_depths(fit)
c(leaves = median(sizes$num_leaves), depth = median(sizes$max_depths))

leaf = prediction_nodes(fit, X[1, ])[[1]][[1]]    # the first car in the first tree
c(leaf$location, leaf$size)
unique(leaf$indices)                              # the cars that share its leaf
```
<!-- end only -->

### Which observations are alike?

Two cars are alike, for the forest, if they often share a leaf. The proportion of trees where they do is their *proximity* (Shi and Horvath, 2006).

<!-- only r -->
```{r proximity}
# the cars that are most like the sixth one, an Audi
raw = compute_raw_proximity_info(fit, X[6, ], X[-6, ], verbose = FALSE)
raw[[1]][[1]][[1]]$shared_node_location       # where it parts from the first car in the first tree ("P" is the root)
average = tree_average_proximity_info(raw)
cars = cbind(X[-6, c("body_style", "horsepower", "curb_weight")], price = round(exp(y[-6])),
  proximity = sapply(average[[1]], function(pair) pair$same_node))
rbind(this_car = cbind(X[6, names(cars)[1:3]], price = round(exp(y[6])), proximity = 1),
  head(cars[order(-cars$proximity), ], 4))
```

`proximity_info()` gives the way of each observation through each tree, with a value for every node on it, for proximities of your own.
<!-- end only -->

## Saving, copying and reproducing
<!-- part saving -->

{{export}} writes everything about a model to one file: data, settings, trees and the text of your functions. The file does not depend on {{lang}}, so another language can read it.

<!-- only r -->
```{r saving}
data(automobile)
fit = YARF(Xy = automobile, num_trees = 100, seed = 1, verbose = FALSE)
file = tempfile(fileext = ".yarf")
YARF_export(fit, file)
again = YARF_import(file)
identical(predict(again, automobile[, -25]), predict(fit, automobile[, -25]))
```

The usual `saveRDS()` and `save()` work after `YARF_serialize(fit)`, or with `YARF(..., serialize = TRUE)`: the trees live in C++, and this puts a copy of them into the R object.

`yarf_duplicate()` builds a model again with the same settings, samples and functions, if you like for other data. Here the information in one variable is taken away:

```{r duplicate}
X = fit$X
set.seed(1)
X$curb_weight = sample(X$curb_weight)
c(original = fit$rmse_oob, shuffled = yarf_duplicate(fit, X = X)$rmse_oob)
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

In what follows, every model is built twice, once with each language, and the output checks that both give the same predictions. The numbers are the same on every system. Only `log()`, `exp()` and the like come from the system, and may differ in the last digit.

## A cost of your own: how much to bake
<!-- part bakery -->

*`cost_single_node_calc_script`, `node_assign_script`, `oob_cost_calculation_script`, `shared_scripts`*

A bakery decides each evening how many loaves to bake. A loaf that is left over costs 1, a customer who is sent away costs 3. The mean demand is the wrong answer: the bakery should bake for the 75th percentile, and the forest should look for days that are alike *in this cost*. We simulate two years. On weekends and holidays, more people come, and it is much less certain how many.

<!-- only r -->
```{r bakery-data}
set.seed(1)
n = 730
bakery = data.frame(weekday = factor(rep(c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"), length.out = n)),
  temperature = round(12 - 10 * cos(2 * pi * (1:n) / 365) + rnorm(n, sd = 3), 1),
  rain = rbinom(n, 1, 0.3), holiday = rbinom(n, 1, 0.05))
weekend = bakery$weekday %in% c("Sat", "Sun")
bakery$demand = round(200 + 80 * weekend - 40 * bakery$rain - 2 * bakery$temperature + 60 * bakery$holiday +
  rnorm(n, sd = ifelse(weekend | bakery$holiday == 1, 50, 15)))
train = 1:500
days = subset(bakery, select = -demand)
```
<!-- end only -->
<!-- data bakery -->

The cost of one day is shared by the split function and the out-of-bag error:

<!-- custom bakery_shared bakery -->

<!-- only r -->
```{r bakery-fit}
usual = YARF(days[train, ], bakery$demand[train], num_trees = 200, nodesize = 20, seed = 1, verbose = FALSE)
in_cpp = YARF(days[train, ], bakery$demand[train], num_trees = 200, nodesize = 20, seed = 1, verbose = FALSE,
  shared_scripts = "bakery_shared.cpp", cost_single_node_calc_script = "bakery.cpp",
  node_assign_script = "bakery.cpp", oob_cost_calculation_script = "bakery.cpp")
in_js = YARF(days[train, ], bakery$demand[train], num_trees = 200, nodesize = 20, seed = 1, verbose = FALSE,
  shared_scripts = js("bakery_shared.js"), cost_single_node_calc_script = js("bakery.js"),
  node_assign_script = js("bakery.js"), oob_cost_calculation_script = js("bakery.js"))
in_cpp

# what 230 new days would have cost
cost = function(baked, demand) mean(ifelse(demand > baked, 3 * (demand - baked), baked - demand))
new = days[-train, ]
actual = bakery$demand[-train]
round(c(mean_forest = cost(predict(usual, new), actual), bakery_forest = cost(predict(in_cpp, new), actual)), 1)
all.equal(predict(in_cpp, new), predict(in_js, new))
```
<!-- end only -->

The out-of-bag cost is now in the bakery's own money. `cost_single_node_calc_script` should return a total over the observations of the node, not a mean, as the costs of the two daughters are added up.

## Another aggregation: price ranges instead of prices
<!-- part prices -->

*`aggregation_script`*

What should a used car of 1985 cost? A seller wants a range, not a number. A quantile regression forest (Meinshausen, 2006) looks at the *training observations* that share leaves with the new car. Each gets a weight, `query.weights()`, and the quantiles are those of the training prices with these weights. The trees themselves are the usual ones.

<!-- custom price_range -->

<!-- only r -->
```{r prices}
data(automobile)
X = subset(automobile, select = -log_price)
price = exp(automobile$log_price)
in_cpp = YARF(X, price, num_trees = 500, nodesize = 10, seed = 1, verbose = FALSE,
  aggregation_script = "price_range.cpp")
cars = c(19, 30, 70)
range = in_cpp$y_oob                              # out of bag: a matrix with a column for each quantile
colnames(range) = c("low", "median", "high")
cbind(X[cars, c("body_style", "horsepower")], round(range[cars, ]), price = price[cars])
mean(price >= range[, 1] & price <= range[, 3])

in_js = YARF(X, price, num_trees = 500, nodesize = 10, seed = 1, verbose = FALSE)
YARF_set_aggregation_method(in_js, js("price_range.js"))
all.equal(predict(in_cpp, X), predict(in_js, X))
```
<!-- end only -->

The ranges are made to hold 80% of the prices. Note the last lines: {{set_aggregation}} changes the aggregation of a forest that is built already.

## Another split function: who benefits from a drug?
<!-- part trial -->

*`cost_both_children_calc_script`, `choose_split_script`, `other_indices`, `Xother`*

In a clinical trial, 1,000 patients got a drug or a placebo at random, and $y$ is how much their blood pressure fell. The question is not who has a large $y$, but for whom the *difference* between drug and placebo is large. No patient shows this difference, so there is nothing to compute a squared error with. But a split can be scored by how far apart the effects in its two daughters are.

One more thing is needed. If the same patients choose the splits and estimate the effects, the leaves with the largest effects are those with the luckiest noise. *Honest* trees (Wager and Athey, 2018) use one half of a sample for the splits and the other half, the `other_indices`, for the leaves.

<!-- only r -->
```{r trial-data}
set.seed(1)
n = 1000
trial = data.frame(age = round(runif(n, 30, 80)), bmi = round(rnorm(n, 28, 4), 1),
  salt = round(runif(n, 2, 14), 1), smoker = rbinom(n, 1, 0.25), exercise = round(rexp(n, 1 / 2), 1))
drug = rbinom(n, 1, 0.5)
true_effect = ifelse(trial$salt > 8, 12, 2)       # it works for those who eat much salt
fall = 0.2 * (trial$age - 55) - 0.5 * (trial$bmi - 28) + true_effect * drug + rnorm(n, sd = 8)
```
<!-- end only -->
<!-- data trial drug true_effect fall -->

<!-- custom trial -->

<!-- only r -->
```{r trial-fit}
halves = lapply(1:200, function(t) sample(n, 700))
arguments = list(X = trial, y = fall, Xother = data.frame(drug = drug), num_trees = 200, mtry = 3, seed = 1, verbose = FALSE,
  bootstrap_indices = lapply(halves, function(half) half[1:350]),
  other_indices = lapply(halves, function(half) half[351:700]), calculate_oob_error = FALSE)
in_cpp = do.call(YARF, c(arguments, cost_both_children_calc_script = "trial.cpp",
  choose_split_script = "trial.cpp", node_assign_script = "trial.cpp"))
estimate = predict(in_cpp, trial)
round(tapply(estimate, ifelse(trial$salt > 8, "much salt", "little salt"), mean), 1)
round(cor(estimate, true_effect), 2)

# what does the first split of each tree use?
first_split = sapply(prediction_nodes(in_cpp, trial[1, ])[[1]], function(node) {
  while (!is.null(node$parent)) node = node$parent
  node$split_attribute
})
table(names(trial)[first_split])

in_js = do.call(YARF, c(arguments, cost_both_children_calc_script = js("trial.js"),
  choose_split_script = js("trial.js"), node_assign_script = js("trial.js")))
all.equal(estimate, predict(in_js, trial))
```
<!-- end only -->

The true effects are 12 and 2. The forest was never told that salt matters, but almost whenever salt is among the three features that the first split may use, it is chosen. Age and BMI change the blood pressure, but not what the drug does, and the forest is not misled by them. The averages are pulled towards each other, as leaves near the cutoff mix both kinds of patients.

## Curves instead of numbers: when do machines fail?
<!-- part survival -->

*`cost_both_children_calc_script`, `choose_split_script`, `node_assign_script` with several numbers, `output_names`*

A factory follows 800 machines for up to 36 months. Those that still run at the end, or that were sold before, are *censored*: we only know that they lasted at least so long. Leaving them out would make machines look worse than they are. A random survival forest (Ishwaran et al., 2008) splits where the log-rank test finds the largest difference between the lifetimes on both sides, and each leaf predicts a Kaplan-Meier curve.

<!-- only r -->
```{r survival-data}
set.seed(1)
n = 800
machines = data.frame(load = round(runif(n, 20, 100)), temperature = round(rnorm(n, 60, 10)),
  serviced = rbinom(n, 1, 0.5), age = round(runif(n, 0, 15)))
rate = 0.03 * exp(0.03 * (machines$load - 60) - 1 * machines$serviced)
lifetime = ceiling(rexp(n, rate))
sold = sample(6:60, n, replace = TRUE)
months = pmin(lifetime, sold, 36)
failed = as.numeric(lifetime <= pmin(sold, 36))
mean(failed)
```
<!-- end only -->
<!-- data machines months failed rate -->

<!-- custom survival -->

<!-- only r -->
```{r survival-fit}
arguments = list(X = machines, y = months, Xother = data.frame(failed = failed), num_trees = 200, mtry = 2,
  nodesize = 80, output_names = c("12 months", "24 months", "36 months"), seed = 1, verbose = FALSE)
in_cpp = do.call(YARF, c(arguments, cost_both_children_calc_script = "survival.cpp",
  choose_split_script = "survival.cpp", node_assign_script = "survival.cpp"))
new = data.frame(load = c(30, 90, 90), temperature = 60, serviced = c(1, 1, 0), age = 5)
cbind(new[, c("load", "serviced")], round(predict(in_cpp, new), 2))
round(exp(-0.03 * exp(0.03 * (new$load - 60) - new$serviced) %o% c(12, 24, 36)), 2) # the truth

in_js = do.call(YARF, c(arguments, cost_both_children_calc_script = js("survival.js"),
  choose_split_script = js("survival.js"), node_assign_script = js("survival.js")))
all.equal(predict(in_cpp, new), predict(in_js, new))
```
<!-- end only -->

If the leaves return several numbers, predictions are a matrix with a column for each. The curves are close to the truth, though six in ten machines never failed while they were watched.

## Two outcomes at once: yield and protein of wheat
<!-- part wheat -->

*`cost_single_node_calc_script`, `node_assign_script`, and `oob_cost_calculation_script` with the row and the data*

Wheat is paid by weight and by protein, and the two pull against each other: more rain gives more grain with less protein in it. One forest for both finds fields that are alike in both. The second outcome comes in `Xother`, where functions can see it but trees cannot split on it.

<!-- only r -->
```{r wheat-data}
set.seed(1)
n = 500
fields = data.frame(nitrogen = round(runif(n, 0, 200)), rain = round(runif(n, 200, 700)), clay = round(runif(n, 5, 50)))
yield = 3 + 3 * (1 - exp(-fields$nitrogen / 60)) + 0.005 * (fields$rain - 450) + rnorm(n, sd = 0.5)
protein = 11 + 0.015 * fields$nitrogen - 0.005 * (fields$rain - 450) + rnorm(n, sd = 0.5)
```
<!-- end only -->
<!-- data fields yield protein -->

<!-- custom wheat -->

<!-- only r -->
```{r wheat-fit}
arguments = list(X = fields, y = yield, Xother = data.frame(protein = protein), num_trees = 100,
  output_names = c("yield", "protein"), seed = 1, verbose = FALSE)
in_cpp = do.call(YARF, c(arguments, cost_single_node_calc_script = "wheat.cpp", node_assign_script = "wheat.cpp",
  oob_cost_calculation_script = "wheat.cpp"))
new = data.frame(nitrogen = c(20, 180, 180), rain = c(450, 300, 600), clay = 25)
cbind(new, round(predict(in_cpp, new), 1))
in_cpp$y_oob_average_cost
c(yield = cor(in_cpp$y_oob[, 1], yield)^2, protein = cor(in_cpp$y_oob[, 2], protein)^2)

in_js = do.call(YARF, c(arguments, cost_single_node_calc_script = js("wheat.js"), node_assign_script = js("wheat.js"),
  oob_cost_calculation_script = js("wheat.js")))
all.equal(predict(in_cpp, new), predict(in_js, new))
```
<!-- end only -->

## Lines in the leaves: heating a house
<!-- part heating -->

*`cost_single_node_calc_script`, `node_assign_script`, `leaf_predict_script`*

The colder it is, the more a house needs for heating, in a straight line, up to about 16 degrees. How steep the line is depends on the house. A tree has to draw this line as a staircase, and for a night that is colder than all that it has seen, it is flat. So let each leaf keep a line instead of a mean: `assignYhatToNode` fits it and stores it with the node, and `predictAtLeaf` uses it for each observation.

The split function should know about this. The usual one looks for daughters whose *means* fit well, and so spends its splits on the temperature. This one looks for daughters where a *line* fits well, and so can split on what changes the line: insulation, area, and the 16 degrees.

<!-- only r -->
```{r heating-data}
set.seed(1)
n = 400
houses = data.frame(temperature = round(runif(n, -5, 25), 1), area = round(runif(n, 60, 200)), insulated = rbinom(n, 1, 0.5))
kwh = function(h) 8 + 0.02 * h$area * ifelse(h$insulated == 1, 0.5, 1) * pmax(16 - h$temperature, 0)
used = kwh(houses) + rnorm(n, sd = 2)
```
<!-- end only -->
<!-- data houses used -->

<!-- custom heating -->

<!-- only r -->
```{r heating-fit}
usual = YARF(houses, used, num_trees = 200, mtry = "all", seed = 1, verbose = FALSE)
lines = function(file) YARF(houses, used, num_trees = 200, mtry = "all", nodesize = 20, seed = 1, verbose = FALSE,
  cost_single_node_calc_script = file, node_assign_script = file, leaf_predict_script = file)
in_cpp = lines("heating.cpp")
in_js = lines(js("heating.js"))
round(c(means = usual$rmse_oob, lines = in_cpp$rmse_oob), 2)
cold_night = data.frame(temperature = -12, area = 150, insulated = 0)   # colder than all of the data
round(c(means = predict(usual, cold_night), lines = predict(in_cpp, cold_night), truth = kwh(cold_night)), 1)
all.equal(predict(in_cpp, houses), predict(in_js, houses))
```
<!-- end only -->

The noise has a standard deviation of 2, so no forest can have an error below that. Whether such a split function pays off in general is the question of [the bakeoff](#a-bakeoff-of-split-functions).

## Splits of another form: loans and incomes
<!-- part loans -->

*`split_candidates_script`, `split_direction_script`, `mtry = 0`*

Whether someone can pay back a loan depends less on the loan or the income than on their ratio. A tree that splits on one of them at a time has to approximate the slanted border between safe and risky with many small steps. With `trySplits`, YARF also tries splits on the ratio, and they compete with the usual ones. `goesRight` says on which side an observation belongs, in training and in prediction. (With `mtry = 0`, only your own splits are tried.)

<!-- only r -->
```{r loans-data}
set.seed(1)
n = 5000
loans = data.frame(log_loan = rnorm(n, 11, 0.7), log_income = rnorm(n, 10.6, 0.5), age = round(runif(n, 21, 70)),
  years_employed = round(rexp(n, 1 / 6), 1))
risk = plogis(10 * (loans$log_loan - loans$log_income - 0.8))
outcome = factor(ifelse(rbinom(n, 1, risk) == 1, "default", "repaid"))
train = 1:500
```
<!-- end only -->
<!-- data loans outcome -->

<!-- custom loans -->

<!-- only r -->
```{r loans-fit}
arguments = list(X = loans[train, ], y = outcome[train], num_trees = 300, nodesize = 10, seed = 1, verbose = FALSE)
usual = do.call(YARF, arguments)
in_cpp = do.call(YARF, c(arguments, split_candidates_script = "loans.cpp", split_direction_script = "loans.cpp"))
in_js = do.call(YARF, c(arguments, split_candidates_script = js("loans.js"), split_direction_script = js("loans.js")))
wrong = function(model) mean(predict(model, loans[-train, ]) != outcome[-train])
round(c(usual_splits = wrong(usual), with_ratios = wrong(in_cpp),
  true_border = mean(ifelse(risk > 0.5, "default", "repaid")[-train] != outcome[-train])), 3)
all.equal(predict(in_cpp, loans), predict(in_js, loans))
```
<!-- end only -->

`true_border` is the error of someone who knows the true risk and still cannot foresee the luck of each borrower. With the ratios, 500 loans are enough to come about as close as one can.

## What is tried, and where: a clinic's rules
<!-- part clinic -->

*`mtry_script`, `split_vals_script`, `make_node_to_leaf_script`, `missing_direction_script`, `after_node_birth_function_script`*

A model that doctors are to use has to follow their rules. In this simulated clinic, we predict the days that patients with a risk of diabetes will spend in hospital:

- Age, BMI and blood pressure are always at hand, but the blood test (HbA1c) costs money, so the trees should rely on it less.
- Cutoffs should be those that doctors know, such as a BMI of 30, and not 29.35.
- A leaf should stand for at least 15 different patients.
- The blood test is missing mostly for patients who look healthy, so a missing value belongs with the low ones.

<!-- only r -->
```{r clinic-data}
set.seed(1)
n = 600
patients = data.frame(age = round(runif(n, 30, 85)), bmi = round(rnorm(n, 29, 5), 1),
  pressure = round(rnorm(n, 135, 18)), hba1c = round(rgamma(n, 30, 5), 1))
hospital_days = pmax(0, 1 + 0.05 * (patients$age - 50) + 2 * (patients$bmi > 35) + 3 * (patients$hba1c > 6.5) + rnorm(n))
patients$hba1c[patients$hba1c < 6 & runif(n) < 0.7] = NA
```
<!-- end only -->
<!-- data patients hospital_days -->

<!-- custom clinic -->

<!-- only r -->
```{r clinic-fit}
rules = function(file) list(mtry_script = file, split_vals_script = file, make_node_to_leaf_script = file,
  missing_direction_script = file, after_node_birth_function_script = file)
arguments = list(X = patients, y = hospital_days, num_trees = 200, seed = 1, verbose = FALSE)
usual = do.call(YARF, arguments)
in_cpp = do.call(YARF, c(arguments, rules("clinic.cpp")))
in_js = do.call(YARF, c(arguments, rules(js("clinic.js"))))
round(c(usual = usual$rmse_oob, clinic_rules = in_cpp$rmse_oob), 2)

# every cutoff that the forest uses for the BMI (column 2)
cutoffs = function(model) {
  nodes = unlist(lapply(prediction_nodes(model, patients[1:20, ]), function(trees) lapply(trees, function(leaf) leaf$parent)), recursive = FALSE)
  sort(unique(unlist(lapply(nodes, function(node) if (isTRUE(node$split_attribute == 2)) node$split_value))))
}
cutoffs(in_cpp)
length(cutoffs(usual))
all.equal(predict(in_cpp, patients), predict(in_js, patients))
```
<!-- end only -->

What `nodeAfterNodeBirth` stored with the nodes can be used by functions that run later. Here, only trees that put a patient into a leaf where the outcomes are close to each other may predict:

<!-- only r -->
```{r clinic-info}
predict_if(in_cpp, patients[1:3, ], "bool predictIf(Node& leaf) { return leaf.other_info.at(\"sd\")[0] < 1.2; }")
predict_if(in_js, patients[1:3, ], js("function predictIf(leaf) { return leaf.get_other_info('sd')[0] < 1.2; }"))
```
<!-- end only -->

## The order of growth: short rules for wine
<!-- part priority -->

*`split_priority_script`, `max_leaves`*

With `max_leaves`, a tree is a short list of rules, and the order in which nodes are split decides which ones. By default, the split that saves most comes first, which can give one long chain of conditions. If somebody has to read the rules, short ones are better. This priority halves what a split saves with each level:

<!-- custom short_rules -->

<!-- only r -->
```{r priority}
data(benchmark_datasets)
wine = subset(wine.red, select = -quality)
grade = as.numeric(wine.red$quality)
arguments = list(X = wine, y = grade, num_trees = 200, max_leaves = 12, seed = 1, verbose = FALSE)
usual = do.call(YARF, arguments)
in_cpp = do.call(YARF, c(arguments, split_priority_script = "short_rules.cpp"))
in_js = do.call(YARF, c(arguments, split_priority_script = js("short_rules.js")))
depth = function(model) mean(get_tree_num_nodes_leaves_max_depths(model)$max_depths)
rbind(usual = c(depth = depth(usual), rmse = usual$rmse_oob), short_rules = c(depth(in_cpp), in_cpp$rmse_oob))
all.equal(predict(in_cpp, wine), predict(in_js, wine))
```
<!-- end only -->

## Trees that learn from each other: boosting
<!-- part boosting -->

*`prepare_tree_script`, `trees_per_round`, `aggregation_script`*

The trees of a random forest do not know of each other. `prepareTree` is called before each tree is grown, when the trees before it are complete, and may change the responses, weights and samples of the new one. If each small tree is fitted to what the trees before it have left over, and the forest predicts the sum, this is gradient boosting (Friedman, 2001).

<!-- custom boosting -->

<!-- only r -->
```{r boosting}
data(automobile)
set.seed(1)
train = sample(nrow(automobile), 150)
X = subset(automobile, select = -log_price)
y = automobile$log_price
arguments = list(X = X[train, ], y = y[train], num_trees = 150, max_leaves = 6, seed = 1, verbose = FALSE,
  bootstrap_indices = rep(list(seq_along(train)), 150), calculate_oob_error = FALSE) # each tree sees all, so nothing is out of bag
in_cpp = do.call(YARF, c(arguments, prepare_tree_script = "boosting.cpp", aggregation_script = "boosting.cpp"))
in_js = do.call(YARF, c(arguments, prepare_tree_script = js("boosting.js"), aggregation_script = js("boosting.js")))
single_trees = do.call(YARF, arguments)
rmse = function(model) sqrt(mean((predict(model, X[-train, ]) - y[-train])^2))
round(c(averaged = rmse(single_trees), boosted = rmse(in_cpp)), 3)
all.equal(predict(in_cpp, X), predict(in_js, X))
```
<!-- end only -->

The same small trees are of more use when they build on each other. `trees_per_round` prepares several trees at once, which can then be built on several cores but cannot learn from each other.

## Enough trees
<!-- part patience -->

*`convergence_script`*

With {{until_convergence}}, your own rule can decide when to stop. This one has patience for 50 trees:

<!-- custom patience -->

<!-- only r -->
```{r patience}
library(YARF)
data(benchmark_datasets)
wine = subset(wine.red, select = -quality)
grade = as.numeric(wine.red$quality)
finish = function(model) {
  model = YARF_wait(model)        # until it has converged
  c(trees = YARF_progress(model, console_message = FALSE)$num_trees_completed, rmse = model$rmse_oob)
}
in_cpp = finish(YARF(wine, grade, fit_until_convergence = TRUE, convergence_script = "patience.cpp", seed = 1, verbose = FALSE))
in_js = finish(YARF(wine, grade, fit_until_convergence = TRUE, convergence_script = js("patience.js"), seed = 1, verbose = FALSE))
rbind(in_cpp, in_js)
```
<!-- end only -->

## After the fit
<!-- part after -->

*`predict_if_script`, `prune_if_script`, `prox_single_node_calc_script`, `print_at_split_node_script`, `print_at_leaf_script`*

Some functions work on a forest that is built already. Here are five for the prices of cars, all in one file:

<!-- custom after_the_fit -->

<!-- only r -->
```{r after}
data(automobile)
X = subset(automobile, select = -log_price)
y = automobile$log_price
grow = function() YARF(X, y, num_trees = 200, seed = 1, verbose = FALSE)
fit = grow()

# only trees where the car is among at least 8 others
large_leaves = YARF(X, y, num_trees = 200, nodesize = 20, seed = 1, verbose = FALSE)
round(exp(predict_if(large_leaves, X[1:3, ], "after_the_fit.cpp")))
round(exp(predict_if(large_leaves, X[1:3, ], js("after_the_fit.js"))))

# how the spread of prices falls on the way of the first car through the first tree
way = proximity_info(fit, X[1, ], "after_the_fit.cpp")
way$path[, 1]
round(way$vals[[1]][[1]], 2)
all.equal(way, proximity_info(fit, X[1, ], js("after_the_fit.js")))
```
<!-- end only -->

Pruning changes the model itself, and all copies of it. {{r: `yarf_duplicate()` makes a model that is independent of the first.}}

<!-- only r -->
```{r prune}
leaves = function(model) mean(get_tree_num_nodes_leaves_max_depths(model)$num_leaves)
pruned = grow()
prune_YARF_model(pruned, "after_the_fit.cpp")
pruned = YARF_update_with_oob_results(pruned)
rbind(full = c(leaves = leaves(fit), rmse = fit$rmse_oob), pruned = c(leaves(pruned), pruned$rmse_oob))
pruned_js = grow()
prune_YARF_model(pruned_js, js("after_the_fit.js"))
all.equal(predict(pruned, X), predict(pruned_js, X))
```

And a drawing of a tree, with prices in dollars at the leaves and what each split explains:

```{r draw}
small = YARFCART(X, y, max_leaves = 6, seed = 1, calculate_oob_error = FALSE, verbose = FALSE)
illustrate_trees(small, trees = 1, title = "car_tree", font_family = "sans", length_in_px_per_half_split = 45,
  print_at_split_node_script = js("after_the_fit.js"), print_at_leaf_script = js("after_the_fit.js"))
```
<!-- end only -->
<!-- figure car_tree A regression tree for the logarithm of the price of a car, with six leaves. Each split shows its rule and how much it explains, and each leaf a price in dollars. -->

# A bakeoff of split functions
<!-- part bakeoff -->

Does it pay to replace the split function? That depends on the data, so here are three split functions and three kinds of data. The split functions are

- *squared error*, the usual one: daughters whose means fit well;
- *line*: daughters where a line on the temperature fits well, with lines in the leaves. This is [the file of the heating example](#lines-in-the-leaves-heating-a-house), unchanged;
- *absolute error*: daughters whose medians fit well, in the sum of the absolute errors, with medians in the leaves. One wild response then counts by its distance and not by the square of it.

<!-- custom absolute_error -->

A fourth forest has lines in its leaves but the usual split function. It tells what is due to the splits and what to the leaves.

The data are heating bills again, with two features that do not matter, the number of people and the wind. In each replication, all forests get the same 300 houses and the same random numbers:

- *lines*: the energy used is a line up to 16 degrees, as before;
- *steps*: the heating is off, on, or on full, so that there is no line at all;
- *bad records*: lines, but one meter in twenty was read wrongly, with an error of standard deviation 60.

Each forest chooses its `nodesize`, 5 or 20, by its own out-of-bag error, as one would do with real data. The errors are those from the true energy use at 1,000 new houses.

<!-- only r -->
```{r bakeoff-code}
new_houses = function(n) data.frame(temperature = round(runif(n, -5, 25), 1), area = round(runif(n, 60, 200)),
  insulated = rbinom(n, 1, 0.5), people = sample(1:5, n, replace = TRUE), wind = round(rexp(n, 1 / 10)))
line_use = function(h) 8 + 0.02 * h$area * ifelse(h$insulated == 1, 0.5, 1) * pmax(16 - h$temperature, 0)
step_use = function(h) 8 + 20 * (h$temperature < 16) + 15 * (h$temperature < 8 & h$area > 120 & h$insulated == 0)
worlds = list(
  "lines" = list(use = line_use, noise = function(n) rnorm(n, sd = 2)),
  "steps" = list(use = step_use, noise = function(n) rnorm(n, sd = 2)),
  "bad records" = list(use = line_use, noise = function(n) rnorm(n, sd = 2) + rbinom(n, 1, 0.05) * rnorm(n, sd = 60)))

line_leaves = list(node_assign_script = "heating.cpp", leaf_predict_script = "heating.cpp")
forests = list(
  "squared error (usual)" = list(),
  "squared error, line leaves" = line_leaves,
  "line" = c(line_leaves, cost_single_node_calc_script = "heating.cpp"),
  "absolute error" = list(cost_single_node_calc_script = "absolute_error.cpp", node_assign_script = "absolute_error.cpp"))

one_replication = function(r, world) {
  set.seed(r)
  X = new_houses(300)
  y = worlds[[world]]$use(X) + worlds[[world]]$noise(300)
  X_new = new_houses(1000)
  do.call(rbind, lapply(names(forests), function(name) {
    fits = lapply(c(5, 20), function(nodesize) do.call(YARF, c(list(X = X, y = y, num_trees = 100, mtry = 3,
      nodesize = nodesize, seed = r, verbose = FALSE), forests[[name]])))
    best = fits[[which.min(sapply(fits, function(fit) fit$rmse_oob))]]
    off = predict(best, X_new) - worlds[[world]]$use(X_new)
    data.frame(r, world, forest = name, RMSE = sqrt(mean(off^2)), MAE = mean(abs(off)))
  }))
}
results = do.call(rbind, lapply(names(worlds), function(world) do.call(rbind, lapply(1:25, one_replication, world = world))))
```

The means over 25 replications:

```{r bakeoff-table, results="asis"}
results$world = factor(results$world, names(worlds))
results$forest = factor(results$forest, names(forests))
table_of = function(measure) knitr::kable(tapply(results[[measure]], results[c("forest", "world")], mean), digits = 2, caption = measure)
table_of("RMSE")
table_of("MAE")
```

All forests see the same data, so they can be compared within each replication. This is how much larger or smaller the error is than that of the usual forest, in percent, with two standard errors:

```{r bakeoff-difference, results="asis"}
change = function(measure) {
  error = tapply(results[[measure]], results[c("r", "forest", "world")], mean)
  percent = 100 * (error[, -1, ] / error[, c(1, 1, 1), ] - 1)
  text = sprintf("%+.0f ± %.0f", round(apply(percent, 2:3, mean)) + 0, 2 * apply(percent, 2:3, sd) / sqrt(nrow(percent)))
  knitr::kable(matrix(text, 3, dimnames = dimnames(percent)[2:3]), align = "r", caption = paste("Change of the", measure, "in percent"))
}
change("RMSE")
change("MAE")
```

```{r bakeoff-plot, echo=FALSE, fig.width=7.5, fig.height=5, fig.alt="The errors of the four forests in the 25 replications, for lines, steps and bad records. The tables above have their means."}
long = rbind(data.frame(results[c("world", "forest")], measure = "RMSE", error = results$RMSE),
  data.frame(results[c("world", "forest")], measure = "MAE", error = results$MAE))
long$measure = factor(long$measure, c("RMSE", "MAE"))
ggplot2::ggplot(long, ggplot2::aes(forest, error, fill = forest)) +
  ggplot2::geom_boxplot(outlier.size = 0.6, linewidth = 0.3) +
  ggplot2::facet_grid(measure ~ world, scales = "free_y") +
  ggplot2::scale_fill_manual(values = c("#2a78d6", "#a9cbf2", "#1baf7a", "#eb6834"), name = NULL) +
  ggplot2::guides(fill = ggplot2::guide_legend(nrow = 1)) +
  ggplot2::expand_limits(y = 0) +
  ggplot2::labs(x = NULL, y = "error (kWh)") +
  ggplot2::theme_minimal() +
  ggplot2::theme(axis.text.x = ggplot2::element_blank(), panel.grid.major.x = ggplot2::element_blank(), legend.position = "bottom")
```
<!-- end only -->

What the bakeoff says:

- **Where the data have the shape that a split function looks for, it pays off well.** With lines, the line split function lowers the RMSE by 29% and the MAE by 27%. This is due to the splits and not to the leaves: with lines in the leaves but the usual splits, nothing is gained.
- **It cost nothing here where that shape is missing.** With steps, the line forest is still a little better than the usual one.
- **Robustness has a price.** With one bad record in twenty, absolute errors lower the RMSE by 9% and the MAE by 11%. Without bad records they are worse, and with steps by a third. The line split function did as well on the bad records.
- **RMSE and MAE agree** on all of this, so it does not depend on how the errors are measured.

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

{{r: The vignette "Getting started with YARF" has short versions of honest trees, linear leaves, oblique splits and boosting. The help pages of each function have more examples and all details.}} If you write a function that others could use, or miss a step that cannot be replaced, please open an [issue](https://github.com/kapelner/YARF/issues).

# References

- Breiman, L. (2001). Random forests. *Machine Learning* 45(1), 5-32. [doi:10.1023/A:1010933404324](https://doi.org/10.1023/A:1010933404324)
- Friedman, J. H. (1991). Multivariate adaptive regression splines. *The Annals of Statistics* 19(1), 1-67. [doi:10.1214/aos/1176347963](https://doi.org/10.1214/aos/1176347963)
- Friedman, J. H. (2001). Greedy function approximation: a gradient boosting machine. *The Annals of Statistics* 29(5), 1189-1232. [doi:10.1214/aos/1013203451](https://doi.org/10.1214/aos/1013203451)
- Guillame-Bert, M., Bruch, S., Stotz, R. and Pfeifer, J. (2023). Yggdrasil decision forests: a fast and extensible decision forests library. *Proceedings of the 29th ACM SIGKDD Conference on Knowledge Discovery and Data Mining*, 4068-4077. [doi:10.1145/3580305.3599933](https://doi.org/10.1145/3580305.3599933)
- Ishwaran, H., Kogalur, U. B., Blackstone, E. H. and Lauer, M. S. (2008). Random survival forests. *The Annals of Applied Statistics* 2(3), 841-860. [doi:10.1214/08-AOAS169](https://doi.org/10.1214/08-AOAS169)
- Jamieson, K. and Talwalkar, A. (2016). Non-stochastic best arm identification and hyperparameter optimization. *Proceedings of the 19th International Conference on Artificial Intelligence and Statistics*, PMLR 51, 240-248. [proceedings.mlr.press](https://proceedings.mlr.press/v51/jamieson16.html)
- Kapelner, A. and Bleich, J. (2015). Prediction with missing data via Bayesian additive regression trees. *Canadian Journal of Statistics* 43(2), 224-239. [doi:10.1002/cjs.11248](https://doi.org/10.1002/cjs.11248)
- Ke, G., Meng, Q., Finley, T., Wang, T., Chen, W., Ma, W., Ye, Q. and Liu, T.-Y. (2017). LightGBM: a highly efficient gradient boosting decision tree. *Advances in Neural Information Processing Systems* 30, 3146-3154.
- Lopes, M. E. (2019). Estimating the algorithmic variance of randomized ensembles via the bootstrap. *The Annals of Statistics* 47(2), 1088-1112. [doi:10.1214/18-AOS1707](https://doi.org/10.1214/18-AOS1707)
- Meinshausen, N. (2006). Quantile regression forests. *Journal of Machine Learning Research* 7(35), 983-999. [jmlr.org](https://www.jmlr.org/papers/v7/meinshausen06a.html)
- Pedregosa, F. et al. (2011). Scikit-learn: machine learning in Python. *Journal of Machine Learning Research* 12, 2825-2830.
- Shi, T. and Horvath, S. (2006). Unsupervised learning with random forest predictors. *Journal of Computational and Graphical Statistics* 15(1), 118-138. [doi:10.1198/106186006X94072](https://doi.org/10.1198/106186006X94072)
- Twala, B. E. T. H., Jones, M. C. and Hand, D. J. (2008). Good methods for coping with missing data in decision trees. *Pattern Recognition Letters* 29(7), 950-956. [doi:10.1016/j.patrec.2008.01.010](https://doi.org/10.1016/j.patrec.2008.01.010)
- Wager, S. and Athey, S. (2018). Estimation and inference of heterogeneous treatment effects using random forests. *Journal of the American Statistical Association* 113(523), 1228-1242. [doi:10.1080/01621459.2017.1319839](https://doi.org/10.1080/01621459.2017.1319839)
- Wright, M. N. and Ziegler, A. (2017). ranger: a fast implementation of random forests for high dimensional data in C++ and R. *Journal of Statistical Software* 77(1), 1-17. [doi:10.18637/jss.v077.i01](https://doi.org/10.18637/jss.v077.i01)
