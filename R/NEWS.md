# YARF 2.0.0

The Java engine is replaced by a C++ engine, and custom functions are written in C++. **Java, rJava and YARFJARs are no
longer needed**, and `options(java.parameters = ...)` has no effect. With the same random numbers and bootstrap indices, the new
engine gave the same trees, costs and predictions as the Java engine, bit for bit, on 22 models, apart from the change to
constant nodes below. Only then were the random numbers and the regression split rule changed.

## License

* YARF is now under the **MIT License**, no longer the GPL-3, with the agreement of all its authors (Adam Kapelner, Matt Olson and Abhinav Patil).
  It may be used in other software, closed or open, as long as the copyright notice is kept. Versions before 2.0.0 stay under the GPL-3.

## Breaking changes

* Regression trees split where the sum of the squared errors of the two daughters is lowest, the usual CART criterion. Before, each sum of
  squared errors was also weighted by the number of observations in the daughter, so their size counted twice. **Results of all regression
  models change.** In 30 simulations with the Friedman function (n = 500, p = 10), the test RMSE fell
  by 12%, from 2.61 to 2.29, the same as that of ranger. Classification (the mean Gini impurity,
  weighted by size) was right and does not change.
* A custom `cost_single_node_calc_script` for regression without a `cost_both_children_calc_script`: the costs of the daughters are now
  summed, as documented, not averaged by size. It should return a total over the observations of the node, not a mean.
* Results for a fixed `seed` change: every tree now has random numbers of its own. Before, all trees of a model with a `seed` used the
  same ones, so all of them tried the same `mtry` features at the root, which made the trees more alike than they should be.
  Models without a `seed` were not affected. The random numbers now come from the xoshiro256++ generator instead of Java's.
* Custom functions (all arguments ending in `_script`, and `shared_scripts`) are written in C++ instead of JavaScript, and compiled
  when they are used. See `?YARF_custom_functions`. Java no longer comes with the JavaScript engine that they needed (since Java 15).
* `seed` fixes the whole forest. The default bootstrap samples came from R's `sample()`, so two models with the same `seed` differed unless
  `set.seed()` was called too. They now come from the seeds of the trees. **Results of all models without `bootstrap_indices` change.**
* Models saved by 1.x hold Java objects and cannot be read. Please build them again.
* `saveRDS()` files of models that a development version of 2.0.0 saved with `serialize = TRUE` cannot be read any more. Write them with `YARF_export()` there; those files can be read.
* The component `java_YARF` of a model is gone; `forest` holds the C++ forest.
* `prediction_nodes()` and `compute_raw_proximity_info()` return nodes as `YARFNode` lists, not as references to Java objects:
  `node$cost` instead of `node$cost()`. See `?prediction_nodes`.
* `illustrate_trees()` draws with R's graphics, places leaves evenly, and writes "png" and "jpg" but no "gif" files.
* `debug_log` is ignored, with a warning.
* `fit_until_convergence` stops when the estimated distance of the error from that of infinitely many trees is at most `tolerance` (#3). The
  old rule averaged the changes from tree to tree, which cancel each other, so it was met sooner or later whatever the distance. `tolerance` now has units: R^2,
  the misclassification rate, or the custom cost. Its default is 0.001 for a regression and 0.005 for a classification, no longer 0.01 for
  both, and it must be given with a custom cost. `YARF_progress()` tells the distance and how many trees are needed. See `?YARF`.
* **Results no longer depend on the computer or on the number of cores**, but for the last digit of `log()`, `exp()` and the like in custom functions. For this, some results change:
    * The split into validation and test and the permutations of `cov_importance_test()` and `model_fit_test()` come from the seed of the model, no longer from R's random numbers.
      So `set.seed()` before a test has no effect. `cov_importance_test()` has a new argument `seed` for other permutations.
    * With `fit_until_convergence`, trees are judged in the order of their numbers, and those that other cores have built beyond the last one needed are left out. The number
      of trees depended on the number of cores and on chance.
    * The sums of the out-of-bag errors use compensated summation, not `long double`, which has fewer digits on Apple's processors. This can change the last digit.
    * Custom functions in C++ are compiled without fused multiply-adds and without the vectorization of Eigen, whatever the flags of your compiler. With `-march=native`, they could
      give other trees than elsewhere. Functions that mostly add up long Eigen vectors take up to 1.5 times as long.
* `YARFMissForest()` is gone. The trees handle missing values themselves, so it is not needed to fit or predict. To fill in a data set, use the package missForest.

* `benchmark_datasets` no longer has `ankara`, `baseball`, `boston`, `compactiv`, `ozone` and `pole`, whose terms conflict with the
  package's license or are not stated.

## New features

* All checks of arguments, defaults, messages and printed texts are in a C++ interface (`bindings/cpp`), which R uses, and which a C interface (`bindings/c`) gives to other languages. R's functions, arguments and results are the same, but
  some errors about arguments of the wrong type have other words. The packages checkmate, readr and stringr are not needed any more.
* `model_fit_test()` without a `model_fit` can have factors in `X`. Missing values are an error that says so.

* `monotone = c(age = 1, distance = -1)`: predictions only rise, or only fall, in these columns. This holds for every tree, the forest, class probabilities and votes, also after pruning and shrinking.
* `interaction_constraints = list(c("age", "income"), c("age", "region"))`: only columns of the same group are split below one another. A column in no group only meets itself.
* `feature_penalty = 0.5`: the gain of a split counts less if its column is not used yet, so that the forest uses fewer columns (regularized random forests, Deng and Runger, 2012).
* `split_rule = "entropy"` splits classifications by the information gain, instead of the Gini impurity.
* `split_rule = "poisson"`, `"absolute"` and `"rank"` split regressions by Poisson deviances, absolute errors (leaves then predict medians) and ranks (Wilcoxon forests), for counts, heavy tails and outliers.
* `factors = "ordered"` splits the levels of a factor into two groups, instead of splitting off one level at a time: the levels are ordered by the response, once for each tree. A factor is then one feature.
* `split_rule = "extratrees"` builds extremely randomized trees (Geurts et al., 2006): only `num_random_splits` random values of each feature are tried in a node, and nothing is sorted.
* `YARF_shrink()` shrinks the leaves of a finished regression forest towards the nodes above them (hierarchical shrinkage; Agarwal et al., 2022), and `prune_YARF_model(prune = "alpha")` prunes its trees where there is little signal (alpha-trimming;
  Surjanovic et al., 2024). `lambda` and `alpha` are chosen by the out-of-bag error, without a new fit. Copies and permutation tests of such a model are changed in the same way.
* Models pruned by a `prune_if_script` can no longer be tested with `cov_importance_test()`: it compared the pruned trees with full ones.
* `YARF_update()` adds observations to the training data of a model, takes some out, or both. The result is the forest that `YARF()` builds from these data with the same seed and settings, not an approximation.
  Regressions with `poisson_bootstrap = TRUE` that use neither missing values nor most special settings are not built again as a whole: the trees change only where they must, with the same result to the last digit.
  `stream_max_memory_cache` limits what a model keeps in memory to make its next update faster, by default to 2 gigabytes. It changes only the time, not the forest.
  Models of `YARF_boost_once()`, `YARF_offset()`, `YARF_mixed()` and `YARF_local_linear()` cannot be updated yet, which is an error.
* `YARF_add_trees()` adds trees to a finished model, with the same result as if all had been built at once, and `YARF_merge()` joins models that were built apart on the same data.
* `predict(type = "shap")` tells how much each column of the data has moved each prediction: exact SHAP values (Lundberg et al., 2020), in the engine. A factor is one column, and a classification has values for each class.
* `predict(se = TRUE)` also gives standard errors, for regressions and for class probabilities: about how much the prediction would vary with other training data, computed from the one forest by the infinitesimal
  jackknife (Wager et al., 2014). They are not for an interval that a new response falls into, leave out the bias, and need at least as many trees as there are observations. They are best with `replace = FALSE`. `se_method = "jack"` is the jackknife after bootstrap, and
  `se_calibrate = TRUE` takes out the noise of too few trees, so that the standard error of a row depends on the others. These are the two methods of ranger: for the same trees and samples, both packages give the same numbers,
  except that YARF corrects the jackknife for the size of the samples too. See `?predict.YARF`.
* `predict(interval = "oob", level = 0.95)` gives prediction intervals for a regression, as a matrix with the columns `fit`, `lwr` and `upr`: the prediction plus quantiles of the out-of-bag errors (Zhang et al., 2020), without a new forest.
  The level holds on average over all rows, not for each, as all intervals have the same width. Weights, clusters and custom aggregations are supported.
* `predict()` for a YARF model stops if it gets an argument that it does not know. Before, a misspelled one was ignored.
* `predict(interval = "conformal", level = 0.95)` gives an interval that a new response falls into, or for a classification a set of classes, from the trees without each training observation: the jackknife+-after-bootstrap (Kim, Xu and
  Barber, 2020). At the level 0.95, new responses are mostly in them in about 95% of the cases. At least 90% on average are guaranteed whatever the distribution of the data is, which is proved in full if the number of trees is drawn at random, see the help. Whole clusters are left out together.
  `benchmarking/conformal` compares them with simpler ones.
* `predict(interval = "local", level = 0.95)` gives prediction intervals of a regression from the out-of-bag errors of observations that are similar to the row (Lu and Hardin, 2021), so their width differs between rows. `predict(type = "local_error")` gives the bias and the mean squared
  error of each prediction from the same errors. In `benchmarking/local_errors`, the intervals were better than those of `interval = "oob"` on 10 of 15 data sets and worse on 2,
  and predictions without their bias had a lower error on 13 and a higher one with pure noise. There is no guarantee, and intervals are still too narrow where the noise depends on a feature that the mean does not depend on.
* `YARF_proximity()` gives the proximities of observations as a matrix, computed in the engine: the usual ones, those out of bag, and those of RF-GAP (Rhodes et al., 2023), with which the average of the
  responses is exactly the out-of-bag prediction. `YARF_outliers()` finds observations that are far from their class, and `YARF_map()` gives each observation a place, such that those that are alike to the forest are close.
* The samples of the trees can be drawn in other ways (`?YARF`). The default is still the bootstrap, and default models do not change:
    * `replace = FALSE` draws without replacement, and `sample_fraction` sets the size of the samples as a share of n, which may be above 1 with replacement.
    * `strata` and `sample_sizes` draw so many observations of each group. `sample_sizes = "balanced"` gives each tree as many of a rare class as of the others.
    * `clusters` keeps observations that belong together, such as those of a patient, in or out of bag together, so that the out-of-bag error is that for new clusters.
      Nor are they divided by `YARF_update_with_oob_validation_results()` and by the halves of the data that `YARF_tune()` corrects its error with.
      Whether other settings are clearly better than the default is judged there by the clusters too.
* Models can be given as formulas: `YARF(log(price) ~ . - year, data = homes)`, also for `YARFBAG()`, `YARFCART()` and `YARF_tune()`. New data are transformed in the same way.
* `max_seconds` limits the time for building the trees. The model has the trees that there was time for, and tells how many. With this number as `num_trees`, the same seed gives the same forest.
* The format of model files is now `YARFMOD3`, as it has these settings too. Files with `YARFMOD2` can still be read.
* `YARF_tune()` tunes any of `mtry`, `nodesize` and the number of trees by out-of-bag errors, without cross-validation, and returns the best forest. Combinations with a high error drop
  out early, and the error of the best one is also given corrected for the choice. `benchmarking/tuning` compares it with the default forest.
* `predict(type = "prob")` and `predict_if(type = "prob")` give the probabilities of the classes: the shares of the classes in the leaves, averaged over the trees and weighted if the
  model has `weights`. `YARF_update_with_oob_results(probabilities = TRUE)` gives them out of bag, with their log score and Brier score. The log score counts a probability of 0 as 2.2e-16.
  `benchmarking/reference_packages.R` compares them with `ranger(probability = TRUE)`.
* `YARF_importance()` tells how much the out-of-bag error rises when a variable, or a group of variables, is permuted. It works with every cost and aggregation of your own, and
  gives standard errors from subsamples if you ask for them. `benchmarking/reference_packages.R` compares it with ranger and randomForest.
* `YARF_importance(type = "sobol")` is the Sobol-MDA (Bénard et al., 2022): how much worse the forest gets if its trees ignore the splits on a variable. A useless variable that is correlated with a useful one is not important, as it can be by permutation.
* `YARF_importance(type = "conditional")` permutes a variable only among observations that are alike in the variables that are correlated with it (Strobl et al., 2008). `min_correlation` and `min_cell_size` tell which these are, and how much alike.
* `YARF_importance(type = "impurity_oob")` is the decrease in impurity, measured out of bag (Li et al., 2019), so that noise with many values is not important. It takes about as long as a prediction. `type = "impurity"` is the usual
  one, or Gini importance, in the samples of the trees, for comparison.
* `cov_importance_test(method = "exchange")` tests covariates with two forests of small trees, which are exchanged at random (Coleman et al., 2019), and `method = "negative"` gives p-values for all covariates at once, from the importances that are
  negative by chance (Janitza et al., 2016). Neither builds a forest for each permutation.
* `YARF_select()` finds the variables that matter: Boruta (Kursa and Rudnicki, 2010), which compares each with copies whose rows are permuted.
* `YARF_interactions()` finds sets of two or more variables that often share a path in the trees, and how stable they are over bootstrap samples: iterative random forests (Basu et al., 2018).
* `YARF_importance(type = "mdi_plus")` is MDI+ (Agarwal et al., 2023): the decrease in impurity as what a ridge regression on the splits and the variables explains, with each observation left out. Good at ranking variables if there is much noise.
* `predict(type = "mdi_plus")` is Local MDI+ (Liang et al., 2026): what each column adds to single observations by the regressions of MDI+, for training data and new data, in the form of `predict(type = "shap")`. The values add up to what these regressions predict, not to the prediction of the forest.
* `predict(type = "quantiles", quantiles = c(0.1, 0.5, 0.9))` gives quantiles of the response of a regression, by quantile regression forests (Meinshausen, 2006): those of the training responses, with the weights that make the prediction of the forest.
  Two of them make a prediction interval that is wide where the responses vary much. Before, this needed an `aggregation_script`. See `benchmarking/quantile_forests`.
* `predict(type = "extreme", quantiles = c(0.99, 0.995, 0.999))` gives quantiles of a regression beyond the data, by extremal random forests (Gnecco et al., 2024): a generalized Pareto distribution above the quantile for 0.8, fitted for each row with the weights of the forest.
  In `benchmarking/extreme_quantiles` they were closer to the truth than those of `type = "quantiles"` on most of 12 simulations, but worse than one tail for all out-of-bag errors where the noise does not depend on the features. The penalty of the shape is 1 and not 0.01 as in the paper, with which some quantiles were far too high.
* `YARF_causal()` estimates the effect of a treatment for each observation, from an experiment or from observational data: a causal forest (Athey et al., 2019; Nie and Wager, 2021). `predict()` gives effects and their standard errors, `YARF_average_effect()` the average with a confidence interval, for all, the treated, the untreated or where both
  arms overlap, and `YARF_heterogeneity()` tests whether the effects differ at all, and describes them by a line. A treatment can have two arms or be a number. See `benchmarking/causal` for the comparison with grf.
  Standard errors of single effects are not confidence intervals, as they leave out the bias of the forest, and some can be missing, with a warning that says how many: with 2000 observations, 2 to 22% with the 2000 trees by default, and hardly any with 8000.
* `honest = TRUE`, for `YARF()`, `YARFBAG()` and `YARFCART()`, builds honest trees (Wager and Athey, 2018): one half of the sample of a tree chooses its splits and the other one estimates its leaves. Samples are drawn without replacement, by default half of the observations. Leaves
  without estimating observations are removed. Nodes are split until `nodesize` even if the responses that choose the splits are all equal there, as the others can differ. Everything that reads the leaves uses the estimating half: probabilities, quantiles, SHAP values, importance, proximities, shrinkage. All custom functions work, and those for leaves are honest without a change. It is for questions about the true mean, not for better
  predictions, which get worse on most data: see `benchmarking/honest`. Ordinary forests are the same as before.
* Honest forests with `monotone` columns are monotone for certain. Before, a tree could break the rule if the half that estimates its leaves contradicted the half that chose its splits, as with much noise.
* `oob_gap`, for `YARF()`, `YARFBAG()` and all that takes their arguments, is for time series: an observation is out of bag only if a tree has not seen its neighbors in time either. With `clusters` made of blocks of the series, the out-of-bag error was within 7% of the true one in simulations with dependent errors, where the usual one was 25 to 36% too low. `times` checks the order. With a trend, hold out the end of the series instead: see `?YARF` and `benchmarking/time_series`. Files of models with a gap cannot be read by versions of YARF without it; all others are as before.
* `YARF_rules()` replaces a forest by a short list of rules that is nearly the same for other samples of the data: SIRUS (Bénard et al., 2021). `predict()` predicts with them.
* `plot()` draws the importance of the variables as bars, with their standard errors.
* `illustrate_trees(color_by = "prediction")` colors the nodes, and `branch_width` makes branches as wide as their share of the observations. The nodes are then boxes that do not overlap, with the names of the classes.
* `illustrate_trees(observation = )` highlights the way of an observation through each tree, with its own value at each split.
* `plot_split_values()` draws a histogram of the cutoffs of a feature in all splits of the forest, or a bar for each level of a factor.
* `plot_first_depths()` shows for each feature how many trees split it first at each depth. Important features come early.
* `plot()` of a regression model draws the actual responses and the residuals against the out-of-bag predictions.
* `plot()` of a classification model draws the out-of-bag confusion matrix, with the counts and the shares of the actual classes.
* `plot_boundaries()` draws the predictions, or classes, for two features with all others fixed, and the observations on top.
* `YARF_calibrate()` corrects the class probabilities of a forest with a logistic or a monotone curve that is fitted to the out-of-bag probabilities. `predict(type = "prob")` uses it, and the out-of-bag scores come from curves that did not see the observations. `plot_calibration()` draws the probabilities against the shares of the classes.
* `YARF_calibrate()` also corrects regressions: a straight line through the out-of-bag predictions moves those of the forest away from the middle, or towards it with much noise. `predict()`, its intervals from out-of-bag errors and local errors, SHAP values, plots and all out-of-bag results use it, and each observation is judged by the line without it, its cluster and what is near in time (`oob_gap`). On 22 data sets it lowered the RMSE by 8% on average and was clearly worse on none. Corrected predictions can lie outside of the range of the responses, and have no standard errors or conformal intervals. See `benchmarking/calibrate_regression`.
* `YARF_threshold()` makes a model predict the class whose probability is the largest compared with its share of the data (O'Brien and Ishwaran, 2019), so that rare classes are predicted more often, without another fit. The out-of-bag results, `print()` and the plots go with it. It takes shares of your own too, and more than two classes, which the paper treats in another way. More of the rare observations are found, and more predictions are wrong in total: see `benchmarking/rare_classes`.
* `YARF_boost_once()` fits a one-step boosted forest (Ghosal and Hooker, 2020): a second forest for the out-of-bag residuals of the first, whose predictions are added. Less bias and more variance, so it helps with a strong, smooth signal and hurts with much noise. Its errors come from fits without a part of the data, as adding the out-of-bag predictions of both would not be honest, and `predict(interval = "oob")` uses them. All settings and custom functions work, also separately for the second forest. See `benchmarking/boost_once`.
* `YARF_local_linear()` makes a local linear forest (Friedberg, Tibshirani, Athey and Wager, 2020) of a fitted regression: a ridge regression for each new observation, with the weights of the forest, so that predictions follow a slope and are less flat at the edges of the data. The penalty is chosen out of bag, one of the candidates is the forest itself, and `predict()` also gives the slopes and intervals. It was clearly better than the forest on five of 14 data sets and never clearly worse, but `YARF_offset()` was better more often: see `benchmarking/local_linear`.
* `YARF_offset()` fits a ridge regression first and a forest to its residuals, and adds both (regression-enhanced random forests: Zhang, Nettleton and Zhu, 2017), so that the model can follow a line and go on outside of the training data. The out-of-bag errors come from regressions and trees without the observation, or its cluster, and `predict(interval = "oob")` makes intervals from them. All custom functions work for its forest, which sees the residuals. Outside of the data it is wrong without a limit if the line ends there: see `benchmarking/offset`.
* `YARF_ordinal()` fits a forest to ordered classes, such as grades: a regression forest for the scores 1, 2, 3, ..., whose predictions are cut into classes where a measure of your choice is best out of bag, for example the weighted kappa. It gives classes, probabilities and cumulative probabilities, and errors from cuts that did not see the observation. The search for scores of ordinal forests (Hornung, 2020) was tried and is not offered, as it was not better for the kappa than these cuts on any of 12 data sets: see `benchmarking/ordered_classes`. All custom functions work, and see the scores.
* `YARF_mixed()` fits mixed-effects random forests for clustered data (Hajjem, Bellavance and Larocque, 2014): a forest for what all clusters have in common, and random intercepts and slopes for how they differ, by an EM algorithm. `predict()` adds the effects of known clusters. It reports errors for known and for new clusters, by models that did not see the observation. All custom functions work. In simulations with large effects, the errors for known clusters were 37 to 45% lower than those of a plain forest. New clusters gain little, and lose if features have one value for each cluster: see `benchmarking/mixed`.
* `YARF_counts()` fits two forests to counts with many zeros (Mathlouthi, Larocque and Fredette, 2019), one for zero or not and one for the counts above zero, or a single forest with the Poisson deviance. Both take exposures, such as the time of observation, and report the Poisson deviance and the log score out of bag. `predict()` gives the mean count, the probability of zero, also of one that is not from the Poisson distribution, and the rate. All custom functions work for the forests, apart from those whose result would not be used, which are errors. Two forests are much better for the probabilities where there are too many zeros, and worse where there are not. For the mean, one forest is nearly as good: see `benchmarking/counts`.
* `YARF_isolation()` finds outliers without a response by an isolation forest (Liu, Ting and Zhou, 2008): `score_oob` has out-of-bag scores between 0 and 1 for the training data, and `predict()` scores new observations. Factors and missing values are allowed, and custom functions for the splits. On the whole, it was not better than simple distances on scaled features: on 19 data sets, its average precision was better than that of the distance to the 10th neighbor on 7, and worse on 7. See `benchmarking/isolation`.
* `illustrate_trees(show_data = TRUE)` draws the observations inside each node: the responses against the feature with the cutoff, or a histogram with the classes.
* `plot_importance_matrix()` draws the importance of the features and how often two of them are split right below one another in one matrix.
* `illustrate_trees(file_format = "html")` writes each tree as a page that can be zoomed, folded and asked about its nodes, by mouse or keyboard. It needs neither a server nor the internet.
* The engine computes what the plots show: points, lines, bins, places, labels and limits (`yarf_plots.h`). R only draws them, so the plots can show the same in every language. They look as before.
* `max_depth` and `min_leaf_size` limit the depth of the trees and the size of their leaves. `nodesize` only says which nodes are still split.
* `class_weights`, also `"balanced"`, make some classes of a classification count more than others when the trees are grown. The out-of-bag errors and the class probabilities do not have them.
* `feature_weights` say how likely each column is to be tried at a split, and `always_try` names columns that are always tried.
* `redraw_constant = TRUE`: if all features that were drawn in a node are constant in it, which is common for factors and 0/1 columns, others are drawn until one varies, as in scikit-learn. By default the node is a leaf, as before and as in
  randomForest and ranger. On 9 data sets with many factors (`benchmarking/factors`) it was better without much noise and worse with it, and made no clear difference once `mtry` and `nodesize` were tuned. `YARF_tune()` can try both.
* `poisson_bootstrap = TRUE` draws how often each observation is in the sample of a tree as a Poisson random number, independent of the other observations, so the size of the samples is random.
* `draws_by_node = TRUE` takes the random numbers of each node from the `seed`, the tree and the place of the node, not from one sequence for the whole tree. This is the default with `poisson_bootstrap = TRUE`, as `YARF_update()` is faster then, and
  `draws_by_node = FALSE` gives the forests that these had before. All others do not change.
* Model files have these settings, so their format has a new version. Files of the version before can still be read.
* `YARF_tune()` can also tune `"sample_fraction"`, the size of the bootstrap samples as a part of n, which may exceed 1, and `"max_leaves"`. Forests with samples of different sizes are
  compared fairly: each gets as many trees as make the out-of-bag forests equally large. Random combinations are tried, as many as `num_combinations`. Neither
  is tuned by default: on the data sets of `benchmarking/tuning`, the first helped a little with regressions, and the second did not help.
* `YARF_tune()` also tries 1%, 3% and 10% of n for `nodesize`, where that is at least 120. With noise and very few features this lowers the error much (by 40% to 66% in simulations with one feature), and it changed next to nothing for other data.
* `YARF_tune()` can tune `"max_depth"` and `"min_leaf_size"` too, for experiments. On the data sets of `benchmarking/tuning` this did not improve the forests, so neither is tuned by default.
* The number of trees of `YARF_tune(tune = "num_trees")` could depend on the number of cores, by a few trees. It no longer does.
* `YARF_wait()` waits for a model that is built in the background, and returns it with its out-of-bag results, as if `YARF()` had waited. Interrupting it does not halt the model.
* `YARF_stop()` has an argument `verbose`: with `FALSE` it prints no message.
* `predict_if()` predicts with only the trees that pass a test of your own in C++, for example those where the row lands in a leaf with at least 10
  observations, or those that never split on a certain feature (#2).
* Custom functions can be in a text file: give its path, e.g. `cost_single_node_calc_script = "my_custom_split.cpp"`.
* Every part of the forest can be replaced by a custom function. `?YARF_custom_functions` describes them, and the vignette has examples. New arguments of `YARF()`, `YARFBAG()` and `YARFCART()`:
    * `leaf_predict_script`: a leaf predicts from `x`, e.g. with a linear model.
    * `node_assign_script` may return several numbers (class probabilities, curves, several outcomes), which `output_names` names. Predictions are matrices then.
    * `aggregation_script`, so far only set by `YARF_set_aggregation_method()`. The function may also get the observation, its leaves and the weights of the training data for it.
    * `split_candidates_script` and `split_direction_script`: splits of any form, e.g. on combinations of features or groups of categories. `mtry = 0` tries only them.
    * `choose_split_script`: which of all possible splits is made, if any.
    * `missing_direction_script`: where missing values go.
    * `weights` of the observations.
    * `split_priority_script` and `max_leaves`: trees that grow best split first.
    * `convergence_script`: when there are enough trees (not for `YARFCART()`).
    * `prepare_tree_script` and `trees_per_round`: trees that depend on earlier ones, as in boosting (not for `YARFCART()`).
* `other_indices` are sent down the trees, so that leaves can be estimated from other observations than those that chose the splits (`node.other_ys()` etc.).
* An `oob_cost_calculation_script` may read the row and all training data, `Xother` included.
* `YARFBAG()` and `YARFCART()` have the argument `no_missing_data_split_rule`.
* The vignette "YARF: Fully Customizable and Fully Featured Random Forests Software" (`vignette("YARF")`) goes through all features. It replaces "Getting started with YARF". One data set, the homes that were sold in a town, runs through
  all of it, with an example for every custom function in both C++ and JavaScript, and a simulation that compares split functions.
* The vignette "Custom Functions" (`vignette("custom-functions")`) compares every custom function with the default, each in a situation of its own: which one is better, by how much, and why.
* The histogram of `cov_importance_test()` and `model_fit_test()` is drawn with ggplot2, and returned as `plot`. `YARFROC()` and `calcAUC()` join the points of a curve by lines.
  They drew a smooth curve through them, with many warnings while there were few points.
* `YARF_export()` and `YARF_import()` write a whole model to a file and read it. The file does not depend on R and is checked when it is read; its
  format is in `inst/model_file_format.md`.
* All help pages have examples that run, nearly all without a compiler, and references. `REFERENCES.md` in the repository lists all of them.
* Errors in custom functions stop the model with an R error that has their message.
* Building a model and predicting can be interrupted.
* The bootstrap sample of a tree is drawn when the tree is built, so models that stop at convergence do not draw, hold and save samples of up to 10,000
  trees. `mod$bootstrap_indices` still gives all of them. The samples and the forests are the same as before.
* Forests with `weights` are built 2 to 3.5 times as fast, with the same trees as before.
* Building until convergence with a custom aggregation is faster. The error after each tree is only computed while `YARF_convergence()` runs, or for a
  `convergence_script`. So the plot of `YARF_convergence()` begins where you call it then. It also returns the numbers of trees, `num_trees`.
* `prediction_nodes()` makes all nodes of a tree at once, which is several times faster.
* `compute_raw_proximity_info()` and `tree_average_proximity_info()` are written in C++, about 50 times faster.
* Fitting without custom functions needs much less memory: finished trees are kept in a compact form, and their nodes are made again when they are asked
  for. With any custom function, also one that is set after the fit, all nodes are there and stay, as before. Custom functions do not change.
* The innermost loops use AVX2 instructions where the processor has them. A package installed from source can be tuned to one computer
  with the environment variable `YARF_PORTABLE=0`. `YARF_build_info()` tells how the package was compiled.
* `fit_until_convergence` uses many cores better, as no core waits for its turn to count a tree: half the time for a classification with n = 300 on 8 threads, and 6 to 12% less on one thread. Nodes with
  few observations are sorted faster, which saves 3 to 11% of the time of most forests. The forests are the same.
* `prediction_nodes()` is about 2 to 7 times faster, `compute_raw_proximity_info()` 2 times and `tree_average_proximity_info()` 3 times.
* `first_order_interaction_investigator()` counts the pairs of features about 3 to 25 times faster.
* `YARF_importance()` by permutation takes a third to two thirds of the time it took, and so `YARF_select()` about 40% less. The results are the same.
* The features are ranked on all cores before the trees are built: a quarter less time to fit 60 trees with n = 300 and p = 2,000 on 4 cores. The nodes of a finished tree are
  used again for the next one, which saves 2 to 8% for all but wide data. The forests are the same.
* Features with few different values, as the dummies of factors and rounded measurements, are sorted by counting: on real data, fits take about 5% less time.
* Most forests without custom functions take 3 to 5% less time to fit, as growing trees allocate less memory. The forests are the same.
* Without `seed`, the forest depends on R's random numbers, so `set.seed()` makes it reproducible. Results do not depend on the number of cores.
* The packages Bolstad2 and R6 are no longer needed.
* Predicting the same data again gives the same classes. Ties between classes were broken differently in every call.
* Models saved with `serialize = TRUE` can do everything after loading, out-of-bag results included.
* Faster on one core: about 40 times for 500 trees on the Boston housing data, and 150 times for 20 trees with n = 5,000 and p = 10.
* Compiling the package takes about a third less compiler time: the sources are merged into two files (`YARF_UNITY=0` turns this off).
* Compilers show no warnings about Eigen any more, neither for the package nor for custom functions.
* Compiled custom functions are always kept in a file, under a hash of their code, so later sessions do not compile the same code again. A message says
  what is compiled and how long it took. `options(YARF.cache.dir = )` sets the directory. See `?YARF_custom_functions`.
* Custom functions can be written in JavaScript again, as `js("function assignYhatToNode(node) { ... }")`: without a compiler, but slower than C++. It is run
  by the QuickJS-ng engine, which is a part of the package. See `?js`.

## Bug fixes

* A model with one feature can predict new data with more columns. It stopped with "argument is of length zero".
* Regression trees no longer have leaves without observations, whose predictions were `NA`. They came from features with neighboring floating-point numbers, such as
  identifiers above 2^53, if all split values of a feature in a node were rounded to the next value.
* Data in which all values of all features are missing are an error that says so, if missing values are imputed or the features are factors. They crashed R or gave an error about random numbers.
* `YARF_offset()` warns if the forest has no predictions because responses are missing, which needs custom functions. All its predictions were `NA` without a word.
* `y` must be finite. With one infinite response, all predictions were missing, without a warning.
* Responses that are too large or too close to each other for squared errors (from about 1e152, or below about 1e-145) are an error that says what to do. Such forests had few splits or none,
  without a warning. The split rules "absolute", "rank" and "poisson" have no such limits.
* `replace_missing_data_with_x_j_bar = TRUE` left out columns with missing values and both `-Inf` and `Inf`, without a warning. Now the mean of the finite numbers is imputed.
* `YARF_rules()` and `YARF_select()` work if a factor has nothing but missing values. `YARF_select()` rejects it.
* Model files keep what transformations in a formula have learned, such as those of `poly()` and `scale()`, to the last digit also for R without long doubles. Predictions could differ.
* `YARFROC()` ignored `n_max_per_tree` without a word. It is an error now, which names `use_prop_data`.
* `n_max_per_tree` with `bootstrap_indices` is an error, no longer ignored with a warning: the samples are given, so their size cannot be too. The new arguments for drawing samples, such as `poisson_bootstrap`, do the same.
* The out-of-bag pseudo-R^2 compares the errors with the total sum of squares of the same observations, those with an out-of-bag prediction, not of all.
  It was too high for forests with few trees: 0.26 instead of -0.73 for one tree on pure noise. Nothing changes once every observation has been out of bag.
  The same holds for the costs after each tree, as in `YARF_convergence()`.
* Features may be infinite. A split between -Inf and Inf predicted the same on both sides, and one between a number and Inf was never made.
* `YARFBAG()` and `YARFCART()` take `Xy`. It was ignored, so they stopped with an error.
* `YARFCART()` uses `mtry`, which it ignored. The default is still to try all features.
* `YARF_predict_all_trees()` returns a matrix for a classification too, a factor with dimensions. They were lost.
* An ordered factor as `y` gives an error that says what to do instead.
* `YARF_update_with_oob_test_results()` prints the right percentage of the data. It was one observation too low.
* A classification whose `aggregation_script` returns something that is no class counts it as an error, with and without `weights`.
* If a custom function fails while a tree is pruned, the tree stays as it was. It was half pruned, but predicted as before.
* `YARFROC()` ends for any `tolerance`. It could go on forever with a tiny one.
* With `replace_missing_data_with_x_j_bar`, a factor without any value is left out, as a number without any. It got its first level.
* `fit_until_convergence` takes at most about 200 MB for its estimate of the gap, unless there are very many classes. For a classification with a million observations and 10 classes, it was
  2.2 GB. Larger data are represented by a random sample of at least 20,000 observations; nothing changes for others.
* `node.tree->num_leaves` is 1, not 0, for custom functions that are called for the root.
* A damaged saved forest whose nodes have wrong sizes is refused.
* A regression node whose responses are all equal is a leaf. Rounding errors could split it before; predictions were the same.
* `query_variable_counts(type = "trees")` counts trees. It returned at most 2.
* `max_depths` of `get_tree_num_nodes_leaves_max_depths()` is the depth of the deepest leaf (the root has depth 1), not nearly twice that.
* `prune_YARF_model()` prunes the trees asked for, not the ones after them, and pruned forests can predict.
* `prediction_nodes(oob_only = TRUE)`, the default, returned the trees where an observation is in the bag, not out of it.
* `proximity_info()` sends missing values the way the trees do, and works for splits on missingness.
* A model that was corrected by `YARF_calibrate()` and then pruned refused to predict after `saveRDS()` and `readRDS()`.
* With missing responses, `rmse_oob`, `mae_oob` and `misclassification_error` were too small, as the observations without a response counted in the number that the errors are divided by.
* `YARF_update_with_oob_validation_results()` and `YARF_update_with_oob_test_results()` stopped with an error. So they did for classification after that was fixed.
* A class of the response without observations no longer stops a classification: it has zeros in the confusion matrix.
* `y_oob_median_cost` leaves out observations that are never out of bag. They counted as observations with cost 0.
* `YARF_update_with_oob_results()` uses the `oob_cost_calculation_script` it is given, not the one given to `YARF()`.
* With missing responses, the error after each tree, as in `YARF_convergence()`, was missing for a regression, and counted them as wrong for a classification. Now it leaves out these observations, as the final error does, and so does the rule that decides
  when a regression with `fit_until_convergence = TRUE` has enough trees. A custom cost is still asked about them.
* `YARF_convergence()` returns and plots the errors of all trees. If the model was completed while it drew a plot, those of the last trees were missing.
* `yarf_duplicate()`, and so `cov_importance_test()`, turned classification into regression and dropped two of the custom functions.
* `cov_importance_test()` ignored covariates given by number and names that do not exist, and with a `seed` reported p = 0 for them. Numbers are now
  those of the columns of `X`, and an unknown covariate is an error.
* `cov_importance_test()` for a regression with a custom out-of-bag cost took high costs for good ones, so that the p-value of a covariate that matters was near 1.
* `cov_importance_test()` fits the permuted data with the random numbers and the aggregation function of the model. Without a `seed` it used other random
  numbers, so that the luck of the model counted as evidence.
* `YARFROC()` computed its rates from a table that included the column and row of the errors, so all of them were slightly off: 0.7085 for 25 of 35, say.
* Predictions for new data with an ordered factor depended on which of its levels the new data had.
* `use_prop_data` of `YARFROC()`, which had no effect, is the size of the samples of the trees as a proportion of the number of observations.
* `YARFROC()` fits each proportion of the classes once, not up to four times, and each is one row of the result. `verbose = FALSE` prints nothing. A `seed`
  or `set.seed()` reproduces it. It drew samples for 10,000 trees, whatever `num_trees`.
* `calcAUC()` works for all rates that `YARFROC()` can plot, not only "fpr" and "tpr", and leaves out points where a rate is undefined.
* `cov_importance_test()` counts permuted fits that are exactly as good as the model against it. A covariate that cannot matter, as a constant, could get p = 0.
* The p-value of `cov_importance_test()` and `model_fit_test()` is (1 + count) / (1 + permutations), so it is never 0. The 1 was missing above the line.
* `yarf_duplicate()` keeps the aggregation function, `fit_until_convergence`, `tolerance` and `no_missing_data_split_rule`.
* `YARFBAG()` and `YARFCART()` ignored `cost_both_children_calc_script`.
* `no_missing_data_split_rule = "CONDITIONAL_ON_QUANTILE"` was accepted and ignored. It does what its documentation says now.
* `other_indices` could not be used.
* `tree_average_proximity_info()` stopped with an error for the proximities of the training data with themselves.
* Predictions of a forest that is not complete use all finished trees. Equal predictions were counted once.

# YARF 1.2.0

* Added R-universe installation metadata, a pkgdown website, and GitHub Actions checks.
* Added repository citation, archival, and machine-readable software metadata.
* Added a getting-started vignette, package logo, dataset documentation, and regression tests.
* Modernized namespace and dependency declarations so packages no longer attach unnecessarily.
* Fixed undefined-object bugs in covariate importance testing, interaction queries, and tree pruning.
* Regenerated documentation with current roxygen2 and resolved package-check documentation warnings.

# YARF 1.1

* Fixed compatibility issues with R 4.4.x.
* Added support for missingness incorporated in attributes.
* Added the MissForest imputation algorithm.
* Added argument validation with checkmate.
* Setting the seed in the YARF constructor no longer changes R's seed.
* Improved the speed of transfers from Java to R.
* Added `YARF_all_oob_results_matrix()` to return out-of-bag results for every observation and tree.

# YARF 1.0

* Initial release.
