#' Tune a random forest
#'
#' Finds good values of \code{mtry} (how many features are tried at each split), \code{nodesize} (how many observations a node must have to be split), the number of trees, the size of the
#' samples of the trees, their largest number of leaves, their largest depth and the smallest size of their leaves, and returns the forest that is built with them. It needs neither cross-validation nor a validation set, because all errors are out of bag.
#'
#' @section How it works:
#' All settings but the number of trees are tuned together by a race. A forest of 25 trees is built for each combination. The worse half drops out, the others grow to 50 trees, and so
#' on up to 200 trees. The best one grows to its full size. So most of the time goes into good combinations. All forests have the same bootstrap samples, which
#' makes their errors comparable.
#'
#' The defaults of \code{\link{YARF}} are good for most data, and the best of many combinations is often better only by chance. So the default stays until the end of the race, and wins unless the
#' error of the best is lower by more than one standard error of the difference. This is so if the default is among the values that are tried, as it is if you give none.
#' With \code{clusters}, this standard error is that among clusters, as observations of the same cluster are alike.
#'
#' The number of trees is not a part of the race, as more trees do not make a forest worse on average. If it is tuned, the best forest grows until more trees would hardly
#' change its error: see \code{fit_until_convergence} of \code{\link{YARF}}.
#'
#' With the same \code{seed}, the result does not depend on the number of cores.
#'
#' @section The size of the samples and the leaves:
#' With \code{"sample_fraction"}, each tree gets a bootstrap sample of \code{round(sample_fraction * n)} of the n observations, drawn with replacement. Small samples make trees that differ more from each
#' other, which can help with noisy responses. Samples of more than n observations leave fewer of them out, which can help if there is little noise. With \code{"max_leaves"}, the trees have a largest number of leaves,
#' and the best splits are made first.
#'
#' The larger the samples, the fewer trees have not seen an observation: 61\% of the trees for a \code{sample_fraction} of 0.5, 37\% for 1 and 14\% for 2. So with equally many trees, large samples would look worse than
#' they are, as their out-of-bag predictions come from fewer trees. Therefore each forest of the race gets as many trees as make these numbers equal: instead of 25, it is 15 for 0.5 and 68 for 2. No forest gets more trees than
#' \code{num_trees}; if that is not enough, all of them have fewer. This also holds for classifications and with custom functions.
#'
#' All combinations of four settings would be about 1,000. With any setting besides \code{mtry}, \code{nodesize} and the number of trees, \code{num_combinations} of them are drawn at random, and the default is always one
#' of them.
#'
#' They are not tuned by default, as they rarely help. On 21 data sets, tuning \code{sample_fraction} besides \code{mtry}, \code{nodesize} and the number of trees lowered the RMSE of regressions by another 0.5\% on
#' average (at most 2\%), and made no clear difference for classifications, in about twice the time. Tuning \code{max_leaves} made regressions worse by 0.3\%, probably because \code{nodesize} already limits the size of
#' the trees, and one more setting to try leaves fewer combinations for those that matter. Tuning both was no better than tuning only the other three.
#'
#' @section The depth of the trees and the smallest leaves:
#' \code{"max_depth"} and \code{"min_leaf_size"} are there for experiments. \strong{In our own benchmark, tuning them did not improve the forests}, so we do not recommend them, and they are not tuned by default. On the
#' same 21 data sets, with 10 repetitions, tuning \code{max_depth} besides \code{mtry}, \code{nodesize} and the number of trees changed the RMSE of regressions by -0.15\% (95\% interval -0.54 to 0.24) and the
#' misclassification rate by 0.06 percentage points (-0.08 to 0.20). For \code{min_leaf_size}, these were 0.08\% (-0.07 to 0.24) and 0.25 points (0.11 to 0.40), so classifications became slightly worse. Neither was clearly
#' better on any data set, and both took longer. Your data may differ: compare the errors on test data that the tuning has not seen.
#'
#' @section Factors and 0/1 columns:
#' With \code{"redraw_constant"}, each combination is tried with \code{redraw_constant = FALSE} and \code{TRUE}: see \code{\link{YARF}}. It is not tuned by default, as it
#' rarely helps: on 9 data sets with many factors, it made no clear difference once \code{mtry} and \code{nodesize} were tuned, in twice the time. With a larger \code{mtry}, nodes whose drawn features are all
#' constant are rare. With continuous features only, both forests are the same.
#'
#' @section The corrected error:
#' The best of many combinations is also a lucky one: its out-of-bag error is a little too low, because the same observations chose it and judge it. For the corrected error, one random
#' half of the observations chooses and the other half judges, and the other way round. What the error rises by that way is added to it. If there are \code{clusters}, each is in one of the halves as a whole. The difference is largest for few
#' observations and many combinations. The correction is an estimate that leans to the cautious side, and only for this tuning. If you also choose between other models by their out-of-bag errors, keep test data that
#' none of them has seen.
#'
#' @param X				The data frame of training data
#' @param y				The responses: numeric for a regression, a factor for a classification
#' @param Xy				A data frame whose last column is the responses, instead of \code{X} and \code{y}
#' @param tune				What to tune: one or more of \code{"mtry"}, \code{"nodesize"}, \code{"num_trees"}, \code{"sample_fraction"}, \code{"max_leaves"}, \code{"max_depth"},
#'   \code{"min_leaf_size"} and \code{"redraw_constant"}. The default is the first two.
#' @param mtry				If it is tuned, the values to try. The default, \code{NULL}, is for the usual one of \code{\link{YARF}}, the square root of p and 10\%, 20\%, 33\%, 50\%, 75\% and 100\%
#'   of p, the number of features, where a factor has one for each level. If it is not tuned, its value, as in \code{\link{YARF}}.
#' @param nodesize			If it is tuned, the values to try. The default, \code{NULL}, is for the usual one of \code{\link{YARF}} and 1, 5, 10, 20, 40 and 80, up to a fifth of the number of
#'   observations, and for 1\%, 3\% and 10\% of the number of observations where that is at least 120. If it is not tuned, its value, as in \code{\link{YARF}}.
#' @param num_trees			The number of trees of the final forest. If it is tuned, the largest number allowed. The default, \code{NULL}, is 500, or 10,000 if it is tuned.
#' @param tolerance			If the number of trees is tuned, when to stop: see \code{\link{YARF}}
#' @param verbose			Whether to print the progress. The default is \code{TRUE}.
#' @param sample_fraction	If it is tuned, the values to try: the size of the sample of each tree as a part of n, which may exceed 1. The default, \code{NULL}, is for 0.2, 0.3, 0.5, 0.7, 1, 1.5 and 2, but without
#'   those above 1 for which \code{num_trees} is too small: 2 needs 68 trees, and 1.5 needs 42. If it is not tuned, its value, as in \code{\link{YARF}}.
#' @param max_leaves		If it is tuned, the values to try, where \code{Inf} is for no limit. The default, \code{NULL}, is for no limit and 8, 16, 32 and so on, up to a fifth of the number of observations. If it is not
#'   tuned, its value, as in \code{\link{YARF}}.
#' @param num_combinations	How many combinations to try at most. If there are more, the default and others at random are tried. The default, \code{NULL}, is 60 if anything but
#'   \code{mtry}, \code{nodesize} and the number of trees is tuned, and otherwise all.
#' @param max_depth			If it is tuned, the values to try, where \code{Inf} is for no limit and the root has the depth 1. The default, \code{NULL}, is for no limit and 3, 5, 8, 12 and 20. If it is not tuned, its value, as in
#'   \code{\link{YARF}}.
#' @param min_leaf_size	If it is tuned, the values to try. The default, \code{NULL}, is for 1, 3, 5, 10, 20 and 40, up to a tenth of the number of observations. If it is not tuned, its value, as in \code{\link{YARF}}.
#' @param ...				Other arguments of \code{\link{YARF}}, such as \code{seed}, \code{weights} and custom functions. \code{wait}, \code{fit_until_convergence}, \code{max_seconds} and
#'   \code{calculate_oob_error} are not allowed, since \code{tune} decides them, nor are custom functions that replace what is tuned. With \code{"sample_fraction"}, neither are \code{n_max_per_tree}, \code{replace = FALSE}, \code{strata}, \code{sample_sizes}, \code{clusters},
#'   \code{bootstrap_indices}, \code{other_indices} and a \code{prepare_tree_script} that changes the samples.
#' @return				A list of class \code{YARF_tune}:
#'   \itemize{
#'     \item \code{model}: the forest with the best values, a model as from \code{\link{YARF}}, for \code{predict()} etc.;
#'     \item \code{best}: a list of its \code{mtry}, \code{nodesize} and \code{num_trees}, and if they were tuned, \code{sample_fraction}, \code{redraw_constant}, \code{max_leaves}, \code{max_depth} and \code{min_leaf_size}, where \code{NULL} is for no limit;
#'     \item \code{results}: a data frame with a row for each combination, the best first: \code{mtry}, \code{nodesize} and, if they were tuned, \code{sample_fraction}, \code{redraw_constant}, \code{max_leaves}, \code{max_depth} and
#'       \code{min_leaf_size}, where \code{Inf} is for no limit;
#'       \code{num_trees}, the number of trees with which it was compared last, \code{error}, its out-of-bag error then, and \code{first_error}, that in the first round, when all had 25 trees (or \code{num_trees}, if that is
#'       less). Errors of different numbers of trees are not comparable. If \code{sample_fraction} was tuned, there is also the \code{round} of the race in which it was compared last, and errors of the same round are
#'       comparable, although the numbers of trees differ. With only one combination, there is no race, and these are \code{NA};
#'     \item \code{error}: the out-of-bag error of the model;
#'     \item \code{corrected_error}: the same, corrected for the choice (see above);
#'     \item \code{error_type}: \code{"RMSE"}, \code{"misclassification rate"} or \code{"average cost"}, if there is an \code{oob_cost_calculation_script}.
#'   }
#'
#' @seealso \code{\link{YARF}}, \code{\link{YARF_progress}}
#' @references Bergstra, J. and Bengio, Y. (2012). Random search for hyper-parameter optimization. Journal of Machine Learning Research 13(10), 281-305,
#'   \url{https://jmlr.org/papers/v13/bergstra12a.html}. (Why random combinations.)
#'
#'   Martínez-Muñoz, G. and Suárez, A. (2010). Out-of-bag estimation of the optimal sample size in bagging. Pattern Recognition 43(1), 143-152,
#'   \doi{10.1016/j.patcog.2009.05.010}. (Choosing the size of the samples by out-of-bag errors.)
#'
#'   Kaźmierczak, S. and Mańdziuk, J. (2024). Bootstrap sampling rate greater than 1.0 may improve random forest performance. arXiv:2410.04297,
#'   \url{https://arxiv.org/abs/2410.04297}. (Samples of more than n observations.)
#'
#'   Zhou, S. and Mentch, L. (2023). Trees, forests, chickens, and eggs: when and why to prune trees in a random forest. Statistical Analysis and Data Mining
#'   16(1), 45-64, \doi{10.1002/sam.11594}. (When trees with fewer leaves help.)
#'
#'   Probst, P., Wright, M. N. and Boulesteix, A.-L. (2019). Hyperparameters and tuning strategies for random forest. WIREs Data Mining and Knowledge Discovery
#'   9(3), e1301, \doi{10.1002/widm.1301}. (What to tune, and out-of-bag errors for it.)
#'
#'   Jamieson, K. and Talwalkar, A. (2016). Non-stochastic best arm identification and hyperparameter optimization. Proceedings of the 19th International Conference on
#'   Artificial Intelligence and Statistics, PMLR 51, 240-248, \url{https://proceedings.mlr.press/v51/jamieson16.html}. (The race: successive halving.)
#'
#'   Lopes, M. E. (2019). Estimating the algorithmic variance of randomized ensembles via the bootstrap. The Annals of Statistics
#'   47(2), 1088-1112, \doi{10.1214/18-AOS1707}. (When there are enough trees.)
#'
#' @examples
#' # mtry and nodesize
#' tuned = YARF_tune(iris[, 2:4], iris$Sepal.Length, num_trees = 100, seed = 1, verbose = FALSE)
#' tuned
#' plot(tuned)
#' predict(tuned$model, iris[1:5, 2:4])
#'
#' # all three, in one go
#' data(automobile)
#' tuned = YARF_tune(Xy = automobile, tune = c("mtry", "nodesize", "num_trees"), seed = 1,
#'   verbose = FALSE)
#' tuned$best
#'
#' # values of your own, for one of them
#' tuned = YARF_tune(iris[, 1:4], iris$Species, tune = "mtry", mtry = 1:4, num_trees = 100, seed = 1,
#'   verbose = FALSE)
#' tuned$results
#'
#' # also the size of the samples and the number of leaves
#' tuned = YARF_tune(iris[, 2:4], iris$Sepal.Length, num_trees = 100, seed = 1, verbose = FALSE,
#'   tune = c("mtry", "nodesize", "sample_fraction", "max_leaves"), num_combinations = 20)
#' tuned
#' plot(tuned)
#' @author Adam Kapelner
#' @export
YARF_tune = function(X = NULL, y = NULL, Xy = NULL, tune = c("mtry", "nodesize"), mtry = NULL, nodesize = NULL, num_trees = NULL, tolerance = NULL, verbose = TRUE, sample_fraction = NULL,
		max_leaves = NULL, num_combinations = NULL, max_depth = NULL, min_leaf_size = NULL, ...){
	from_formula = without_formula(given())
	arguments = from_formula$arguments
	tuned = engine_function("tune", arguments)
	model = as_yarf(tuned$models[[1]], features_in(arguments), from_formula)
	model$verbose = verbose
	results = tuned$results
	results$results = as_table(results$results)
	structure(c(list(model = finish_model(model, TRUE)), results), class = "YARF_tune")
}

#' Print the result of tuning
#'
#' @param x		The result of \code{\link{YARF_tune}}
#' @param num_rows	How many of the combinations to print, from the best on. The default is 5.
#' @param ...		Not used
#' @method print YARF_tune
#' @return		\code{x}, invisibly
#'
#' @seealso \code{\link{YARF_tune}}
#' @examples
#' tuned = YARF_tune(iris[, 2:4], iris$Sepal.Length, num_trees = 100, seed = 1, verbose = FALSE)
#' print(tuned, num_rows = 3)
#' @author Adam Kapelner
#' @export
print.YARF_tune = function(x, num_rows = 5, ...){
	cat(engine_function("summary_of_tuning", list(results = unclass(x)[setdiff(names(x), "model")], num_rows = num_rows)))
	invisible(x)
}

#' Plot the result of tuning
#'
#' Shows how the error depends on what was tuned: the out-of-bag error of each combination in the first round of the race, where all forests have 25 trees. It is higher than that of a
#' whole forest, and noisier, but can be compared between all combinations. The one that won the race is circled; its error need not be the lowest here.
#'
#' If three or more settings were tuned besides the number of trees, there is a panel for each. Each shows all combinations, with a line through the medians.
#' If the size of the samples was tuned, the forests of the first round have different numbers of trees, so that their errors can be compared: see \code{\link{YARF_tune}}.
#'
#' @param x		The result of \code{\link{YARF_tune}}, with more than one combination
#' @param ...		Not used
#' @method plot YARF_tune
#' @return		The plot, an object of ggplot2, invisibly. It can be changed and saved like any other.
#'
#' @seealso \code{\link{YARF_tune}}, and \code{\link{YARF_convergence}} for the number of trees
#' @examples
#' tuned = YARF_tune(iris[, 2:4], iris$Sepal.Length, num_trees = 100, seed = 1, verbose = FALSE)
#' plot(tuned)
#' @author Adam Kapelner
#' @export
plot.YARF_tune = function(x, ...) show_results(tuning_picture, "plot_tuning", unclass(x)[setdiff(names(x), "model")])

