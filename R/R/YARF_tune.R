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
	assertCharacter(tune, any.missing = FALSE, min.len = 1)
	assertSubset(tune, c("mtry", "nodesize", "num_trees", "sample_fraction", "max_leaves", "max_depth", "min_leaf_size", "redraw_constant"))
	assertFlag(verbose)
	assertCount(num_combinations, positive = TRUE, null.ok = TRUE)
	others = list(...)
	decided = intersect(names(others), c("wait", "fit_until_convergence", "calculate_oob_error"))
	if (length(decided) > 0){
		stop("YARF_tune() decides '", decided[1], "' itself. To tune the number of trees, add \"num_trees\" to 'tune'.")
	}
	if (!is.null(others$max_seconds)){
		stop("YARF_tune() compares forests with equally many trees, so 'max_seconds' cannot be given.")
	}
	#what is tuned, the argument that does not go with it, and why
	for (forbidden in list(
		c("mtry", "mtry_script", "replaces 'mtry'"),
		c("redraw_constant", "mtry_script", "chooses all features that are tried"),
		c("nodesize", "make_node_to_leaf_script", "replaces 'nodesize'"),
		c("sample_fraction", "bootstrap_indices", "replaces 'sample_fraction'"),
		c("sample_fraction", "n_max_per_tree", "replaces 'sample_fraction'"),
		c("sample_fraction", "strata", "changes how often an observation is out of bag, which tuning 'sample_fraction' must know"),
		c("sample_fraction", "sample_sizes", "changes how often an observation is out of bag, which tuning 'sample_fraction' must know"),
		c("sample_fraction", "clusters", "changes how often an observation is out of bag, which tuning 'sample_fraction' must know"),
		c("sample_fraction", "blocks", "changes how often an observation is out of bag, which tuning 'sample_fraction' must know"),
		c("sample_fraction", "oob_gap", "changes how often an observation is out of bag, which tuning 'sample_fraction' must know"),
		c("sample_fraction", "other_indices", "changes how often an observation is out of bag, which tuning 'sample_fraction' must know")
	)){
		if (forbidden[1] %in% tune && !is.null(others[[forbidden[2]]])){
			stop("'", forbidden[2], "' ", forbidden[3], ". So '", forbidden[1], "' cannot be tuned: leave it out of 'tune'.")
		}
	}
	if ("redraw_constant" %in% tune && !is.null(others$redraw_constant)){
		stop("'redraw_constant' is in 'tune', so both TRUE and FALSE are tried, and it cannot be given.")
	}
	if ("sample_fraction" %in% tune && isTRUE(others$honest)){
		stop("'honest = TRUE' draws samples without replacement, which changes how often an observation is out of bag, and tuning 'sample_fraction' must know that. So 'sample_fraction' cannot be tuned: leave it out of 'tune'.")
	}
	if ("sample_fraction" %in% tune && isFALSE(others$replace)){
		stop("'replace = FALSE' changes how often an observation is out of bag, which tuning 'sample_fraction' must know. So 'sample_fraction' cannot be tuned: leave it out of 'tune'.")
	}
	for (setting in setdiff(c("mtry", "nodesize", "sample_fraction", "max_leaves", "max_depth", "min_leaf_size"), tune)){
		if (length(get(setting)) > 1){
			stop("There are several values of '", setting, "', but it is not in 'tune'.")
		}
	}
	if (!is.null(tolerance) && !("num_trees" %in% tune)){
		stop("'tolerance' has no effect unless \"num_trees\" is in 'tune'.")
	}
	if ("nodesize" %in% tune) assertIntegerish(nodesize, lower = 1, any.missing = FALSE, min.len = 1, null.ok = TRUE)
	assertNumeric(sample_fraction, lower = .Machine$double.xmin, finite = TRUE, any.missing = FALSE, min.len = 1, null.ok = TRUE)
	limits = list(max_leaves = max_leaves, max_depth = max_depth)
	for (limit in intersect(names(limits), tune)){
		assertNumeric(limits[[limit]], lower = 1, any.missing = FALSE, min.len = 1, null.ok = TRUE, .var.name = limit)
		assertIntegerish(as.numeric(limits[[limit]][is.finite(limits[[limit]])]), .var.name = limit) #Inf is for no limit
	}
	if ("min_leaf_size" %in% tune) assertIntegerish(min_leaf_size, lower = 1, any.missing = FALSE, min.len = 1, null.ok = TRUE)

	#a forest without trees, whose settings are those of all candidates
	yarf_mod = prepare_YARF(X = X, y = y, Xy = Xy, mtry = if (!("mtry" %in% tune)) mtry, nodesize = if (!("nodesize" %in% tune)) nodesize, num_trees = num_trees,
		sample_fraction = if (!("sample_fraction" %in% tune)) sample_fraction, max_leaves = if (!("max_leaves" %in% tune)) max_leaves, max_depth = if (!("max_depth" %in% tune)) max_depth,
		min_leaf_size = if (!("min_leaf_size" %in% tune)) min_leaf_size, fit_until_convergence = "num_trees" %in% tune, tolerance = tolerance, verbose = FALSE, ...)
	values = cpp_values_to_try(yarf_mod$n, yarf_mod$p, yarf_mod$num_trees, yarf_mod$pred_type == "regression")
	if ("mtry" %in% tune){
		if (!is.null(mtry)){
			values$mtry = unique(ifelse(mtry == "all", yarf_mod$p, suppressWarnings(as.numeric(mtry))))
			assertIntegerish(values$mtry, lower = 1, upper = yarf_mod$p, any.missing = FALSE, .var.name = "mtry")
		}
	} else {
		values$mtry = yarf_mod$forest$settings$mtry
	}
	if (!("nodesize" %in% tune)){
		values$nodesize = yarf_mod$forest$settings$nodesize
	} else if (!is.null(nodesize)){
		values$nodesize = unique(nodesize)
	}
	#for the engine, sample_size 0 and -1 for the last four are for what the forest has, and max_leaves 0 and max_depth 0 are for no limit
	defaults = cpp_defaults(yarf_mod$p, yarf_mod$pred_type == "regression")
	usual = c(if ("mtry" %in% tune) defaults$mtry else values$mtry, if ("nodesize" %in% tune) defaults$nodesize else values$nodesize, 0L, -1L, if ("redraw_constant" %in% tune) 0L else -1L, -1L, -1L)
	values$redraw_constant = if ("redraw_constant" %in% tune) 0:1 else -1L
	values$sample_size = 0L
	if ("sample_fraction" %in% tune){
		if (!is.null(sample_fraction)){
			values$sample_fraction = sample_fraction
		}
		values$sample_size = as.integer(pmax(1, round(values$sample_fraction * yarf_mod$n)))
		values$sample_fraction = values$sample_fraction[!duplicated(values$sample_size)]
		values$sample_size = unique(values$sample_size)
		usual[3] = yarf_mod$n
	}
	for (limit in names(limits)){
		if (!(limit %in% tune)){
			values[[limit]] = -1L
			next
		}
		if (!is.null(limits[[limit]])){
			values[[limit]] = as.integer(unique(ifelse(is.finite(limits[[limit]]), pmin(limits[[limit]], .Machine$integer.max), 0)))
		}
		usual[c(max_leaves = 4, max_depth = 6)[[limit]]] = 0L
	}
	if (!("min_leaf_size" %in% tune)){
		values$min_leaf_size = -1L
	} else {
		if (!is.null(min_leaf_size)){
			values$min_leaf_size = as.integer(unique(min_leaf_size))
		}
		usual[7] = 1L
	}
	if (is.null(num_combinations)){
		num_combinations = if (any(c("sample_fraction", "max_leaves", "max_depth", "min_leaf_size") %in% tune)) 60 else Inf
	}
	#the default is the first, if it is among them: it wins unless another combination is clearly better
	grid = as.data.frame(cpp_combinations_to_try(values$mtry, values$nodesize, values$sample_size, values$max_leaves, values$redraw_constant, values$max_depth, values$min_leaf_size, usual, min(num_combinations, .Machine$integer.max), yarf_mod$forest$settings$seed))
	has_default = all(unlist(grid[1, ]) == usual)
	if (verbose){
		cat("YARF tunes ", paste(unique(tune), collapse = ", "), ": ", nrow(grid), if (nrow(grid) == 1) " combination\n" else " combinations\n", sep = "")
	}
	on_step = function(trees, forests){
		if (!verbose){
			return(invisible())
		}
		if (forests > 1){
			cat("  ", forests, " forests of ", trees, " trees", if ("sample_fraction" %in% tune) " (more for larger samples, fewer for smaller ones)", "\n", sep = "")
		} else if ("num_trees" %in% tune){
			cat("  the best forest, until it converges (at most ", trees, " trees)\n", sep = "")
		} else {
			cat("  the best forest, with ", trees, " trees\n", sep = "")
		}
	}
	tuned = cpp_tune(yarf_mod$forest$pointer, grid$mtry, grid$nodesize, grid$sample_size, grid$max_leaves, grid$redraw_constant, grid$max_depth, grid$min_leaf_size, has_default,
		#a convergence_script needs no tolerance
		if (!("num_trees" %in% tune)) 0 else if (is.null(yarf_mod$tolerance)) 1 else yarf_mod$tolerance,
		yarf_mod$forest$settings$seed, on_step, as.integer(get("YARF_NUM_CORES", YARF_globals)))

	#the model is as YARF() would have made it with the best values
	best = grid[tuned$best, ]
	yarf_mod["mtry"] = list(if ("mtry" %in% tune) best$mtry else mtry)
	yarf_mod["nodesize"] = list(if ("nodesize" %in% tune) best$nodesize else nodesize)
	yarf_mod$forest$settings$mtry = best$mtry
	yarf_mod$forest$settings$nodesize = best$nodesize
	if ("sample_fraction" %in% tune) yarf_mod$forest$settings$sample_size = best$sample_size
	for (limit in intersect(names(limits), tune)) yarf_mod[limit] = list(if (best[[limit]] > 0) best[[limit]])
	if ("min_leaf_size" %in% tune) yarf_mod["min_leaf_size"] = list(if (best$min_leaf_size > 1) best$min_leaf_size)
	if ("redraw_constant" %in% tune) yarf_mod$redraw_constant = best$redraw_constant == 1
	yarf_mod$forest$pointer = tuned$forest
	yarf_mod$verbose = verbose
	check_output_names(yarf_mod)
	if (yarf_mod$serialize){
		YARF_serialize(yarf_mod)
	}
	yarf_mod = YARF_update_with_oob_results(yarf_mod, yarf_mod$oob_cost_calculation_script)

	custom_cost = !is.null(yarf_mod$oob_cost_calculation_script)
	regression = yarf_mod$pred_type == "regression" && !custom_cost
	unit = if (regression) sqrt else identity
	settings = grid[c("mtry", "nodesize")]
	if ("sample_fraction" %in% tune) settings$sample_fraction = values$sample_fraction[match(grid$sample_size, values$sample_size)]
	for (limit in intersect(names(limits), tune)) settings[[limit]] = ifelse(grid[[limit]] > 0, grid[[limit]], Inf)
	if ("min_leaf_size" %in% tune) settings$min_leaf_size = grid$min_leaf_size
	if ("redraw_constant" %in% tune) settings$redraw_constant = grid$redraw_constant == 1
	results = settings
	if ("sample_fraction" %in% tune) results$round = tuned$round
	results = data.frame(results, num_trees = tuned$num_trees, error = unit(tuned$errors), first_error = unit(tuned$first_errors))
	results[tuned$round == 0, intersect(c("round", "num_trees"), names(results))] = NA
	results$error[is.nan(results$error)] = NA
	results$first_error[is.nan(results$first_error)] = NA
	results = results[order(seq_len(nrow(grid)) != tuned$best, -tuned$round, results$error), ]
	rownames(results) = NULL
	best = as.list(settings[tuned$best, , drop = FALSE])
	for (limit in intersect(names(limits), tune)) best[limit] = list(yarf_mod[[limit]])
	structure(list(
		model = yarf_mod,
		best = c(best, num_trees = yarf_mod$num_trees_completed),
		results = results,
		error = unit(tuned$error),
		corrected_error = unit(tuned$error + tuned$optimism),
		error_type = if (custom_cost) "average cost" else if (regression) "RMSE" else "misclassification rate"
	), class = "YARF_tune")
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
	limit_as_text = function(limit, of) if (limit %in% names(x$best)) paste0(", ", if (is.null(x$best[[limit]])) paste("no limit of the", of) else paste(limit, "=", x$best[[limit]]))
	cat("The best forest has mtry = ", x$best$mtry, ", nodesize = ", x$best$nodesize, if (!is.null(x$best$sample_fraction)) paste0(", sample_fraction = ", x$best$sample_fraction),
		limit_as_text("max_leaves", "leaves"), limit_as_text("max_depth", "depth"), if (!is.null(x$best$min_leaf_size)) paste0(", min_leaf_size = ", x$best$min_leaf_size),
		if (!is.null(x$best$redraw_constant)) paste0(", redraw_constant = ", x$best$redraw_constant), " and ", x$best$num_trees, " trees.\n", sep = "")
	cat("Out-of-bag ", x$error_type, ": ", signif(x$error, 4), if (nrow(x$results) > 1) paste0(", or ", signif(x$corrected_error, 4), " corrected for the choice"), "\n", sep = "")
	if (nrow(x$results) > 1){
		cat("The race (errors ", if (is.null(x$results$round)) "with the same number of trees" else "of the same round", " are comparable):\n", sep = "")
		shown = utils::head(x$results[, setdiff(names(x$results), "first_error")], num_rows)
		for (limit in intersect(c("max_leaves", "max_depth"), names(shown))) shown[[limit]] = limits_as_text(shown[[limit]])
		print(shown, row.names = FALSE)
		if (nrow(x$results) > num_rows){
			cat("... and ", nrow(x$results) - num_rows, " more in $results\n", sep = "")
		}
	}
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
plot.YARF_tune = function(x, ...){
	results = x$results
	if (nrow(results) == 1){
		stop("There is nothing to plot, as only one combination was tried. YARF_convergence() plots the error against the number of trees.")
	}
	settings = intersect(c("mtry", "nodesize", "sample_fraction", "max_leaves", "max_depth", "min_leaf_size", "redraw_constant"), names(results))
	#the results have the winner first. Samples of different sizes have different numbers of trees
	num_trees = if (is.null(results$round)) as.integer(min(25, x$model$num_trees)) else 0L
	picture = tuning_picture(cpp_tuning_plot(settings, lapply(results[settings], as.double), results$first_error, 1L, x$error_type, num_trees))
	print(picture)
	invisible(picture)
}

##private: a limit of Inf is none
limits_as_text = function(limits) vapply(limits, function(limit) if (is.infinite(limit)) "none" else format(limit, scientific = FALSE), character(1))
