#' Tune a random forest
#'
#' Finds good values of \code{mtry} (how many features are tried at each split), \code{nodesize} (how many observations a node must have to be split) and the
#' number of trees, and returns the forest that is built with them. It needs neither cross-validation nor a validation set, because all errors are out of bag.
#'
#' @section How it works:
#' \code{mtry} and \code{nodesize} are tuned together by a race. A forest of 25 trees is built for each combination. The worse half drops out, the others grow to 50 trees, and so
#' on up to 200 trees. The best one grows to its full size. So most of the time goes into good combinations. All forests have the same bootstrap samples, which
#' makes their errors comparable.
#'
#' The defaults of \code{\link{YARF}} are good for most data, and the best of many combinations is often better only by chance. So the default stays until the end of the race, and wins unless the
#' error of the best is lower by more than one standard error of the difference. This is so if the default is among the values that are tried, as it is if you give none.
#'
#' The number of trees is not a part of the race, as more trees do not make a forest worse on average. If it is tuned, the best forest grows until more trees would hardly
#' change its error: see \code{fit_until_convergence} of \code{\link{YARF}}.
#'
#' With the same \code{seed}, the result does not depend on the number of cores.
#'
#' @section The corrected error:
#' The best of many combinations is also a lucky one: its out-of-bag error is a little too low, because the same observations chose it and judge it. For the corrected error, one random
#' half of the observations chooses and the other half judges, and the other way round. What the error rises by that way is added to it. The difference is largest for few
#' observations and many combinations. The correction is an estimate that leans to the cautious side, and only for this tuning. If you also choose between other models by their out-of-bag errors, keep test data that
#' none of them has seen.
#'
#' @param X				The data frame of training data
#' @param y				The responses: numeric for a regression, a factor for a classification
#' @param Xy				A data frame whose last column is the responses, instead of \code{X} and \code{y}
#' @param tune				What to tune: one or more of \code{"mtry"}, \code{"nodesize"} and \code{"num_trees"}. The default is the first two.
#' @param mtry				If it is tuned, the values to try. The default, \code{NULL}, is for the usual one of \code{\link{YARF}}, the square root of p and 10\%, 20\%, 33\%, 50\%, 75\% and 100\%
#'   of p, the number of features, where a factor has one for each level. If it is not tuned, its value, as in \code{\link{YARF}}.
#' @param nodesize			If it is tuned, the values to try. The default, \code{NULL}, is for the usual one of \code{\link{YARF}} and 1, 5, 10, 20, 40 and 80, up to a fifth of the number of
#'   observations. If it is not tuned, its value, as in \code{\link{YARF}}.
#' @param num_trees			The number of trees of the final forest. If it is tuned, the largest number allowed. The default, \code{NULL}, is 500, or 10,000 if it is tuned.
#' @param tolerance			If the number of trees is tuned, when to stop: see \code{\link{YARF}}
#' @param verbose			Whether to print the progress. The default is \code{TRUE}.
#' @param ...				Other arguments of \code{\link{YARF}}, such as \code{seed}, \code{weights} and custom functions. \code{wait}, \code{fit_until_convergence} and
#'   \code{calculate_oob_error} are not allowed, since \code{tune} decides them, nor are custom functions that replace what is tuned.
#' @return				A list of class \code{YARF_tune}:
#'   \itemize{
#'     \item \code{model}: the forest with the best values, a model as from \code{\link{YARF}}, for \code{predict()} etc.;
#'     \item \code{best}: a list of its \code{mtry}, \code{nodesize} and \code{num_trees};
#'     \item \code{results}: a data frame with a row for each combination, the best first: \code{mtry}, \code{nodesize}, \code{num_trees}, the number of trees with which it was compared
#'       last, \code{error}, its out-of-bag error then, and \code{first_error}, that in the first round, when all had 25 trees (or \code{num_trees}, if that is less). Errors of different numbers of trees are not comparable. With only
#'       one combination, there is no race, and these three are \code{NA};
#'     \item \code{error}: the out-of-bag error of the model;
#'     \item \code{corrected_error}: the same, corrected for the choice (see above);
#'     \item \code{error_type}: \code{"RMSE"}, \code{"misclassification rate"} or \code{"average cost"}, if there is an \code{oob_cost_calculation_script}.
#'   }
#'
#' @seealso \code{\link{YARF}}, \code{\link{YARF_progress}}
#' @references Probst, P., Wright, M. N. and Boulesteix, A.-L. (2019). Hyperparameters and tuning strategies for random forest. WIREs Data Mining and Knowledge Discovery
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
#' tuned = YARF_tune(Xy = automobile, tune = c("mtry", "nodesize", "num_trees"), seed = 1, verbose = FALSE)
#' tuned$best
#'
#' # values of your own, for one of them
#' tuned = YARF_tune(iris[, 1:4], iris$Species, tune = "mtry", mtry = 1:4, num_trees = 100, seed = 1,
#'   verbose = FALSE)
#' tuned$results
#' @author Adam Kapelner
#' @export
YARF_tune = function(X = NULL, y = NULL, Xy = NULL, tune = c("mtry", "nodesize"), mtry = NULL, nodesize = NULL, num_trees = NULL, tolerance = NULL, verbose = TRUE, sample_fraction = NULL,
		max_leaves = NULL, num_combinations = NULL, ...){
	assertCharacter(tune, any.missing = FALSE, min.len = 1)
	assertSubset(tune, c("mtry", "nodesize", "num_trees", "sample_fraction", "max_leaves"))
	assertFlag(verbose)
	assertCount(num_combinations, positive = TRUE, null.ok = TRUE)
	others = list(...)
	decided = intersect(names(others), c("wait", "fit_until_convergence", "calculate_oob_error"))
	if (length(decided) > 0){
		stop("YARF_tune() decides '", decided[1], "' itself. To tune the number of trees, add \"num_trees\" to 'tune'.")
	}
	#what is tuned, the argument that does not go with it, and why
	for (forbidden in list(
		c("mtry", "mtry_script", "replaces 'mtry'"),
		c("nodesize", "make_node_to_leaf_script", "replaces 'nodesize'"),
		c("sample_fraction", "bootstrap_indices", "replaces 'sample_fraction'"),
		c("sample_fraction", "n_max_per_tree", "replaces 'sample_fraction'"),
		c("sample_fraction", "other_indices", "changes how often an observation is out of bag, which tuning 'sample_fraction' must know")
	)){
		if (forbidden[1] %in% tune && !is.null(others[[forbidden[2]]])){
			stop("'", forbidden[2], "' ", forbidden[3], ". So '", forbidden[1], "' cannot be tuned: leave it out of 'tune'.")
		}
	}
	if (!("sample_fraction" %in% tune) && !is.null(sample_fraction)){
		stop("'sample_fraction' has the values to try, but it is not in 'tune'. For samples of one size, give 'n_max_per_tree'.")
	}
	for (setting in setdiff(c("mtry", "nodesize", "max_leaves"), tune)){
		if (length(get(setting)) > 1){
			stop("There are several values of '", setting, "', but it is not in 'tune'.")
		}
	}
	if (!is.null(tolerance) && !("num_trees" %in% tune)){
		stop("'tolerance' has no effect unless \"num_trees\" is in 'tune'.")
	}
	if ("nodesize" %in% tune) assertIntegerish(nodesize, lower = 1, any.missing = FALSE, min.len = 1, null.ok = TRUE)
	assertNumeric(sample_fraction, lower = .Machine$double.xmin, finite = TRUE, any.missing = FALSE, min.len = 1, null.ok = TRUE)
	if ("max_leaves" %in% tune){
		assertNumeric(max_leaves, lower = 1, any.missing = FALSE, min.len = 1, null.ok = TRUE)
		assertIntegerish(max_leaves[is.finite(max_leaves)], .var.name = "max_leaves")
	}

	#a forest without trees, whose settings are those of all candidates
	yarf_mod = prepare_YARF(X = X, y = y, Xy = Xy, mtry = if (!("mtry" %in% tune)) mtry, nodesize = if (!("nodesize" %in% tune)) nodesize, num_trees = num_trees,
		max_leaves = if (!("max_leaves" %in% tune)) max_leaves, fit_until_convergence = "num_trees" %in% tune, tolerance = tolerance, verbose = FALSE, ...)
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
	#for the engine, sample_size 0 and max_leaves -1 are for what the forest has, and max_leaves 0 is for no limit
	defaults = cpp_defaults(yarf_mod$p, yarf_mod$pred_type == "regression")
	usual = c(if ("mtry" %in% tune) defaults$mtry else values$mtry, if ("nodesize" %in% tune) defaults$nodesize else values$nodesize, 0L, -1L)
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
	if ("max_leaves" %in% tune){
		if (!is.null(max_leaves)){
			values$max_leaves = as.integer(unique(ifelse(is.finite(max_leaves), pmin(max_leaves, .Machine$integer.max), 0)))
		}
		usual[4] = 0L
	} else {
		values$max_leaves = -1L
	}
	if (is.null(num_combinations)){
		num_combinations = if (any(c("sample_fraction", "max_leaves") %in% tune)) 60 else Inf
	}
	#the default is the first, if it is among them: it wins unless another combination is clearly better
	grid = as.data.frame(cpp_combinations_to_try(values$mtry, values$nodesize, values$sample_size, values$max_leaves, usual, min(num_combinations, .Machine$integer.max), yarf_mod$forest$settings$seed))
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
	tuned = cpp_tune(yarf_mod$forest$pointer, grid$mtry, grid$nodesize, grid$sample_size, grid$max_leaves, has_default,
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
	if ("max_leaves" %in% tune) yarf_mod["max_leaves"] = list(if (best$max_leaves > 0) best$max_leaves)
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
	if ("max_leaves" %in% tune) settings$max_leaves = ifelse(grid$max_leaves > 0, grid$max_leaves, Inf)
	results = settings
	if ("sample_fraction" %in% tune) results$round = tuned$round
	results = data.frame(results, num_trees = tuned$num_trees, error = unit(tuned$errors), first_error = unit(tuned$first_errors))
	results[tuned$round == 0, intersect(c("round", "num_trees"), names(results))] = NA
	results$error[is.nan(results$error)] = NA
	results$first_error[is.nan(results$first_error)] = NA
	results = results[order(seq_len(nrow(grid)) != tuned$best, -tuned$round, results$error), ]
	rownames(results) = NULL
	best = as.list(settings[tuned$best, , drop = FALSE])
	if ("max_leaves" %in% tune) best["max_leaves"] = list(yarf_mod$max_leaves)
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
	of_leaves = if (is.null(x$best$max_leaves)) "no limit of the leaves" else paste("max_leaves =", x$best$max_leaves)
	cat("The best forest has mtry = ", x$best$mtry, ", nodesize = ", x$best$nodesize, if (!is.null(x$best$sample_fraction)) paste0(", sample_fraction = ", x$best$sample_fraction),
		if ("max_leaves" %in% names(x$best)) paste0(", ", of_leaves), " and ", x$best$num_trees, " trees.\n", sep = "")
	cat("Out-of-bag ", x$error_type, ": ", signif(x$error, 4), if (nrow(x$results) > 1) paste0(", or ", signif(x$corrected_error, 4), " corrected for the choice"), "\n", sep = "")
	if (nrow(x$results) > 1){
		cat("The race (errors ", if (is.null(x$results$round)) "with the same number of trees" else "of the same round", " are comparable):\n", sep = "")
		shown = utils::head(x$results[, setdiff(names(x$results), "first_error")], num_rows)
		if (!is.null(shown$max_leaves)) shown$max_leaves = limits_as_text(shown$max_leaves)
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
	settings = intersect(c("mtry", "nodesize", "sample_fraction", "max_leaves"), names(results))
	settings = settings[vapply(results[settings], function(values) length(unique(values)) > 1, logical(1))]
	#as text, in the order of the numbers: one of the values may be "none"
	as_steps = function(values) factor(limits_as_text(values), limits_as_text(sort(unique(values))))
	won = 1
	if (length(settings) <= 2){
		along = settings[1]
		results$along = if (along == "max_leaves") as_steps(results[[along]]) else results[[along]]
		picture = ggplot(results, aes(x = .data[["along"]], y = .data[["first_error"]]))
		if (length(settings) == 2){
			results$as_color = as_steps(results[[settings[2]]])
			picture = ggplot(results, aes(x = .data[["along"]], y = .data[["first_error"]])) + geom_line(aes(color = .data[["as_color"]], group = .data[["as_color"]])) +
				geom_point(aes(color = .data[["as_color"]])) + scale_color_viridis_d(end = 0.9) + labs(color = settings[2])
		} else {
			picture = picture + geom_line(color = "#257de0", group = 1) + geom_point(color = "#257de0")
		}
		picture = picture + geom_point(data = results[won, ], shape = 1, size = 5, stroke = 1) + labs(x = along)
		if (along != "max_leaves") picture = picture + scale_x_continuous(breaks = sort(unique(results[[along]])))
	} else {
		#a panel for each setting: every combination is in all of them
		steps = sort(unique(unlist(results[settings])))
		long = do.call(rbind, lapply(settings, function(setting) data.frame(setting = setting, value = factor(limits_as_text(results[[setting]]), limits_as_text(steps)),
			first_error = results$first_error, won = seq_len(nrow(results)) == won)))
		long$setting = factor(long$setting, settings)
		picture = ggplot(long, aes(x = .data[["value"]], y = .data[["first_error"]])) + geom_point(color = "#257de0", alpha = 0.4, size = 1) +
			stat_summary(aes(group = 1), fun = stats::median, geom = "line", color = "#257de0") +
			geom_point(data = long[long$won, ], shape = 1, size = 5, stroke = 1) + facet_wrap(~ setting, scales = "free_x") + labs(x = NULL)
	}
	comparable = if (is.null(results$round)) "" else ", more or fewer for other samples"
	picture = picture + labs(y = paste("out-of-bag", x$error_type, "with", min(25, x$model$num_trees), "trees"),
		subtitle = paste0("Circled: the combination that won the race", if (length(settings) > 2) ". Lines: the medians")) + theme_minimal()
	print(picture)
	invisible(picture)
}

##private: a limit of Inf is none
limits_as_text = function(limits) ifelse(is.infinite(limits), "none", format(limits, trim = TRUE, drop0trailing = TRUE, scientific = FALSE))
