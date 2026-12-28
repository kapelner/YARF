#' Shrink the leaves of a regression forest
#'
#' Hierarchical shrinkage (Agarwal et al., 2022) moves the prediction of each leaf towards those of the nodes above it. The prediction of a tree is the average of the root, plus a step for each node on the way to the leaf: the
#' difference between its average and that of the node above. Each step is divided by \code{1 + lambda / N}, where N is the number of observations in the node above. So steps in small nodes, which are mostly noise,
#' shrink most. The trees keep their splits, and nothing is fitted again.
#'
#' If there are several values of \code{lambda}, the one with the lowest out-of-bag error is taken. As this error is that of the same forest, it is slightly too low.
#'
#' It is only for regressions whose leaves predict averages, not for models with a \code{node_assign_script}, \code{leaf_predict_script} or \code{prepare_tree_script}. A custom out-of-bag cost and a custom aggregation are used for the
#' choice. With \code{weights}, the averages are weighted, but N is the number of observations.
#'
#' @section Order:
#' If you want to prune the trees too, do it first: \code{\link{prune_YARF_model}} is an error for a model that is shrunk. Shrinking again starts from the original averages, so it replaces the first \code{lambda}. Models that are
#' built from this one, by \code{\link{yarf_duplicate}} or \code{\link{cov_importance_test}}, are shrunk with the same \code{lambda}.
#'
#' @param yarf_mod 	The YARF model object. It is changed itself, and so are all copies of it, since they share their trees. \code{lambda = 0} undoes this.
#' @param lambda 		The values to try, at least 0, or one value to use. Larger ones shrink more. The default is that of the authors' program.
#' @return 			The model with its new out-of-bag results, invisibly. Its component \code{shrinkage} is a list with the \code{lambda} that was used and \code{results}, a data frame with the out-of-bag error for each: the root
#'   mean squared error, or the average custom cost. Assign it, as the errors in \code{yarf_mod} are still the old ones.
#'
#' @seealso \code{\link{prune_YARF_model}}
#' @references Agarwal, A., Tan, Y. S., Ronen, O., Singh, C. and Yu, B. (2022). Hierarchical shrinkage: Improving the accuracy and interpretability of tree-based
#'   models. Proceedings of the 39th International Conference on Machine Learning, PMLR 162, 111-135. \url{https://arxiv.org/abs/2202.00858}
#'
#' @examples
#' # little signal
#' set.seed(1)
#' X = data.frame(a = runif(300), b = runif(300))
#' fit = YARF(X, X$a + rnorm(300), num_trees = 100, seed = 1, verbose = FALSE)
#' shrunk = YARF_shrink(yarf_duplicate(fit))
#' shrunk$shrinkage
#' c(full = fit$rmse_oob, shrunk = shrunk$rmse_oob)
#'
#' @author Adam Kapelner
#' @export
YARF_shrink = function(yarf_mod, lambda = c(0, 0.1, 1, 10, 50, 100, 500)){
	assertClass(yarf_mod, "YARF")
	invisible(choose_leaves(yarf_mod, "lambda", lambda))
}

##private: trims (parameter "alpha") or shrinks ("lambda") the trees with the best of these values, and returns the model with its new out-of-bag results
choose_leaves = function(yarf_mod, parameter, values){
	assertNumeric(values, lower = 0, finite = TRUE, any.missing = FALSE, min.len = 1, unique = TRUE, .var.name = parameter)
	values = sort(values)
	pointer = forest_pointer(yarf_mod)
	if (cpp_forest_status(pointer)$building){
		stop("The model is still being built. Wait for it with YARF_wait().")
	}
	settings = yarf_mod$forest$settings
	trims = parameter == "alpha"
	if (trims && or_zero(settings$shrink_lambda) > 0){
		stop("Prune before you shrink: undo the shrinkage first, with YARF_shrink(model, 0).")
	}
	if (trims && or_zero(settings$trim_alpha) > 0){
		stop("This model was pruned with alpha = ", settings$trim_alpha, " already. Build it again to try another one.")
	}
	rule = yarf_mod$split_rule
	if (!is.null(rule) && (rule == "absolute" || trims && rule %in% c("poisson", "rank"))){
		stop(if (trims) "prune = \"alpha\" judges splits by squared errors, so it is not for models with" else "Only averages can be shrunk, not the medians of", " split_rule = \"", rule, "\".")
	}
	errors = NA_real_
	best = 1
	if (length(values) > 1){
		none = rep(0, length(values))
		errors = cpp_forest_errors_of_leaves(pointer, if (trims) values else none, if (trims) none else values, as.integer(get("YARF_NUM_CORES", YARF_globals)))
		if (all(is.nan(errors))){
			stop("No observation is out of bag, so '", parameter, "' cannot be chosen. Give one value.")
		}
		best = which.min(errors) #of equal ones the smallest
	}
	change_leaves(yarf_mod, if (trims) values[best] else 0, if (trims) 0 else values[best])
	yarf_mod = YARF_update_with_oob_results(yarf_mod, yarf_mod$oob_cost_calculation_script)
	results = stats::setNames(data.frame(values, errors), c(parameter, "error"))
	yarf_mod[[if (trims) "pruning" else "shrinkage"]] = stats::setNames(list(values[best], if (length(values) > 1) results), c(parameter, "results"))
	yarf_mod
}

##private: changes the forest, and what it does with trees that are built from it later
change_leaves = function(yarf_mod, alpha, lambda){
	forest = yarf_mod$forest
	cpp_forest_change_leaves(forest_pointer(yarf_mod), or_zero(alpha), or_zero(lambda), as.integer(get("YARF_NUM_CORES", YARF_globals)))
	if (or_zero(alpha) > 0){
		forest$settings$trim_alpha = alpha
	}
	forest$settings$shrink_lambda = or_zero(lambda)
	if (!is.null(forest$bytes)){ #keep the saved form up to date
		forest$bytes = cpp_forest_serialize(forest_pointer(yarf_mod))
	}
}

##private: settings that models from before them do not have
or_zero = function(x) if (is.null(x)) 0 else x
