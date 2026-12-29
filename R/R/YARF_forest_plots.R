#' Plot where a feature is split
#'
#' A histogram of the cutoffs of a feature in all splits of the forest. Many splits at one place point to a jump of the response there, and splits everywhere to a smooth effect. Note
#' that there are also more splits where there are more observations.
#'
#' The levels of a factor each have a bar. With \code{factors = "dummies"}, it is the number of splits that ask for this level. With \code{factors = "ordered"}, it is
#' the number of splits that send the level left, where the observations with lower responses go (for more than two classes: see \code{\link{YARF}}), so levels with similar bars are treated alike. The cutoffs of an ordered factor are between
#' its levels. Splits on whether the value is missing, and custom splits, are not in the histogram but counted below the title. Weights of the observations do not count.
#'
#' @param yarf_mod			The YARF model
#' @param covariate			The name or the number of a column of \code{X}
#' @param num_bins			About how many bins the histogram has, with round borders. The default, \code{NULL}, is for one for five splits, but at most 30. Not for factors.
#' @return 					The plot, a ggplot object, invisibly
#'
#' @seealso \code{\link{plot_first_depths}} for how early a feature is split, \code{\link{query_variable_counts}} for how often
#' @examples
#' fit = YARF(iris[, 2:5], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' plot_split_values(fit, "Petal.Length")
#' plot_split_values(fit, "Species")
#'
#' @author Adam Kapelner
#' @export
plot_split_values = function(yarf_mod, covariate, num_bins = NULL){
	assertClass(yarf_mod, "YARF")
	assert(checkString(covariate), checkCount(covariate, positive = TRUE))
	assertCount(num_bins, positive = TRUE, null.ok = TRUE)
	features = feature_columns(yarf_mod, covariate)
	if (length(features) == 0){
		stop("The column ", covariate, " has no values, so no tree can split it.")
	}
	column = training_columns(yarf_mod)[[if (is.character(covariate)) match(covariate, names(yarf_mod$X)) else covariate]]
	if (!is.null(num_bins) && !is.null(column$levels)){
		stop("'num_bins' is for numbers, and ", column$name, " is a factor: each of its levels has a bar.")
	}
	picture = split_values_picture(cpp_split_values(forest_pointer(yarf_mod), features, as.character(column$levels), if (is.null(num_bins)) 0L else as.integer(num_bins), column$name))
	print(picture)
	invisible(picture)
}

#' Plot how early features are split
#'
#' For each feature, a bar with the number of trees that split it first at each depth, where the root has depth 1. Important features are split early, as the first splits have the
#' most observations and gain the most.
#'
#' The features are ordered by the mean depth of their first split, which is written beside the bar. In a tree that never splits a feature, it counts as the depth of the
#' deepest leaf, one more than any split of the tree. So these means depend on how deep the trees are, and on \code{mtry}: with \code{mtry = 1}, all
#' features come equally early. A factor is one feature, whose first split is that of any of its levels. All features of a custom split count.
#'
#' @param yarf_mod			The YARF model
#' @param covariates		The names or numbers of columns of \code{X}. The default, \code{NULL}, is for all.
#' @param num_bars			So many features are shown at most, the earliest ones. The default is \code{20}.
#' @return 					The plot, a ggplot object, invisibly
#'
#' @seealso \code{\link{plot_split_values}} for where a feature is split, \code{\link{YARF_importance}} for how much the predictions need it
#' @references Ishwaran, H., Kogalur, U. B., Gorodeski, E. Z., Minn, A. J. and Lauer, M. S. (2010). High-dimensional variable selection for survival data. Journal of the American
#'   Statistical Association 105(489), 205-217, \doi{10.1198/jasa.2009.tm08622}.
#' @examples
#' fit = YARF(iris[, 1:4], iris$Species, num_trees = 50, mtry = 2, seed = 1, verbose = FALSE)
#' plot_first_depths(fit)
#'
#' @author Adam Kapelner
#' @export
plot_first_depths = function(yarf_mod, covariates = NULL, num_bars = 20){
	assertClass(yarf_mod, "YARF")
	assertVector(covariates, strict = TRUE, any.missing = FALSE, min.len = 1, unique = TRUE, null.ok = TRUE)
	assertCount(num_bars, positive = TRUE)
	if (is.null(covariates)){
		covariates = names(yarf_mod$X)
	}
	groups = lapply(covariates, function(covariate) feature_columns(yarf_mod, covariate))
	names = if (is.numeric(covariates)) names(yarf_mod$X)[covariates] else covariates
	picture = first_depths_picture(cpp_first_depths(forest_pointer(yarf_mod), groups, enc2utf8(names), as.integer(num_bars)))
	print(picture)
	invisible(picture)
}

#' Plot the out-of-bag predictions of a forest
#'
#' For a regression, the actual responses and the residuals (actual minus predicted), both against the out-of-bag predictions. The lines show where a prediction is exactly right. For a
#' classification, the confusion matrix: for each actual class, how many of its observations are predicted to be in each class out of bag, and the share of them.
#'
#' The points should lie evenly around the lines. A residual that rises with the prediction is usual for forests: their predictions are averages, so they are too close to the middle
#' at both ends. With weights of the observations, points are as large as their weights. More than 5,000 observations are drawn as squares, which are the darker the more
#' observations they have. The confusion matrix counts observations, whatever their weights, while the share of right predictions above it is weighted, as in
#' \code{\link{YARF_update_with_oob_results}}. Its text is left out if there are too many classes for it.
#'
#' The out-of-bag predictions are computed anew. With an \code{oob_cost_calculation_script}, the errors in the title are still the usual ones.
#'
#' @param x				The YARF model. Its predictions must be single numbers or classes.
#' @param indices		The numbers of the observations to be plotted, such as those that were not set aside for a test. The default, \code{NULL}, is for all.
#' @param ... 			Not used: other arguments are an error
#' @return 				The plot, a ggplot object, invisibly
#'
#' @seealso \code{\link{YARF_update_with_oob_results}} for the same as numbers
#' @examples
#' plot(YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 100, seed = 1, verbose = FALSE))
#' plot(YARF(iris[, 1:4], iris$Species, num_trees = 100, seed = 1, verbose = FALSE))
#'
#' @author Adam Kapelner
#' @export
plot.YARF = function(x, indices = NULL, ...){
	if (...length() > 0){
		stop("plot() of a YARF model has no other arguments than 'indices'.")
	}
	assertIntegerish(indices, lower = 1, upper = x$n, any.missing = FALSE, min.len = 1, null.ok = TRUE)
	if (!is.null(indices)){
		indices = as.integer(indices)
	}
	num_cores = as.integer(get("YARF_NUM_CORES", YARF_globals))
	picture = if (x$pred_type == "regression"){
		diagnostics_picture(cpp_oob_diagnostics(forest_pointer(x), indices, 5000L, num_cores))
	} else {
		confusion_matrix_picture(cpp_confusion_picture(forest_pointer(x), enc2utf8(x$y_levels), indices, num_cores))
	}
	print(picture)
	invisible(picture)
}
