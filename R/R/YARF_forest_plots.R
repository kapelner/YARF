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
