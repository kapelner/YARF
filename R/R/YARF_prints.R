#' Summary of a model
#'
#' Prints the kind of model, the size of its training data, how far its construction is, and its out-of-bag results if they were calculated.
#'
#' @param object 		The YARF model object
#' @param ... 		Not used
#' @method summary YARF
#' @return 		\code{NULL}, invisibly. The function is called for what it prints.
#'
#' @seealso \code{\link{print.YARF}}, \code{\link{YARF_update_with_oob_results}} for the out-of-bag results
#' @examples
#' fit = YARF(iris[, 1:4], iris$Species, num_trees = 50, seed = 1, verbose = FALSE)
#' summary(fit)
#'
#' @author Adam Kapelner
#' @export
summary.YARF = function(object, ...){
	known = c("y_oob", "num_oob_obs_missing", "oob_cost_calculation_script", "y_oob_average_cost", "y_oob_median_cost", "y_oob_total_cost", "pseudo_rsq_oob", "rmse_oob", "mae_oob", "L2_err_oob", "L1_err_oob",
		"classification_accuracy", "misclassification_error", "prob_oob", "log_score_oob", "brier_score_oob", "num_zero_prob_oob")
	results = unclass(object)[intersect(names(object), known)]
	if (!is.null(object$confusion_matrix)) results$confusion_matrix = as.matrix(object$confusion_matrix)
	cat(engine("summary", object, results))
}

#' Print a model
#'
#' Prints the kind of model, the size of its training data, how far its construction is, and its out-of-bag results if they were calculated. The same as \code{\link{summary.YARF}}.
#'
#' @param x 		The YARF model object
#' @param ... 		Not used
#' @method print YARF
#' @return 		\code{NULL}, invisibly. The function is called for what it prints.
#'
#' @seealso \code{\link{summary.YARF}}, \code{\link{YARF_update_with_oob_results}} for the out-of-bag results
#' @examples
#' fit = YARF(iris[, 1:4], iris$Species, num_trees = 50, seed = 1, verbose = FALSE)
#' fit
#'
#' @author Adam Kapelner
#' @export
print.YARF = function(x, ...){summary(x, ...)}
