#' Progress of the construction of a model
#'
#' Tells how many trees are completed, and about how long the rest will take. This is useful for models that are built in the background, with
#' \code{wait = FALSE} or \code{fit_until_convergence = TRUE} (see \code{\link{YARF}}).
#'
#' @param yarf_mod 		The YARF model object
#' @param console_message	Whether to print a message to the console. The default is \code{TRUE}.
#' @return 				A list (invisibly) with \code{num_trees_completed}, \code{progress} (the proportion of \code{num_trees}), \code{done} (whether all
#'   \code{num_trees} are completed), \code{time_elapsed_in_min} and \code{time_remaining_estimate} (\code{NULL} if it is not known). For a model with
#'   \code{fit_until_convergence} also \code{gap}, the estimated distance of its error from that of infinitely many trees, and
#'   \code{num_trees_needed}, about how many trees bring it down to \code{tolerance}. Both are \code{NA} if they are not known yet, or if there is
#'   a \code{convergence_script}.
#'
#' @seealso \code{\link{YARF_convergence}} for a plot, \code{\link{YARF_stop}}, \code{\link{YARF_wait}}
#' @references Lopes, M. E. (2019). Estimating the algorithmic variance of randomized ensembles via the bootstrap. The Annals of Statistics
#'   47(2), 1088-1112, \doi{10.1214/18-AOS1707}. (The gap of a classification or a custom cost.)
#'
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 5000, wait = FALSE, verbose = FALSE)
#' Sys.sleep(0.1)
#' YARF_progress(fit)
#' YARF_stop(fit)
#' progress = YARF_progress(fit, console_message = FALSE)
#' progress$num_trees_completed
#'
#' @author Adam Kapelner
#' @export
YARF_progress = function(yarf_mod, console_message = TRUE){
	progress = engine("progress", yarf_mod)
	if (!is.null(progress$warning)){
		warning(progress$warning, call. = FALSE)
	}
	if (console_message){
		cat(progress$text)
	}
	invisible(progress[setdiff(names(progress), c("text", "warning"))])
}

#' Plot the out-of-bag error against the number of trees
#'
#' Draws the out-of-bag error after each tree. While the model is built in the background, the plot and a message of its progress are renewed until it
#' is completed, converged or stopped, or until you interrupt the function.
#'
#' The errors after each tree are only known for a model with \code{fit_until_convergence = TRUE} (see \code{\link{YARF}}), and for the trees of other models that are
#' completed while this function runs. So for another model that is completed already, there is nothing to plot.
#'
#' With a custom aggregation, the error after each tree takes time, as your function is called for every observation again. So then it is only computed
#' while this function runs, and the plot begins with the first tree that is completed after you call it. Call it soon after \code{\link{YARF}} with
#' \code{wait = FALSE} to see (nearly) all trees. A \code{convergence_script} needs the errors of all trees, so with one the plot has all.
#'
#' The console is locked while the function runs. For a model without \code{fit_until_convergence}, following the errors slows down the construction, since the out-of-bag error is
#' then calculated after each tree. This ends when the function returns.
#'
#' @param yarf_mod 				The YARF model object
#' @param time_delay_in_seconds	The time between two plots. The default is \code{5} seconds and the minimum 0.1.
#'   \code{NULL} plots once and returns.
#' @param trail_pts				A second plot next to the first shows only this many of the last trees, once there are more than that. This tells the convergence more
#'   closely. The default is \code{50}, and \code{NULL} is for no second plot.
#' @return 						A list (invisibly) with \code{oob_cost_by_iteration}, the out-of-bag errors that are known (see Details): 1 - R^2 for a regression, the
#'   misclassification rate for a classification, or your own cost. \code{num_trees} is the number of trees of each.
#'
#' @seealso \code{\link{YARF_progress}}, and the argument \code{fit_until_convergence} of \code{\link{YARF}}
#' @references Lopes, M. E. (2019). Estimating the algorithmic variance of randomized ensembles via the bootstrap. The Annals of Statistics
#'   47(2), 1088-1112, \doi{10.1214/18-AOS1707}.
#'
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, fit_until_convergence = TRUE, tolerance = 0.002,
#'   verbose = FALSE)
#' # until it has converged
#' errors = YARF_convergence(fit, time_delay_in_seconds = 0.5)
#' tail(errors$oob_cost_by_iteration)
#'
#' @author Adam Kapelner
#' @export
YARF_convergence = function(yarf_mod, time_delay_in_seconds = 5, trail_pts = 50){
	engine("track_oob_costs", yarf_mod, list(on = TRUE))
	on.exit(engine("track_oob_costs", yarf_mod, list(on = FALSE)))
	first = TRUE
	repeat {
		#whether the model is done comes first: the errors read after it are then those of all its trees
		status = engine("status", yarf_mod)
		finished = status$stopped || YARF_progress(yarf_mod, console_message = FALSE)$done
		found = engine("convergence", yarf_mod, list(trail_pts = if (is.null(trail_pts)) 0 else trail_pts))
		if (first && !is.null(found$warning)){
			warning(found$warning, call. = FALSE)
		}
		first = FALSE
		picture = function(curve) error_picture(list(points = data.frame(x = curve$x, y = curve$y), x_limits = curve$x_limits, y_limits = curve$y_limits, labels = labels_of(found$labels)))
		if (length(found$num_trees) > 0){
			if (length(found$recent$x) == 0) print(picture(found$all)) else grid.arrange(picture(found$all), picture(found$recent), ncol = 2)
		} else if (!status$building){
			cat("There are no errors to plot: with a custom aggregation they are only computed while this function runs, and the model is complete.\n")
		}
		if (status$stopped){
			break
		}
		YARF_progress(yarf_mod)
		if (finished || is.null(time_delay_in_seconds)){
			break
		}
		Sys.sleep(time_delay_in_seconds)
	}
	invisible(found[c("oob_cost_by_iteration", "num_trees")])
}

#' Halt the construction of a model
#'
#' No more trees are built. The completed ones stay, and the model can predict with them.
#'
#' @param yarf_mod 	The YARF model object, which is built in the background: with \code{wait = FALSE} or \code{fit_until_convergence = TRUE} (see \code{\link{YARF}})
#' @param verbose	Whether to print a message to the console. The default is \code{TRUE}.
#' @return 			The model (invisibly), with the component \code{stopped} set to \code{TRUE}. The trees are shared by all copies of the model, so \code{yarf_mod}
#'   itself is halted too.
#'
#' @seealso \code{\link{YARF_progress}}, \code{\link{YARF_wait}}
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 5000, wait = FALSE, verbose = FALSE)
#' Sys.sleep(0.1)
#' YARF_stop(fit, verbose = FALSE)
#' fit = YARF_update_with_oob_results(fit) # with the trees that there are
#' fit
#'
#' @author Adam Kapelner
#' @export
YARF_stop = function(yarf_mod, verbose = TRUE){
	yarf_mod$stopped = TRUE
	engine("stop", yarf_mod)
	if (verbose){
		cat("stopped\n")
	}
	invisible(yarf_mod)
}

#' Wait for a model that is built in the background
#'
#' Returns when all trees are built, or when the model has converged or was halted. The result is the same as if \code{\link{YARF}} itself had waited: so
#' assign it, as in \code{fit = YARF_wait(fit)}.
#'
#' If you interrupt the function, only the waiting ends, and the model is still built in the background. \code{\link{YARF_stop}} halts it.
#'
#' @param yarf_mod 			The YARF model object, which is built in the background: with \code{wait = FALSE} or \code{fit_until_convergence = TRUE} (see
#'   \code{\link{YARF}}). A model that is complete is returned at once.
#' @param calculate_oob_error	Whether to calculate the out-of-bag results when the model is complete, as \code{\link{YARF_update_with_oob_results}} does. The default
#'   is \code{TRUE}.
#' @return 					The model. An error if its construction failed, for example in a custom function.
#'
#' @seealso \code{\link{YARF_progress}}, \code{\link{YARF_stop}}, and \code{\link{YARF_convergence}}, which waits too and plots the errors in the meantime
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, fit_until_convergence = TRUE, tolerance = 0.002,
#'   verbose = FALSE)
#' # ... do something else ...
#' fit = YARF_wait(fit)
#' fit
#'
#' @author Adam Kapelner
#' @export
YARF_wait = function(yarf_mod, calculate_oob_error = TRUE){
	#waiting in the engine would halt the model when it is interrupted
	while (engine("status", yarf_mod)$building){
		Sys.sleep(0.02)
	}
	engine("wait", yarf_mod) #throws what went wrong
	if (!is.null(yarf_mod$max_seconds)){
		yarf_mod$num_trees_completed = engine("status", yarf_mod)$num_trees_completed
	}
	if (calculate_oob_error) YARF_update_with_oob_results(yarf_mod, oob_cost_calculation_script = yarf_mod$oob_cost_calculation_script) else yarf_mod
}
