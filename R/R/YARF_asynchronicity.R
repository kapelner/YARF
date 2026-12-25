#' Prints out a message reflecting the progress of the YARF model construction
#' 
#' @param yarf_mod 							The yarf model object
#' @param console_message					Should we print a message to console? Default is \code{TRUE}.
#' @return 									A list (invisibly) with \code{num_trees_completed}, \code{progress} (the proportion of \code{num_trees}), \code{done}, 
#' 											\code{time_elapsed_in_min} and \code{time_remaining_estimate}. For a model with \code{fit_until_convergence}
#' 											also \code{gap}, the estimated distance of its error from that of infinitely many trees, and 
#' 											\code{num_trees_needed}, about how many trees bring it down to \code{tolerance}. Both are \code{NA} if they are not known yet, or if there is
#' 											a \code{convergence_script}.
#' 
#' @author Adam Kapelner
#' @export
YARF_progress = function(yarf_mod, console_message = TRUE){
	assertClass(yarf_mod, "YARF")
	assertLogical(console_message)
	
	status = cpp_forest_status(forest_pointer(yarf_mod))
	num_trees_completed = status$num_trees_completed
	progress = num_trees_completed / yarf_mod$num_trees
	
	if (progress < 1){
		time_elapsed_in_min = (as.numeric(Sys.time()) - as.numeric(yarf_mod$t0)) / 60
	} else {
		time_elapsed_in_min = (status$completion_time - as.numeric(yarf_mod$t0)) / 60
	}	
	time_remaining_estimate = NULL
	
	converged = status$converged
	stopped = status$stopped
	if (nzchar(status$error)){
		warning("The construction of this model failed: ", status$error, call. = FALSE)
	}
	if (console_message && stopped && !converged){
		if (yarf_mod$fit_until_convergence){
			cat("Construction of this model was halted at", num_trees_completed, "trees.\n")
		} else {
			cat("Construction of this model was halted at", num_trees_completed, "trees before all", yarf_mod$num_trees, "trees were constructed.\n")
		}
	} else if (console_message && converged){
		cat("This model converged in", 
			num_trees_completed, 
			if (is.na(status$gap)) "trees (as decided by the convergence_script)\nwithin" else
				paste0("trees (estimated gap to infinitely many trees: ", signif(status$gap, 2), " with tolerance ", yarf_mod$tolerance, ")\nwithin"), 
			round(time_elapsed_in_min, 1), 
			"min.\n");
	} else {
		#now estimate how long it will take to complete
		if (num_trees_completed >= 1 & progress < 1){
			num_trees_expected = yarf_mod$num_trees
			if (yarf_mod$fit_until_convergence && !is.na(status$num_trees_needed)){
				num_trees_expected = min(num_trees_expected, max(status$num_trees_needed, num_trees_completed))
			}
			total_time_estimate = time_elapsed_in_min * num_trees_expected / num_trees_completed
			time_remaining_estimate = total_time_estimate - time_elapsed_in_min
		}
		
		if (console_message){
			cat(num_trees_completed, " / ", yarf_mod$num_trees, " trees completed (", round(progress * 100, 1), "% done in ", round(time_elapsed_in_min, 1), "min).\n", sep = "")	
			
			if (num_trees_completed >= 1 && progress < 1){
				cat("Estimated time until completion: ", round(time_remaining_estimate, 1), "min.\n", sep = "")
			} else if (progress < 1) {
				cat("No time estimate for completion until the first tree is constructed.\n")
			}
			if (yarf_mod$fit_until_convergence && !is.na(status$num_trees_needed)){
				cat("Not converged: the estimated gap to infinitely many trees is ", signif(status$gap, 2), ". A tolerance of ", yarf_mod$tolerance, 
					" needs about ", status$num_trees_needed, " trees.\n", sep = "")
			}
		}
	}

	result = list(
		num_trees_completed = num_trees_completed, 
		progress = progress,
		done = (progress == 1),
		time_elapsed_in_min = time_elapsed_in_min,
		time_remaining_estimate = time_remaining_estimate
	)
	if (yarf_mod$fit_until_convergence){
		result$gap = status$gap
		result$num_trees_needed = status$num_trees_needed
	}
	invisible(result)
}

#' Plot YARF convergence
#' 
#' Prints out a messages reflecting the progress of the YARF model construction until completion.
#' 
#' If \code{time_delay_in_seconds} is not NULL, running this function once will slow down your model construction since it will forever
#' be calculating OOB statistics after each tree (until completion or until the user stops the function).
#' 
#' With a custom aggregation, the error after each tree takes time, as your function is called for every observation again. So then it is only computed
#' while this function runs, and the plot begins with the first tree that is completed after you call it. Call it soon after \code{\link{YARF}} with
#' \code{wait = FALSE} to see (nearly) all trees. A \code{convergence_script} needs the errors of all trees, so with one the plot has all.
#' 
#' @param yarf_mod 							The yarf model object
#' @param time_delay_in_seconds				Frequency of messages in seconds. Default is \code{5} seconds. Minimum is 0.1. 
#' 											\code{NULL} indicates it is shown once and then it completes.
#' @param trail_pts							If non-null, it will plot a secondary window with only the trees in the last \code{trail_trees}
#' 											number of progress updates defined by \code{time_delay_in_seconds} 
#' 											versus error which allows assessing the convergence more closely.
#' 											Default is \code{50}. 								
#' @return 									A list (invisibly) with \code{oob_cost_by_iteration}, the errors in the plot, and \code{num_trees}, the number of trees of each.
#' 
#' @author Adam Kapelner
#' @export
YARF_convergence = function(yarf_mod, time_delay_in_seconds = 5, trail_pts = 50){
	assertClass(yarf_mod, "YARF")
	assertNumeric(time_delay_in_seconds, lower = 0.1, null.ok = TRUE)
	assertCount(trail_pts, positive = TRUE, null.ok = TRUE)
	
	if (!is.null(yarf_mod$oob_cost_calculation)){
		ylab = "OOB total cost (custom)"
	} else if (yarf_mod$pred_type == "regression"){
		ylab = "OOB 1-R^2"
	} else {
		ylab = "OOB misclassification rate"
	}
	
	pointer = forest_pointer(yarf_mod)
	cpp_forest_track_oob_costs(pointer, TRUE)
	on.exit(cpp_forest_track_oob_costs(pointer, FALSE))
	repeat {
		#first get the iteration data
		oob_costs_by_iteration = cpp_forest_oob_costs_by_iteration(pointer)
		t = length(oob_costs_by_iteration)
		num_trees = cpp_forest_num_trees_of_last_cost(pointer) - t + seq_len(t) #with a custom aggregation the first one may be for more than one tree
#		cat("t", t, "trail_pts", trail_pts, "oob_costs_by_iteration", oob_costs_by_iteration, "\n")
		
		#now plot it if the user wishes
		if (t > 0){

			
			long_range_plot = ggplot(data.frame(x = num_trees, y = oob_costs_by_iteration), aes(x = .data[["x"]], y = .data[["y"]])) +
					geom_point() + geom_line() + xlab("# trees") + ylab(ylab)
			
			if (!is.null(trail_pts) && t > trail_pts){
				short_range_plot = ggplot(data.frame(x = num_trees, y = oob_costs_by_iteration)[(t - trail_pts) : t, ], aes(x = .data[["x"]], y = .data[["y"]])) +
						geom_point() + geom_line() + xlab("# trees") + ylab(ylab)
				grid.arrange(long_range_plot, short_range_plot, ncol = 2)
			} else {
				print(long_range_plot)				
			}

		}
		status = cpp_forest_status(pointer)
		if (t == 0 && !status$building){
			cat("There are no errors to plot: with a custom aggregation they are only computed while this function runs, and the model is complete.\n")
		}
		#now ditch if the model is done, converged or halted by the user
		if (status$stopped){
			break
		}
		progress = YARF_progress(yarf_mod)
		if (progress$done){
			break
		}
		if (is.null(time_delay_in_seconds)){
			break
		}
		#otherwise take a break and then do it again
		Sys.sleep(time_delay_in_seconds)
	}
	invisible(list(oob_cost_by_iteration = oob_costs_by_iteration, num_trees = num_trees))
}

#' Halts the model building.
#' 
#' @param yarf_mod 								The yarf model object
#' 
#' @author Adam Kapelner
#' @export
YARF_stop = function(yarf_mod){
	assertClass(yarf_mod, "YARF")
	
	yarf_mod$stopped = TRUE
	cpp_forest_stop(forest_pointer(yarf_mod))
	cat("stopped\n")
	invisible(yarf_mod)
}
