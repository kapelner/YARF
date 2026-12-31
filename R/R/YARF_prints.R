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
	assertClass(object, "YARF")
	
	cat(paste("YARF v", packageVersion("YARF"), ifelse(object$pred_type == "regression", " for regression", " for classification"), "\n", sep = ""))
	if (object$use_missing_data){
		cat("Missing data feature ON.\n")
	}
	if (isTRUE(object$honest)){
		cat("Honest trees: one half of the sample of each chooses its splits, the other one estimates its leaves.\n")
	}
	blocks = blocks_of(object)
	if (blocks$length > 0){
		cat("The sample of each tree is made of ", if (blocks$circular) "circular ", "blocks of ", blocks$length, " consecutive observations.\n", sep = "")
	}
	if (blocks$gap > 0){
		cat("Out of bag are observations with none of the sample among the", blocks$gap, "before and after them.\n")
	}
	n = object$n
	#first print out characteristics of the training data
	status = cpp_forest_status(forest_pointer(object))
	if (status$converged || status$out_of_time){ #fewer than num_trees, as told below
		cat(paste("training data n =", n, "and p =", object$p, "\n"))
	} else {
		cat(paste(object$num_trees, "trees,", "training data n =", n, "and p =", object$p, "\n"))
	}
	
	
	if (!is.null(object$threshold)){
		shares = threshold_shares(object)
		cat("Predicts the class with the largest probability compared with ", if (is.numeric(object$threshold)) "the shares that were given" else "its share", ": ", 
			paste(utils::head(object$y_levels, 10), signif(utils::head(shares, 10), 3), collapse = ", "), if (length(shares) > 10) ", ...", ".\n", sep = "")
	}
	
	progress_report = YARF_progress(object, console_message = FALSE)
	
	if (progress_report$done){
		cat("Model construction completed within", round(progress_report$time_elapsed_in_min, 2), "minutes.\n")
	} else {
		#just print out a progress report
		YARF_progress(object, console_message = TRUE)
	}
	
	#print out OOB info if calculated (even if model not fully constructed yet...)
	if (!is.null(object$y_oob)){ 
		miss = object$num_oob_obs_missing
		pct_reporting = round((n - miss) / n * 100, 2)
		if (pct_reporting == 0){
			cat("No OOB results to show (no trees have been fit as of yet).\n") #BUG FOR 1 tree
		}
		else {
			if (miss > 0){
				cat("OOB results on ", pct_reporting, "% of the observations (", miss, " missing)", sep = "")
			} else {
				cat("OOB results on all observations")
			}	
			
			if (!is.null(object$oob_cost_calculation)){
				cat(" for your custom cost function:\n")
				cat("  average cost:", round(object$y_oob_average_cost, 5), "\n")
				cat("  median cost:", round(object$y_oob_median_cost, 5), "\n")
				cat("  total cost:", round(object$y_oob_total_cost, 5), "\n")
			} else if (is.matrix(object$y_oob)){
				cat(": the cost of predictions with", ncol(object$y_oob), "numbers is unknown\n")
			} else if (object$pred_type == "regression"){
				cat(":\n")
				cat("  R^2:", round(object$pseudo_rsq_oob, 5), "\n")
				cat("  RMSE:", round(object$rmse_oob, 3), "\n")
				cat("  MAE:", round(object$mae_oob, 3), "\n")
				cat("  L2:", round(object$L2_err_oob, 2), "\n")
				cat("  L1:", round(object$L1_err_oob, 2), "\n")
			} else {
				cat(" as a confusion matrix:\n")
				print(object$confusion_matrix)
				cat("    Accuracy: ", round(object$classification_accuracy * 100, 3), "%\n", sep = "")
			}			
			if (!is.null(object$prob_oob)){
				cat("  class probabilities", if (!is.null(object$calibration)) paste0(", with a ", object$calibration$method, " correction that did not see the observation"), ":\n", sep = "")
				cat("    log score:", round(object$log_score_oob, 5), if (object$num_zero_prob_oob > 0) paste0("(", object$num_zero_prob_oob, " with probability 0)"), "\n")
				cat("    Brier score:", round(object$brier_score_oob, 5), "\n")
			}
		}
	} else {
		cat("Run the 'YARF_update_with_oob_results' function to get out of sample\nperformance estimates using the out of bag predictions.\n")
	}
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
