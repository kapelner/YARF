#' Out-of-bag results
#'
#' Predicts each training observation with only the trees whose sample does not have it, and calculates the errors of these predictions. This tells, without
#' other data, about how good the model is for new observations (Breiman, 2001). \code{\link{YARF}} does it already, unless the model is
#' built in the background or \code{calculate_oob_error = FALSE}.
#'
#' @param yarf_mod 	The YARF model object. If it is not completed, the trees that there are are used.
#' @param oob_cost_calculation_script A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) for the cost of a prediction. The default, \code{NULL}, is for the usual errors, even if
#'   the model was built with a cost of its own. It is likely similar to \code{cost_single_node_calc_script}, and both can share code in the \code{shared_scripts} of
#'   \code{\link{YARF}}. For other signatures, e.g. for predictions with several numbers, see \code{\link{YARF_custom_functions}}.
#'
#'   \preformatted{
#'   double oobCost(double y_hat, double y) { // the prediction and the true value
#'     ...
#'     return double; // a larger number is a higher cost
#'   }
#'   }
#' @param indices		The observations to use. The default, \code{NULL}, is for all. This is for the functions for validation and test results.
#' @return 			The model with the results as components, so assign it: \code{fit = YARF_update_with_oob_results(fit)}. They are \code{y_oob}, the predictions (\code{NA} for an observation in the samples of all trees),
#'   \code{num_oob_obs_missing}, the number of these \code{NA}s, \code{num_trees_completed}, and
#'   \itemize{
#'     \item for a regression, \code{residuals}, \code{L1_err_oob} and \code{L2_err_oob} (the sums of the absolute and of the squared errors), \code{mae_oob}, \code{rmse_oob} and \code{pseudo_rsq_oob};
#'     \item for a classification, \code{misclassification_error}, \code{classification_accuracy} and \code{confusion_matrix};
#'     \item with a cost of your own, \code{y_oob_costs} for each observation, \code{y_oob_total_cost}, \code{y_oob_average_cost} and \code{y_oob_median_cost}.
#'   }
#'
#' @seealso \code{\link{YARF_all_oob_results_matrix}}, \code{\link{YARF_update_with_oob_validation_results}}
#' @references Breiman, L. (2001). Random forests. Machine Learning 45(1), 5-32, \doi{10.1023/A:1010933404324}.
#'
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, calculate_oob_error = FALSE,
#'   verbose = FALSE)
#' fit = YARF_update_with_oob_results(fit)
#' fit$rmse_oob
#' head(fit$y_oob)
#'
#' # a cost of your own: errors below 0.5 do not matter. JavaScript needs no compiler
#' fit = YARF_update_with_oob_results(fit,
#'   js("function oobCost(y_hat, y) { return Math.max(Math.abs(y_hat - y) - 0.5, 0); }"))
#' fit$y_oob_average_cost
#'
#' \dontrun{
#' # the same in C++, which needs a compiler
#' fit = YARF_update_with_oob_results(fit,
#'   "double oobCost(double y_hat, double y) { return std::max(std::abs(y_hat - y) - 0.5, 0.0); }")
#' }
#'
#' @author Adam Kapelner
#' @export
YARF_update_with_oob_results = function(yarf_mod, oob_cost_calculation_script = NULL, indices = NULL){
	assertClass(yarf_mod, "YARF")
	assertCharacter(oob_cost_calculation_script, null.ok = TRUE)

	
	if (!is.null(indices)){
		assertSubset(indices, 1 : yarf_mod$n)
	}
	
	oob_cost_calculation_script = read_custom_function(oob_cost_calculation_script, "oob_cost_calculation_script", "oobCost")
	if (!is.null(oob_cost_calculation_script) && !identical(oob_cost_calculation_script, yarf_mod$forest$scripts$oob_cost)){
		set_custom_functions(yarf_mod, list(oob_cost = oob_cost_calculation_script))
	}
	yarf_mod$oob_cost_calculation_script = oob_cost_calculation_script

	custom_cost = !is.null(oob_cost_calculation_script)
	num_cores = as.integer(get("YARF_NUM_CORES", YARF_globals))
	oob = cpp_forest_oob_summary(forest_pointer(yarf_mod), yarf_mod$num_y_levels, indices, custom_cost, num_cores)
	yarf_mod$num_trees_completed = cpp_forest_status(forest_pointer(yarf_mod))$num_trees_completed
	yarf_mod$num_oob_obs_missing = oob$num_missing
	oob = lapply(oob, function(x) replace(x, is.nan(x), NA))
	if (oob$num_outputs > 1){
		oob$y_hat = name_outputs(yarf_mod, matrix(oob$y_hat, ncol = oob$num_outputs))
	}
	
	if (custom_cost){
		yarf_mod$y_oob = oob$y_hat
		yarf_mod$y_oob_costs = oob$costs
		yarf_mod$y_oob_total_cost = oob$total_cost
		yarf_mod$y_oob_average_cost = oob$average_cost
		yarf_mod$y_oob_median_cost = oob$median_cost
	} else if (oob$num_outputs > 1){
		yarf_mod$y_oob = oob$y_hat
		yarf_mod$y_oob_costs = rep(NA_real_, nrow(oob$y_hat))
		yarf_mod$y_oob_total_cost = yarf_mod$y_oob_average_cost = yarf_mod$y_oob_median_cost = NA_real_
		message("The out-of-bag cost of predictions with several numbers is unknown. An 'oob_cost_calculation_script' can define it.")
	} else if (yarf_mod$pred_type == "regression"){
		yarf_mod$y_oob = oob$y_hat
		yarf_mod$residuals = oob$residuals
		yarf_mod$L1_err_oob = oob$l1
		yarf_mod$L2_err_oob = oob$l2
		yarf_mod$pseudo_rsq_oob = oob$pseudo_rsq
		yarf_mod$rmse_oob = oob$rmse
		yarf_mod$mae_oob = oob$mae
	} else {		
		yarf_mod$y_oob = factor(oob$y_hat, levels = seq_len(yarf_mod$num_y_levels), labels = yarf_mod$y_levels)
		yarf_mod$misclassification_error = oob$misclassification
		yarf_mod$classification_accuracy = 1 - oob$misclassification
		#the counts, with the errors of each actual class on the right, those of each predicted class below and the overall error in the corner
		confusion_matrix = as.data.frame(rbind(
			cbind(matrix(oob$confusion, yarf_mod$num_y_levels), round(oob$model_errors, 3)),
			round(c(oob$use_errors, oob$misclassification), 3)
		))
		rownames(confusion_matrix) = c(paste("actual", yarf_mod$y_levels), "use errors")
		colnames(confusion_matrix) = c(paste("predicted", yarf_mod$y_levels), "model errors")
		yarf_mod$confusion_matrix = confusion_matrix
	}
	if (yarf_mod$serialize){ #if they did it before, do it now too
		YARF_serialize(yarf_mod)
	}
	#send it back
	yarf_mod
}

#' Out-of-bag results for a validation part of the data
#'
#' Divides the observations at random into a validation and a test part, and calculates and prints the out-of-bag results of the validation part only. So you can compare many
#' models with it, and still get an honest estimate for the one that you choose from \code{\link{YARF_update_with_oob_test_results}}.
#'
#' The division is drawn from the seed of the model. To compare models on the same validation part, build them with the same \code{seed}.
#'
#' If the model has \code{clusters}, they are not divided, so that the test part has new clusters only. The proportion is then about the one that you ask for. For the same validation part, the models need the
#' same \code{clusters} too.
#'
#' @param yarf_mod 				The YARF model object
#' @param validation_proportion	The proportion of the observations for validation. The rest is for the test. The default is 0.8, and it must be below 1 if you want test results.
#' @return 						The model with the out-of-bag results of the validation part, as from \code{\link{YARF_update_with_oob_results}}, and with \code{n_validation}, its number of
#'   observations, which \code{\link{YARF_update_with_oob_test_results}} needs.
#'
#' @seealso \code{\link{YARF_update_with_oob_test_results}}
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' fit = YARF_update_with_oob_validation_results(fit, validation_proportion = 0.7)
#' fit$n_validation
#'
#' @author Adam Kapelner
#' @export
YARF_update_with_oob_validation_results = function(yarf_mod, validation_proportion = 0.8){
	assertClass(yarf_mod, "YARF")
	assertNumeric(validation_proportion, lower = .Machine$double.xmin, upper = 1)
	n = yarf_mod$n
	n_validation = cpp_validation_size(yarf_mod$validation_test_indices, as.integer(.subset2(yarf_mod, "clusters")), as.integer(round(n * validation_proportion)))
	validation_indices = yarf_mod$validation_test_indices[1 : n_validation]
	yarf_mod = YARF_update_with_oob_results(yarf_mod, yarf_mod$oob_cost_calculation_script, validation_indices)
	cat("Validation Results (", round((if (is.null(.subset2(yarf_mod, "clusters"))) validation_proportion else n_validation / n) * 100, 1), "% of the data) for...\n", sep = "")
	print(yarf_mod)
	#it's critical to return n_validation so the test results function can be run
	yarf_mod$n_validation = n_validation
	yarf_mod
}

#' Out-of-bag results for the test part of the data
#'
#' Calculates and prints the out-of-bag results of the observations that were not in the validation part. Run it only once, for the final model. If you
#' change the model after it, you adapt it to the test data, and the results are too optimistic. A second time gives a warning.
#'
#' @param yarf_mod 	The YARF model object, as \code{\link{YARF_update_with_oob_validation_results}} returned it
#' @return 			The model with the out-of-bag results of the test part, as from \code{\link{YARF_update_with_oob_results}}, and with \code{test_data_revealed = TRUE}
#'
#' @seealso \code{\link{YARF_update_with_oob_validation_results}}
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' fit = YARF_update_with_oob_validation_results(fit)
#' # ... change the model here until its validation results are good, and then once:
#' fit = YARF_update_with_oob_test_results(fit)
#'
#' @author Adam Kapelner
#' @export
YARF_update_with_oob_test_results = function(yarf_mod){
	assertClass(yarf_mod, "YARF")
	
	n_validation = yarf_mod$n_validation
	n = yarf_mod$n
	if (is.null(n_validation)){
		stop("You must first run \"yarf_mod = YARF_update_with_oob_validation_results(yarf_mod, .)\" to establish a validation subset.")
	}
	if (!is.null(yarf_mod$test_data_revealed)){
		warning("You have already peeked at the test data!!!")
	}
	test_indices = yarf_mod$validation_test_indices[(n_validation + 1) : n]
	yarf_mod = YARF_update_with_oob_results(yarf_mod, yarf_mod$oob_cost_calculation_script, test_indices)
	cat("FINAL Test Results (", round((n - n_validation) / n * 100, 1), "% of the data) for...\n", sep = "")
	print(yarf_mod)
	yarf_mod$test_data_revealed = TRUE
	yarf_mod
}



#' Out-of-bag predictions of every tree
#'
#' The predictions of the single trees for the training data, before they are aggregated. This is useful to look for errors, or for aggregations and intervals of your own.
#'
#' @param yarf_mod 	The YARF model object
#' @return 			A matrix with a row for each training observation and a column for each tree, \code{NA} where the sample of the tree has the
#'   observation. For a classification, the numbers are those of the classes in \code{yarf_mod$y_levels}. If each tree predicts K > 1 numbers, an array (n x num_trees x K).
#'
#' @seealso \code{\link{YARF_predict_all_trees}} for new data
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' oob = YARF_all_oob_results_matrix(fit)
#' dim(oob)
#' # their averages are the out-of-bag predictions
#' all.equal(rowMeans(oob, na.rm = TRUE), fit$y_oob)
#'
#' @author Adam Kapelner
#' @export
YARF_all_oob_results_matrix = function(yarf_mod){
	assertClass(yarf_mod, "YARF")
	
	num_cores = as.integer(get("YARF_NUM_CORES", YARF_globals))
	oob_matrix = cpp_forest_predict_all_trees(forest_pointer(yarf_mod), yarf_mod$model_matrix_training_data, TRUE, num_cores)
	oob_matrix[is.nan(oob_matrix)] = NA
	if (length(dim(oob_matrix)) == 3) name_outputs(yarf_mod, oob_matrix) else oob_matrix
}

