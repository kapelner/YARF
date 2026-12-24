#' Computes the out-of-bag (OOB) predictions for the training data. 
#' This gives a good sense of out-of-sample performance in the future.
#' 
#' @param yarf_mod 							The yarf model object
#' @param oob_cost_calculation_script		An optional custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) which calculates the cost of a prediction given the true
#' 											value of the prediction (see below). If is likely similar to \code{cost_single_node_calc_script}. It
#' 											is recommended to share code between them by writing a function included in \code{shared_scripts} which is
#' 											passed into \code{YARF} upon construction and can be referenced when calculating OOB results.
#' 
#' 											  double oobCost(double y_hat, double y)\{ //y_hat is the predicted value and y is the true value (both are of type double)
#' 
#' 											    ...
#' 
#' 											    return double //where a larger number indicates a higher cost to the error between y and y_hat.
#' 
#' 											  \}
#' 
#' @param indices							The indices to compute OOB performance. This is generally a private argument
#' 											for use by the validation / test functions.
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

#' Computes the out-of-bag (OOB) predictions for the validation subset of the training data. 
#' This allows the user to try many different models while still leaving test data for 
#' true out-of-sample performance estimation.
#' 
#' @param yarf_mod 							The yarf model object
#' @param validation_proportion				The percentage of the data to use for validation data
#' 											(and the remaining is test data). The default is 80\%.
#' 
#' @author Adam Kapelner
#' @export
YARF_update_with_oob_validation_results = function(yarf_mod, validation_proportion = 0.8){
	assertClass(yarf_mod, "YARF")
	assertNumeric(validation_proportion, lower = .Machine$double.xmin, upper = 1)
	n = yarf_mod$n
	n_validation = round(n * validation_proportion)
	validation_indices = yarf_mod$validation_test_indices[1 : n_validation]
	yarf_mod = YARF_update_with_oob_results(yarf_mod, yarf_mod$oob_cost_calculation_script, validation_indices)
	cat("Validation Results (", round(validation_proportion * 100, 1), "% of the data) for...\n", sep = "")
	print(yarf_mod)
	#it's critical to return n_validation so the test results function can be run
	yarf_mod$n_validation = n_validation
	yarf_mod
}

#' Computes the out-of-bag (OOB) predictions for the test subset of the training data. 
#' This function should only be run once. If it run again you risk adapting your model to the 
#' test data which will lead to overfitting and hence a biased out-of-sample performance estimate.
#' 
#' @param yarf_mod 							The yarf model object such that \code{YARF_update_with_oob_validation_results}
#' 											has been run before on a user-determined proportion of OOB samples 
#' 											as data validation.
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
	cat("FINAL Test Results (", round((n - n_validation - 1) / n * 100, 1), "% of the data) for...\n", sep = "")
	print(yarf_mod)
	yarf_mod$test_data_revealed = TRUE
	yarf_mod
}



#' All OOB Results Matrix
#' 
#' Computes the out-of-bag (OOB) predictions for all observations in training data by tree,
#' returning a matrix. This is useful for debugging or other analyses
#' 
#' @param yarf_mod 							The yarf model object such that \code{YARF_update_with_oob_validation_results}
#' 											has been run before on a user-determined proportion of OOB samples 
#' 											as data validation.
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

