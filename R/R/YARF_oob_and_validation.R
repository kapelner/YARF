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
#' @param probabilities	With \code{TRUE}, a classification also gets its out-of-bag class probabilities and their scores (see \code{\link{predict.YARF}}). The default is \code{FALSE}, as this takes
#'   about as long as the rest.
#' @return 			The model with the results as components, so assign it: \code{fit = YARF_update_with_oob_results(fit)}. They are \code{y_oob}, the predictions (\code{NA} for an observation in the samples of all trees),
#'   \code{num_oob_obs_missing}, the number of these \code{NA}s, \code{num_trees_completed}, and
#'   \itemize{
#'     \item for a regression, \code{residuals}, \code{L1_err_oob} and \code{L2_err_oob} (the sums of the absolute and of the squared errors), \code{mae_oob}, \code{rmse_oob} and \code{pseudo_rsq_oob};
#'     \item for a classification, \code{misclassification_error}, \code{classification_accuracy} and \code{confusion_matrix};
#'     \item with a cost of your own, \code{y_oob_costs} for each observation, \code{y_oob_total_cost}, \code{y_oob_average_cost} and \code{y_oob_median_cost};
#'     \item with \code{probabilities = TRUE}, \code{prob_oob}, a matrix with a column for each class; \code{log_score_oob}, the mean of -log(p), where p is the probability of the actual class (Good, 1952);
#'       \code{brier_score_oob}, the mean of the summed squared differences between the probabilities of all classes and 1 for the actual class or 0 for the others (Brier, 1950); and \code{num_zero_prob_oob} (see below).
#'       Lower scores are better. If the model has \code{weights}, the means are weighted.
#'   }
#'
#' With \code{\link{YARF_threshold}}, the predicted classes, and so the errors, costs and the confusion matrix, are those by the threshold.
#'
#' @section Scores of probabilities:
#' The Brier score is between 0 and 2. For two classes, it is twice the mean squared difference for one of them, which is also called by this name.
#'
#' The log score is infinite as soon as one observation has a class whose probability is 0. That is common: no leaf in which the observation landed has its class. So
#' probabilities below 2.2e-16 count as this number, as in the \code{log_loss()} of scikit-learn, and each such observation adds 36.04 divided by the number of observations to the score. \code{num_zero_prob_oob}
#' tells how many there are. If there are any, the score says mostly that: compare Brier scores, or build the model with a larger \code{nodesize} or more trees.
#' For a model of \code{\link{YARF_calibrate}}, the probabilities of each observation are corrected by curves that were fitted without it.
#'
#' @seealso \code{\link{YARF_all_oob_results_matrix}}, \code{\link{YARF_update_with_oob_validation_results}}
#' @references Breiman, L. (2001). Random forests. Machine Learning 45(1), 5-32, \doi{10.1023/A:1010933404324}.
#'
#'   Brier, G. W. (1950). Verification of forecasts expressed in terms of probability. Monthly Weather Review 78(1), 1-3,
#'   \doi{10.1175/1520-0493(1950)078<0001:VOFEIT>2.0.CO;2}.
#'
#'   Good, I. J. (1952). Rational decisions. Journal of the Royal Statistical Society, Series B 14(1), 107-114, \doi{10.1111/j.2517-6161.1952.tb00104.x}.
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
#' # class probabilities
#' fit = YARF(iris[, 1:4], iris$Species, num_trees = 200, nodesize = 10, seed = 1, verbose = FALSE)
#' fit = YARF_update_with_oob_results(fit, probabilities = TRUE)
#' fit$prob_oob[c(1, 71, 107), ]
#' c(fit$log_score_oob, fit$brier_score_oob)
#'
#' \dontrun{
#' # the same in C++, which needs a compiler
#' fit = YARF_update_with_oob_results(fit,
#'   "double oobCost(double y_hat, double y) { return std::max(std::abs(y_hat - y) - 0.5, 0.0); }")
#' }
#'
#' @author Adam Kapelner
#' @export
YARF_update_with_oob_results = function(yarf_mod, oob_cost_calculation_script = NULL, indices = NULL, probabilities = FALSE){
	assertClass(yarf_mod, "YARF")
	assertCharacter(oob_cost_calculation_script, null.ok = TRUE)
	assertFlag(probabilities)
	if (probabilities){
		check_probabilities(yarf_mod)
	}

	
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
	oob = cpp_forest_oob_summary(forest_pointer(yarf_mod), yarf_mod$num_y_levels, indices, custom_cost, threshold_shares(yarf_mod), threshold_calibration(yarf_mod), num_cores)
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
	#those from before may be of other observations
	yarf_mod[c("prob_oob", "log_score_oob", "brier_score_oob", "num_zero_prob_oob")] = NULL
	if (probabilities){
		calibration = calibration_of(yarf_mod)
		oob = oob_probabilities(yarf_mod, indices, if (is.null(calibration)) 0L else calibration$method)
		yarf_mod$prob_oob = name_classes(yarf_mod, oob$probabilities)
		yarf_mod$log_score_oob = if (is.nan(oob$log_score)) NA_real_ else oob$log_score
		yarf_mod$brier_score_oob = if (is.nan(oob$brier_score)) NA_real_ else oob$brier_score
		yarf_mod$num_zero_prob_oob = oob$num_impossible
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
#' @param probabilities			Whether to calculate class probabilities and their scores too, as in \code{\link{YARF_update_with_oob_results}}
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
YARF_update_with_oob_validation_results = function(yarf_mod, validation_proportion = 0.8, probabilities = FALSE){
	assertClass(yarf_mod, "YARF")
	assertNumeric(validation_proportion, lower = .Machine$double.xmin, upper = 1)
	n = yarf_mod$n
	n_validation = cpp_validation_size(yarf_mod$validation_test_indices, as.integer(.subset2(yarf_mod, "clusters")), as.integer(round(n * validation_proportion)))
	validation_indices = yarf_mod$validation_test_indices[1 : n_validation]
	yarf_mod = YARF_update_with_oob_results(yarf_mod, yarf_mod$oob_cost_calculation_script, validation_indices, probabilities)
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
#' @param probabilities	Whether to calculate class probabilities and their scores too. The default is to do as for the validation part.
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
YARF_update_with_oob_test_results = function(yarf_mod, probabilities = !is.null(yarf_mod$prob_oob)){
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
	yarf_mod = YARF_update_with_oob_results(yarf_mod, yarf_mod$oob_cost_calculation_script, test_indices, probabilities)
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

