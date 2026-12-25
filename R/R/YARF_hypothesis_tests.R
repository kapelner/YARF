#' Tests the effect of H0: one, or two, ... or all covariates are not predictive (out of sample) via a permutation test. 
#' We permute the covariates column(s) and build YARF models \code{num_permutation_samples} times.
#' The p-val is determined by a permutation-like test.
#'  
#' @param yarf_mod 					The fit model to test against permuted training data.
#' @param covariates 				The covariates to permute as a vector of indices or names. If multiple covariates
#' 									they are permuted as a single block to not break collinearity. If this parameter is 
#' 									specified as \code{NULL}, we test all the covariates by permuting y instead. 
#' 									Default is \code{NULL}.
#' @param num_permutation_samples 	How many different YARF models should be built - one for each different
#' 									permutation of the variables tests. The is the resolution of the test. The 
#' 									default is \code{100}.
#' @param plot 						Plot a histogram of the permutation samples with the original sample displayed?
#' 									Default is \code{TRUE}.
#' @return 							A list with the following components: \code{permutation_samples_of_error} whose value
#' 									is a vector with entries being the error values for each permutation sample, 
#' 									\code{observed_error_estimate} is the error value of the original model built with 
#' 									unpermuted data and \code{pval} is the estimated significance level of the permutation test.
#' 
#' @author Adam Kapelner
#' @export
cov_importance_test = function(yarf_mod, covariates = NULL, num_permutation_samples = 100, plot = TRUE){
	assertClass(yarf_mod, "YARF")
	assertCount(num_permutation_samples, positive = TRUE)
	assertLogical(plot)
	features = if (is.null(covariates)) integer() else feature_columns(yarf_mod, covariates)
	
	if (is.null(covariates)){
		title = "YARF omnibus test for covariate importance\n"
	} else if (length(covariates) <= 3){
		cov_names = paste(if (is.numeric(covariates)) names(yarf_mod$X)[covariates] else covariates, collapse = ", ")
		title = paste("YARF test for importance of covariate(s):", cov_names, "\n")
	} else {
		title = paste("YARF test for importance of", length(covariates), "covariates", "\n")
	}
	cat(title)
	
	#the error in the true, unpermuted model is the yardstick for those of the permuted ones
	custom_cost = !is.null(yarf_mod$oob_cost_calculation_script)
	test = cpp_permutation_test(forest_pointer(yarf_mod), yarf_mod$num_y_levels, custom_cost, features, as.integer(num_permutation_samples), 
		floor(runif(1, 0, 2^31)), function(nsim) cat(if (nsim %% 50 == 0) ".\n" else "."), as.integer(get("YARF_NUM_CORES", YARF_globals)))
	cat("\n")
	observed_error_estimate = test$observed
	permutation_samples_of_error = test$permuted
	pval = test$p_value
	
	if (plot){
		hist(permutation_samples_of_error, 
				xlim = c(min(permutation_samples_of_error, 0.99 * observed_error_estimate), max(permutation_samples_of_error, 1.01 * observed_error_estimate)),
				xlab = paste("permutation samples\n pval = ", round(pval, 3)),
				br = num_permutation_samples / 10,
				main = paste(title, "Null Samples of", if (custom_cost) "Out-of-bag Costs" else if (yarf_mod$pred_type == "regression") "Pseudo-R^2's" else "Misclassification Errors"))
		abline(v = observed_error_estimate, col = "blue", lwd = 3)
	}
	cat("p_val = ", pval, "\n")
	invisible(list(
		permutation_samples_of_error = permutation_samples_of_error, 
		observed_error_estimate = observed_error_estimate, 
		pval = pval
	))
}

##private: the columns of the model matrix that come from these columns of X, given by name or number
feature_columns = function(yarf_mod, covariates){
	numbers = if (is.numeric(covariates)) covariates else match(covariates, names(yarf_mod$X))
	unknown = is.na(numbers) | !(numbers %in% seq_along(yarf_mod$X))
	if (any(unknown)){
		stop("These covariates are not among the columns of X: ", paste(covariates[unknown], collapse = ", "), call. = FALSE)
	}
	which(cpp_feature_columns(training_columns(yarf_mod)) %in% numbers)
}

#' Convenience method for testing a model's fit. The strategy is simple: one builds a YARF model from the 
#' residuals of the model you wish to fit and performs an omnibus test of all covariates against those 
#' residuals. This effecticely answers the question: "is there out-of-sample predictive information left over after 
#' this model was fit?" The p-val is determined by a permutation-like test.
#' 
#' @param X							The training data frame 
#' @param y 						The vector of training responses
#' @param model_fit 				An already-fit model that you wish to test if there
#' 									is any predictive power left over. This model's class must respond 
#' 									to the "predict" S3 method. The default is \code{NULL}
#' 									which indicates the standard linear model (missingness not allowed there).
#' @param num_permutation_samples 	The resolution of the test. See \link{cov_importance_test}. The 
#' 									default is \code{100}.
#' @param plot 						Plot the result as a histogram. Default is \code{TRUE}.
#' @param ... 						Additional parameters to be passed to \link{YARF}.
#' @return 							The same as \link{cov_importance_test}.
#' 
#' @author Adam Kapelner
#' @export
model_fit_test = function(X, y, model_fit = NULL, num_permutation_samples = 100, plot = TRUE, ...){
	assertDataFrame(X, null.ok = TRUE)
	assertChoice(class(y), c("numeric", "integer"), null.ok = TRUE)
	assertCount(num_permutation_samples, positive = TRUE)
	assertLogical(plot)
	
	if (is.null(model_fit)){
		model_fit = lm(y ~ as.matrix(X))
	}
	y_hat = predict(model_fit, X)
	yarf_mod = YARF(X, y - y_hat, ...)
	cov_importance_test(yarf_mod, num_permutation_samples = num_permutation_samples, plot = plot)	
}


#' Duplicates the settings of YARF model. Wait is \code{TRUE}, all verbose logging is turned
#' off and serializing is turned off as well.
#' 
#' @param yarf_mod	The YARF model with settings you wish to duplicate 
#' @param X 		The training data as a data frame. Default is \code{NULL} indicating the original training data.
#' @param y 		The training responses as numeric / integer / factor vector. Default is \code{NULL} indicating 
#' 					the original training responses.
#' @return A newly fitted YARF model with the original settings and the supplied training data.
#' 
#' @author Adam Kapelner
#' @export
yarf_duplicate = function(yarf_mod, X = NULL, y = NULL){	
	assertClass(yarf_mod, "YARF")
	
	if (is.null(X)){
		X = yarf_mod$X
	}
	if (is.null(y)){
		y = yarf_mod$y
	}
	if (yarf_mod$pred_type == "classification" && !is.factor(y)){ #the model holds the numbers of the classes
		y = factor(y, levels = 1 : yarf_mod$num_y_levels, labels = yarf_mod$y_levels)
	}
	#with the same seed the same samples are drawn again
	draw = samples_are_drawn(yarf_mod) && !is.null(yarf_mod$seed) && nrow(X) == yarf_mod$n
	copy = YARF(X = X, y = y,
		Xother = yarf_mod$Xother,
		allow_missingness_in_y = yarf_mod$allow_missingness_in_y,		
		num_trees = yarf_mod$num_trees,
		bootstrap_indices = if (!draw) yarf_mod$bootstrap_indices,
		n_max_per_tree = if (draw) yarf_mod$forest$settings$sample_size,
		other_indices = yarf_mod$other_indices,
		mtry = yarf_mod$mtry,
		nodesize = yarf_mod$nodesize,
		mtry_script = yarf_mod$mtry_script,
		split_vals_script = yarf_mod$split_vals_script,
		make_node_to_leaf_script = yarf_mod$make_node_to_leaf_script,
		cost_single_node_calc_script = yarf_mod$cost_single_node_calc_script,
		cost_both_children_calc_script = yarf_mod$cost_both_children_calc_script,
		node_assign_script = yarf_mod$node_assign_script,
		after_node_birth_function_script = yarf_mod$after_node_birth_function_script,
		oob_cost_calculation_script = yarf_mod$oob_cost_calculation_script,
		aggregation_script = yarf_mod$forest$scripts$aggregation,
		choose_split_script = yarf_mod$choose_split_script,
		missing_direction_script = yarf_mod$missing_direction_script,
		split_priority_script = yarf_mod$split_priority_script,
		convergence_script = yarf_mod$convergence_script,
		max_leaves = yarf_mod$max_leaves,
		weights = yarf_mod$weights,
		leaf_predict_script = yarf_mod$leaf_predict_script,
		output_names = yarf_mod$output_names,
		split_direction_script = yarf_mod$split_direction_script,
		split_candidates_script = yarf_mod$split_candidates_script,
		prepare_tree_script = yarf_mod$prepare_tree_script,
		trees_per_round = yarf_mod$trees_per_round,
		shared_scripts = yarf_mod$shared_scripts, 
		use_missing_data = yarf_mod$use_missing_data,
		replace_missing_data_with_x_j_bar = yarf_mod$replace_missing_data_with_x_j_bar,
		no_missing_data_split_rule = yarf_mod$no_missing_data_split_rule,
		fit_until_convergence = yarf_mod$fit_until_convergence,
		tolerance = yarf_mod$tolerance,
		seed = yarf_mod$seed,
		wait = TRUE, #we need to wait because it goes in serial
		calculate_oob_error = FALSE, #below, when everything is set
		serialize = FALSE, #we do not want to waste CPU time here since these are created internally by us
		verbose = FALSE, #no way 
		debug_log = FALSE #no way
	)
	cpp_forest_wait(forest_pointer(copy)) #a model that is fitted until convergence does not wait
	YARF_update_with_oob_results(copy, copy$oob_cost_calculation_script)
}
