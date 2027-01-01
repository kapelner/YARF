#' Tests of the importance of covariates
#'
#' Tests the null hypothesis that one, several or all covariates do not help to predict the response out of sample. By default, the columns of the covariates are
#' permuted, and the model is built again with the same settings and random numbers, \code{num_permutation_samples} times. If the covariates matter, the original model
#' is better than nearly all of these.
#'
#' The p-value is (1 + b) / (1 + m), where b of the m permuted models are at least as good out of bag as the original one. So it is never 0, and at least
#' 1 / (1 + m) (Phipson and Smyth, 2010). The package bartMachine has the same tests for Bayesian additive regression trees (Kapelner and Bleich, 2016).
#'
#' The permutations are drawn from the seed of the model, so the same test of the same model gives the same result, on every computer. Give another \code{seed} to see how much
#' the result depends on the permutations. The test is not for forests that predict several numbers.
#'
#' The test takes the observations as exchangeable. Those of a cluster are usually alike, so for models with \code{clusters} the p-values can be too small, and there is a warning. If the
#' \code{strata} of the model are the classes of \code{y}, they are permuted with \code{y}.
#'
#' @section Fast tests:
#' The other methods build two forests, whatever the number of permutations.
#'
#' With \code{method = "exchange"} (Coleman et al., 2019), one forest is built from the data and one from data whose covariates are permuted once, each with 125 trees from samples of \eqn{n^{0.6}} observations, as in the paper. If the covariates do not
#' matter, it makes no difference which of the forests a tree is from. So the trees are exchanged at random \code{num_permutation_samples} times (1,000 by default), and the difference of the errors of the two forests is compared with those after the exchanges: the squared errors out of bag,
#' or for a classification those of the class probabilities. The trees are small because the test does not hold for the large ones of the model: the trees of a forest share its data, and so also what is true there by chance. In simulations with 500
#' trees from full bootstrap samples, 12\% of the p-values of noise were below 0.05. With small samples it was 6\% (1,000 data sets). But small trees see less: a variable that the refits found in 70\% of 120 data sets with 300 observations was found in 22\% of 300. So use \code{"refit"} if there is time.
#'
#' With \code{method = "negative"} (Janitza et al., 2016), all covariates are tested at once. It is for data with \emph{many covariates of which most do not matter}, such as genes. The observations are divided into halves, a forest like the model is built on each, and the importance of
#' each covariate is measured on the other half, as in \code{\link{YARF_importance}} with \code{type = "impurity_oob"} (in the paper, by permutation). The importance of noise is as often negative as positive. So the negative values, and the same with the other sign, show how the importance of a covariate that does not matter is distributed.
#' There is a warning if fewer than 50 are negative, as the p-values are coarse then. They are not adjusted for the number of tests: see \code{\link[stats]{p.adjust}}. A covariate that is correlated with one that matters is not noise, and gets a small p-value too.
#'
#' Both ask whether the forest uses what a covariate tells, so a copy of an important covariate can be significant. Neither works for models whose samples were given or whose trees were pruned by your own function, and \code{"exchange"} not with custom functions for predictions or
#' aggregations. The p-values of \code{"exchange"} are for observations that are independent; the halves of \code{"negative"} have whole \code{clusters}.
#'
#' @param yarf_mod 		The fitted model
#' @param covariates 		The covariates to permute, as numbers or names of columns of \code{X}. Several are
#'   permuted together as one block, so that their relation to each other is kept. The default, \code{NULL}, tests
#'   all covariates by permuting \code{y} instead, or with \code{method = "negative"} each of them.
#' @param num_permutation_samples How many models to build, each with another permutation. This is the resolution of the test. The
#'   default is \code{100}. With \code{method = "exchange"}, how often trees are exchanged, by default \code{1000}. It has no effect with \code{"negative"}, so it is an error there.
#' @param plot 			Whether to plot a histogram of the results of the permuted models, with the original one as a blue line. The default is \code{TRUE} for \code{method = "refit"}, the only one with a plot.
#' @param seed 			A number for other permutations, or forests of the fast tests. The default, \code{NULL}, is for the seed of the model.
#' @param method 			\code{"refit"} builds a model for each permutation. \code{"exchange"} and \code{"negative"} build only two: see below.
#' @return 				A list (invisibly) with \code{permutation_samples_of_error}, a number for each permuted model;
#'   \code{observed_error_estimate}, that of the original model; and \code{pval}, the p-value. The numbers are the out-of-bag pseudo-R^2 for a regression (more is
#'   better), the misclassification error for a classification, or your own out-of-bag cost. With \code{plot = TRUE} also \code{plot}, the histogram as a ggplot2 object.
#'
#'   With \code{method = "exchange"}, the numbers are by how much the error of the forest for permuted data is larger: \code{observed_error_estimate} as built, and \code{permutation_samples_of_error} after each exchange. With \code{method = "negative"}, the list has \code{table}, a data
#'   frame with the \code{name}, \code{importance} and \code{pval} of each covariate, the smallest p-value first; and \code{num_negative}, how many importances were negative.
#'
#' @seealso \code{\link{model_fit_test}}, \code{\link{query_variable_counts}}
#' @references Phipson, B. and Smyth, G. K. (2010). Permutation P-values should never be zero: calculating exact P-values when permutations are randomly
#'   drawn. Statistical Applications in Genetics and Molecular Biology 9(1), Article 39, \doi{10.2202/1544-6115.1585}.
#'
#'   Coleman, T., Peng, W. and Mentch, L. (2019). Scalable and efficient hypothesis testing with random forests. \href{https://arxiv.org/abs/1904.07830}{arXiv:1904.07830}.
#'
#'   Janitza, S., Celik, E. and Boulesteix, A.-L. (2016). A computationally fast variable importance test for random forests for high-dimensional data. Advances in Data Analysis and
#'   Classification 12, 885-915, \doi{10.1007/s11634-016-0276-4}.
#'
#'   Kapelner, A. and Bleich, J. (2016). bartMachine: Machine learning with Bayesian additive regression trees. Journal of
#'   Statistical Software 70(4), 1-40, \doi{10.18637/jss.v070.i04}.
#'
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' test = cov_importance_test(fit, "Petal.Length", num_permutation_samples = 20, plot = FALSE)
#' test$pval
#'
#' # two covariates as a block, with the plot
#' cov_importance_test(fit, c("Sepal.Width", "Petal.Width"), num_permutation_samples = 20)
#'
#' # without a new model for each permutation
#' cov_importance_test(fit, "Petal.Length", method = "exchange")
#'
#' # all of them
#' cov_importance_test(fit, num_permutation_samples = 20, plot = FALSE)
#'
#' @author Adam Kapelner
#' @export
cov_importance_test = function(yarf_mod, covariates = NULL, num_permutation_samples = 100, plot = method == "refit", seed = NULL, method = c("refit", "exchange", "negative")){
	assertClass(yarf_mod, "YARF")
	method = match.arg(method)
	assertCount(num_permutation_samples, positive = TRUE)
	assertFlag(plot)
	assertNumber(seed, finite = TRUE, null.ok = TRUE)
	if (plot && method != "refit"){
		stop("There is a plot only for method = \"refit\".")
	}
	if (method == "negative" && !missing(num_permutation_samples)){
		stop("'num_permutation_samples' has no effect with method = \"negative\", which permutes nothing.")
	}
	warn_of_votes(yarf_mod, "The error that is tested is")
	features = if (is.null(covariates)) integer() else feature_columns(yarf_mod, covariates)
	if (method != "refit"){
		if (!samples_are_drawn(yarf_mod)){
			stop("The 'bootstrap_indices' of this model were given or come from a file, so YARF cannot draw other samples: only method = \"refit\" is possible.")
		}
		return(fast_importance_test(yarf_mod, covariates, features, method, if (missing(num_permutation_samples)) 1000 else num_permutation_samples, if (is.null(seed)) yarf_mod$forest$settings$seed else floor(seed)))
	}
	if (!is.null(yarf_mod$clusters)){
		warning("The observations are permuted as if they had no clusters, so the p-value can be too small.")
	}
	
	covariate_names = if (is.numeric(covariates)) names(yarf_mod$X)[covariates] else as.character(covariates)
	cat(cpp_permutation_title(covariate_names), "\n")
	
	#the error in the true, unpermuted model is the yardstick for those of the permuted ones
	custom_cost = !is.null(yarf_mod$oob_cost_calculation_script)
	test = cpp_permutation_test(forest_pointer(yarf_mod), yarf_mod$num_y_levels, custom_cost, features, as.integer(num_permutation_samples), 
		if (is.null(seed)) yarf_mod$forest$settings$seed else floor(seed), function(nsim) cat(if (nsim %% 50 == 0) ".\n" else "."), as.integer(get("YARF_NUM_CORES", YARF_globals)))
	cat("\n")
	observed_error_estimate = test$observed
	permutation_samples_of_error = test$permuted
	pval = test$p_value
	
	result = list(
		permutation_samples_of_error = permutation_samples_of_error, 
		observed_error_estimate = observed_error_estimate, 
		pval = pval
	)
	if (plot){
		result$plot = permutation_picture(cpp_permutation_histogram(permutation_samples_of_error, observed_error_estimate, pval, covariate_names, custom_cost, yarf_mod$pred_type == "regression"))
		print(result$plot)
	}
	cat("p_val = ", pval, "\n")
	invisible(result)
}

##private: the tests that build two forests instead of one for each permutation
fast_importance_test = function(yarf_mod, covariates, features, method, num_exchanges, seed){
	num_cores = as.integer(get("YARF_NUM_CORES", YARF_globals))
	if (method == "exchange"){
		if (!is.null(yarf_mod$clusters)){
			warning("The observations are permuted as if they had no clusters, so the p-value can be too small.")
		}
		test = cpp_tree_exchange_test(forest_pointer(yarf_mod), features, as.integer(num_exchanges), seed, num_cores)
		cat("p_val = ", test$p_value, "\n")
		return(invisible(list(permutation_samples_of_error = test$permuted, observed_error_estimate = test$observed, pval = test$p_value)))
	}
	test = cpp_negative_importances_test(forest_pointer(yarf_mod), seed, num_cores)
	if (test$num_negative < 50){
		warning("Only ", test$num_negative, " variables have a negative importance, so the p-values are coarse. This method is for many variables of which most do not matter.")
	}
	table = data.frame(name = names(yarf_mod$X), importance = test$importance, pval = test$p_value, stringsAsFactors = FALSE)
	if (!is.null(covariates)){
		table = table[if (is.numeric(covariates)) covariates else match(covariates, table$name), ]
	}
	table = table[order(table$pval, -table$importance), ]
	rownames(table) = NULL
	print(utils::head(table, 20), digits = 3)
	if (nrow(table) > 20) cat("... and", nrow(table) - 20, "more\n")
	invisible(list(table = table, num_negative = test$num_negative))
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

#' Test of the fit of any regression model
#'
#' Builds a YARF model for the residuals of your model, and tests with \code{\link{cov_importance_test}} whether all covariates together predict them. So it answers the question:
#' is there out-of-sample predictive information left over after this model was fit? A small p-value says yes.
#'
#' @param X				The data frame of covariates
#' @param y 				The vector of numeric responses
#' @param model_fit 		The fitted model to be tested. \code{predict(model_fit, X)} must give its predictions for \code{X}. The default, \code{NULL},
#'   is for a linear model with all covariates, which must be numeric and without missing values then.
#' @param num_permutation_samples The resolution of the test: see \code{\link{cov_importance_test}}. The default is \code{100}.
#' @param plot 			Whether to plot the result as a histogram. The default is \code{TRUE}.
#' @param ... 				Additional arguments passed to \code{\link{YARF}}
#' @return 				The same as \code{\link{cov_importance_test}}
#'
#' @seealso \code{\link{cov_importance_test}}
#' @references Kapelner, A. and Bleich, J. (2016). bartMachine: Machine learning with Bayesian additive regression trees. Journal of
#'   Statistical Software 70(4), 1-40, \doi{10.18637/jss.v070.i04}.
#'
#' @examples
#' set.seed(1)
#' X = data.frame(a = runif(100), b = runif(100))
#' y = 10 * (X$a - 0.5)^2 + X$b + rnorm(100, sd = 0.1)
#'
#' # a line misses the curve in a ...
#' model_fit_test(X, y, num_permutation_samples = 20, plot = FALSE, num_trees = 50,
#'   verbose = FALSE)$pval
#'
#' # ... which a parabola does not
#' parabola = lm(y ~ poly(a, 2) + b, data.frame(X, y))
#' model_fit_test(X, y, parabola, num_permutation_samples = 20, plot = FALSE, num_trees = 50,
#'   verbose = FALSE)$pval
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


#' Build a model again, with the same or other data
#'
#' The new model has the settings of the old one, its custom functions, bootstrap samples and \code{seed} included. It is always completed before the function returns, prints
#' nothing while it is built, and is not serialized. If the old one has fewer trees because of \code{max_seconds}, the new one has as many, and no time limit.
#'
#' @param yarf_mod	The YARF model whose settings are used
#' @param X 		The training data as a data frame. The default, \code{NULL}, is for that of \code{yarf_mod}. If it was made from a formula, give the features
#'   as \code{yarf_mod$X} has them.
#' @param y 		The responses as a numeric, integer or factor vector. The default, \code{NULL}, is for those of \code{yarf_mod}.
#'   New data must have as many observations as the old, because the bootstrap samples are kept.
#' @return 		The new YARF model, with its out-of-bag results
#'
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 20, seed = 1, verbose = FALSE)
#' # the same model without the information in the first covariate
#' X = fit$X
#' X$Sepal.Width = sample(X$Sepal.Width)
#' permuted = yarf_duplicate(fit, X = X)
#' c(original = fit$rmse_oob, permuted = permuted$rmse_oob)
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
	num_trees = yarf_mod$num_trees
	if (!is.null(yarf_mod$max_seconds)){
		cpp_forest_wait(forest_pointer(yarf_mod))
		status = cpp_forest_status(forest_pointer(yarf_mod))
		num_trees = if (status$out_of_time) status$num_trees_completed else num_trees
	}
	#with the same seed the same samples are drawn again
	draw = samples_are_drawn(yarf_mod) && !is.null(yarf_mod$seed) && nrow(X) == yarf_mod$n && is.null(yarf_mod$row_numbers)
	copy = YARF(X = X, y = y,
		Xother = yarf_mod$Xother,
		allow_missingness_in_y = yarf_mod$allow_missingness_in_y,		
		num_trees = num_trees,
		max_seconds = NULL, #the copy has as many trees as the model, however long they take
		bootstrap_indices = if (!draw) yarf_mod$bootstrap_indices,
		n_max_per_tree = if (draw && is.null(yarf_mod$sample_sizes) && is.null(yarf_mod$sample_fraction)) yarf_mod$forest$settings$sample_size,
		replace = if (draw) sampling_of(yarf_mod)$replace else !isTRUE(yarf_mod$honest),
		sample_fraction = if (draw && is.null(yarf_mod$sample_sizes)) yarf_mod$sample_fraction,
		strata = if (draw) yarf_mod$strata,
		sample_sizes = if (draw) yarf_mod$sample_sizes,
		clusters = yarf_mod$clusters,
		poisson_bootstrap = draw && isTRUE(yarf_mod$poisson_bootstrap),
		other_indices = yarf_mod$other_indices,
		honest = isTRUE(yarf_mod$honest),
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
		max_depth = yarf_mod$max_depth,
		min_leaf_size = yarf_mod$min_leaf_size,
		factors = if (is.null(yarf_mod$factors)) "dummies" else yarf_mod$factors,
		split_rule = yarf_mod$split_rule,
		num_random_splits = yarf_mod$num_random_splits,
		monotone = yarf_mod$monotone,
		interaction_constraints = yarf_mod$interaction_constraints,
		feature_penalty = yarf_mod$feature_penalty,
		weights = yarf_mod$weights,
		class_weights = yarf_mod$class_weights,
		feature_weights = yarf_mod$feature_weights,
		always_try = yarf_mod$always_try,
		redraw_constant = isTRUE(yarf_mod$redraw_constant),
		draws_by_node = isTRUE(yarf_mod$draws_by_node),
		stream_max_memory_cache = cache_limit_of(yarf_mod),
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
	if (draw){ #how the size of the samples was chosen, on which it depends for other observations: see YARF_update()
		for (name in c("n_max_per_tree", "balanced_sample_sizes", "sample_fraction")) copy[name] = list(yarf_mod[[name]])
	}
	copy["formula"] = list(yarf_mod$formula)
	copy["formula_predictors"] = list(yarf_mod$formula_predictors)
	copy$part_of = yarf_mod$part_of
	cpp_forest_wait(forest_pointer(copy)) #a model that is fitted until convergence does not wait
	settings = yarf_mod$forest$settings
	if (or_zero(settings$trim_alpha) > 0 || or_zero(settings$shrink_lambda) > 0){
		change_leaves(copy, settings$trim_alpha, settings$shrink_lambda)
		copy["pruning"] = list(yarf_mod$pruning)
		copy["shrinkage"] = list(yarf_mod$shrinkage)
	}
	if (!is.null(yarf_mod$calibration)){
		copy = fit_calibration(copy, yarf_mod$calibration$method)
	}
	copy["threshold"] = list(yarf_mod$threshold)
	if (identical(yarf_mod$threshold, "prevalence") && !draw && samples_are_drawn(yarf_mod) && !sampling_of(yarf_mod)$by_class){
		#the copy got the samples as numbers and does not know that they were drawn whatever the class, so it gets the shares in the data as numbers too
		copy$threshold = stats::setNames(cpp_threshold_shares(forest_pointer(copy), copy$num_y_levels, numeric(), TRUE), copy$y_levels)
	}
	YARF_update_with_oob_results(copy, copy$oob_cost_calculation_script)
}
