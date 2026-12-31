#' A ridge regression first, and a forest for its residuals
#'
#' A forest predicts means of responses that it has seen, so it never predicts more than the largest one, and it draws a line as a staircase. Here a ridge regression takes the linear part, a forest is fitted to what it leaves over, and the
#' two predictions are added: regression-enhanced random forests (Zhang, Nettleton and Zhu, 2017). For regressions only.
#'
#' @section When to use it:
#' If a part of the truth is a line, or if new observations lie outside of the training data and you have a reason to believe that the line goes on. In \code{benchmarking/offset}, on 7 simulated and 7 other data sets, the RMSE for new data like the training data was 2 to 27\% lower than that of a
#' forest with as many trees in all on ten of them, and not clearly different on the other four, among them pure noise and a truth without any line. It was never clearly higher. A forest that took as long was no better than the usual one. \bold{If all of the truth is a line, the regression
#' alone is better}, by 1 to 2\% there: compare \code{rmse_linear_oob} with \code{rmse_oob}. It takes about twice as long as \code{\link{YARF}}.
#'
#' @section Outside of the training data:
#' There the forest is flat, and \bold{all that changes comes from the line, which goes on forever}. That is the reason for this method, and its danger. If the truth goes on as a line, the predictions are much better than those of a forest.
#' If it bends or ends where the data end, they are \bold{wrong without a limit}, while a forest stays within the responses that it knows. The training data cannot tell which of the two holds, and neither can the out-of-bag error, which is
#' for new observations like the old ones. In \code{benchmarking/offset}, the RMSE outside was 30 to 48\% lower than that of a forest where the line went on, and \bold{more than three times as high where it ended at the end of the data}: there,
#' intervals that were meant to hold 90\% of new responses held 18\%, and 70\% for a forest.
#' So use it there only if you have a reason to believe in the line. \code{predict(type = "linear")} shows what the line adds, and \code{range()} of each column of the training data where it ends.
#'
#' @section The linear part:
#' All columns are used, with mean 0 and variance 1 (weighted, if there are \code{weights}). The regression has the lowest mean squared error plus \code{penalty} times the sum of the squared coefficients. The intercept is not shrunk. A small
#' penalty is nearly the method of least squares, and an infinite one leaves only the mean, so that all is as in \code{\link{YARF}}.
#' \itemize{
#'   \item \bold{The choice of the penalty}. As in the paper, the default \code{"sum"} takes the one with the lowest error of the sum: for each of nine penalties, among them the infinite one, a forest of \code{penalty_trees} trees is fitted to the residuals. This costs
#'     as much time as \code{9 * penalty_trees} more trees. \code{"regression"} takes the penalty that is best for the regression alone, by leaving out each observation, or cluster, once. This costs nearly nothing.
#'   \item \bold{Factors} get a dummy for each level, also with \code{factors = "ordered"}, which is for the trees only. A level that the training data do not have adds nothing. Ordered factors are numbers.
#'   \item \bold{Missing values} of a feature count as its mean, so they add nothing, and for each column that has some in the training data there is a column more that says so. The trees use them as always.
#'   \item \bold{Constant columns} get the coefficient 0. Columns that say the same share their coefficient, so read \code{coefficients} with care.
#'   \item \bold{Missing responses} are left out of the regression. In the forest they need \code{allow_missingness_in_y} and custom functions, as in \code{\link{YARF}}.
#'   \item \bold{Transformed features}, such as squares or products, are step 1 of the paper. Give them as columns, or in the formula: \code{y ~ x + I(x^2)}. They are then features of the forest too.
#' }
#' With p columns (dummies count) and n observations, the regression needs about \code{min(n, p)^3} steps: nothing for 100, about 3 seconds for 1000 and half a minute for 2000. This part cannot be interrupted.
#'
#' @section Differences from the paper:
#' It takes the lasso, which can leave out features. Here it is a ridge regression, which shrinks all of them but leaves none out. The reason is the out-of-bag error: what a ridge regression without an observation predicts for it is known exactly without another fit, and
#' for the lasso it is not. The price: \bold{if only a few of many features matter and there are few observations, the lasso is far better}. With 5 of 100 features and 60 observations, the RMSE was 1.12 here and 0.64 with the lasso (by hand, with the package glmnet: fit the lasso, give its residuals to
#' \code{\link{YARF}} and add the predictions). On the other data sets, the two were within 3\% of each other, or this one was better. The paper chooses the penalty by cross-validation, and at the same time \code{mtry} and \code{nodesize}. Here the out-of-bag errors choose the penalty, and the two others are as you give them.
#'
#' @section The out-of-bag errors:
#' The regression has seen all observations, so its residuals are too small, and adding the out-of-bag predictions of the forest to it would look too good, much so with few observations or many columns. So \code{y_oob} adds up two predictions
#' that do not know the response: that of the regression without the observation, and that of the trees that do not have it. The residuals of the other observations know the response a little too, through the coefficients. They are replaced by those of the regression without
#' it. All of this leaves out the whole cluster if there are \code{clusters}. For a time series with \code{blocks} or an \code{oob_gap}, the forest leaves the gap,
#' and the regression leaves out a piece of the series that is as long as a block or the gap. For the first and last observations of a piece, the regression has seen a neighbor, which matters little unless there are many features.
#'
#' What remains is that all responses had a say in where the trees split and in the penalty. The splits make the error hardly wrong, and if so too large. The choice of the penalty makes it \bold{too low if there are few observations and many columns}: the same observations choose the penalty and judge it. In simulations with 60 observations and 100 features, the mean squared error was right for a penalty
#' that was given, and 11\% too low for one that was chosen. With 5 or 20 features it was at most 7\% too high, and never clearly too low. So if the penalty is chosen, there is a corrected error too, \code{rmse_oob_corrected}, made as in \code{\link{YARF_tune}}: one half of the observations chooses and the other half judges, and the other way round,
#' and what the error rises by is added. In the same simulations it was 4\% too low with 100 features, and 7 to 10\% too high with fewer (\code{benchmarking/offset/honesty.R}). \code{y_oob} and the intervals are not corrected. For responses that are pure noise, the out-of-bag \eqn{R^2}{R^2} was -0.09 on average.
#'
#' The replacement is possible if the forest predicts means of means. With \code{split_rule = "absolute"} or a custom function for \code{node_assign_script}, \code{leaf_predict_script}, \code{aggregation_script}, \code{prepare_tree_script} or
#' \code{after_node_birth_function_script}, the residuals are taken as they are, and the error is a little too large with few observations and many columns: an observation that pulls the line up pulls the residuals of its neighbors down.
#'
#' \code{predict(interval = "oob")} adds the quantiles of these errors to the prediction, as \code{\link{predict.YARF}} does, and what is said there holds here too. The intervals are for new observations like the training data. \bold{Outside of them they promise nothing.}
#'
#' @section Custom functions:
#' All of them work, in C++ and JavaScript. \bold{The response that they see is the residual of the regression}, not \code{y}: in \code{node.node_ys()} as well as in \code{yarf.data.y}. So costs that need positive numbers, or the units of \code{y}, do not fit. Give \code{y} in \code{Xother} if a function
#' needs it. The exception is \code{oob_cost_calculation_script}: it gets \code{y} and the prediction of the sum, and then its average also chooses the penalty. (The data that it can ask for have the residuals.) The forest must predict one number for each observation in the end.
#'
#' @section Which functions take such a model:
#' Only \code{predict()}, \code{print()} and \code{coef()}. It is not of class \code{YARF}, so that no function uses the forest and forgets the line: the others stop with an error. You can give them \code{model$forest}, for example for \code{\link{YARF_importance}} or SHAP values, but what they
#' say is then about \bold{what the regression has left over}. Do not change the trees of this forest, as with \code{\link{YARF_shrink}}: the errors here would no longer be theirs. To save a model with \code{saveRDS()}, fit it with
#' \code{serialize = TRUE} or call \code{YARF_serialize(model$forest)} first. \code{\link{YARF_export}} cannot write it.
#'
#' @param X 			A data frame with the features, or a formula, as in \code{\link{YARF}}
#' @param y 			The numeric response, or for a formula the data frame
#' @param data 			For a formula: the data frame that has its variables
#' @param penalty 		\code{"sum"} (the default) for the penalty with the lowest out-of-bag error of the sum, \code{"regression"} for the best one of the regression alone, or a number above 0. \code{Inf} is a forest without a linear part.
#' @param penalty_trees 	The number of trees that each penalty is tried with, for \code{penalty = "sum"}, but at most \code{num_trees}. Default is 50.
#' @param seed 			The seed of the forest, as in \code{\link{YARF}}. The same seed gives the same model.
#' @param verbose 		Print the errors of the penalties? Default is \code{TRUE}.
#' @param ... 			For \code{YARF_offset}: arguments of \code{\link{YARF}} for the forests, such as \code{num_trees}, \code{mtry}, \code{weights} or \code{clusters}. The regression uses \code{weights} and \code{clusters} too. \code{feature_weights}, \code{feature_penalty}
#' 						and \code{interaction_constraints} are for the trees only: a feature with weight 0 is still in the line. Errors: \code{Xy}, \code{wait = FALSE}, \code{monotone}, which would not hold for the sum, \code{split_rule = "poisson"}, as residuals are no counts, and
#' 						\code{fit_until_convergence} together with \code{oob_cost_calculation_script}. \code{max_seconds} is for the last forest, and convergence is judged by the residuals. For the methods: nothing else is known, and an error.
#' @param object,x 		A model from \code{YARF_offset}
#' @param new_data 		A data frame with the new observations, as in \code{\link{predict.YARF}}
#' @param type 			\code{"response"} for the sum, \code{"linear"} or \code{"forest"} for one of its parts
#' @param interval 		\code{"oob"} for prediction intervals from the out-of-bag errors of the sum
#' @param level 		How often new responses should be in their intervals. Default is 0.95. Only with an \code{interval}.
#'
#' @return \code{YARF_offset} returns a list of class \code{YARF_offset} with
#' \item{coefficients}{for the features as they are, and the intercept}
#' \item{penalty, penalties}{the penalty, and a table with the out-of-bag errors of all that were tried: RMSE, or your average cost}
#' \item{forest}{the \code{\link{YARF}} model of the residuals}
#' \item{y_oob, residuals}{the out-of-bag predictions of the sum, and \code{y} minus them}
#' \item{rmse_oob, mae_oob, pseudo_rsq_oob}{their errors, weighted if there are \code{weights}. \code{num_oob_obs_missing} observations have no out-of-bag prediction and do not count}
#' \item{rmse_oob_corrected, y_oob_average_cost_corrected}{the error, or your average cost, corrected for the choice of the penalty (see above). Only if it was chosen}
#' \item{y_linear_oob, rmse_linear_oob}{the same for the regression alone, with this penalty}
#' \item{y_oob_costs, y_oob_average_cost, y_oob_median_cost, y_oob_total_cost}{your costs, with an \code{oob_cost_calculation_script}}
#' \item{y, n, weights, clusters, linear, penalty_for}{what it was made from. With \code{calculate_oob_error = FALSE} there is nothing out of bag, and no intervals}
#'
#' \code{predict} returns a vector, or with an \code{interval} a matrix with the columns \code{fit}, \code{lwr} and \code{upr}.
#'
#' @references
#'   Zhang, H., Nettleton, D. and Zhu, Z. (2017). Regression-enhanced random forests. JSM Proceedings, Section on Statistical Learning and Data Science. \href{https://arxiv.org/abs/1904.10416}{arXiv:1904.10416}.
#'
#'   Hoerl, A. E. and Kennard, R. W. (1970). Ridge regression: biased estimation for nonorthogonal problems. Technometrics 12(1), 55-67, \doi{10.1080/00401706.1970.10488634}.
#'
#' @seealso \code{\link{YARF}}, \code{\link{predict.YARF}}
#' @examples
#' set.seed(1)
#' x = data.frame(a = runif(200), b = runif(200))
#' y = 5 * x$a + (x$b > 0.5) + rnorm(200, sd = 0.2)      # a line and a step
#' fit = YARF_offset(x, y, num_trees = 100, penalty_trees = 25, seed = 1, verbose = FALSE)
#' fit
#' coef(fit)
#'
#' # a = 2 is outside of the training data. The truth is 11, if the line goes on
#' new = data.frame(a = c(0.5, 2), b = 0.7)
#' predict(fit, new)
#' predict(fit, new, type = "linear")
#' forest = YARF(x, y, num_trees = 100, seed = 1, verbose = FALSE)
#' predict(forest, new)
#'
#' # intervals for new observations like the training data
#' predict(fit, new[1, ], interval = "oob", level = 0.9)
#'
#' @author Adam Kapelner
#' @export
YARF_offset = function(X, y = NULL, data = NULL, penalty = "sum", penalty_trees = 50, seed = NULL, verbose = TRUE, ...){
	assertFlag(verbose)
	assertCount(penalty_trees, positive = TRUE)
	if (is.character(penalty)){
		assertChoice(penalty, c("sum", "regression"))
	} else if (!testNumber(penalty) || penalty <= 0){
		stop("'penalty' must be \"sum\", \"regression\" or a number above 0, which may be Inf.", call. = FALSE)
	}
	arguments = c(list(X = X, y = y, data = data, verbose = FALSE), forest_arguments_of_offset(list(...)))
	response = if (inherits(X, "formula") || is.data.frame(y)) NULL else y
	if (is.factor(response) || is.character(response) || is.logical(response)){
		stop_offset_of_classes()
	}
	arguments$y = if (is.integer(y)) as.numeric(y) else y
	calculate_oob_error = !isFALSE(arguments$calculate_oob_error)
	arguments$calculate_oob_error = FALSE
	seed = if (is.null(seed)) floor(runif(1, 0, 2^31)) else as.integer(seed)

	#the checks and the matrix of the features are those of a forest for y, which is not built
	whole = c(arguments, seed = seed)
	whole$num_trees = 1
	whole = suppressWarnings(do.call(prepare_YARF, whole))
	if (whole$pred_type != "regression"){
		stop_offset_of_classes()
	}
	y = whole$y
	n = whole$n
	weights = as.numeric(whole$weights)
	clusters = as.integer(whole$clusters)
	together = dependent_groups(whole) #what is left out together, and not divided
	features = whole$model_matrix_training_data
	storage.mode(features) = "double"
	num_cores = as.integer(get("YARF_NUM_CORES", YARF_globals))

	columns = whole$training_columns
	indicators = cpp_offset_indicators(features, columns)
	regression = cpp_offset_regression(features, columns, indicators, y, weights, together)

	arguments[c("X", "data")] = list(whole$X, NULL)
	custom_cost = !is.null(arguments$oob_cost_calculation_script)
	forest_for = function(penalty, arguments){
		arguments$y = cpp_offset_fit(regression, penalty)$residuals
		forest = do.call(YARF, arguments)
		if (isTRUE(arguments$fit_until_convergence)) YARF_wait(forest, calculate_oob_error = FALSE) else forest
	}
	results_for = function(penalty, forest){
		y_oob = cpp_offset_out_of_bag(regression, penalty, forest_pointer(forest), num_cores)
		y_oob[is.nan(y_oob)] = NA
		errors = cpp_offset_errors(y, y_oob, weights)
		costs = if (custom_cost) cpp_offset_costs(forest_pointer(forest), y, y_oob)
		list(y_oob = y_oob, errors = errors, costs = costs)
	}

	penalty_for = if (is.character(penalty)) penalty else "given"
	penalties = NULL
	optimism = NULL
	if (penalty_for == "regression"){
		choice = cpp_offset_best_penalty(regression, together, seed)
		penalty = choice$penalty
		optimism = choice$optimism
	} else if (penalty_for == "sum"){
		small = arguments
		small$num_trees = min(penalty_trees, arguments$num_trees)
		small[c("max_seconds", "fit_until_convergence", "tolerance", "convergence_script", "serialize")] = NULL
		small$seed = (seed + 1) %% 2^31 #all candidates get the same samples, but not those of the final forest
		candidates = cpp_offset_penalties(TRUE)
		rows = matrix(NA_real_, n, length(candidates)) #the errors of all observations
		errors = vapply(seq_along(candidates), function(at){
			candidate = candidates[at]
			if (verbose){
				cat("Fitting", small$num_trees, "trees with the penalty", format(candidate, digits = 3), "...")
			}
			results = results_for(candidate, suppressWarnings(forest_for(candidate, small)))
			rows[, at] <<- if (is.null(results$costs)) (y - results$y_oob)^2 else replace(results$costs$costs, is.na(results$y_oob), NA)
			error = if (is.null(results$costs)) results$errors$rmse else results$costs$average
			if (verbose){
				cat(" error:", format(error, digits = 5), "\n")
			}
			error
		}, numeric(1))
		if (all(is.nan(errors))){
			stop("There are no out-of-bag predictions to choose the penalty by. Give a number, or penalty = \"regression\".", call. = FALSE)
		}
		penalties = data.frame(penalty = candidates, error = errors)
		choice = cpp_offset_choose_penalty(rows, candidates, if (custom_cost) numeric() else weights, together, seed)
		penalty = choice$penalty
		optimism = choice$optimism
	}

	if (verbose){
		cat("Fitting the forest to the residuals for the penalty", format(penalty, digits = 3), "...")
	}
	forest = forest_for(penalty, c(arguments, seed = seed))
	if (verbose){
		cat("done.\n")
	}
	forest$formula = whole$formula
	forest$formula_predictors = whole$formula_predictors

	fit = cpp_offset_fit(regression, penalty)
	yarf_offset = list(
		coefficients = stats::setNames(c(fit$intercept, fit$coefficients), c("(Intercept)", cpp_offset_names(features, columns, indicators))),
		penalty = penalty,
		penalty_for = penalty_for,
		penalties = penalties,
		forest = forest,
		linear = list(constant = fit$constant, means = fit$means, coefficients = fit$coefficients, indicators = indicators, columns = columns),
		n = n,
		y = y,
		weights = weights,
		clusters = clusters
	)
	if (calculate_oob_error){
		results = results_for(penalty, forest)
		yarf_offset$y_oob = results$y_oob
		yarf_offset$residuals = y - results$y_oob
		yarf_offset$num_oob_obs_missing = results$errors$num_missing
		yarf_offset$pseudo_rsq_oob = results$errors$r_squared
		yarf_offset$rmse_oob = results$errors$rmse
		yarf_offset$mae_oob = results$errors$mae
		yarf_offset$y_linear_oob = fit$without
		yarf_offset$rmse_linear_oob = cpp_offset_errors(y, fit$without, weights)$rmse
		if (!is.null(results$costs)){
			yarf_offset$y_oob_costs = results$costs$costs
			yarf_offset$y_oob_total_cost = results$costs$total
			yarf_offset$y_oob_average_cost = results$costs$average
			yarf_offset$y_oob_median_cost = results$costs$median
		}
		#the same observations chose the penalty and judge it
		if (!is.null(optimism)){
			if (custom_cost && penalty_for == "sum"){
				yarf_offset$y_oob_average_cost_corrected = results$costs$average + optimism
			} else {
				yarf_offset$rmse_oob_corrected = sqrt(results$errors$rmse^2 + optimism)
			}
		}
	}
	structure(yarf_offset, class = "YARF_offset")
}

##private
stop_offset_of_classes = function() stop("YARF_offset() is for regressions only: classes have no residuals that a forest could be fitted to. 'y' must be numeric.", call. = FALSE)

##private: checks the arguments for YARF()
forest_arguments_of_offset = function(arguments){
	if (length(arguments) == 0){
		return(arguments)
	}
	unknown = if (is.null(names(arguments))) rep(TRUE, length(arguments)) else !(names(arguments) %in% names(formals(YARF)))
	if (any(unknown)){
		stop("YARF_offset() passes '...' on to YARF(), which has no argument ", paste0("'", names(arguments)[unknown], "'", collapse = ", "), ".", call. = FALSE)
	}
	if (anyDuplicated(names(arguments))){
		stop("'", names(arguments)[anyDuplicated(names(arguments))], "' is given twice.", call. = FALSE)
	}
	reasons = c(
		if (!is.null(arguments$Xy)) "'Xy' is not supported: give 'X' and 'y', or a formula and 'data'.",
		if (isFALSE(arguments$wait)) "'wait = FALSE' is not supported: the forest needs the regression first, and the out-of-bag errors need the forest.",
		if (!is.null(arguments$class_weights)) "'class_weights' are for a classification, and this is a regression.",
		if (!is.null(arguments$monotone)) "'monotone' would hold for the forest only, not for its sum with the linear part.",
		if (identical(arguments$split_rule, "poisson")) "split_rule = \"poisson\" is for counts, but the forest is fitted to residuals, which can be negative.",
		if (isTRUE(arguments$fit_until_convergence) && !is.null(arguments$oob_cost_calculation_script)) 
			"'fit_until_convergence' and 'oob_cost_calculation_script' do not go together: while the forest is built, the cost would be that of the residuals, not of the sum."
	)
	if (length(reasons) > 0){
		stop(reasons[1], call. = FALSE)
	}
	arguments
}

#' @rdname YARF_offset
#' @export
predict.YARF_offset = function(object, new_data, type = "response", interval = "none", level = 0.95, ...){
	others = names(match.call(expand.dots = FALSE)$...)
	if (...length() > 0){
		stop("predict() for a YARF_offset model does not know ", if (any(others != "")) paste0("the argument(s) ", paste0("'", others[others != ""], "'", collapse = ", ")) else "an argument without a name", ".",
			if ("newdata" %in% others) " The data are 'new_data'.", if ("se" %in% others) " There are no standard errors for the sum.", " See ?YARF_offset.", call. = FALSE)
	}
	assertClass(object, "YARF_offset")
	assertDataFrame(new_data)
	assertChoice(type, c("response", "linear", "forest"))
	assertChoice(interval, c("none", "oob"))
	if (interval == "none" && !missing(level)){
		stop("'level' has no effect without an 'interval'.", call. = FALSE)
	}
	if (interval == "oob"){
		assertNumber(level, lower = 0, upper = 1)
		if (level == 0 || level == 1){
			stop("'level' must be above 0 and below 1.", call. = FALSE)
		}
		if (type != "response"){
			stop("An 'interval' is only for type = \"response\".", call. = FALSE)
		}
		if (is.null(object$y_oob)){
			stop("Intervals need the out-of-bag predictions, which a model with calculate_oob_error = FALSE does not have.", call. = FALSE)
		}
		if (!is.null(object$forest$forest$scripts$prepare_tree)){
			stop("There are no intervals from out-of-bag errors with a 'prepare_tree_script', which can make trees depend on each other, so that a tree without an observation still knows its response.", call. = FALSE)
		}
	}
	new_data = prepare_new_data(object$forest, new_data)
	storage.mode(new_data) = "double"
	predictions = 0
	if (type != "forest"){
		linear = object$linear
		predictions = cpp_offset_linear(new_data, linear$columns, linear$indicators, linear$constant, linear$means, linear$coefficients)
	}
	if (type != "linear"){
		predictions = predictions + cpp_forest_predict(forest_pointer(object$forest), new_data, as.integer(get("YARF_NUM_CORES", YARF_globals)))[, 1]
	}
	if (interval == "none"){
		return(predictions)
	}
	intervals_of_errors(cpp_offset_intervals(predictions, object$y, object$y_oob, object$weights, object$clusters, level), level, length(object$clusters) > 0)
}

#' @rdname YARF_offset
#' @export
print.YARF_offset = function(x, ...){
	cat("Ridge regression with a forest for its residuals\n")
	cat("training data n =", x$n, "with", length(x$linear$means), "columns in the regression, and", YARF_progress(x$forest, console_message = FALSE)$num_trees_completed, "trees\n")
	cat("penalty:", format(x$penalty, digits = 3), if (is.infinite(x$penalty)) "(there is no linear part, so this is a forest)", 
		switch(x$penalty_for, sum = "chosen for the sum", regression = "chosen for the regression alone", given = "as given"), "\n")
	if (is.null(x$y_oob)){
		cat("There are no out-of-bag errors, as calculate_oob_error = FALSE.\n")
		return(invisible(x))
	}
	cat("Out-of-bag errors, from what has not seen the ", if (length(x$clusters) > 0) "cluster of the ", "observation", if (x$num_oob_obs_missing > 0) paste0(" (", x$num_oob_obs_missing, " missing)"), ":\n", sep = "")
	corrected = function(error) if (!is.null(error)) paste0("(or ", signif(error, 4), " corrected for the choice of the penalty)")
	if (!is.null(x$y_oob_costs)){
		cat("  your cost, average:", round(x$y_oob_average_cost, 5), corrected(x$y_oob_average_cost_corrected), "\n")
	}
	cat("  R^2:", round(x$pseudo_rsq_oob, 5), "\n")
	cat("  RMSE:", round(x$rmse_oob, 3), corrected(x$rmse_oob_corrected), "\n")
	cat("  MAE:", round(x$mae_oob, 3), "\n")
	cat("  RMSE of the linear part alone:", round(x$rmse_linear_oob, 3), "\n")
	invisible(x)
}
