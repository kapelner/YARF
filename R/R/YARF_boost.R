#' One-step boosted forest
#'
#' Fits a forest for a regression, and then a second one whose responses are the out-of-bag residuals of the first. Its prediction is the sum of both (Ghosal and Hooker, 2020, who call this a one-step boosted forest). The
#' second forest learns what the first one gets wrong again and again: a forest draws predictions towards the mean, so it is too low where the response is high and too high where it is low.
#'
#' \bold{This lowers the bias and raises the variance.} It helps if the signal is strong and the noise is weak, and more so if there are few observations or large leaves. It hurts if there is much noise: the second forest then fits
#' noise only, and the predictions become worse than those of the first forest alone. \code{print()} shows the errors with and without the second forest, so look at them before you use the model. In
#' \code{benchmarking/boost_once}, on 7 usual data sets and 5 simulations, it was better than a forest with twice the trees on 5, by 9 to 51\% of the RMSE, all with a smooth signal and not much noise. It was worse on 2, by 2.5\% with much
#' noise and by 5\% without a signal. On the others, among them the three real data sets, no difference was seen.
#'
#' @section How the forests are fitted:
#' As in the paper (sections 2 and 5, algorithm 2):
#' \enumerate{
#'   \item The first forest is \code{YARF(X, y, ...)}.
#'   \item The residual of an observation is its response minus the mean of the trees that did not have it in their samples. With the residuals of all trees, which the paper also tries, less of the bias would be found (its appendix C.4).
#'     Observations without such a tree, or with a missing response, have no residual, so no tree of the second forest has them.
#'   \item The second forest is \code{YARF(X, residuals, ...)}, with samples of its own (variant II). The paper finds it slightly better than the same samples for both (variant I), which you get with
#'     \code{second = list(seed = )} and the \code{seed} of the first forest, or with \code{bootstrap_indices}.
#' }
#' The theory of the paper is for small samples without replacement (such as \code{replace = FALSE, sample_fraction = 0.2}). The defaults here are those of \code{\link{YARF}}, bootstrap samples, with which boosting did best in the paper.
#'
#' @section The out-of-bag error:
#' \bold{Adding the out-of-bag predictions of the two forests does not give an honest one.} A tree of the second forest that does not have an observation was still fitted to the residuals of its neighbors, and these come from trees that had
#' it. If its response is high by chance, the neighbors were predicted too high, so their residuals are too low, and so is the second forest at this place. The paper does not treat this. In our simulations, the RMSE
#' was then \emph{too large}, by 3 to 12\% with bootstrap samples. It is not known that this is always so.
#'
#' So \code{y_oob} comes from other fits: the observations are divided into \code{oob_folds} parts, and for each part \bold{both forests are fitted again without it}. They have the samples of the original trees, from which the
#' observations of the part are removed, and their responses are hidden, so no stage has seen them. This is a cross-validation, and it has its price and its limits:
#' \itemize{
#'   \item With 5 parts, it takes about 5 times as long as the two forests alone. \code{calculate_oob_error = FALSE} leaves it out. Then there are no errors and no intervals.
#'   \item The forests have a fifth fewer observations, so the error is a little too large: the RMSE by up to 7\% in our simulations, most with 200 observations and hardly any noise. More parts make this smaller.
#' }
#' \code{y_oob_first} and \code{rmse_oob_first} are the predictions of the first forest alone in the same fits, so the comparison is fair. \code{forests$first$rmse_oob} is the usual out-of-bag error of the first forest, which has all
#' observations. Do not use the errors of \code{forests$second}: its responses are residuals.
#'
#' With \code{clusters}, whole clusters are in the same part, and both forests have whole clusters in or out of bag.
#'
#' @section Intervals and standard errors:
#' \code{predict(interval = "oob")} adds quantiles of the errors above to the predictions, as for a forest: see \code{\link{predict.YARF}}. The intervals have the same width everywhere.
#'
#' There is no \code{se = TRUE}. The paper has an estimate of the variance (equation 3.8), for which the second forest must hardly depend on how the first one varies (its condition 1). We compared it with the true variance over new training
#' data, with 2000 trees and 100 or 400 observations. As it is in the paper, without a correction for the number of trees, it was between 0.7 and 4.7 times the true variance. With the corrections of
#' \code{\link{predict.YARF}}, which work for the first forest alone (1.0 to 1.3 times), it was 1.7 to 2.3 times too large for samples without replacement, for which the theory is. For bootstrap samples it was about right, but it was a third too
#' small for the first forest alone, so two errors cancel there, and we do not know when else they do. The standard error of the first
#' forest alone, \code{predict(model$forests$first, new_data, se = TRUE)}, is too small for the sum.
#'
#' @section Settings and functions of your own:
#' What is in \code{...} goes to both forests, and what is in \code{second} replaces it for the second one: \code{second = list(nodesize = 20)}. \code{NULL} means the default of \code{\link{YARF}}, so
#' \code{aggregation_script = code, second = list(aggregation_script = NULL)} gives only the first forest this function. Data belong to both forests, so \code{X}, \code{weights}, \code{clusters}, \code{Xother} and the like cannot be in \code{second}.
#'
#' All custom functions of \code{\link{YARF}} (the arguments that end in \code{_script}, see \code{\link{YARF_custom_functions}}) work in both forests. \bold{In the second one, the responses that they see are the residuals of the first}:
#' numbers around 0, about half of them negative. So a function that takes a logarithm or knows a range of the response is only for the first forest. The predictions are added, so each forest must predict
#' one number for an observation, after its \code{aggregation_script} if there is one, and the first one should be for the mean of the response. An \code{oob_cost_calculation_script} is for each forest by itself, and decides when it has converged,
#' not for the sum. For the fits without a part of the data, the functions are called again. Instead of the responses that are left out, they see the mean of the others.
#'
#' \code{split_rule = "poisson"} is for the first forest only, as residuals can be negative.
#'
#' @param X			The features, or a formula, as for \code{\link{YARF}}
#' @param y			The response: numbers. With a formula, the data.
#' @param ...			Other arguments of \code{\link{YARF}}, for both forests. \code{num_trees} is the number of trees of each of them. \code{wait = FALSE} is not possible, and \code{max_seconds} is the time for each forest, without the
#'					fits for the error, which build as many trees as there was time for
#' @param second		A list of arguments for the second forest only, which replace those in \code{...}. Its \code{seed} is that of the first forest plus 1, unless it is given here.
#' @param oob_folds		In how many parts the data are divided to get honest errors: see the section on the out-of-bag error
#' @param calculate_oob_error	\code{FALSE}: no errors, which saves most of the time
#'
#' @return				A list of the class \code{YARF_boosted_once}. It is not a YARF model, so functions for these do not take it, but they take its two forests:
#' \itemize{
#'   \item \code{forests}: the two YARF models, \code{first} and \code{second};
#'   \item \code{y_oob}: for each observation the prediction of the sum by forests that did not have it, and \code{y_oob_first} the same for the first forest alone;
#'   \item \code{rmse_oob}, \code{mae_oob} and \code{pseudo_rsq_oob}, and the same with \code{_first} at the end. With \code{weights}, they are weighted;
#'   \item \code{residuals}: \code{y - y_oob}; \code{num_oob_obs_missing}: how many observations with a response have no such prediction;
#'   \item \code{y}, \code{weights}, \code{clusters}, \code{oob_folds}, and \code{fold}, the part of each observation.
#' }
#'
#' To save it with \code{saveRDS()}, give \code{serialize = TRUE} or call \code{\link{YARF_serialize}} first, as for a forest. \code{\link{YARF_export}} cannot write it into one file, but it can write each of the forests.
#'
#' @references Ghosal, I. and Hooker, G. (2020). Boosting random forests to reduce bias; one-step boosted forest and its variance estimate. Journal of Computational and Graphical Statistics 30(2), 493-502,
#'   \doi{10.1080/10618600.2020.1820345}. The sections are those of \href{https://arxiv.org/abs/1803.08000}{arXiv:1803.08000}, version 3.
#' @seealso \code{\link{predict.YARF_boosted_once}}
#' @examples
#' set.seed(1)
#' X = data.frame(a = runif(200), b = runif(200), c = runif(200))
#' y = 10 * X$a + 5 * X$b + rnorm(200, sd = 0.3)
#' fit = YARF_boost_once(X, y, num_trees = 100, seed = 1, verbose = FALSE)
#' fit
#' new = data.frame(a = c(0.1, 0.9), b = c(0.1, 0.9), c = 0.5)
#' predict(fit, new)
#' predict(fit$forests$first, new) # drawn towards the mean
#' predict(fit, new, interval = "oob", level = 0.9)
#'
#' \donttest{
#' # larger leaves for the second forest
#' YARF_boost_once(X, y, num_trees = 100, second = list(nodesize = 20), seed = 1, verbose = FALSE)
#' }
#'
#' @author Adam Kapelner
#' @export
YARF_boost_once = function(X = NULL, y = NULL, ..., second = list(), oob_folds = 5, calculate_oob_error = TRUE){
	for_both = list(...)
	check_boosting_arguments(for_both, second)
	assertFlag(calculate_oob_error)
	if (!calculate_oob_error && !missing(oob_folds)){
		stop("'oob_folds' has no effect with 'calculate_oob_error = FALSE'.")
	}
	assertInt(oob_folds, lower = 2)
	response = if (!is.null(for_both$Xy) && is.null(y)) for_both$Xy[[length(for_both$Xy)]] else y
	if (is.factor(response) || is.character(response) || is.logical(response)){
		stop("A one-step boosted forest is for regressions only: a class has no residual that a second forest could predict. For a classification, use YARF().")
	}
	verbose = is.null(for_both$verbose) || isTRUE(for_both$verbose)
	
	of_first = c(list(X = X, y = y), for_both)
	first = fit_stage(of_first)
	if (first$pred_type != "regression"){
		stop("A one-step boosted forest is for regressions only, and this response is a factor.")
	}
	check_one_prediction(first, "first")
	residuals = first$y - first$y_oob
	never_out = sum(is.na(residuals) & !is.na(first$y))
	if (all(is.na(residuals))){
		stop("The first forest has no out-of-bag predictions, so there are no residuals for the second one. ", if (anyNA(first$y)) 
			"With missing responses, YARF() needs custom functions that can take them (see 'allow_missingness_in_y'). If you have none, leave these observations out." else "Give more trees, or smaller samples.")
	}
	if (never_out > 0){
		warning(never_out, " of ", sum(!is.na(first$y)), " observations are in the samples of all trees of the first forest, so they have no out-of-bag residual, and the second forest is fitted without them. More trees help.", call. = FALSE)
	}
	#the data as the first forest has them, without a formula
	of_second = for_both[setdiff(names(for_both), c("Xy", "data"))]
	of_second["seed"] = list(if (!is.null(for_both$seed)) next_seed(for_both$seed))
	of_second[names(second)] = second
	of_second$X = first$X
	of_second$allow_missingness_in_y = NULL #there are none
	second_forest = fit_stage(with_known_responses(of_second, residuals))
	check_one_prediction(second_forest, "second")
	second_forest["formula"] = list(first$formula) #so that it can predict the same new data
	second_forest["formula_predictors"] = list(first$formula_predictors)
	
	boosted = structure(list(forests = list(first = first, second = second_forest), y = first$y, weights = first$weights, clusters = first$clusters), class = "YARF_boosted_once")
	if (!calculate_oob_error){
		return(boosted)
	}
	if (verbose){
		cat("Fitting both forests", oob_folds, "times more, each time without a part of the data, for honest errors...")
	}
	boosted = c(boosted, errors_of_boosting(first, second_forest, of_first, of_second, oob_folds))
	if (verbose){
		cat("done.\n")
	}
	structure(boosted, class = "YARF_boosted_once")
}

##private: stops for arguments that YARF() does not have or that make no sense here
check_boosting_arguments = function(for_both, second){
	known = names(formals(YARF))
	if (length(for_both) > 0 && (is.null(names(for_both)) || any(names(for_both) == ""))){
		stop("All arguments after 'y' need their names.", call. = FALSE)
	}
	if (anyDuplicated(names(for_both))){
		stop("The argument '", names(for_both)[anyDuplicated(names(for_both))], "' is there twice.", call. = FALSE)
	}
	assertList(second)
	if (length(second) > 0 && (is.null(names(second)) || any(names(second) == "") || anyDuplicated(names(second)))){
		stop("'second' must be a list of arguments of YARF() with their names, each once.", call. = FALSE)
	}
	unknown = setdiff(c(names(for_both), names(second)), known)
	if (length(unknown) > 0){
		stop("YARF() has no argument ", paste0("'", unknown, "'", collapse = ", "), ".", call. = FALSE)
	}
	for_data = c("X", "y", "Xy", "Xother", "data", "allow_missingness_in_y", "weights", "clusters", "use_missing_data", "replace_missing_data_with_x_j_bar", "calculate_oob_error")
	wrong = intersect(names(second), for_data)
	if (length(wrong) > 0){
		stop("'", wrong[1], "' is the same for both forests, so it cannot be in 'second'.", call. = FALSE)
	}
	if (isFALSE(for_both$wait) || isFALSE(second$wait)){
		stop("'wait = FALSE' is not possible, as the second forest needs the first one to be complete.", call. = FALSE)
	}
	if (length(dependent <- time_arguments(c(for_both, second))) > 0){
		stop("The errors of a one-step boosted forest come from fits without a random part of the observations, whose neighbors in time would stay. So '", dependent[1], "' cannot be given. 'clusters' made of blocks can: see the section on time series in ?YARF.", call. = FALSE)
	}
	rule = if ("split_rule" %in% names(second)) second$split_rule else for_both$split_rule
	if (identical(rule, "poisson")){
		stop("split_rule = \"poisson\" is for responses that are not negative, and those of the second forest are residuals. Give it another one, such as second = list(split_rule = NULL).", call. = FALSE)
	}
	if (!is.null(for_both$class_weights) || !is.null(second$class_weights)){
		stop("'class_weights' are for a classification, and a one-step boosted forest is for regressions only.", call. = FALSE)
	}
}

##private: fun() with these arguments. The call has names instead of the data, so that errors can be read
eval_with = function(fun, arguments) eval(as.call(c(fun, lapply(stats::setNames(nm = names(arguments)), as.name))), list2env(arguments, parent = topenv()))

##private: YARF() with these arguments, when all its trees are there
fit_stage = function(arguments){
	mod = eval_with(quote(YARF), arguments)
	#convergence is judged by threads in the background
	if (isTRUE(arguments$fit_until_convergence)) YARF_wait(mod) else mod
}

##private: the arguments of a fit to the responses y in which no tree has the observations whose response is missing. Without functions of one's own, one of them would make the predictions of all its leaves missing
with_known_responses = function(arguments, y){
	unknown = which(is.na(y))
	arguments$y = replace(y, unknown, mean(y, na.rm = TRUE))
	if (length(unknown) == 0){
		return(arguments)
	}
	#the samples that would have been drawn, or that were given
	utils::capture.output(planned <- eval_with(quote(prepare_YARF), arguments))
	arguments = without_observations(arguments, planned, unknown)
	arguments$seed = planned$forest$settings$seed
	arguments
}

##private: the arguments with the samples of this model without these observations, instead of what draws samples
without_observations = function(arguments, mod, left_out, num_trees = mod$num_trees){
	keep = setdiff(seq_len(mod$n), left_out)
	without = function(samples, at_least_one) lapply(samples[seq_len(num_trees)], function(rows){
		rows = rows[!(rows %in% left_out)]
		if (length(rows) == 0 && at_least_one) keep[1] else rows
	})
	arguments[c("n_max_per_tree", "replace", "sample_fraction", "strata", "sample_sizes", "poisson_bootstrap")] = NULL
	arguments$bootstrap_indices = without(if (samples_are_drawn(mod)) drawn_samples(mod, num_trees) else mod$bootstrap_indices, TRUE)
	if (!is.null(mod$other_indices)){
		arguments$other_indices = without(mod$other_indices, FALSE)
	}
	arguments
}

##private: both forests must predict a number for each observation
check_one_prediction = function(mod, which){
	if (is.matrix(mod$y_oob)){
		stop("The predictions of the two forests are added, so each needs one number for an observation, but the ", which, " one predicts ", ncol(mod$y_oob), ". An 'aggregation_script' can make one of them.", call. = FALSE)
	}
}

##private: another seed for the second forest, or it would have the samples of the first
next_seed = function(seed) if (seed >= .Machine$integer.max) seed - 1 else seed + 1

##private: the errors of both forests together and of the first one, for observations that no stage has seen. of_first, of_second: the arguments of their fits
errors_of_boosting = function(first, second, of_first, of_second, num_folds){
	#in the order of the engine, whole clusters
	units = if (is.null(first$clusters)) seq_len(first$n) else first$clusters
	order = cpp_validation_order(first$n, first$forest$settings$seed, as.integer(first$clusters))
	in_order = unique(units[order])
	if (length(in_order) < num_folds){
		stop("There are only ", length(in_order), if (is.null(first$clusters)) " observations" else " clusters", " for 'oob_folds' = ", num_folds, " parts.", call. = FALSE)
	}
	fold = rep_len(seq_len(num_folds), length(in_order))[match(units, in_order)]
	
	of_first[c("Xy", "data")] = NULL
	of_first["X"] = list(first$X)
	of_first$num_trees = of_second$num_trees = NULL
	num_cores = as.integer(get("YARF_NUM_CORES", YARF_globals))
	y_oob = y_oob_first = rep(NA_real_, first$n)
	for (k in seq_len(num_folds)){
		left_out = which(fold == k)
		some = first$model_matrix_training_data[left_out, , drop = FALSE]
		storage.mode(some) = "double"
		again = refit_without(first, of_first, first$y, left_out)
		y_oob_first[left_out] = cpp_forest_predict(forest_pointer(again), some, num_cores)[, 1]
		residuals = first$y - again$y_oob
		again = refit_without(second, of_second, residuals, union(left_out, which(is.na(residuals))))
		y_oob[left_out] = y_oob_first[left_out] + cpp_forest_predict(forest_pointer(again), some, num_cores)[, 1]
	}
	y_oob[is.nan(y_oob)] = NA
	y_oob_first[is.nan(y_oob_first)] = NA
	weights = as.numeric(first$weights)
	errors = cpp_summarize_errors(first$y, y_oob, weights)
	if (errors$num_errors == 0){
		stop("There are no errors: all observations with a response are without a prediction by the forests that did not have them.", call. = FALSE)
	}
	of_first_alone = cpp_summarize_errors(first$y, y_oob_first, weights)
	list(y_oob = y_oob, residuals = replace(errors$residuals, is.nan(errors$residuals), NA), rmse_oob = errors$rmse, mae_oob = errors$mae, pseudo_rsq_oob = errors$pseudo_rsq, num_oob_obs_missing = errors$num_missing,
		y_oob_first = y_oob_first, rmse_oob_first = of_first_alone$rmse, mae_oob_first = of_first_alone$mae, pseudo_rsq_oob_first = of_first_alone$pseudo_rsq, oob_folds = as.integer(num_folds), fold = fold)
}

##private: the same forest with the same samples but for these observations, whose responses it does not know. y: the responses
refit_without = function(mod, arguments, y, left_out){
	arguments = without_observations(arguments, mod, left_out, mod$num_trees_completed)
	#what ends the fit early or tells something
	arguments[c("max_seconds", "fit_until_convergence", "convergence_script", "tolerance", "oob_cost_calculation_script", "serialize", "wait")] = NULL
	#No tree has the observations. A number and not NA, as custom functions may add up all responses, with weights that are 0 for these, and some split rules take no NA
	arguments$y = replace(y, left_out, mean(y[-left_out], na.rm = TRUE))
	arguments$num_trees = mod$num_trees_completed
	arguments$seed = mod$forest$settings$seed
	arguments$verbose = FALSE
	fit_stage(arguments)
}

#' Predict with a one-step boosted forest
#'
#' The sum of the predictions of the two forests of \code{\link{YARF_boost_once}}.
#'
#' With \code{interval = "oob"}, the quantiles of the errors \code{residuals} of the model are added to it, as in \code{\link{predict.YARF}} for a forest. These errors are from forests that had not seen the observation, so the
#' level holds for new observations on average, but not for each kind of them: the intervals are equally wide everywhere. The other interval, \code{"conformal"}, and standard errors do not exist for this model: see
#' \code{\link{YARF_boost_once}}.
#'
#' @param object		A model from \code{\link{YARF_boost_once}}
#' @param new_data		A data frame with the features, as for \code{\link{predict.YARF}}. For the training data, take \code{y_oob} of the model.
#' @param type			Only \code{"response"}
#' @param se			Standard errors are not available, so \code{TRUE} is an error
#' @param interval		\code{"oob"} for prediction intervals, or \code{"none"}
#' @param level			The share of new responses that the intervals should have in them
#' @param ...			Nothing: other arguments are an error
#' @return 				A number for each row, or with an interval a matrix with the columns \code{fit}, \code{lwr} and \code{upr}
#' @examples
#' # see ?YARF_boost_once
#' @author Adam Kapelner
#' @method predict YARF_boosted_once
#' @export
predict.YARF_boosted_once = function(object, new_data, type = "response", se = FALSE, interval = "none", level = 0.95, ...){
	check_no_other_arguments(match.call(expand.dots = FALSE)$...)
	assertDataFrame(new_data)
	if (!identical(type, "response")){
		stop("A one-step boosted forest only has type = \"response\". Its two forests, model$forests, have other types.")
	}
	assertFlag(se)
	if (se){
		stop("A one-step boosted forest has no standard errors: the estimate of its authors was wrong in our simulations, mostly too large, see ?YARF_boost_once. interval = \"oob\" gives prediction intervals.")
	}
	if (identical(interval, "conformal")){
		stop("interval = \"conformal\" needs the trees without each observation, and the second forest knows the responses from the residuals of the first. Take interval = \"oob\".")
	}
	assertChoice(interval, c("none", "oob"))
	if (interval == "none" && !missing(level)){
		stop("'level' has no effect without an 'interval'.")
	}
	if (interval == "oob"){
		assertNumber(level, lower = 0, upper = 1)
		if (level == 0 || level == 1){
			stop("'level' must be above 0 and below 1.")
		}
		if (is.null(object$y_oob)){
			stop("This model has no out-of-bag errors to make intervals from, as it was fitted with 'calculate_oob_error = FALSE'.")
		}
	}
	y_hats = predict(object$forests$first, new_data) + predict(object$forests$second, new_data)
	if (interval == "none"){
		return(y_hats)
	}
	errors = cpp_error_quantiles(object$y, object$y_oob, as.numeric(object$weights), as.integer(object$clusters), level)
	errors$values = cbind(y_hats, y_hats + errors$lower, y_hats + errors$upper)
	intervals_of_errors(errors, level, !is.null(object$clusters))
}

#' Print a one-step boosted forest
#'
#' Its size, and its errors next to those of the first forest alone. Both are for observations that the forests had not seen: see \code{\link{YARF_boost_once}}.
#'
#' @param x				A model from \code{\link{YARF_boost_once}}
#' @param ...			Not used
#' @return 				The model, invisibly
#' @author Adam Kapelner
#' @method print YARF_boosted_once
#' @export
print.YARF_boosted_once = function(x, ...){
	first = x$forests$first
	num_trees = function(mod) mod$num_trees_completed
	cat("YARF v", as.character(utils::packageVersion("YARF")), " one-step boosted forest for regression\n", sep = "")
	cat(num_trees(first), " trees, and ", num_trees(x$forests$second), " trees for their out-of-bag residuals; training data n = ", first$n, " and p = ", first$p, "\n", sep = "")
	if (is.null(x$y_oob)){
		cat("No errors were calculated (calculate_oob_error = FALSE).\n")
		return(invisible(x))
	}
	cat("Errors for observations that neither forest had seen, from fits without each of ", x$oob_folds, " parts of the data:\n", sep = "")
	print(data.frame("first forest alone" = signif(c(x$pseudo_rsq_oob_first, x$rmse_oob_first, x$mae_oob_first), 4), "both forests" = signif(c(x$pseudo_rsq_oob, x$rmse_oob, x$mae_oob), 4), 
		row.names = c("  R^2", "  RMSE", "  MAE"), check.names = FALSE))
	if (x$num_oob_obs_missing > 0){
		cat(x$num_oob_obs_missing, "observations have no such prediction and do not count.\n")
	}
	if (x$rmse_oob >= x$rmse_oob_first){
		cat("The second forest does not help here: better use the first one alone, $forests$first.\n")
	}
	invisible(x)
}
