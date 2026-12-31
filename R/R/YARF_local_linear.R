#' Local linear forests: a regression line at each new observation
#'
#' A forest predicts a weighted mean of the training responses, where an observation weighs more the more often it is in the same leaf as the new one. A mean draws a slope as a staircase, and is flat at the edges of the data. Here a ridge
#' regression with the same weights is fitted for each new observation, so that the prediction follows the slope around it (Friedberg, Tibshirani, Athey and Wager, 2020). Nothing is grown again: the function takes a model from \code{\link{YARF}}. For regressions only.
#'
#' @section When to use it:
#' If features have strong slopes that go on for a while, and several of them. In \code{benchmarking/local_linear}, on 7 simulated and 7 other data sets, the RMSE for new data was clearly lower than that of the forest on five, by 4 to 57\%, not clearly different on the other nine, and never clearly higher. More trees
#' did nothing of the kind. A smooth truth is not enough: for waves in three of ten features, the best penalty was always the infinite one, so nothing was gained. It gains most with \code{honest = TRUE} (up to 66\%), where leaves are larger.
#'
#' \bold{Try \code{\link{YARF_offset}} too.} One line for all observations was clearly better on six of the 14 data sets, and this method on one. Both report honest out-of-bag errors, so compare \code{rmse_oob}. This method is cheaper to fit, as it needs no other forest.
#'
#' With \code{stepwise = TRUE} it was clearly better than with all features on five data sets, by 1 to 10\%, and clearly worse on one, by 4\%, where the features that mattered had no line for all of the data. Try it if there are many features.
#'
#' @section Outside of the training data:
#' Close to the edge this is the purpose of the method. Further out, the slope at the edge goes on forever, \bold{and predictions can be wrong without a limit}, while a forest stays within the responses that it knows. So counts or prices can also be predicted to be below 0.
#' In the benchmark, the errors outside were up to 38\% lower than those of the forest where the truth went on, but for waves and an honest forest they were 27\% higher. The out-of-bag errors do not warn of it, as they are for observations like those of the training data, and neither do intervals: of those that
#' were meant to hold 90\%, some held 37\%.
#'
#' @section The regressions:
#' Let \eqn{\alpha_i}{alpha_i} be the weights for the new observation \eqn{x}, which add up to 1: the mean over the trees of the share that observation \eqn{i} has of the sample in the leaf of \eqn{x}. The prediction is the \eqn{m} that, together with the slopes \eqn{b}, has the smallest
#' \deqn{\sum_i \alpha_i (y_i - m - \sum_j (x_{ij} - x_j) b_j)^2 + penalty \sum_j (s_j b_j)^2,}{sum_i alpha_i (y_i - m - sum_j (x_ij - x_j) b_j)^2 + penalty * sum_j (s_j b_j)^2,}
#' equation 3 of the paper, except that \eqn{s_j}, the standard deviation of the feature in the training data, makes the units of the features irrelevant.
#' \itemize{
#'   \item \bold{The penalty}. A small one lets the slopes free, and an infinite one leaves no slope, so that the prediction is that of the forest. The default takes the one of nine, from 2^-10 to 16 and infinity, with the lowest out-of-bag error. So where slopes do not help, you mostly get the forest again.
#'   \item \bold{The features}. All numeric columns, also ordered factors, or those that you name. More features cost time and make the slopes less certain. With \code{stepwise = TRUE}, only those are kept that forward selection finds in one regression for all observations, by the criterion BIC. The paper
#'     takes the lasso for this. It cannot see a feature whose effect goes up and down. Factors are never in the regressions; they count for the weights.
#'   \item \bold{Missing values} of a feature among the training observations count as the weighted mean of the others. If it is missing in the new observation, its slope adds nothing.
#'   \item \bold{\code{weights}} of the observations count in the forest weights, as they do in the predictions of a forest, and in the errors.
#' }
#' The paper also has a rule for splits, by the residuals of a ridge regression in each node, so that trees leave alone what the regressions will find later. YARF does not have it: the splits are those of your model. Nor are there the standard errors of its section 4.2.
#'
#' @section The out-of-bag errors:
#' For each observation of the training data, the weights come only from the trees for which it is out of bag. These have neither the observation nor others of its cluster, so its response is not in its regression. With \code{stepwise = TRUE}, its features are chosen without the fifth of the data that has it.
#' What remains is that the same errors choose the penalty and judge it. \code{rmse_oob_corrected} takes this into account, as in \code{\link{YARF_offset}}: one half of the observations chooses and the other half judges.
#'
#' In simulations with 40 to 100 observations (\code{benchmarking/local_linear/honesty.R}), the mean squared error was 6\% too low to 2\% too high if the penalty was chosen, and right to 9\% too high after the correction. The out-of-bag \eqn{R^2}{R^2} of pure noise was below 0.
#'
#' About a third of the trees count for an observation out of bag, and all do for a new one. \code{predict(interval = "oob")} adds the quantiles of the errors to the prediction, as in \code{\link{predict.YARF}}. If you give a very small penalty with more features than observations,
#' the regressions out of bag, with fewer neighbors, are not like those for new data: the error was up to 14\% too low in the same simulations, for models that were useless.
#'
#' @section Time:
#' For each new observation, all training observations that share a leaf with it are looked at, m of them, and a system with the p features is solved: about \eqn{m p^2 / 2 + p^3 / 6} multiplications. The training data need as much for each observation, and the second part for each penalty. With 500 trees, this took 0.2 to 0.5
#' milliseconds for each new observation with 500 observations and 5 to 50 features, and 0.6 to 1.43 with 20000 observations, whose out-of-bag errors took 6 to 18 seconds of one processor. A forest alone needs 0.05 to 0.2.
#'
#' @section Custom functions:
#' All that decide how the trees grow work, in C++ and JavaScript, and so does \code{oob_cost_calculation_script}: it gets the predictions of the regressions, and chooses the penalty by its average. What a \code{node_assign_script}, a \code{leaf_predict_script} or an \code{aggregation_script} predicts has no
#' role, as the regressions take the place of it: there is a warning. The same is true for the responses that a \code{prepare_tree_script} gives to a tree, for \code{\link{YARF_shrink}} and for the medians of \code{split_rule = "absolute"}. A forest with \code{monotone} is an error, as the slopes would not keep to it.
#'
#' @section Which functions take such a model:
#' Only \code{predict()} and \code{print()}. It is not of class \code{YARF}, so that no function uses the forest and forgets the regressions, or the other way round: the others stop with an error. You can give them \code{model$forest}, and what they say is then about the forest alone. If you add trees or prune
#' them, call \code{YARF_local_linear} again with the new model. To save a model with \code{saveRDS()}, fit the forest with \code{serialize = TRUE} or call \code{YARF_serialize(model$forest)} first. \code{\link{YARF_export}} cannot write it.
#'
#' @param yarf_mod 		A complete model for a regression, from \code{\link{YARF}}. It does not change.
#' @param features 		The names of the numeric columns for the regressions. Default is \code{NULL} for all of them.
#' @param stepwise 		Choose among these features by forward selection? Default is \code{FALSE}.
#' @param penalty 		\code{"oob"} (the default) for the penalty with the lowest out-of-bag error, or a number from 1e-8. \code{Inf} is for no slopes.
#' @param object,x 		A model from \code{YARF_local_linear}
#' @param new_data 		A data frame with the new observations, as in \code{\link{predict.YARF}}
#' @param type 			\code{"response"} for the predictions, \code{"forest"} for those of the forest alone, or \code{"slopes"} for the slopes \eqn{b}: by how much the prediction rises around the observation if a feature rises by 1. They are shrunk by the penalty,
#' 						and those of features that go together share what they have in common.
#' @param interval 		\code{"oob"} for prediction intervals from the out-of-bag errors
#' @param level 		How often new responses should be in their intervals. Default is 0.95. Only with an \code{interval}.
#' @param ... 			Nothing else is known, and an error.
#'
#' @return \code{YARF_local_linear} returns a list of class \code{YARF_local_linear} with
#' \item{features}{the columns in the regressions}
#' \item{penalty, penalties}{the penalty, and a table with the out-of-bag errors of all that were tried: RMSE, or your average cost}
#' \item{forest}{the model that was given}
#' \item{y_oob, residuals}{the out-of-bag predictions, and \code{y} minus them}
#' \item{rmse_oob, mae_oob, pseudo_rsq_oob}{their errors, weighted if there are \code{weights}. \code{num_oob_obs_missing} observations have no out-of-bag prediction and do not count}
#' \item{rmse_oob_corrected, y_oob_average_cost_corrected}{the error, or your average cost, corrected for the choice of the penalty. Only if it was chosen}
#' \item{rmse_forest_oob}{the RMSE without slopes, to compare with}
#' \item{y_oob_costs, y_oob_average_cost, y_oob_median_cost, y_oob_total_cost}{your costs, if the forest has an \code{oob_cost_calculation_script}}
#' \item{y, n, weights, clusters, stepwise, num_nodes}{what it was made from}
#'
#' \code{predict} returns a vector; with an \code{interval} a matrix with the columns \code{fit}, \code{lwr} and \code{upr}; and for \code{type = "slopes"} a matrix with a column for each feature in the regressions.
#'
#' @references
#'   Friedberg, R., Tibshirani, J., Athey, S. and Wager, S. (2020). Local linear forests. Journal of Computational and Graphical Statistics 30(2), 503-517, \doi{10.1080/10618600.2020.1831930}. \href{https://arxiv.org/abs/1807.11408}{arXiv:1807.11408}.
#'
#' @seealso \code{\link{YARF_offset}}, which has one line for all observations; \code{\link{predict.YARF}}
#' @examples
#' set.seed(1)
#' x = data.frame(a = runif(300), b = runif(300))
#' y = 10 * sin(3 * x$a) + 5 * x$b + rnorm(300, sd = 0.5)
#' forest = YARF(x, y, num_trees = 200, seed = 1, verbose = FALSE)
#' fit = YARF_local_linear(forest)
#' fit
#'
#' # in the middle, and in a corner, where a forest is too high. The truth is 12.47 and 0
#' new = data.frame(a = c(0.5, 0), b = c(0.5, 0))
#' predict(fit, new)
#' predict(forest, new)
#' predict(fit, new, type = "slopes")
#' predict(fit, new, interval = "oob", level = 0.9)
#'
#' @author Adam Kapelner
#' @export
YARF_local_linear = function(yarf_mod, features = NULL, stepwise = FALSE, penalty = "oob"){
	assertClass(yarf_mod, "YARF")
	assertFlag(stepwise)
	if (yarf_mod$pred_type != "regression"){
		stop("YARF_local_linear() is for regressions only, and this model is a classification: classes have no slopes.", call. = FALSE)
	}
	if (is.character(penalty)){
		assertChoice(penalty, "oob")
	} else if (!testNumber(penalty, lower = 1e-8)){
		stop("'penalty' must be \"oob\" or a number of at least 1e-8, which may be Inf.", call. = FALSE)
	}
	trees = completed_trees(yarf_mod) #or an error
	if (length(yarf_mod$monotone) > 0){
		stop("The slopes of the local regressions do not keep to 'monotone', so a model with it cannot have them.", call. = FALSE)
	}
	warn_of_unused_predictions(yarf_mod)
	columns = columns_of_local_regressions(yarf_mod, features)

	num_cores = as.integer(get("YARF_NUM_CORES", YARF_globals))
	pointer = forest_pointer(yarf_mod)
	custom_cost = !is.null(yarf_mod$oob_cost_calculation_script)
	chosen = is.character(penalty)
	found = cpp_local_linear_fit(pointer, unname(columns), stepwise, if (chosen) NA_real_ else as.numeric(penalty), custom_cost, num_cores)
	
	y = as.numeric(yarf_mod$y)
	weights = as.numeric(yarf_mod$weights)
	errors = cpp_offset_errors(y, found$y_hat, weights)
	found$y_hat[is.nan(found$y_hat)] = NA
	local_linear = list(
		features = names(columns)[match(found$features, columns)],
		penalty = found$penalty,
		penalties = if (chosen) data.frame(penalty = found$penalties, error = found$errors),
		forest = yarf_mod,
		stepwise = stepwise,
		n = yarf_mod$n,
		y = y,
		weights = weights,
		clusters = as.integer(yarf_mod$clusters),
		num_nodes = count_nodes(yarf_mod),
		y_oob = found$y_hat,
		residuals = y - found$y_hat,
		num_oob_obs_missing = errors$num_missing,
		pseudo_rsq_oob = errors$r_squared,
		rmse_oob = errors$rmse,
		mae_oob = errors$mae,
		rmse_forest_oob = cpp_offset_errors(y, found$y_hat_mean, weights)$rmse
	)
	if (custom_cost){
		costs = cpp_offset_costs(pointer, y, local_linear$y_oob)
		local_linear$y_oob_costs = costs$costs
		local_linear$y_oob_total_cost = costs$total
		local_linear$y_oob_average_cost = costs$average
		local_linear$y_oob_median_cost = costs$median
	}
	#the same observations chose the penalty and judge it
	if (chosen){
		if (custom_cost){
			local_linear$y_oob_average_cost_corrected = costs$average + found$optimism
		} else {
			local_linear$rmse_oob_corrected = sqrt(errors$rmse^2 + found$optimism)
		}
	}
	structure(local_linear, class = "YARF_local_linear")
}

##private: the numbers of the features (from 1) of these columns of the data, ascending and with the names of the columns
columns_of_local_regressions = function(yarf_mod, features){
	training = training_columns(yarf_mod)
	names = vapply(training, `[[`, character(1), "name")
	numeric = vapply(training, function(column) is.null(column$levels) || column$ordered, logical(1))
	if (is.null(features)){
		if (!any(numeric)){
			stop("No column is numeric, so there is nothing that a slope could be for.", call. = FALSE)
		}
		features = names[numeric]
	} else {
		assertCharacter(features, any.missing = FALSE, min.len = 1, unique = TRUE)
		unknown = setdiff(features, names)
		if (length(unknown) > 0){
			stop("The model has no column ", paste0("'", unknown, "'", collapse = ", "), " for the local regressions.", call. = FALSE)
		}
		factors = intersect(features, names[!numeric])
		if (length(factors) > 0){
			stop("The local regressions are for numeric columns only, and not for the factor(s) ", paste0("'", factors, "'", collapse = ", "), ".", call. = FALSE)
		}
	}
	at = sort(match(features, names))
	#a numeric column is one feature, unless it was dropped
	numbers = stats::setNames(match(at, cpp_feature_columns(training)), names[at])
	numbers[!is.na(numbers)]
}

##private: a warning if the forest predicts by something that plays no role for its weights
warn_of_unused_predictions = function(yarf_mod){
	scripts = names(Filter(Negate(is.null), yarf_mod$forest$scripts))
	unused = c(vapply(custom_function_specs()[intersect(c("node_assign", "leaf_predict", "aggregation"), scripts)], function(spec) paste("what your", spec$arg, "predicts"), character(1)),
		if ("prepare_tree" %in% scripts) "the responses that your prepare_tree_script may give to trees",
		if (or_zero(yarf_mod$forest$settings$shrink_lambda) > 0) "the shrinkage of YARF_shrink()", if (identical(yarf_mod$split_rule, "absolute")) "the medians of split_rule = \"absolute\"")
	if (length(unused) > 0){
		warning("The local regressions use the responses themselves, with the weights that the trees give to them. They do not use ", paste(unused, collapse = " and "), ".", call. = FALSE)
	}
}

##private: how many nodes all completed trees have together
count_nodes = function(yarf_mod) sum(cpp_forest_tree_sizes(forest_pointer(yarf_mod))$num_nodes, na.rm = TRUE)

#' @rdname YARF_local_linear
#' @export
predict.YARF_local_linear = function(object, new_data, type = "response", interval = "none", level = 0.95, ...){
	others = names(match.call(expand.dots = FALSE)$...)
	if (...length() > 0){
		stop("predict() for a YARF_local_linear model does not know ", if (any(others != "")) paste0("the argument(s) ", paste0("'", others[others != ""], "'", collapse = ", ")) else "an argument without a name", ".",
			if ("newdata" %in% others) " The data are 'new_data'.", if ("se" %in% others) " There are no standard errors for local regressions.", " See ?YARF_local_linear.", call. = FALSE)
	}
	assertClass(object, "YARF_local_linear")
	assertDataFrame(new_data)
	assertChoice(type, c("response", "forest", "slopes"))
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
		if (!is.null(object$forest$forest$scripts$prepare_tree)){
			stop("There are no intervals from out-of-bag errors with a 'prepare_tree_script', which can make trees depend on each other, so that a tree without an observation still knows its response.", call. = FALSE)
		}
	}
	if (type == "forest"){
		return(predict(object$forest, new_data))
	}
	if (count_nodes(object$forest) != object$num_nodes){
		stop("The trees of the forest were changed after YARF_local_linear(), so the penalty and the out-of-bag errors are not theirs. Call it again.", call. = FALSE)
	}
	new_data = prepare_new_data(object$forest, new_data)
	storage.mode(new_data) = "double"
	numbers = columns_of_local_regressions(object$forest, if (length(object$features) > 0) object$features)
	if (length(object$features) == 0){
		numbers = numbers[0]
	}
	found = cpp_local_linear_predict(forest_pointer(object$forest), new_data, unname(numbers), object$penalty, as.integer(get("YARF_NUM_CORES", YARF_globals)))
	if (type == "slopes"){
		found$slopes[is.nan(found$slopes)] = NA
		dimnames(found$slopes) = list(NULL, object$features)
		return(found$slopes)
	}
	if (interval == "none"){
		found$y_hat[is.nan(found$y_hat)] = NA
		return(found$y_hat)
	}
	intervals_of_errors(cpp_offset_intervals(found$y_hat, object$y, object$y_oob, object$weights, object$clusters, level), level, length(object$clusters) > 0)
}

#' @rdname YARF_local_linear
#' @export
print.YARF_local_linear = function(x, ...){
	cat("Local linear forest: a ridge regression for each prediction, with the weights of a forest\n")
	cat("training data n =", x$n, "with", length(x$features), "features in the regressions", if (x$stepwise) "(chosen by forward selection)", "and", YARF_progress(x$forest, console_message = FALSE)$num_trees_completed, "trees\n")
	cat("penalty:", format(x$penalty, digits = 3), if (is.infinite(x$penalty)) "(there are no slopes, so this is a forest)", if (is.null(x$penalties)) "as given" else "chosen by the out-of-bag error", "\n")
	cat("Out-of-bag errors", if (x$num_oob_obs_missing > 0) paste0(" (", x$num_oob_obs_missing, " missing)"), ":\n", sep = "")
	corrected = function(error) if (!is.null(error)) paste0("(or ", signif(error, 4), " corrected for the choice of the penalty)")
	if (!is.null(x$y_oob_costs)){
		cat("  your cost, average:", round(x$y_oob_average_cost, 5), corrected(x$y_oob_average_cost_corrected), "\n")
	}
	cat("  R^2:", round(x$pseudo_rsq_oob, 5), "\n")
	cat("  RMSE:", round(x$rmse_oob, 3), corrected(x$rmse_oob_corrected), "\n")
	cat("  MAE:", round(x$mae_oob, 3), "\n")
	cat("  RMSE without slopes, as in a forest:", round(x$rmse_forest_oob, 3), "\n")
	invisible(x)
}
