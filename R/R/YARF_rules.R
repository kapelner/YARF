#' A short list of rules
#'
#' Replaces the forest by a few rules that a person can read, such as \emph{if size < 80 then 210 else 340}, and that are nearly the same for other samples of the same data: SIRUS (Bénard et al., 2021).
#'
#' There are four steps:
#' \enumerate{
#'   \item A forest of small trees is built with the settings of your model, whose splits are only at the quantiles of the variables. So the same splits come back in many trees, and for other samples of the data.
#'   \item Each node of a tree is a rule: the conditions on the way to it. The rules that are in more than a share \code{min_frequency} of the trees are kept.
#'   \item A rule that tells the same as more frequent ones together is left out.
#'   \item Each rule predicts the mean response of the observations for which it holds, or else that of the others. The prediction is a constant plus a weighted sum of the rules, by a ridge regression whose weights are not negative.
#' }
#'
#' If you do not give \code{min_frequency}, it is chosen by cross-validation: for 1, 2, ..., \code{max_rules} rules, the list is made without each fold in turn. The error on the fold is compared with the variance of the response (\emph{unexplained}), and \emph{stability} is how many rules two of these lists share on average. The choice is the one that is closest to
#' an unexplained variance of 0 and a stability of 0.9, as in the paper. The paper repeats this 10 times and takes the median; here it is done once. Change \code{seed} to see how much this matters.
#'
#' For a classification with two classes, the response is 1 for the second class and 0 for the first, so the predictions are probabilities. The paper has the plain mean of the rules for classes; here they have weights too. There are no rules for more classes.
#'
#' In simulations with 500 observations and 10 variables, lists of 10 to 21 rules on average explained 74\% to 86\% of the variance of the true means or probabilities for new data, the forest 81\% to 89\%, and a tree of the package rpart 63\% to 84\%. Between the folds, the lists shared 62\% to 71\% of their rules.
#'
#' @section Settings of the model:
#' The forest of the rules has the settings of the model for \code{mtry}, weights, limits, constraints and samples, but its own depth and number of trees. The means and weights of the rules use \code{weights} but not \code{class_weights}, which only have a say in the trees. The folds have whole \code{clusters}. Models with
#' \code{factors = "ordered"} are errors, as groups of levels are others in each tree, and so are given \code{bootstrap_indices} and custom functions, except for the aggregation and the out-of-bag cost, which play no role here. \code{monotone} holds for the trees, not for the sum of the rules.
#'
#' @param yarf_mod 		The YARF model object, for a regression or two classes
#' @param depth 			The most conditions of a rule, which is the depth of the trees: a depth of 2 is \code{max_depth = 3} in \code{\link{YARF}}, where the root counts. The default is 2.
#' @param num_quantiles 	Splits are at the 1/10, 2/10, ..., 9/10 quantiles by default, for which this is 10. A variable with fewer values than this can be split between any of them.
#' @param num_trees 		The number of trees. The more, the less the frequencies depend on chance. The default is 1000.
#' @param max_rules 		The most rules. The default is 25.
#' @param min_frequency 	The share of the trees in which a rule must be, from 0 to 1. The default, \code{NULL}, is for cross-validation.
#' @param num_folds 		The number of folds. The default is 10.
#' @param seed 			A seed for another forest and other folds. The default, \code{NULL}, is for the seed of the model.
#' @return 				A list of class \code{YARF_rules} with
#'   \itemize{
#'     \item \code{rules}: a data frame with a row for each, the most frequent first: \code{rule}, its text; \code{frequency}, the share of the trees; \code{weight}; \code{if_true} and \code{if_false}, the means; and \code{num_true}, for how many observations it holds;
#'     \item \code{constant}, which is added to the weighted sum;
#'     \item \code{min_frequency}, \code{penalty}, that of the ridge regression, and \code{tried}: a data frame with \code{min_frequency}, \code{num_rules}, \code{unexplained} and \code{stability} of the cross-validation, \code{NULL} without one;
#'     \item \code{conditions}, a data frame for \code{predict()}, and \code{yarf_mod}, the model.
#'   }
#'
#' @seealso \code{\link{predict.YARF_rules}}
#' @references Bénard, C., Biau, G., Da Veiga, S. and Scornet, E. (2021). Interpretable random forests via rule extraction. Proceedings of the 24th International Conference on Artificial Intelligence and Statistics,
#'   PMLR 130, 937-945, \href{https://arxiv.org/abs/2004.14841}{arXiv:2004.14841}.
#'
#' @examples
#' fit = YARF(iris[, 2:5], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' rules = YARF_rules(fit, num_trees = 300)
#' rules
#' predict(rules, iris[c(1, 60, 120), 2:5])
#'
#' @author Adam Kapelner
#' @export
YARF_rules = function(yarf_mod, depth = 2, num_quantiles = 10, num_trees = 1000, max_rules = 25, min_frequency = NULL, num_folds = 10, seed = NULL){
	assertClass(yarf_mod, "YARF")
	for (count in c("depth", "num_trees", "max_rules")) assertCount(get(count), positive = TRUE, .var.name = count)
	assertInt(num_quantiles, lower = 2)
	assertInt(num_folds, lower = 2)
	assertNumber(min_frequency, lower = 0, upper = 1, null.ok = TRUE)
	assertNumber(seed, finite = TRUE, null.ok = TRUE)
	if (yarf_mod$pred_type == "classification" && yarf_mod$num_y_levels != 2){
		stop("There are rules only for regressions and for classifications with two classes.")
	}
	if (isTRUE(yarf_mod$honest)){
		stop("The rules are chosen and estimated from the same observations, so they are not honest. Extract them from a forest with honest = FALSE.")
	}
	stop_if_in_time(yarf_mod, "Rules")
	if (!samples_are_drawn(yarf_mod) || !is.null(yarf_mod$other_indices)){
		stop("The 'bootstrap_indices' or 'other_indices' of this model were given or come from a file, so YARF cannot draw others.")
	}
	is_factor = vapply(training_columns(yarf_mod), function(column) !is.null(column$levels), NA)
	result = cpp_extract_rules(forest_pointer(yarf_mod), as.integer(depth), as.integer(num_quantiles), as.integer(num_trees), as.integer(max_rules), if (is.null(min_frequency)) NaN else min_frequency, as.integer(num_folds),
		is_factor[cpp_feature_columns(training_columns(yarf_mod))], if (is.null(seed)) yarf_mod$forest$settings$seed else floor(seed), as.integer(get("YARF_NUM_CORES", YARF_globals)))
	structure(list(rules = result$rules, constant = result$constant, min_frequency = result$min_frequency, penalty = result$penalty, tried = if (is.null(min_frequency)) result$tried, conditions = result$conditions,
		yarf_mod = yarf_mod), class = "YARF_rules")
}

#' Predict with a list of rules
#'
#' @param object 		The result of \code{\link{YARF_rules}}
#' @param new_data 	A data frame with the variables of the model. The default, \code{NULL}, is for the training data.
#' @param type 		\code{"response"} for the numbers of a regression, or the classes of a classification: the second one if its probability is at least 1/2. \code{"prob"} for the probability of the second class. \code{"rules"} for a logical matrix that says
#'   which rules hold for which observations.
#' @param ... 		Not used
#' @method predict YARF_rules
#' @return 			A vector, or a matrix for \code{type = "rules"}. As the predictions of a regression, probabilities are a weighted sum. They are cut off at 0 and 1.
#'
#' @author Adam Kapelner
#' @export
predict.YARF_rules = function(object, new_data = NULL, type = "response", ...){
	assertChoice(type, c("response", "prob", "rules"))
	mod = object$yarf_mod
	is_class = mod$pred_type == "classification"
	if (type == "prob" && !is_class){
		stop("There are probabilities only for classifications.")
	}
	X = pre_process_new_data(if (is.null(new_data)) mod$X else new_data, mod)
	result = cpp_predict_rules(object$rules, object$conditions, object$constant, X)
	if (type == "rules"){
		colnames(result$holds) = object$rules$rule
		return(result$holds)
	}
	if (!is_class){
		return(result$y_hat)
	}
	prob = pmin(1, pmax(0, result$y_hat))
	if (type == "prob") prob else factor(mod$y_levels[1 + (prob >= 0.5)], levels = mod$y_levels)
}

#' Print a list of rules
#'
#' @param x 			The result of \code{\link{YARF_rules}}
#' @param digits 	The number of significant digits
#' @param ... 		Not used
#' @method print YARF_rules
#' @return 			\code{x}, invisibly
#'
#' @author Adam Kapelner
#' @export
print.YARF_rules = function(x, digits = 3, ...){
	number = function(values) format(signif(values, digits), trim = TRUE)
	what = if (x$yarf_mod$pred_type == "classification") paste0("the probability of \"", x$yarf_mod$y_levels[2], "\"") else "the prediction"
	cat(nrow(x$rules), if (nrow(x$rules) == 1) " rule" else " rules", ": ", what, " is ", number(x$constant), " plus the sum of weight * value\n", sep = "")
	if (nrow(x$rules) > 0){
		print(data.frame(weight = number(x$rules$weight), rule = format(paste("if", x$rules$rule)), then = number(x$rules$if_true), `else` = number(x$rules$if_false), frequency = number(x$rules$frequency), check.names = FALSE), row.names = FALSE)
	}
	if (!is.null(x$tried)){
		chosen = x$tried[match(x$min_frequency, x$tried$min_frequency), ]
		if (!anyNA(chosen)) cat("cross-validation: ", number(100 * chosen$unexplained), "% of the variance unexplained, stability ", number(chosen$stability), "\n", sep = "")
	}
	invisible(x)
}
