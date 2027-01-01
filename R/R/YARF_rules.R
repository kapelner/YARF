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
	found = engine("rules", yarf_mod, given())
	found$rules = as_table(found$rules)
	structure(c(as_tables(found), list(yarf_mod = yarf_mod)), class = "YARF_rules")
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
	mod = object$yarf_mod
	engine("predict_rules", mod, list(rules = unclass(object)[setdiff(names(object), "yarf_mod")], new_data = features_from_formula(if (is.null(new_data)) mod$X else new_data, mod), type = type))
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
print.YARF_rules = function(x, digits = 3, ...) show_summary("summary_of_rules", x, nrow(x$rules), digits)
