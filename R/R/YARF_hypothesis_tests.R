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
	method = match.arg(method)
	show_test(engine("importance_test", yarf_mod, given()), plot)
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
	arguments = given("model_fit")
	if (!is.null(model_fit)) arguments$fitted = as.numeric(predict(model_fit, X))
	show_test(engine_function("model_fit_test", arguments), plot)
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
	pointer = engine_model("duplicate", list(X = X, y = y), list(yarf_mod))
	copy = as_yarf(pointer, if (is.null(X)) yarf_mod$X else X, yarf_mod[c("formula", "formula_predictors")])
	copy["formula_predictors"] = list(yarf_mod$formula_predictors)
	YARF_update_with_oob_results(copy, copy$oob_cost_calculation_script)
}
