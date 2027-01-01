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
YARF_boost_once = function(X = NULL, y = NULL, ..., second = list(), oob_folds = 5, calculate_oob_error = TRUE) as_combined(engine_function("boost", on_known_data(given())), given(), "YARF_boosted_once")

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
	no_others(...)
	of_combined("predict_boosted", object, given("object"))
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
	cat(of_combined("summary_boosted", x))
	invisible(x)
}
