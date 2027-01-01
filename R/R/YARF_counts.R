#' Two forests for counts with many zeros, and one for counts with exposures
#'
#' Counts often have more zeros than a Poisson distribution allows: most customers have no claim, most patients no visit. Here one forest predicts whether the count is zero, a second one how large the counts above zero are, and both are put
#' together (Mathlouthi, Larocque and Fredette, 2019). With \code{zero_forest = FALSE} it is a single forest, whose splits have the lowest Poisson deviance. Both take exposures, such as the time that somebody was observed, and report the
#' Poisson deviance out of bag.
#'
#' @section When to use it:
#' \bold{Two forests are for the probabilities, not for the mean.} In \code{benchmarking/counts}, on 9 simulations and 5 other data sets, the mean count was predicted nearly as well by a single Poisson forest: with the usual settings, two had a deviance that was at most 2\% lower, and no difference was more than chance. But with too many zeros, the error of the
#' probability of zero was 34 to 68\% lower with two forests, and the log score better. \bold{Without too many zeros they are worse}: the error of the probability of zero was 57 to 122\% higher. So fit both and compare \code{log_score_oob}, which told rightly which one is better for new data in nearly all cases.
#' Where the truth was a simple formula, a hurdle regression, as in the package pscl, was better than both. Larger leaves (\code{nodesize}) help with much noise.
#'
#' @section The model:
#' It is a zero-altered Poisson distribution, also called a hurdle model. The count is 0 with the probability \eqn{\theta(x)}{theta(x)}, and if it is not, it has a Poisson distribution with the parameter \eqn{\lambda(x)}{lambda(x)} without its zeros. So its mean is
#' \deqn{(1 - \theta) \lambda / (1 - e^{-\lambda}).}{(1 - theta) lambda / (1 - exp(-lambda)).}
#' \itemize{
#'   \item \bold{Zero or not}: a classification forest with the classes \code{zero} and \code{positive}, whose probability is \eqn{\theta}{theta}.
#'   \item \bold{The counts above zero}: a regression forest for these observations only, with \code{split_rule = "poisson"}. The mean of a Poisson distribution without its zeros is larger than \eqn{\lambda}{lambda}. So \eqn{\lambda}{lambda} is
#'     the one whose mean \eqn{\lambda / (1 - e^{-\lambda})}{lambda / (1 - exp(-lambda))} is that of the counts in the leaves, which is the estimate with the largest likelihood (equation 12 of the working paper).
#' }
#' The method is the same if the zeros are of two kinds, those of the Poisson distribution and others that are always zero (a zero-inflated distribution): \code{predict(type = "excess")} gives the probability of the latter. This is section 4 of the paper.
#'
#' @section Differences from the paper:
#' Read was the working paper G-2015-77 of the authors, not the version in the journal.
#' \itemize{
#'   \item The paper chooses the splits of the second forest by the likelihood of the Poisson distribution without zeros. Here they have the lowest usual Poisson deviance, which is much faster. In \code{benchmarking/counts}, this changed the deviance by 0.2\% at most.
#'   \item The paper takes \eqn{\lambda}{lambda} in each tree and averages these. Here the counts are averaged first, and then there is one \eqn{\lambda}{lambda}. So the mean count is that of the forest. In a small leaf in which all counts are 1,
#'     \eqn{\lambda}{lambda} is 0, which draws the mean of the trees down. In the benchmark, the way of the paper was a little better in 2 of 7 simulations, by 0.7\% of the deviance, and else the same.
#'   \item The paper has no exposures, and its second part, for rates that change with time, is not here.
#' }
#'
#' @section Exposures:
#' With an \code{exposure} \eqn{e}, the parameter of the Poisson distribution is \eqn{e \lambda(x)}{e lambda(x)}.
#' \itemize{
#'   \item \bold{A single forest} is fitted to the rates \code{y / exposure} with the weights \code{exposure} (times yours). Its splits then have the lowest Poisson deviance of the counts, and a leaf predicts the sum of its counts divided by the sum of its exposures.
#'   \item \bold{Of two forests}, the second one is grown in the same way. But its rates are too high for small exposures, as every count is at least 1. So \eqn{\lambda}{lambda} is the one with the largest likelihood of all counts above zero, each with its exposure and with its weight in
#'     the forest, as in quantile regression forests. The first forest gets the exposure as one more feature, named \code{exposure}, as nothing says how the probability of zero depends on it. So twice the exposure does not mean twice the predicted count.
#' }
#'
#' @section The out-of-bag errors:
#' Each forest predicts an observation with the trees that do not have it, nor anything of its cluster. Trees of the second forest never have an observation with a count of 0, so for these all of its trees count, or with \code{clusters} those
#' without the others of the cluster. The two forests are fitted apart, so this is all that is needed.
#' \itemize{
#'   \item \code{deviance_oob} is the mean Poisson deviance \eqn{2 (y \log(y / \mu) - (y - \mu))}{2 (y log(y / mu) - (y - mu))}. It judges the mean \eqn{\mu}{mu} only. \code{deviance_explained_oob} is 1 minus its ratio to that of a constant rate.
#'   \item \code{log_score_oob} is the mean of \eqn{-\log}{-log} of the probability that the model gave to the count. It judges the whole distribution, also the probability of zero.
#' }
#' Both can be compared between two forests and one. Lower is better. If a model says that a count cannot be, such as a count of 2 where all trees predict 0, both would be infinite. Its probability then counts as 2.2e-16, and \code{num_impossible_oob} is how often this
#' happened. Larger leaves (\code{nodesize}) prevent it.
#'
#' @section Custom functions:
#' All arguments of \code{\link{YARF}} whose names end in \code{_script} work, in C++ and JavaScript, for each forest apart: give those in \code{zero} or \code{counts}, as the forests have other responses. The first one sees the classes 1 (zero) and 2 (positive), the second one the
#' counts above zero, and only these observations. \bold{With exposures, the second forest or the single one sees the rates \code{y / exposure}}, and \code{node.weights()} are the exposures times your weights. With your own costs, the usual \code{split_rule} is not set. An
#' \code{oob_cost_calculation_script} is for the out-of-bag errors of its own forest. Errors, as they would have no effect:
#' \itemize{
#'   \item In \code{zero}: \code{node_assign_script}, \code{leaf_predict_script} and \code{aggregation_script}. The probability of zero is the share of zeros in the leaves.
#'   \item In \code{counts}, with exposures: the same three, as \eqn{\lambda}{lambda} is then estimated from the observations in the leaves, and \code{prepare_tree_script}, which can change responses. Without exposures they work, and must predict mean counts above zero.
#' }
#'
#' @section Which functions take such a model:
#' Only \code{predict()} and \code{print()}. It is not of class \code{YARF}, so functions for forests stop with an error. Give them one of its \code{forests}, which are usual models: \code{YARF_importance(fit$forests$zero)} says what decides about zero or not. If you change a forest, the errors of the whole model are no longer right.
#' To save a model with \code{saveRDS()}, fit it with \code{serialize = TRUE} or call \code{\link{YARF_serialize}} for each of the \code{forests} first. \code{\link{YARF_export}} can only write the single forests.
#'
#' @param X 			A data frame with the features, or a formula, as in \code{\link{YARF}}. The exposure does not belong to them.
#' @param y 			The counts: whole numbers, at least 0, none missing. For a formula: the data frame
#' @param data 			For a formula: the data frame that has its variables
#' @param exposure 		A positive number for each observation, such as the time or the area in which was counted. \code{NULL} if all are the same.
#' @param zero_forest 	\code{FALSE} for a single forest with the Poisson deviance
#' @param zero,counts 	Lists of arguments of \code{\link{YARF}} for the first and for the second forest only, which replace those in \code{...}: \code{counts = list(nodesize = 20)}. Only with two forests
#' @param seed 			The seed, as in \code{\link{YARF}}. The second forest gets the next number.
#' @param verbose 		Say what is being done? Default is \code{TRUE}.
#' @param ... 			For \code{YARF_counts}: other arguments of \code{\link{YARF}} for both forests, such as \code{num_trees}, \code{nodesize}, \code{weights}, \code{clusters} or \code{honest}. The second forest gets what belongs to its observations. \code{class_weights} belong into \code{zero}, where they
#' 						change the trees but not the meaning of the probabilities. \code{monotone} holds for the predicted mean, too: up to rounding, it rises if the probability of zero falls and the counts above zero rise. With an exposure it is only possible for a single forest, or in \code{zero}. Errors: \code{Xy},
#' 						\code{wait = FALSE}, \code{use_missing_data = FALSE}, and with two forests \code{bootstrap_indices} and \code{other_indices}, except in \code{zero}, and \code{blocks} and \code{oob_gap}. For the methods: nothing else is known, and an error.
#' @param object,x 		A model from \code{YARF_counts}
#' @param new_data 		A data frame with the features of new observations, as in \code{\link{predict.YARF}}. For the training data, take \code{y_oob} of the model.
#' @param type 			\code{"response"} for the mean count, \code{"zero"} for the probability of zero, \code{"rate"} for \eqn{\lambda}{lambda}, the parameter of the Poisson distribution for an exposure of 1, and with two forests \code{"excess"} for the probability of a zero
#' 						that is not from the Poisson distribution
#'
#' @return \code{YARF_counts} returns a list of class \code{YARF_counts} with
#' \item{forests}{the \code{\link{YARF}} models: \code{zero} and \code{counts}, or \code{poisson} for a single one}
#' \item{y_oob, residuals}{the out-of-bag mean counts, and \code{y} minus them}
#' \item{zero_oob, rate_oob}{the out-of-bag probabilities of zero, and \eqn{\lambda}{lambda}}
#' \item{deviance_oob, deviance_explained_oob, log_score_oob, num_impossible_oob}{see above}
#' \item{rmse_oob, mae_oob, pseudo_rsq_oob}{the errors as in \code{\link{YARF}}. All are weighted if there are \code{weights}}
#' \item{num_oob_obs_missing}{how many observations have no out-of-bag prediction, and do not count}
#' \item{y, exposure, weights, clusters, zero_forest}{what it was made from. With \code{calculate_oob_error = FALSE} there is nothing out of bag}
#'
#' \code{predict} returns a number for each row.
#'
#' @references
#'   Mathlouthi, W., Larocque, D. and Fredette, M. (2019). Random forests for homogeneous and non-homogeneous Poisson processes with excess zeros. Statistical Methods in Medical Research 29(8), 2217-2237, \doi{10.1177/0962280219888741}.
#'   Working paper: \href{https://www.gerad.ca/papers/G-2015-77.pdf}{Les Cahiers du GERAD G-2015-77}.
#'
#' @seealso \code{\link{YARF}} with \code{split_rule = "poisson"}
#' @examples
#' set.seed(1)
#' x = data.frame(a = runif(300), b = runif(300))
#' # a: many zeros, b: larger counts
#' visits = ifelse(runif(300) < 0.7 * x$a, 0, rpois(300, 1 + 4 * x$b))
#' fit = YARF_counts(x, visits, num_trees = 100, nodesize = 10, seed = 1, verbose = FALSE)
#' fit
#' new = data.frame(a = c(0.1, 0.9), b = 0.5)
#' predict(fit, new)
#' predict(fit, new, type = "zero")
#'
#' # is it better than a single forest?
#' single = YARF_counts(x, visits, zero_forest = FALSE, num_trees = 100, nodesize = 10, seed = 1,
#'   verbose = FALSE)
#' c(two = fit$log_score_oob, one = single$log_score_oob)
#'
#' # observed for 1 to 12 months
#' months = sample(12, 300, replace = TRUE)
#' claims = rpois(300, months * 0.2 * (1 + x$a))
#' fit = YARF_counts(x, claims, exposure = months, zero_forest = FALSE, num_trees = 100,
#'   nodesize = 10, seed = 1, verbose = FALSE)
#' predict(fit, new, exposure = 12)
#'
#' @author Adam Kapelner
#' @export
YARF_counts = function(X, y = NULL, data = NULL, exposure = NULL, zero_forest = TRUE, zero = list(), counts = list(), seed = NULL, verbose = TRUE, ...){
	from_formula = without_formula(given())
	arguments = from_formula$arguments
	found = engine_function("counts", arguments)
	results = found$results
	X = arguments$X
	X_of = if (length(found$models) == 1) list(poisson = X) else list(zero = X, counts = X[results$y > 0, , drop = FALSE])
	if (!is.null(X_of$zero)) X_of$zero$exposure = results$exposure
	#the forests do not know the formula, as the exposure is a feature of the first one only
	structure(c(list(forests = Map(as_yarf, stats::setNames(found$models, names(X_of)), X_of)), results, list(formula = from_formula$formula, formula_predictors = from_formula$predictors)), class = "YARF_counts")
}

#' @rdname YARF_counts
#' @export
predict.YARF_counts = function(object, new_data, type = "response", exposure = NULL, ...){
	no_others(...)
	arguments = given("object")
	if (!is.null(object$formula)){
		like = object$forests[[1]]
		like$X = like$X[object$features]
		like[c("formula", "formula_predictors")] = object[c("formula", "formula_predictors")]
		arguments$new_data = features_from_formula(arguments$new_data, like)
	}
	of_combined("predict_counts", object, arguments)
}

#' @rdname YARF_counts
#' @export
print.YARF_counts = function(x, ...){
	cat(of_combined("summary_counts", x))
	invisible(x)
}
