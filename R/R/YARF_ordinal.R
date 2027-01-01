#' A forest for ordered classes
#'
#' For a response whose classes have an order but no distances, such as "bad", "fair" and "good". Each class gets a number, its score, and a regression forest is fitted to the scores. Its prediction is cut into classes again. So a mistake by one class
#' counts less than one by three classes, which a classification with \code{\link{YARF}} does not know.
#'
#' @section When to use it:
#' If mistakes by several classes are worse than mistakes by one. In \code{benchmarking/ordered_classes}, the quadratic kappa for new data was higher than that of a classification with as many trees on nine of twelve data sets, by 0.03 to 0.43, and not clearly different on the others, among them pure noise. The ranked probability score was better on seven and worse
#' on three. \bold{If only the share of right classes counts, a classification does as well}: \code{classes = "median"} had more of them on three and fewer on three. And \bold{each measure has its price}: cuts for the quadratic kappa predict the outer classes more often, so there were more wrong classes than with \code{"median"} on most data sets. For the quality of wine,
#' 63\% instead of 69\% were right, for a kappa of 0.66 instead of 0.64. So choose the \code{measure} that fits what mistakes cost. If the order of the classes has no meaning, the forest is worse than a classification in most measures.
#'
#' @section From the prediction to a class:
#' The predictions of a forest are averages, so they are \bold{too close to the middle}: the lowest and the highest class are seldom predicted if the predictions are only rounded. \code{classes} says what is done instead:
#' \itemize{
#'   \item \code{"cuts"} (the default) cuts the prediction where \code{measure} is best for the out-of-bag predictions. These cuts are found exactly, not by trying some. A class can be left out if this is better, as is often the case for a rare one with \code{"mae"} and \code{"accuracy"}.
#'   \item \code{"median"} predicts the class in which the probabilities of the classes, added up from the lowest, reach one half. This class has the lowest expected distance. The scores then matter for the splits of the trees only, and nothing is chosen. In the benchmark, \code{"cuts"} with \code{measure = "mae"} had a lower mean distance on six data sets, but a higher one on three: the quality of wine, the prices of cars, and classes whose order had no meaning.
#'   \item \code{"middle"} cuts in the middle between the scores. With the scores 1, 2, 3, ... this is rounding.
#' }
#'
#' @section The measures:
#' They are means over the observations, with their \code{weights}, and \code{d} is the distance of the predicted from the actual class in classes.
#' \itemize{
#'   \item \code{"kappa_quadratic"} and \code{"kappa_linear"}: Cohen's weighted kappa, 1 minus the mean of \eqn{d^2}{d^2} or \eqn{d}{d}, divided by what it would be if the predictions had nothing to do with the classes. 1 is perfect, and 0 no better than chance.
#'   \item \code{"mae"}: the mean of \eqn{d}{d}. Lower is better.
#'   \item \code{"accuracy"}: the share of right classes. The order plays no role.
#'   \item \code{"youden"}: for each class, the share of its observations that are found plus the share of the others that are not called so, minus 1. The mean over the classes, so that small ones count as much as large ones. The default of Hornung (2020).
#'   \item \code{"rps"}: the ranked probability score, for probabilities. The sum over the classes k of the squared difference between \eqn{P(y \le k)}{P(y <= k)} and 1 if the actual class is at most k, or 0 if not. Lower is better. It is for the probabilities, which no cut changes. Cuts for it are those for \code{"mae"}.
#' }
#' All of them are in \code{measures_oob}, whichever was asked for.
#'
#' @section The scores:
#' \code{"ranks"} are the numbers 1, 2, 3, ... of the levels. Or give numbers of your own, if you know how far apart the classes are. They decide where the trees split, and little else, as the cuts are chosen for them.
#'
#' Ordinal forests (Hornung, 2020) search for the scores, by many small forests. This is not offered, as it was tried and did not help: in \code{benchmarking/ordered_classes}, such scores were not clearly better for the quadratic kappa than 1, 2, 3, ... on any of twelve data sets when both had their best cuts, and took about 20 times as long.
#'
#' @section The out-of-bag errors:
#' The cuts are chosen with the out-of-bag predictions, so the same predictions would make them look better than they are. Therefore the observations are divided into \code{folds} parts, and \code{y_oob} has for each part the classes from cuts that were chosen without it. \code{measures_oob} comes from these classes, and
#' \code{measures_oob_uncorrected} shows how much better it looks without this care. Whole \code{clusters} or \code{blocks} are out of bag, and in the same part. With \code{"median"} and \code{"middle"} nothing is chosen, so nothing has to be corrected.
#' For responses that are pure noise, the mean out-of-bag kappa is not above 0, while the uncorrected one is.
#'
#' With a \code{prepare_tree_script} that makes trees learn from each other, no error is honest, as a tree without an observation can know its response from the others.
#'
#' @section Probabilities:
#' \code{predict(type = "prob")} gives the mean over the trees of the shares of the classes in the leaf, as for a classification, but from trees that know the order. \code{type = "cumulative"} adds them up: \eqn{P(y \le k)}{P(y <= k)}, which never falls in k.
#'
#' @section Special cases:
#' \itemize{
#'   \item \bold{Classes without observations} (or only with weight 0) are never predicted and have the probability 0 and no score. They count as steps between the others: levels 1, 2, 3 without observations of 2 have the scores 1 and 3. Use \code{\link{droplevels}} if this is not what you want.
#'   \item \bold{Two classes} work, but all distances are the same then, so \code{\link{YARF}} does as well, and has more to offer: \code{\link{YARF_threshold}}, \code{\link{YARF_calibrate}}.
#'   \item \bold{Missing responses} need \code{allow_missingness_in_y} and custom functions, as in \code{\link{YARF}}. They do not count in any measure.
#'   \item \bold{\code{monotone}} holds for the scores, and so for the classes that they are cut into, but not for the probabilities. With \code{"median"} it is an error.
#' }
#'
#' @section Custom functions:
#' All of them work, in C++ and JavaScript. \bold{They see the scores as numbers}: the numbers of the levels, or those that you gave. The forest must predict one number for each observation in the end. The exception is \code{oob_cost_calculation_script}: it gets the numbers 1, 2, 3, ... of the
#' actual and of the predicted class, and its average is in the result, but it chooses nothing. Probabilities do not use \code{node_assign_script}, \code{leaf_predict_script} and \code{aggregation_script}, so these are errors with \code{classes = "median"}.
#'
#' @section Differences from the papers:
#' Regression trees for the scores 1, 2, 3, ... are the forests that Janitza, Tutz and Boulesteix (2016) study, with conditional inference trees, and that Hornung (2020) calls naive. Neither chooses cuts. Hornung lets the trees vote, which had a lower quadratic kappa than cuts on most data sets of the benchmark. The importance that is made for ordered classes (Janitza, Tutz and Boulesteix, 2016)
#' and trees whose splits are made for them (Buri and Hothorn, 2020) are not there. Nothing was compared with the package ordinalForest.
#'
#' @section Which functions take such a model:
#' Only \code{predict()} and \code{print()}. It is not of class \code{YARF}, so that no function takes the scores for the response: the others stop with an error. You can give them \code{model$forest}, for example for \code{\link{YARF_importance}}, but what they say is then about \bold{the scores}. Do not change its trees, as with
#' \code{\link{YARF_shrink}}: the cuts and errors here would no longer be theirs. To save a model with \code{saveRDS()}, fit it with \code{serialize = TRUE} or call \code{YARF_serialize(model$forest)} first. \code{\link{YARF_export}} cannot write it.
#'
#' @param X 			A data frame with the features, or a formula, as in \code{\link{YARF}}
#' @param y 			The response: an \code{\link{ordered}} factor, whose levels go from the lowest to the highest class. For a formula the data frame
#' @param data 			For a formula: the data frame that has its variables
#' @param scores 		\code{"ranks"} (the default), or a number for each level of \code{y}, each larger than the one before
#' @param classes 		How a class is predicted: \code{"cuts"} (the default), \code{"median"} or \code{"middle"}. See above.
#' @param measure 		What the cuts are chosen for: \code{"kappa_quadratic"} (the default), \code{"kappa_linear"}, \code{"mae"}, \code{"accuracy"}, \code{"youden"} or \code{"rps"}. An error without cuts to choose.
#' @param folds 		The number of parts for honest out-of-bag errors of the cuts. Default is 5.
#' @param seed 			The seed of the forest, as in \code{\link{YARF}}. The same seed gives the same model.
#' @param verbose 		Print what is being done? Default is \code{TRUE}.
#' @param ... 			For \code{YARF_ordinal}: arguments of \code{\link{YARF}} for the forests, such as \code{num_trees}, \code{mtry}, \code{honest}, \code{weights} or \code{clusters}. Errors: \code{Xy}, \code{wait = FALSE}, \code{class_weights}, \code{output_names} and \code{split_rule = "poisson"}. For the methods: nothing else is known, and an error.
#' @param object,x 		A model from \code{YARF_ordinal}
#' @param new_data 		A data frame with the new observations, as in \code{\link{predict.YARF}}
#' @param type 			\code{"response"} for the classes, \code{"prob"} for their probabilities, \code{"cumulative"} for the probabilities of each class or a lower one, or \code{"score"} for the prediction before it is cut
#'
#' @return \code{YARF_ordinal} returns a list of class \code{YARF_ordinal} with
#' \item{scores}{of the classes, \code{NA} for those without observations}
#' \item{cuts}{between the classes. A prediction that is equal to a cut is in the lower class. \code{-Inf} and \code{Inf} are for classes that are never predicted. Not with \code{classes = "median"}}
#' \item{forest}{the \code{\link{YARF}} model of the scores}
#' \item{y_oob}{the honest out-of-bag classes (see above), an ordered factor}
#' \item{probabilities_oob}{the same for the probabilities}
#' \item{measures_oob}{all measures of these. \code{num_oob_obs_missing} observations have no out-of-bag prediction and do not count}
#' \item{measures_oob_uncorrected}{the same with the cuts that all observations have chosen. Only with \code{classes = "cuts"}}
#' \item{y_oob_costs, y_oob_average_cost}{your costs, with an \code{oob_cost_calculation_script}}
#' \item{y, n, weights, clusters, classes, measure, scores_for}{what it was made from. With \code{calculate_oob_error = FALSE} there is nothing out of bag}
#'
#' \code{predict} returns an ordered factor, a matrix with a column for each class, or a vector of numbers.
#'
#' @references
#'   Hornung, R. (2020). Ordinal forests. Journal of Classification 37, 4-17, \doi{10.1007/s00357-018-9302-x}.
#'
#'   Janitza, S., Tutz, G. and Boulesteix, A.-L. (2016). Random forest for ordinal responses: prediction and variable selection. Computational Statistics & Data Analysis 96, 57-73, \doi{10.1016/j.csda.2015.10.005}.
#'
#'   Buri, M. and Hothorn, T. (2020). Model-based random forests for ordinal regression. The International Journal of Biostatistics 16(2), \doi{10.1515/ijb-2019-0063}.
#'
#'   Cohen, J. (1968). Weighted kappa: nominal scale agreement with provision for scaled disagreement or partial credit. Psychological Bulletin 70(4), 213-220, \doi{10.1037/h0026256}.
#'
#'   Epstein, E. S. (1969). A scoring system for probability forecasts of ranked categories. Journal of Applied Meteorology 8(6), 985-987, \doi{10.1175/1520-0450(1969)008<0985:ASSFPF>2.0.CO;2}.
#'
#' @seealso \code{\link{YARF}}, \code{\link{predict.YARF}}
#' @examples
#' set.seed(1)
#' x = data.frame(a = runif(300), b = runif(300), c = runif(300))
#' taste = 5 * x$a + 3 * (x$b > 0.5) + rnorm(300)
#' grade = cut(taste, c(-Inf, 1.5, 4, 7, Inf), labels = c("bad", "fair", "good", "great"),
#'   ordered_result = TRUE)
#' fit = YARF_ordinal(x, grade, num_trees = 200, seed = 1, verbose = FALSE)
#' fit
#' table(actual = grade, out_of_bag = fit$y_oob)
#'
#' new = data.frame(a = c(0.1, 0.5, 0.9), b = c(0.1, 0.9, 0.9), c = 0.5)
#' predict(fit, new)
#' round(predict(fit, new, type = "prob"), 2)
#' round(predict(fit, new, type = "cumulative"), 2)
#'
#' # the lowest mean distance from the actual class
#' YARF_ordinal(x, grade, classes = "median", num_trees = 200, seed = 1, verbose = FALSE)$measures_oob
#'
#' @author Adam Kapelner
#' @export
YARF_ordinal = function(X, y = NULL, data = NULL, scores = "ranks", classes = "cuts", measure = "kappa_quadratic", folds = 5, seed = NULL, verbose = TRUE, ...){
	arguments = given()
	if (is.data.frame(arguments$y) && is.null(arguments$data)){
		names(arguments)[names(arguments) == "y"] = "data"
	}
	as_combined(engine_function("ordinal", on_known_data(arguments)), arguments, "YARF_ordinal")
}

#' @rdname YARF_ordinal
#' @export
predict.YARF_ordinal = function(object, new_data, type = "response", ...){
	no_others(...)
	of_combined("predict_ordinal", object, given("object"))
}

#' @rdname YARF_ordinal
#' @export
print.YARF_ordinal = function(x, ...){
	cat(of_combined("summary_ordinal", x))
	invisible(x)
}
