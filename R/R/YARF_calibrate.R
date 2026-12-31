#' Correct the class probabilities of a forest
#'
#' The probabilities of a forest can be too close to 0 and 1, or, more often, too far from them. This function fits a curve that turns the out-of-bag probabilities into the shares of the
#' classes that they stand for, and \code{predict(type = "prob")} applies it from then on.
#'
#' With \code{method = "logistic"}, the curve is \eqn{1 / (1 + \exp(-(a + b p)))} (Platt 1999), which has only two numbers to fit and so is safe for small data. With \code{method = "isotonic"} it is any
#' curve that does not fall (Zadrozny and Elkan 2002). This needs about a thousand observations or more, and gives probabilities of exactly 0 and 1 at its ends, which ruin the log score if one of
#' them is wrong. For two classes there is one curve. For more there is one for each class against all others, and the results are divided by their sum. The curves are
#' the same as those of \code{CalibratedClassifierCV} of scikit-learn for the same probabilities.
#'
#' A correction does not always help. So the function tells the out-of-bag log and Brier scores before and after it (see \code{\link{YARF_update_with_oob_results}}), and warns if neither is
#' better. After the correction, curves that were fitted to all observations would look too good for the same observations. So these scores, and all later ones of the model with their \code{prob_oob},
#' take curves for each tenth of the observations that were fitted to the other nine tenths. Clusters stay in one piece. The curves for new data are fitted to all observations.
#'
#' Out of bag, only about a third of the trees predict an observation, so its probabilities vary a little more than those of new data. With a few hundred trees or more this does not matter.
#'
#' Observations count by their \code{weights}. \code{class_weights} do not count: they change the trees, but probabilities are always the shares of the classes in the data. The predicted
#' classes do not change, as they are the votes of the trees (unless the model has a \code{\link{YARF_threshold}}, which then goes by the corrected probabilities), so the class with the largest corrected probability can be another one. \code{predict(type = "shap")} explains the
#' probabilities before the correction, and \code{\link{predict_if}} does not correct those of a part of the trees. Both say so in a warning.
#'
#' The curves belong to the trees. \code{\link{YARF_add_trees}}, \code{\link{YARF_merge}} (if all models have the same method), \code{\link{yarf_duplicate}} and \code{\link{prune_YARF_model}} fit them
#' again for the forest that they return. Models in files keep them.
#'
#' @param yarf_mod		A YARF model for a classification, with class probabilities (see \code{\link{predict.YARF}})
#' @param method		\code{"logistic"} (the default), \code{"isotonic"}, or \code{"none"} to remove a correction
#' @return 				The model, with corrected probabilities. The model that was given does not change. Its component \code{calibration} is a list with the \code{method}, the \code{curves} (for
#' 						\code{"logistic"} a and b, for \code{"isotonic"} the places of the points and then their heights) and the \code{scores} before and after the correction, out of bag. The
#' 						components \code{prob_oob}, \code{log_score_oob} and \code{brier_score_oob} are those after it.
#'
#' @seealso \code{\link{plot_calibration}} for the probabilities against the shares of the classes
#' @references Platt, J. (1999). Probabilistic outputs for support vector machines and comparisons to regularized likelihood methods. In Advances in Large Margin Classifiers, 61-74.
#'
#'   Zadrozny, B. and Elkan, C. (2002). Transforming classifier scores into accurate multiclass probability estimates. KDD 2002, 694-699, \doi{10.1145/775047.775151}.
#'
#'   Niculescu-Mizil, A. and Caruana, R. (2005). Predicting good probabilities with supervised learning. ICML 2005, 625-632, \doi{10.1145/1102351.1102430}.
#' @examples
#' versicolor = factor(iris$Species == "versicolor")
#' fit = YARF(iris[, 1:2], versicolor, num_trees = 200, seed = 1, verbose = FALSE)
#' fit = YARF_calibrate(fit)
#' fit$calibration$scores
#' predict(fit, iris[1:3, 1:2], type = "prob")
#'
#' @author Adam Kapelner
#' @export
YARF_calibrate = function(yarf_mod, method = "logistic"){
	assertClass(yarf_mod, "YARF")
	assertChoice(method, c(names(calibration_methods), "none"))
	check_probabilities(yarf_mod)
	completed_trees(yarf_mod) #or an error
	if (method == "none"){
		yarf_mod["calibration"] = list(NULL)
	} else {
		yarf_mod = fit_calibration(yarf_mod, method)
		scores = yarf_mod$calibration$scores
		if (all(scores["after", ] >= scores["before", ])){
			warning("The correction did not make the probabilities better out of bag: the log score went from ", signif(scores["before", "log_score"], 4), " to ", signif(scores["after", "log_score"], 4),
				" and the Brier score from ", signif(scores["before", "brier_score"], 4), " to ", signif(scores["after", "brier_score"], 4), ".", call. = FALSE)
		}
	}
	YARF_update_with_oob_results(yarf_mod, yarf_mod$oob_cost_calculation_script, probabilities = TRUE)
}

##private: their numbers in the engine (see src/yarf_calibration.h)
calibration_methods = c(logistic = 1L, isotonic = 2L)

##private: the model with curves that fit the probabilities of its trees
fit_calibration = function(yarf_mod, method = yarf_mod$calibration$method){
	number = calibration_methods[[method]]
	yarf_mod["calibration"] = list(NULL)
	score = function(which) oob_probabilities(yarf_mod, NULL, which)[c("log_score", "brier_score", "probabilities")]
	before = score(0L)
	fitted = cpp_fit_calibration(number, before$probabilities, as.numeric(yarf_mod$y), as.numeric(yarf_mod$weights))
	after = score(number)
	yarf_mod$calibration = list(method = method, curves = fitted$curves, scores = data.frame(log_score = c(before$log_score, after$log_score), brier_score = c(before$brier_score, after$brier_score),
		row.names = c("before", "after")), num_prunings = or_zero(yarf_mod$forest$num_prunings))
	yarf_mod
}

##private: the correction for the engine, or NULL
calibration_of = function(yarf_mod){
	calibration = yarf_mod$calibration
	if (is.null(calibration)){
		return(NULL)
	}
	if (or_zero(yarf_mod$forest$num_prunings) != calibration$num_prunings){
		stop("The trees were pruned after their probabilities were corrected. Use the model that prune_YARF_model() returned, or call YARF_calibrate() again.", call. = FALSE)
	}
	list(method = calibration_methods[[calibration$method]], curves = calibration$curves)
}

##private: the probabilities out of bag and their scores. method: the number of a correction, 0 for none
oob_probabilities = function(yarf_mod, indices, method){
	cpp_forest_oob_probabilities(forest_pointer(yarf_mod), yarf_mod$num_y_levels, indices, method, yarf_mod$forest$settings$seed, as.integer(get("YARF_NUM_CORES", YARF_globals)))
}

#' Plot class probabilities against what happened
#'
#' The observations are put into groups by their out-of-bag probability of a class. The mean probability of each group is drawn against the share of the class in it: if the probabilities are right,
#' the points lie on the diagonal, but for chance. For a model of \code{\link{YARF_calibrate}}, this is done before and after the correction, with the curves that did not see the observations.
#'
#' For two classes, the picture is about the second one. For more, each class has a panel. With weights, the means and shares are weighted, while the groups have equal numbers of observations.
#'
#' @param yarf_mod			A YARF model for a classification
#' @param num_points		The number of points of each line. The default is \code{10}. With small data, take fewer: a point for fifty observations still varies by up to 0.07 (one standard error).
#' @return 					The plot, a ggplot object, invisibly
#'
#' @seealso \code{\link{YARF_calibrate}}
#' @examples
#' versicolor = factor(iris$Species == "versicolor")
#' fit = YARF(iris[, 1:2], versicolor, num_trees = 200, seed = 1, verbose = FALSE)
#' plot_calibration(YARF_calibrate(fit), num_points = 5)
#'
#' @author Adam Kapelner
#' @export
plot_calibration = function(yarf_mod, num_points = 10){
	assertClass(yarf_mod, "YARF")
	assertCount(num_points, positive = TRUE)
	check_probabilities(yarf_mod)
	calibration = calibration_of(yarf_mod)
	before = oob_probabilities(yarf_mod, NULL, 0L)$probabilities
	after = if (is.null(calibration)) before[0, , drop = FALSE] else oob_probabilities(yarf_mod, NULL, calibration$method)$probabilities
	picture = calibration_picture(cpp_calibration_plot(before, after, enc2utf8(yarf_mod$y_levels), as.numeric(yarf_mod$y), as.numeric(yarf_mod$weights), as.integer(num_points)))
	print(picture)
	invisible(picture)
}
