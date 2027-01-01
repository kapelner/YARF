#' Predict rare classes more often
#'
#' A forest predicts the class that most of its trees vote for. If a class is rare, that is seldom this one, even where it is much more likely than elsewhere. With this function, a model predicts the class whose
#' probability (see \code{\link{predict.YARF}}) is the largest \bold{compared with its share of the data}. For two classes, this is the rare one as soon as its probability is at least its share, instead of a half: the
#' q*-classifier, or random forests quantile classifier, of O'Brien and Ishwaran (2019). Nothing is fitted again, and no observation is left out, as with balanced samples.
#'
#' \bold{This does not make the forest better at telling the classes apart.} It moves the errors: more of the rare observations are found, and more of the common ones are taken for rare ones. With the true
#' probabilities, no other rule has a lower balanced error, the mean of the error rates of the classes. The price is that \bold{more predictions are wrong in total}, and that fewer of those that are predicted to be in the rare
#' class are. So use it if an error in a rare class is worse than one in a common class, about by the factor by which it is rarer. If you know what each error costs, give the shares yourself (see below). If you only
#' want to rank observations, take the probabilities: they do not change.
#'
#' @section How well it does:
#' In \code{benchmarking/rare_classes}, on 5 simulated and 9 real data sets, the threshold lowered the balanced error by 23 and 3 percentage points, and raised the share of wrong predictions by 16 and 4 points.
#' \bold{Forests with \code{sample_sizes = "balanced"} did better} where a class was very rare: the same balanced error or a lower one, for a smaller rise of the error, in less time. The reason is that a forest seldom says that the
#' probability of a rare class is as low as it is, so the threshold takes too many observations for rare ones. After \code{\link{YARF_calibrate}}, the balanced error was the same, and the error rose by 6 and 2 points only. So
#' \itemize{
#'   \item if you can fit another forest, try \code{sample_sizes = "balanced"} first;
#'   \item if you have a forest that you want to keep, say for its probabilities, use \code{YARF_threshold(YARF_calibrate(model))}.
#' }
#' The paper finds the threshold as good as balanced samples on average, and better for data with many columns. We did not see that with 50 columns.
#'
#' @section What changes in the model:
#' The threshold belongs to the model, so that all that predicts classes agrees: \code{predict()} and \code{\link{predict_if}} with \code{type = "response"}, \code{y_oob}, the confusion matrix, the errors and costs of
#' \code{\link{YARF_update_with_oob_results}}, \code{print()}, \code{plot()} and \code{\link{plot_boundaries}}. \code{\link{YARF_add_trees}}, \code{\link{YARF_merge}} (if all models have the same threshold), \code{\link{yarf_duplicate}},
#' \code{\link{prune_YARF_model}} and files keep it, and so does \code{\link{YARF_update}}, for which the shares in the data are computed again. The probabilities, their scores and \code{predict(type = "shap")} stay as they are.
#'
#' \code{\link{YARF_importance}} and \code{\link{YARF_select}} with a type that permutes, \code{\link{cov_importance_test}} and \code{\link{YARF_convergence}} still judge the votes of the trees, and say so in a warning. So do single trees, as in \code{\link{YARF_predict_all_trees}}.
#'
#' @section Which shares:
#' The shares must be those that the probabilities refer to, or the rare class would be corrected for twice.
#' \itemize{
#'   \item Usually they are the shares of the classes in the training data, by the \code{weights} of the observations if there are any.
#'   \item If each tree has certain numbers of each class (\code{sample_sizes}, also \code{"balanced"}), they are the shares in these samples, as the probabilities are those of the samples too (theorem 4 of the paper). With balanced samples all
#'     shares are equal, so the most likely class is predicted, and the threshold changes little.
#'   \item \code{class_weights} do not count, as they do not in the probabilities.
#'   \item After \code{\link{YARF_calibrate}}, the corrected probabilities are used. They are those of the data, however the samples were drawn, so the shares are too.
#' }
#' It is not known how the probabilities are shifted if there are \code{sample_sizes} for \code{strata} that are not the classes, if you gave the \code{bootstrap_indices}, or if there is a \code{prepare_tree_script}. Then \code{"prevalence"} is an
#' error, unless the model was corrected by \code{\link{YARF_calibrate}} or you give the shares. The same is true for a copy by \code{\link{yarf_duplicate}} of a model without \code{seed} that has \code{sample_sizes} for its classes, as the copy
#' only knows the samples and not how they were drawn. Only if each tree has every observation, as from \code{\link{YARFCART}}, are the shares those of the data.
#'
#' A model whose classes are predicted by a function of your own (\code{aggregation_script}, \code{node_assign_script} or \code{leaf_predict_script}) cannot have a threshold.
#'
#' @section Shares of your own:
#' With \code{threshold = c(yes = 0.2)}, a model with two classes predicts \code{yes} if its probability is at least 0.2. This is best if missing a \code{yes} costs (1 - 0.2) / 0.2 = 4 times as much as a false one. For more classes, give a number for
#' each, with the sum 1.
#'
#' @section More than two classes:
#' The paper builds a forest for each pair of classes and lets them vote. Here, one forest takes the largest ratio of probability and share, which is \bold{an extension of the method, not the one of the paper}. For two classes both rules are
#' the same, and for more it is the one with the lowest balanced error if the probabilities are right (Menon et al., 2021).
#'
#' If ratios are equal, the class with the smallest share is predicted, and of equally rare ones the first one.
#'
#' @param yarf_mod		A YARF model for a classification. It must be complete.
#' @param threshold		\code{"prevalence"} (the default) for the shares of the classes; numbers between 0 and 1 with the names of the classes, for shares of your own (see above); or \code{"none"} for the votes of the trees again
#' @return 				The model with this threshold and new out-of-bag results. The model that was given does not change. Its component \code{threshold} is \code{"prevalence"}, or your shares.
#'
#' @seealso \code{sample_sizes} and \code{class_weights} of \code{\link{YARF}}, which change the trees
#' @references O'Brien, R. and Ishwaran, H. (2019). A random forests quantile classifier for class imbalanced data. Pattern Recognition 90, 232-249, \doi{10.1016/j.patcog.2019.01.036}.
#'
#'   Menon, A. K., Jayasumana, S., Rawat, A. S., Jain, H., Veit, A. and Kumar, S. (2021). Long-tail learning via logit adjustment. ICLR 2021, \href{https://arxiv.org/abs/2007.07314}{arXiv:2007.07314}.
#' @examples
#' # about one in eight is sick
#' set.seed(1)
#' X = data.frame(a = runif(1000), b = runif(1000))
#' sick = factor(ifelse(runif(1000) < 0.4 * X$a^3, "yes", "no"))
#' fit = YARF(X, sick, num_trees = 200, seed = 1, verbose = FALSE)
#' fit$confusion_matrix
#'
#' # more of the sick are found, and more of the others are taken for sick
#' careful = YARF_threshold(fit)
#' careful$confusion_matrix
#' new = data.frame(a = c(0.2, 0.9), b = 0.5)
#' data.frame(votes = predict(fit, new), threshold = predict(careful, new),
#'   predict(fit, new, type = "prob"))
#'
#' # sick if this has a probability of at least 0.3
#' YARF_threshold(fit, c(yes = 0.3))$confusion_matrix
#'
#' @author Adam Kapelner
#' @export
YARF_threshold = function(yarf_mod, threshold = "prevalence"){
	assertClass(yarf_mod, "YARF")
	if (yarf_mod$pred_type != "classification"){
		stop("Only a classification has classes to predict, and this model is a regression.")
	}
	completed_trees(yarf_mod) #or an error
	yarf_mod["threshold"] = list(if (is.numeric(threshold)) shares_of_all_classes(threshold, yarf_mod$y_levels) else {
		assertChoice(threshold, c("prevalence", "none"))
		if (threshold == "prevalence") threshold
	})
	threshold_shares(yarf_mod) #or an error
	YARF_update_with_oob_results(yarf_mod, yarf_mod$oob_cost_calculation_script, probabilities = !is.null(yarf_mod$prob_oob))
}

##private: numbers with the names of classes as one for each class, in their order. Of two classes, one is enough
shares_of_all_classes = function(shares, y_levels){
	assertNumeric(shares, lower = 0, upper = 1, any.missing = FALSE, .var.name = "threshold")
	if (is.null(names(shares)) || anyDuplicated(names(shares)) || !all(names(shares) %in% y_levels)){
		stop("The numbers in 'threshold' must have the names of the classes: ", paste(y_levels, collapse = ", "), ".", call. = FALSE)
	}
	if (any(shares == 0 | shares == 1)){
		stop("The numbers in 'threshold' must be between 0 and 1, but neither 0 nor 1.", call. = FALSE)
	}
	if (length(y_levels) == 2 && length(shares) == 1){
		shares[setdiff(y_levels, names(shares))] = 1 - shares
	}
	if (length(shares) != length(y_levels)){
		stop("With more than two classes, 'threshold' needs a number for each: ", paste(y_levels, collapse = ", "), ".", call. = FALSE)
	}
	shares[y_levels]
}

##private: the share of each class that its probability is compared with, or no numbers if the trees vote. corrected: are the probabilities those of YARF_calibrate()?
threshold_shares = function(yarf_mod, corrected = !is.null(yarf_mod$calibration)){
	threshold = yarf_mod$threshold
	if (is.null(threshold)){
		return(numeric())
	}
	cpp_threshold_shares(forest_pointer(yarf_mod), yarf_mod$num_y_levels, if (is.numeric(threshold)) as.numeric(threshold) else numeric(), corrected)
}

##private: the number of the correction of the out-of-bag probabilities that classes come from, 0 for none
threshold_calibration = function(yarf_mod){
	calibration = if (!is.null(yarf_mod$threshold)) calibration_of(yarf_mod)
	if (is.null(calibration)) 0L else calibration$method
}

##private: a warning for what does not know the threshold. what: such as "The importance is"
warn_of_votes = function(yarf_mod, what){
	if (!is.null(yarf_mod$threshold)){
		warning(what, " that of the votes of the trees, without the threshold of YARF_threshold().", call. = FALSE)
	}
}
