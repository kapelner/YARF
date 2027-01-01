#' Correct the predictions or class probabilities of a forest
#'
#' The predictions of a regression forest are too close to the middle: too low where the response is high, and too high where it is low. And the probabilities of a classification can be too close to 0 and 1, or, more
#' often, too far from them. For a regression, this function fits a straight line that turns the out-of-bag predictions into the responses. For a classification, it fits a curve that turns the out-of-bag probabilities into
#' the shares of the classes that they stand for. \code{\link{predict.YARF}} applies them from then on.
#'
#' @section Regressions:
#' The corrected prediction is \eqn{a + b f(x)}, where \eqn{f(x)} is that of the forest. \eqn{a} and \eqn{b} have the least squared errors for the responses, given the out-of-bag predictions: the line of \code{lm(y ~ y_oob)}. The R
#' package randomForest does the same with \code{corr.bias = TRUE}, and calls it experimental. A slope \eqn{b} above 1, which is the usual case, moves the predictions away from the mean. A slope below 1 moves them towards it, as is
#' right if the forest took noise for a signal. The slope is never below 0 here: see below.
#'
#' \bold{When it helps.} In \code{benchmarking/calibrate_regression}, on 22 simulated and real data sets, the line lowered the RMSE for new data by 8\% on average, was clearly better than the forest on 17 and clearly
#' worse on none. It helps most with a smooth signal, little noise, many features or few observations (14 to 42\%), and little with much noise or steps (0 to 4\%, 14\% for steps with 100 observations). On three real data sets, the change was -0.8\%, -0.6\% and
#' +2.4\%: the last one, with 149 observations, was the largest mean loss. The scores before and after the correction tell for your data, and a warning if the RMSE is not lower. \code{\link{YARF_offset}} and \code{\link{YARF_boost_once}} take longer and were
#' better still for strong signals, and the second one was worse with much noise. Chen, Withana Gamage and Ryan (2022) also tried curves instead of a line, which were hardly better.
#'
#' \bold{The errors are honest.} After the correction, \code{y_oob}, and with it \code{rmse_oob}, your own costs, \code{print()} and \code{plot()}, come for each observation from the line that was fitted without it, or without its
#' cluster if there are \code{clusters}. This is exact, not an approximation. (randomForest reports the errors of the line around the points that it was fitted to.) The line for new data is fitted to all observations. Something remains: the
#' out-of-bag predictions of the \emph{other} observations come from trees that saw this one. In simulations with 50 to 1000
#' observations of pure noise, this did not make the errors too small: the reported RMSE was within 3\% of the one for new data, like that of the forest itself, and \code{pseudo_rsq_oob} was below 0. With a strong signal and few observations or clusters,
#' it was 5 to 8\% too high (50 observations, 40 clusters), and up to 3\% with 200 or more.
#'
#' This is also why the slope is not below 0. With no signal and large leaves, an out-of-bag prediction is nearly the mean of the other responses, so it is the lower, the higher the response of its own observation is. \code{lm()} finds a
#' steep line that falls, whose errors look far too small and which is wrong for new data. With a slope of 0, all predictions are the mean of the responses, and a warning says so.
#'
#' \bold{Few trees.} An out-of-bag prediction is the mean of about a third of the trees. So it has more noise than a prediction for new data, and noise makes the slope smaller. With 100 trees or more this is too little to matter: a slope without this noise lowered the RMSE by 0.1\% on average with 100 trees, and not at all with 500. With 20 trees it was 1.5\%, so correct forests with more trees: those help more than the line can.
#' The line is not corrected for this. After \code{\link{YARF_add_trees}} it is fitted again.
#'
#' \bold{Beyond the responses.} The predictions of a forest are always between the smallest and the largest training response. Those on a line need not be. If the responses cannot be negative, as prices, counts or amounts, a corrected
#' prediction can still be: a warning says if any is, out of bag. Then use \code{pmax(0, predict(...))}, or do not correct them.
#'
#' \bold{The mean.} Least squares aim at the mean of the responses. If your forest predicts something else, as the medians of \code{split_rule = "absolute"}, a quantile or a sum from a function of your own, the line moves it towards the
#' mean. A warning says so. If it is an estimate of the mean, as a trimmed one, there is nothing to worry about.
#'
#' What else the line does in the model:
#' \itemize{
#'   \item \code{predict(interval = "oob")} and \code{predict(interval = "local")} add the quantiles of the errors after the correction to the corrected predictions, and \code{predict(type = "local_error")} tells their bias and squared error.
#'   \item \code{predict(type = "shap")} multiplies the SHAP values by the slope, and puts the baseline on the line. So they still add up to the prediction, exactly, as SHAP values are linear in what they explain.
#'   \item \code{predict(interval = "conformal")} and \code{predict(se = TRUE)} are errors. The guarantee of the first one does not hold if the response of an observation played a role for its line, and nothing is known about the standard
#'     errors of the line.
#'   \item \code{predict(type = "quantiles")}, \code{predict(type = "mdi_plus")}, \code{\link{predict_if}}, and \code{\link{YARF_importance}}, \code{\link{YARF_select}}, \code{\link{cov_importance_test}} and \code{\link{YARF_convergence}} with the
#'     errors of predictions are about the forest before the correction, and say so in a warning. So are single trees, as in \code{\link{YARF_predict_all_trees}} and \code{\link{YARF_all_oob_results_matrix}}.
#'   \item With \code{monotone}, the corrected predictions are monotone too, as the line does not fall. \code{honest = TRUE} works too, but the line is fitted to responses that the trees saw, so only the forest is honest, not the line.
#'   \item With \code{oob_gap}, also if it comes from \code{blocks}, an observation is judged by a line without all that are within the gap.
#'   \item Observations count by their \code{weights}, and those without a response do not count.
#'   \item A custom \code{aggregation_script} works if it returns one number. \code{\link{YARF_set_aggregation_method}} needs a model without a line, as the line is that of one aggregation.
#'   \item \code{\link{YARF_boost_once}}, \code{\link{YARF_offset}} and \code{\link{YARF_mixed}} are more than a forest, and cannot be corrected. \code{\link{YARF_local_linear}} takes the responses themselves and not the predictions, so the line plays no
#'     role in it: there is a warning.
#' }
#'
#' @section Class probabilities:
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
#' @section Changed models:
#' The curves and lines belong to the trees. \code{\link{YARF_add_trees}}, \code{\link{YARF_merge}} (if all models have the same method), \code{\link{yarf_duplicate}} and \code{\link{prune_YARF_model}} fit them
#' again for the forest that they return, and so does \code{\link{YARF_shrink}}. Models in files keep them.
#'
#' @param yarf_mod		A YARF model for a regression with one prediction for each observation, or for a classification with class probabilities (see \code{\link{predict.YARF}}). It must be complete.
#' @param method		The default, \code{NULL}, is \code{"line"} for a regression and \code{"logistic"} for a classification, which can also have \code{"isotonic"}. \code{"none"} removes a correction
#' @return 				The model, with corrected predictions or probabilities. The model that was given does not change. Its component \code{calibration} is a list with the \code{method} and the \code{scores} before and after
#' 						the correction, out of bag. For a regression, these are \code{rmse} and \code{mae}, and there is the \code{line}, its \code{intercept} and \code{slope}. All out-of-bag results of the model are those after it.
#' 						For a classification, they are the log and Brier scores, and there are the \code{curves} (for \code{"logistic"} a and b, for \code{"isotonic"} the places of the points and then their heights). The components
#' 						\code{prob_oob}, \code{log_score_oob} and \code{brier_score_oob} are those after it.
#'
#' @seealso \code{\link{plot_calibration}} for the probabilities against the shares of the classes; \code{\link{plot.YARF}} for the corrected predictions of a regression against the responses; \code{\link{YARF_boost_once}} and \code{\link{YARF_offset}}, which can lower the errors further
#' @references Liaw, A. and Wiener, M. (2002). Classification and regression by randomForest. R News 2(3), 18-22. (\code{corr.bias})
#'
#'   Zhang, G. and Lu, Y. (2012). Bias-corrected random forests in regression. Journal of Applied Statistics 39(1), 151-160, \doi{10.1080/02664763.2011.578621}.
#'
#'   Chen, L., Withana Gamage, P. and Ryan, J. (2022). Debias random forest regression predictors. Journal of Statistical Research 56(2), 115-131, \doi{10.3329/jsr.v56i2.67466}.
#'
#'   Platt, J. (1999). Probabilistic outputs for support vector machines and comparisons to regularized likelihood methods. In Advances in Large Margin Classifiers, 61-74.
#'
#'   Zadrozny, B. and Elkan, C. (2002). Transforming classifier scores into accurate multiclass probability estimates. KDD 2002, 694-699, \doi{10.1145/775047.775151}.
#'
#'   Niculescu-Mizil, A. and Caruana, R. (2005). Predicting good probabilities with supervised learning. ICML 2005, 625-632, \doi{10.1145/1102351.1102430}.
#' @examples
#' # a regression: the slope is above 1, as the forest predicts too close to the middle
#' set.seed(1)
#' X = data.frame(matrix(runif(200 * 5), 200))
#' y = 10 * X[, 1] + 5 * X[, 2] + rnorm(200)
#' fit = YARF(X, y, num_trees = 200, seed = 1, verbose = FALSE)
#' corrected = YARF_calibrate(fit)
#' corrected$calibration$line
#' corrected$calibration$scores
#' new = data.frame(matrix(c(0.1, 0.5, 0.9), 3, 5))
#' data.frame(actual = 15 * new[, 1], forest = predict(fit, new), corrected = predict(corrected, new))
#'
#' # a classification
#' versicolor = factor(iris$Species == "versicolor")
#' fit = YARF(iris[, 1:2], versicolor, num_trees = 200, seed = 1, verbose = FALSE)
#' fit = YARF_calibrate(fit)
#' fit$calibration$scores
#' predict(fit, iris[1:3, 1:2], type = "prob")
#'
#' @author Adam Kapelner
#' @export
YARF_calibrate = function(yarf_mod, method = NULL) corrected_by("calibrate", yarf_mod, given())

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
plot_calibration = function(yarf_mod, num_points = 10) show_picture(calibration_picture, "plot_calibration", yarf_mod, given())
