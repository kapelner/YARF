#' Causal forest: the effect of a treatment for each observation
#'
#' Estimates by how much a treatment changes the response, as a function of the features, with standard errors: for which patients does the drug help, and by how much? The data can come from an experiment, or from observation if the features
#' hold all that decides about both the treatment and the response. \code{\link{YARF_average_effect}} gives the average effect with a confidence interval, and \code{\link{YARF_heterogeneity}} tests whether the effects really differ.
#'
#' @section How it works:
#' \enumerate{
#'   \item Two forests predict the response and the treatment from the features. Their out-of-bag errors, \eqn{\tilde y}{y~} and \eqn{\tilde w}{w~}, are what the features do not explain. This removes what the features do to both, so that a drug does not look bad only because it is given to
#'     the sick (confounding).
#'   \item A third forest looks for places where the relation of \eqn{\tilde y}{y~} to \eqn{\tilde w}{w~} differs. Its responses are \eqn{\tilde y / \tilde w}{y~ / w~} with the weights \eqn{\tilde w^2}{w~^2}: the weighted mean of a node is then the slope of \eqn{\tilde y}{y~} on \eqn{\tilde w}{w~} through the origin, and the
#'     usual split search finds the split with the largest difference between two slopes. Its trees are honest: one half of a sample chooses the splits, and the other half estimates.
#'   \item The effect for an observation is the slope of \eqn{\tilde y}{y~} on \eqn{\tilde w}{w~}, with an intercept, among the training observations, weighted by how often they share a leaf with it.
#' }
#' This is the R-learner (Nie and Wager, 2021) with a forest, and steps 1 and 3 are those of a causal forest in the package grf (Athey et al., 2019, section 6). Only the splits differ: grf gives each side of a split a weight by its number of observations, and YARF by how much the treatment varies there, the sum of
#' \eqn{\tilde w^2}{w~^2}. Where half of the observations are treated, this is the same. Where few are, it avoids sides with hardly any of them.
#'
#' @section What must be true:
#' No forest can check these:
#' \itemize{
#'   \item \bold{Nothing else decides about both the treatment and the response.} If healthier people take the drug for a reason that is not in \code{X}, its effect looks too good. In an experiment this holds; give the known \code{propensity} then.
#'   \item \bold{Similar observations are in both arms} (overlap). If everybody over 80 was treated, nothing is known about the effect for them. A warning tells how many observations have a propensity below 0.05 or above 0.95, and \code{print()} shows the range.
#'   \item \code{X} has only what was known \emph{before} the treatment, and the treatment of one observation does not change the response of another.
#' }
#'
#' @section What to expect:
#' In \code{benchmarking/causal}, on nine simulations with 500 and 2000 observations, the effects were as close to the truth as those of grf or closer: 4\% closer on average, 10 to 19\% with 5\% treated, and never clearly further away. They were 5 to 78\% closer than the difference of two forests, one for each arm.
#' \bold{If the effects hardly differ, one number for all is better}: where they were all the same, the average effect had less than half of the error. So look at \code{\link{YARF_heterogeneity}} first.
#'
#' @section Standard errors of single effects:
#' \code{predict(se = TRUE)} says how much an effect would vary with other data, by the infinitesimal jackknife for the slope (the delta method), as for other forests: see \code{\link{predict.YARF}}. 
#'
#' \bold{Some can be missing.} The estimated variance of an effect can be negative if there are too few trees. Its standard error is then \code{NA}, and a warning says how many there are; nothing is put in their place. With 2000 observations and the 2000 trees by default, this was so for 2 to 22\% of the observations in the benchmark, most
#' where the effects did not differ. In a small check (three simulations, three data sets each), 4000 trees left 1 to 8\%, and \bold{8000 trees, four for each observation}, 0 to 0.3\%. More trees can be added: \code{model$forest = YARF_add_trees(model$forest, 6000)}. Keep the others in mind when you report single effects.
#'
#' \bold{It does not contain the bias}: a forest draws effects towards each other, so the effects that differ most from the average are not as large as they should be. With 500 observations, two standard errors around the effect had the truth in them for 63 to 72\% of the observations in most simulations with different effects, and for 29\% with 60 features of which two matter. With 2000, it was 74 to 91\%, and 56\%. The intervals of grf have the same problem, but with 2000 observations they had the truth in them 2 to 5 points more often in seven of nine simulations, and none was missing. So do not call an effect plus or minus two standard errors a confidence interval for it. The interval of the average effect does not have this problem.
#'
#' The first two forests count as known. Their errors matter little, but not nothing.
#'
#' @section Out of bag:
#' \code{effects_oob} has the effect of each training observation by the trees that have it, or others of its cluster, in neither half. \code{y_hat} and \code{propensity} are also from trees without it. What remains: the errors \eqn{\tilde y}{y~} of its \emph{neighbors} come from a first forest that did know it. If its response is high by
#' chance, theirs are a little too low. All causal forests have this, and it makes the out-of-bag effect of an observation go slightly against its own error. It hardly matters for averages, but a test on these effects is then too cautious, which is why \code{\link{YARF_heterogeneity}} fits other forests.
#'
#' @section Settings and functions of your own:
#' What is in \code{...} goes to the third forest. \code{Xother}, \code{weights}, \code{clusters}, \code{use_missing_data} and \code{replace_missing_data_with_x_j_bar} are for all three. Clusters stay together in all samples and in the standard errors. \code{outcome_forest} and \code{propensity_forest} are lists of arguments for
#' the first two forests, such as \code{list(num_trees = 1000, split_rule = "extratrees")}.
#'
#' The defaults are for effects, not for predictions: 2000 honest trees, half of the data for each, \code{min(p, ceiling(sqrt(p) + 20))} features in each node, \code{nodesize = 20} and \code{min_leaf_size = 10}. With smaller leaves, the forest found differences where there are none. The first two forests are also honest, with
#' 500 trees, the same \code{mtry} and \code{nodesize = 6}: the propensities of ordinary forests vary too much.
#'
#' Custom functions (see \code{\link{YARF_custom_functions}}) work in all forests if they decide about \emph{splits}: in the third one, they see the responses \eqn{\tilde y / \tilde w}{y~ / w~} and the weights \eqn{\tilde w^2}{w~^2}, which \code{node.weights()} returns, and they should use these. Observations whose treatment was fully known have the
#' weight 0. What a leaf or the forest predicts cannot be changed there (\code{node_assign_script}, \code{leaf_predict_script}, \code{aggregation_script}, \code{prepare_tree_script}), as this is the effect. In the first two forests, all functions work that predict one number for an observation.
#'
#' @section Functions for forests:
#' The result is no YARF model, so they stop with an error. They take \code{model$forest}, and \code{YARF_importance(model$forest)} tells which features matter for the \emph{differences} between effects, in units of its transformed responses. Its predictions and out-of-bag errors mean little. If you add trees to it, put the new forest
#' into the model, and \code{predict()} uses it; \code{effects_oob}, and so the average effect, are still those of the old one.
#'
#' @param X 					The data frame of the features, without the treatment. Missing values are possible, as in \code{\link{YARF}}.
#' @param y 					The response: numbers. For two classes, give 1 and 0: the effect is then a difference of probabilities.
#' @param treatment 			0 or 1 for each observation, \code{TRUE} or \code{FALSE}, a factor with two levels, of which the second one is the treatment, or any numbers, such as a dose: the effect is then that of 1 more of it, for small changes.
#' 							More than two kinds are not possible: compare two at a time.
#' @param y_hat 				The mean of the response for the features of each observation, without the treatment, if you know it better than a forest. It must come from a model that has not seen the observation.
#' @param propensity 			The probability of the treatment for each observation (or its mean, if it is a number), or one for all. In an experiment you know it: 0.5 after the toss of a coin.
#' @param ... 					Other arguments of \code{\link{YARF}}: see the section on settings
#' @param outcome_forest,propensity_forest 	Lists of arguments of \code{\link{YARF}} for the first two forests
#' @param object,x 			A model from \code{YARF_causal}
#' @param new_data 			A data frame with the features, as in \code{\link{predict.YARF}}. For the training data, take \code{effects_oob}.
#' @param se 					Standard errors too? Default is \code{FALSE}.
#' @param se_calibrate 			As in \code{\link{predict.YARF}}: should the standard errors of more than 20 rows be smoothed together? Default is \code{FALSE}.
#'
#' @return \code{YARF_causal} returns a list of the class \code{YARF_causal} with
#' \item{forest}{the third forest, a YARF model}
#' \item{effects_oob}{the effect for each training observation, out of bag}
#' \item{y, treatment, arms}{the data. The treatment is in numbers, and \code{arms} has the names of the untreated and the treated; \code{NULL} if it is not 0 or 1}
#' \item{y_hat, propensity}{the out-of-bag predictions of the first two forests, or what was given}
#' \item{treatment_variance}{for a treatment that is a number: how much it varies for these features, from one more forest}
#' \item{weights, clusters, n}{as given}
#'
#' \code{predict} returns an effect for each row, and with \code{se = TRUE} a list with \code{fit} and \code{se.fit}.
#'
#' To save a model with \code{saveRDS()}, give \code{serialize = TRUE} or call \code{YARF_serialize(model$forest)} first. \code{\link{YARF_export}} can write its forest only.
#'
#' @references
#'   Athey, S., Tibshirani, J. and Wager, S. (2019). Generalized random forests. The Annals of Statistics 47(2), 1148-1178, \doi{10.1214/18-AOS1709}.
#'
#'   Nie, X. and Wager, S. (2021). Quasi-oracle estimation of heterogeneous treatment effects. Biometrika 108(2), 299-319, \doi{10.1093/biomet/asaa076}.
#'
#'   Wager, S. and Athey, S. (2018). Estimation and inference of heterogeneous treatment effects using random forests. Journal of the American Statistical Association 113(523), 1228-1242, \doi{10.1080/01621459.2017.1319839}.
#' @seealso \code{\link{YARF_average_effect}}, \code{\link{YARF_heterogeneity}}
#' @examples
#' # an experiment: the treatment helps only where a is large
#' set.seed(1)
#' X = data.frame(a = runif(500), b = runif(500), c = runif(500))
#' treatment = rbinom(500, 1, 0.5)
#' y = 2 * X$b + treatment * ifelse(X$a > 0.5, 2, 0) + rnorm(500)
#' fit = YARF_causal(X, y, treatment, propensity = 0.5, num_trees = 500, seed = 1, verbose = FALSE)
#' fit
#' predict(fit, data.frame(a = c(0.2, 0.8), b = 0.5, c = 0.5))
#' YARF_average_effect(fit)
#' \donttest{
#' YARF_heterogeneity(fit)
#' predict(fit, data.frame(a = c(0.2, 0.8), b = 0.5, c = 0.5), se = TRUE)
#' }
#'
#' @author Adam Kapelner
#' @export
YARF_causal = function(X, y, treatment, y_hat = NULL, propensity = NULL, ..., outcome_forest = list(), propensity_forest = list()){
	as_combined(engine_function("causal", given()), given(), "YARF_causal")
}

#' @rdname YARF_causal
#' @export
predict.YARF_causal = function(object, new_data, se = FALSE, se_calibrate = FALSE, ...){
	no_others(...)
	of_combined("predict_causal", object, given("object"))
}

#' @rdname YARF_causal
#' @export
print.YARF_causal = function(x, ...){
	cat(of_combined("summary_causal", x))
	invisible(x)
}

#' The average effect of a treatment
#'
#' The mean of the effects of a causal forest, with a standard error and a confidence interval. It is not the mean of the single effects, which are drawn towards each other, but is corrected by the errors of the predictions (augmented inverse propensity weighting, AIPW).
#'
#' The score of an observation is its out-of-bag effect, plus the error of the prediction for its response, weighted by 1 over the probability of the arm that it was in (Robins et al., 1994). The mean of the scores is right if the forests for the response are, or the one for the treatment, and errors in both
#' are multiplied with each other (it is doubly robust).
#'
#' \bold{Whose average?}
#' \itemize{
#'   \item \code{"all"}: all observations. For a treatment that is a number, the mean effect of 1 more of it.
#'   \item \code{"treated"}, \code{"control"}: those who were treated, or were not. What they would have had otherwise comes from the other arm, whose observations are weighted to look like them. Only that arm needs to have people like them.
#'   \item \code{"overlap"}: all, with weights p (1 - p) for the propensity p. This is the slope of one line for all residuals. It counts observations little that are nearly always in the same arm, so it is the most certain average, but that of a population that weighs differently. \code{print()} of the model shows this
#'     one if there are propensities below 0.05 or above 0.95.
#' }
#'
#' If a treated observation had a propensity near 0, its weight is huge. Propensities below 0.001 count as 0.001, with a warning. Then better take \code{"overlap"}, or leave out observations that nobody can be compared with.
#'
#' The standard error takes the observations as independent, or the clusters if there are any, and the forests as known. In eight simulations with 500 observations, the 95\% intervals had the true average in them in 92.5 to 96.2\% of the cases, 94.8\% together. With confounding, the estimate had a bias of 0.4 standard errors.
#'
#' @param model 		A model from \code{\link{YARF_causal}}
#' @param target 		\code{"all"} (the default), \code{"treated"}, \code{"control"} or \code{"overlap"}
#' @param level 		The level of the confidence interval. Default is 0.95.
#' @param x 			What \code{YARF_average_effect} returned
#' @param ... 			Not used
#' @return 			A list of the class \code{YARF_average_effect} with \code{estimate}, \code{se}, the limits \code{lwr} and \code{upr}, \code{target}, \code{level}, \code{n} (how many observations count) and \code{text}, which \code{print()} shows
#' @references Robins, J. M., Rotnitzky, A. and Zhao, L. P. (1994). Estimation of regression coefficients when some regressors are not always observed. Journal of the American Statistical Association 89(427), 846-866, \doi{10.1080/01621459.1994.10476818}.
#' @seealso \code{\link{YARF_causal}}, which has an example
#' @author Adam Kapelner
#' @export
YARF_average_effect = function(model, target = "all", level = 0.95){
	structure(of_causal("average_effect", model, given("model")), class = "YARF_average_effect")
}

#' Do the effects of a treatment differ between observations?
#'
#' A causal forest always finds some differences, also where there are none. This tests whether they come again in observations that the forest has not seen, and describes them by a line.
#'
#' \bold{The test} divides the data at random into five parts (whole clusters stay together). Forests with the settings of the model are fitted to the first part, to the first two and so on, and each predicts the effects of the next part. There, a regression of \eqn{\tilde y}{y~} on \eqn{\tilde w}{w~} and
#' on \eqn{\tilde w}{w~} times the predicted effect minus its mean shows whether larger effects are larger (the best linear predictor of Chernozhukov et al.). The four z values are added and divided by 2 (Luedtke and van der Laan, 2016; Wager, 2024). As no forest has seen the part that it is tested on, nor a later one, the
#' sum is about normal if there are no differences. The p-value is one-sided: only differences in the right direction count. If a forest predicts the same effect for all, as with few observations, its part does not count.
#'
#' In simulations with 500 observations and no differences, p was below 0.05 in 3.4\% of 800 cases (standard error 0.6), so the test is a little cautious. With an effect for one half of the observations only, which was 0.6 standard deviations of the noise, it was in 48\%. The test of grf with out-of-bag effects found 41\% of these, and
#' rejected in 1\% of the cases without differences.
#'
#' \bold{A large p-value does not prove that the effects are equal.} A small one says that the forest has found something real, not that each effect is right.
#'
#' \bold{The table} is a linear regression of the scores of \code{\link{YARF_average_effect}} on features (Semenova and Chernozhukov, 2021), the best line for the effects, with standard errors that allow for any variances (HC3, or by clusters). The features are centered, so the first row is the average effect. The other ones say by how much the effect
#' changes with 1 more of the feature, or for a level of a factor against its first one, if the others stay the same. An effect that rises and falls again has no slope. Observations with missing values in these features do not count. Nothing corrects for the number of features.
#'
#' @param model 		A model from \code{\link{YARF_causal}}
#' @param features 		The names or numbers of the columns of \code{X} for the table. Default is \code{NULL} for all if there are at most 10, and otherwise none. Choose them before you look at the effects.
#' @param num_trees 	How many trees each of the four forests has. Default is 500.
#' @param x 			What \code{YARF_heterogeneity} returned
#' @param ... 			Not used
#' @return 			A list of the class \code{YARF_heterogeneity} with \code{p_value}, \code{statistic}, the z values \code{statistics} of the four parts (\code{NA}: no differences were predicted), the data frame \code{table}, \code{n} (the observations in the table) and \code{text}, which \code{print()} shows
#' @references
#'   Chernozhukov, V., Demirer, M., Duflo, E. and Fernandez-Val, I. (2017). Fisher-Schultz lecture: generic machine learning inference on heterogenous treatment effects in randomized experiments, with an application to immunization in India. \href{https://arxiv.org/abs/1712.04802}{arXiv:1712.04802}.
#'
#'   Luedtke, A. R. and van der Laan, M. J. (2016). Statistical inference for the mean outcome under a possibly non-unique optimal treatment strategy. The Annals of Statistics 44(2), 713-742, \doi{10.1214/15-AOS1384}.
#'
#'   Semenova, V. and Chernozhukov, V. (2021). Debiased machine learning of conditional average treatment effects and other causal functions. The Econometrics Journal 24(2), 264-289, \doi{10.1093/ectj/utaa027}.
#'
#'   Wager, S. (2024). Sequential validation of treatment heterogeneity. \href{https://arxiv.org/abs/2405.05534}{arXiv:2405.05534}.
#' @seealso \code{\link{YARF_causal}}, which has an example
#' @author Adam Kapelner
#' @export
YARF_heterogeneity = function(model, features = NULL, num_trees = 500){
	structure(as_tables(of_causal("heterogeneity", model, given("model"))), class = "YARF_heterogeneity")
}

#' @rdname YARF_average_effect
#' @export
print.YARF_average_effect = function(x, ...){
	cat(x$text)
	invisible(x)
}

#' @rdname YARF_heterogeneity
#' @export
print.YARF_heterogeneity = print.YARF_average_effect

##private: a function of the engine for a causal forest, which refuses other models
of_causal = function(what, model, arguments) of_combined(what, if (inherits(model, "YARF_causal")) model else list(forest = model), arguments)
