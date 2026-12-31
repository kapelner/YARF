#' Importance of the variables
#'
#' How much each variable, or group of variables, matters for the predictions of the forest.
#'
#' @section Types:
#' \describe{
#'   \item{\code{"permutation"}}{How much the out-of-bag loss of the forest rises when the values of the variable are permuted among
#'     the observations (Breiman, 2001). Permuting takes away what the variable tells, and leaves all else as it is. The loss is the mean squared error for a regression, the misclassification rate for a classification, or
#'     the average cost of your \code{oob_cost_calculation_script}. If the model has \code{weights}, the errors are weighted.}
#'   \item{\code{"sobol"}}{How much the squared error of the forest out of bag rises if its trees \emph{ignore the splits} on the variable: the Sobol-MDA (Bénard et al., 2022). An observation goes to both sides of such a split, and is predicted by the
#'     observations that end in the same leaves. So nothing is permuted, and what a correlated variable tells as well does not count: see below. It is about as much as the error rises when the forest is built again without the variable, but
#'     without building it. For a classification, the error is the Brier score of the class probabilities.}
#'   \item{\code{"conditional"}}{How much the loss of a tree rises when the values are permuted only among observations that are \emph{alike in the variables that are correlated} with it (Strobl et al., 2008). See below.}
#'   \item{\code{"impurity_oob"}}{How much the splits on the variable lower the squared error, or for a classification the Gini impurity, measured on the observations out of bag (Li et al., 2019). Much faster, as nothing is
#'     permuted. Each split moves the prediction of an observation from the mean of its node, \eqn{m}, to that of a daughter, \eqn{d}. The mean of \eqn{(d - m)(y - o)} over the observations out of bag, where \eqn{y} is the response and \eqn{o} its mean over those in the node, says whether that was
#'     in the right direction. In the samples, this would be the decrease in impurity. It is added up over the splits on the variable, and averaged over the trees.}
#'   \item{\code{"mdi_plus"}}{MDI+ (Agarwal et al., 2023). The decrease in impurity is what a linear regression on the splits of a tree explains with those of the variable. MDI+ takes a better regression: with a ridge penalty, with the variables themselves besides their
#'     splits, and with predictions of each observation by the regression without it. It is good at ranking variables when there is much noise or effects are linear, and slow: see below.}
#'   \item{\code{"impurity"}}{The same in the samples that the trees were grown from, which is the usual decrease in impurity, or Gini importance, of other packages. \strong{Only for comparison}: the splits were chosen to be good for just these observations. So variables
#'     that tell nothing are important, and more so the more values they have and the deeper the trees are (Strobl et al., 2007), and correlated variables that matter can be below
#'     noise: see below.}
#' }
#'
#' The trees are not built again, unless you ask for standard errors. Around 0, the forest is as good without the variable. Values can be negative, by chance, except for \code{"impurity"}. A variable that no tree splits on has exactly 0. The size is
#' that of the loss: for a squared error, the root of the importance is in units of the response.
#'
#' @section Honest trees:
#' With \code{honest = TRUE}, "the sample" is always the half that estimates the leaves. So \code{"impurity"} judges the splits by observations that did not choose them, which takes most of its preference for noise with many values away, though it still cannot be negative. It leaves out the splits where all choosing observations have the same response, as these were made on any feature. The regressions of
#' \code{"mdi_plus"} leave out the observations that chose the splits. The other types are measured out of bag, as always.
#'
#' @section MDI+:
#' For each tree, the value of a variable is by how much the squared error of the regression is lower than that of the mean, if only the columns of this variable are used; so it is an \eqn{R^2} times the variance of the response, averaged over the trees. The penalty is the one of 14 with the lowest error. Observations of a
#' cluster are left out together. For a classification, there is a regression for the probability of each class, with squared errors, while the paper has a logistic one. The splits themselves were chosen with the responses that are predicted, so noise with many values is not quite at 0: it had 10\% of its raw decrease in
#' impurity left in simulations with 200 observations, where \code{"impurity_oob"} left about 0. But MDI+ was best at ranking: with 5 useful variables among 30 in correlated groups and 200 observations, a useful one was above a useless one in 98\% of the pairs, against 95\% for
#' \code{"impurity_oob"} and 94\% for \code{"impurity"} (regression; 98\%, 94\% and 95\% for a classification).
#'
#' The time grows with the third power of the number of leaves: with 100 trees and 4 cores, it was 0.5 seconds for 500 observations, 3 for 1,000 and 20 for 2,000. Trees with a larger \code{nodesize}, or with \code{max_leaves}, are much faster.
#'
#' @section Impurity:
#' In simulations with 200 observations, a variable of pure noise with many values had twice the importance of a binary one with an effect by \code{"impurity"}, but about 0 by \code{"impurity_oob"} (-1\% of it). The impurity is always that of the squared error or of Gini, whatever
#' the \code{split_rule} and custom costs are, so that forests which split in different ways can be compared: it is what their splits do for this loss. The means are weighted with \code{weights} and
#' \code{class_weights}, as in the trees. What the leaves predict plays no role, so \code{\link{YARF_shrink}} changes nothing. For a classification, the values are in units of the Brier score of the class probabilities, which is the Gini impurity if
#' the probabilities are the shares of the classes. ranger and randomForest give the sum over the observations of a sample, not the mean.
#'
#' @section Correlated variables:
#' Permuting makes observations that cannot exist if variables are correlated, such as homes with 200 square meters and one room. The forest must \emph{extrapolate} there, where it has seen no data, and its errors at such places
#' count as importance (Hooker et al., 2021). Also, correlated variables stand in for each other in the trees, so the importance of what they tell is divided among them. Two remedies: permute
#' them together, as one group, or ask what the forest loses without a variable that the others do not replace, with \code{type = "sobol"} or \code{"conditional"}. \code{\link{cov_importance_test}} tests whether a variable helps at all.
#'
#' In simulations with 1,500 observations, a useless copy of the best variable (with a correlation of 0.96) was more important by permutation than another variable with an effect: 1.3 against 1.1. By \code{"sobol"} they had 0.02 and 0.67, and the error of forests that
#' were built again without them rose by 0.03 and 0.70. If two variables tell the same, neither is important by \code{"sobol"}, as each can replace the other. Then ask for both as a group. Noise has values a little below 0, as the forest is better without its splits.
#'
#' The original Sobol-MDA is divided by the variance of the response. Here it is in units of the squared error, as all else. The forest must predict the mean of its trees, and the trees that of their leaves, so there is
#' none with custom functions for the predictions of leaves or for the aggregation. The leaves have the means of their samples, with \code{split_rule = "absolute"} their medians, also if they were shrunk or are bounded by \code{monotone}. A custom out-of-bag cost plays no role.
#'
#' @section Correlated variables and weak signals:
#' If the signal is weak, \strong{independent noise can look more important than correlated variables that matter} (Durst et al., 2026). At each split the best of many candidates wins, partly by chance. Correlated variables offer
#' nearly the same split, so together they have about one chance, while each independent variable has its own. This affects types that judge the splits by the data that they were chosen for: \code{"impurity"} above all, \code{"mdi_plus"} less, and also the
#' mean size of the SHAP values of \code{\link{predict.YARF}}. Take \code{"impurity_oob"} or \code{"permutation"} instead, which did not favor independent variables in our simulations, but correlated ones a little.
#'
#' These were regressions with 1,000 observations and 100 binary variables, half of them with correlations of 0.9. Five of each half had an effect, and the signal had a tenth of the variance of the noise. A
#' correlated variable with an effect was above an independent one without in 1\% of the pairs by \code{"impurity"}, 59\% by \code{"permutation"} and 72\% by \code{"impurity_oob"}, where 50\% is chance. With small trees, which have at most 5 splits on the way to a leaf and try all variables, it was 18\%, 64\% and 69\%, and 66\% by
#' \code{"mdi_plus"} and 36\% by the SHAP values. Without any signal, \code{"impurity"} had all independent variables above all correlated ones.
#'
#' @section Conditional permutation:
#' With \code{type = "conditional"}, every tree makes a grid of its splits on the variables that go with the one that is permuted, and permutes only within the cells of this grid. So no home with 200 square meters gets one room, and what the correlated variables tell already
#' does not count. As in the paper, and unlike \code{"permutation"}, the value is the rise of the loss of single trees, averaged over them, as each has its own grid.
#'
#' Variables go together if their rank correlation (Spearman) is at least \code{min_correlation}, or that of a level of a factor. The paper tests whether they are associated, so that with many observations all are. Relations that no rank correlation shows, as that of \eqn{x} and \eqn{x^2}, need
#' \code{min_correlation = 0}, which is for all variables. A cell is not divided if a part would have fewer than \code{min_cell_size} observations out of bag; the splits near the root come first. The paper has the whole grid, \code{min_cell_size = 1}. But its trees were
#' small. In a deep tree nearly every observation is alone in its cell of the whole grid, so there is nothing to permute: in simulations with 500 observations and 12 variables with correlations of 0.7, the importance of the best one was 0.0007 with the whole grid and 2.1 with cells of 5
#' or more, against 4.2 for \code{"permutation"}. Larger cells are less alike: with cells of 20, a useless copy of the best variable had 0.4 of the importance of another variable with an effect, and 0.1 with cells of 5 (300 observations). With \code{"permutation"}, it had 1.7.
#'
#' @section How it differs from other packages:
#' ranger and randomForest permute within the out-of-bag observations of each tree and average the rises of the losses of the \emph{single} trees. Here, each observation gets the value of another one,
#' the same in all trees, and it is the loss of the \emph{forest} that rises. So this works for every cost and aggregation of your own. For a regression, the numbers are about the same (within 2\% in simulations). For a
#' classification, the ranking is about the same, but the numbers are larger, about 1.5 to 1.7 times in the same simulations: the votes of many trees are right more often than one tree, so there is more to lose. When classes are tied for the most votes, the loss is the probability that the random draw between them is
#' wrong. So it can differ a little from the \code{misclassification_error} of the model, for which the draw was made.
#'
#' @section Standard errors:
#' With \code{num_subsamples}, forests with the same settings are built on parts of the observations, drawn without replacement, and the spread of their importances is scaled to the full number of observations
#' (Ishwaran and Lu, 2019). This is how much the importance would vary if the data were collected again, on the assumption that its variance falls as one over the number of observations. It takes about as long as building
#' \code{num_subsamples} / 5 forests. In simulations with 400 and 1,500 observations, the standard errors were within about 25\% of the right ones for the variables that matter, and two to three times too large for those that do not. For a small importance,
#' the interval of two standard errors around it is only a rough guide. Models with \code{bootstrap_indices} or \code{other_indices} of yours have none, as nobody knows how to draw these from a part of the observations.
#'
#' @param yarf_mod 			The YARF model object. If it is not completed, the trees that there are are used.
#' @param type 				The type of importance: \code{"permutation"}, \code{"sobol"}, \code{"conditional"}, \code{"impurity_oob"}, \code{"mdi_plus"} or \code{"impurity"}. See below.
#' @param covariates 		The names or numbers of the columns of \code{X} whose importance you want. A list has a group in each element, whose columns are permuted together, and the names of the list are those of the
#'   groups. Groups may overlap. The default, \code{NULL}, is for all columns, each by itself. A factor is one variable.
#' @param num_permutations 	The importance is the mean over so many permutations. More of them give less noise and take longer. The default, \code{NULL}, is for 5. Only for types that permute.
#' @param num_subsamples 	The number of subsamples for standard errors. The default, 0, is for none. 100 is a good number.
#' @param subsample_size 	The number of observations in each subsample. The default, \code{NULL}, is for a fifth of them.
#' @param seed 				A seed for other permutations and subsamples. The default, \code{NULL}, is for the seed of the model, so the same call gives the same result.
#'   An error if nothing is random.
#' @param min_correlation 	Only for \code{type = "conditional"}: variables with at least this absolute rank correlation go together, from 0 (all) to 1. The default, \code{NULL}, is for 0.2.
#' @param min_cell_size 	Only for \code{type = "conditional"}: the smallest number of observations out of bag in a cell of the grid. The default, \code{NULL}, is for 5.
#' @return 					A list of class \code{YARF_importance}, the same for all types, with
#'   \itemize{
#'     \item \code{table}: a data frame with a row for each variable or group, from the highest to the lowest importance; ties are in the order of the columns or groups. Its columns are \code{name}, \code{importance},
#'       \code{standard_error} (\code{NA} without subsamples) and \code{features}, a list with the names of the columns of \code{X} in the group;
#'     \item \code{type}: that of the importance;
#'     \item \code{loss}: the out-of-bag loss of the forest as it is, and \code{unit}: what the loss is. The importance is in the same units.
#'   }
#'
#' @seealso \code{\link{plot.YARF_importance}}, \code{\link{cov_importance_test}} for tests, \code{\link{query_variable_counts}} for how often variables are used
#' @references Agarwal, A., Kenney, A. M., Tan, Y. S., Tang, T. M. and Yu, B. (2023). Integrating random forests and generalized linear models for improved accuracy and interpretability. \href{https://arxiv.org/abs/2307.01932}{arXiv:2307.01932}.
#'
#'   Breiman, L. (2001). Random forests. Machine Learning 45(1), 5-32, \doi{10.1023/A:1010933404324}.
#'
#'   Bénard, C., Da Veiga, S. and Scornet, E. (2022). Mean decrease accuracy for random forests: inconsistency, and a practical solution via the Sobol-MDA. Biometrika
#'   109(4), 881-900, \doi{10.1093/biomet/asac017}.
#'
#'   Strobl, C., Boulesteix, A.-L., Zeileis, A. and Hothorn, T. (2007). Bias in random forest variable importance measures: illustrations, sources and a solution.
#'   BMC Bioinformatics 8, 25, \doi{10.1186/1471-2105-8-25}.
#'
#'   Strobl, C., Boulesteix, A.-L., Kneib, T., Augustin, T. and Zeileis, A. (2008). Conditional variable importance for random forests. BMC Bioinformatics 9, 307,
#'   \doi{10.1186/1471-2105-9-307}.
#'
#'   Li, X., Wang, Y., Basu, S., Kumbier, K. and Yu, B. (2019). A debiased MDI feature importance measure for random forests. Advances in Neural Information
#'   Processing Systems 32, \href{https://arxiv.org/abs/1906.10845}{arXiv:1906.10845}.
#'
#'   Durst, A., Froehlich, B. and Behr, M. (2026). When independent noise outranks correlated signal: max-selection bias in random forests. Preprint, \href{https://arxiv.org/abs/2612.38959}{arXiv:2612.38959}.
#'
#'   Hooker, G., Mentch, L. and Zhou, S. (2021). Unrestricted permutation forces extrapolation: variable importance requires at least one more model, or there is no
#'   free variable importance. Statistics and Computing 31, 82, \doi{10.1007/s11222-021-10057-z}.
#'
#'   Ishwaran, H. and Lu, M. (2019). Standard errors and confidence intervals for variable importance in random forest regression, classification, and
#'   survival. Statistics in Medicine 38(4), 558-582, \doi{10.1002/sim.7803}.
#'
#' @examples
#' fit = YARF(iris[, 2:5], iris$Sepal.Length, num_trees = 100, seed = 1, verbose = FALSE)
#' YARF_importance(fit)
#' YARF_importance(fit, type = "impurity_oob")
#'
#' # the petals as one group, with standard errors
#' YARF_importance(fit, num_subsamples = 20,
#'   covariates = list(petals = c("Petal.Length", "Petal.Width"), sepals = "Sepal.Width"))
#'
#' @author Adam Kapelner
#' @export
YARF_importance = function(yarf_mod, type = "permutation", covariates = NULL, num_permutations = NULL, num_subsamples = 0, subsample_size = NULL, seed = NULL, min_correlation = NULL, min_cell_size = NULL){
	assertClass(yarf_mod, "YARF")
	assertChoice(type, cpp_importance_types())
	assertCount(num_permutations, positive = TRUE, null.ok = TRUE)
	assertCount(num_subsamples)
	assertCount(subsample_size, positive = TRUE, null.ok = TRUE)
	assertNumber(seed, finite = TRUE, null.ok = TRUE)
	assertNumber(min_correlation, lower = 0, upper = 1, null.ok = TRUE)
	assertCount(min_cell_size, positive = TRUE, null.ok = TRUE)
	if (type != "conditional" && !(is.null(min_correlation) && is.null(min_cell_size))){
		stop("'min_correlation' and 'min_cell_size' have an effect only with type = \"conditional\".")
	}
	if (!cpp_importance_permutes(type)){
		if (!is.null(num_permutations)){
			stop("'num_permutations' has no effect with type = \"", type, "\", which permutes nothing.")
		}
		if (num_subsamples == 0 && !is.null(seed)){
			stop("'seed' has no effect with type = \"", type, "\" without 'num_subsamples', as nothing is random then.")
		}
	}
	if (num_subsamples == 0 && !is.null(subsample_size)){
		stop("'subsample_size' has no effect without 'num_subsamples'.")
	}
	if (num_subsamples == 1){
		stop("Standard errors need at least two subsamples.")
	}
	if (num_subsamples > 0){
		stop_if_in_time(yarf_mod, "Standard errors of importances")
	}
	if (num_subsamples > 0 && (!samples_are_drawn(yarf_mod) || !is.null(yarf_mod$other_indices))){
		stop("The 'bootstrap_indices' or 'other_indices' of this model were given or come from a file, so YARF cannot draw samples from a part of the observations: there are no standard errors.")
	}
	
	if (cpp_importance_permutes(type)){ #the others have squared errors of the probabilities
		warn_of_votes(yarf_mod, "The error that rises is")
	}
	
	groups = importance_groups(yarf_mod, covariates)
	name = groups$name
	names_in_X = groups$names_in_X
	
	result = cpp_importance(forest_pointer(yarf_mod), type, groups$features, if (is.null(num_permutations)) 0L else as.integer(num_permutations), if (is.null(min_correlation)) NaN else min_correlation,
		if (is.null(min_cell_size)) 0L else as.integer(min_cell_size), as.integer(num_subsamples),
		if (is.null(subsample_size)) 0L else as.integer(subsample_size), if (is.null(seed)) yarf_mod$forest$settings$seed else floor(seed),
		as.integer(get("YARF_NUM_CORES", YARF_globals)))
	unknown_as_NA = function(x) replace(x, is.nan(x), NA)
	table = data.frame(name = unname(name[result$group]), importance = unknown_as_NA(result$value), standard_error = unknown_as_NA(result$standard_error), stringsAsFactors = FALSE)
	table$features = unname(names_in_X[result$group])
	structure(list(table = table, type = type, loss = unknown_as_NA(result$loss), unit = result$unit), class = "YARF_importance")
}

##private: for each of the groups in `covariates` (see YARF_importance) its name, its columns of the model matrix and the names of its columns of X
importance_groups = function(yarf_mod, covariates){
	if (is.null(covariates)){
		covariates = names(yarf_mod$X)
	}
	groups = if (is.list(covariates)) covariates else as.list(covariates)
	assertList(groups, min.len = 1)
	features = lapply(groups, function(group){
		assertVector(group, strict = TRUE, any.missing = FALSE, min.len = 1, unique = TRUE, .var.name = "covariates")
		as.integer(feature_columns(yarf_mod, group))
	})
	names_in_X = lapply(groups, function(group) if (is.numeric(group)) names(yarf_mod$X)[group] else as.character(group))
	name = vapply(names_in_X, paste, character(1), collapse = ", ")
	if (!is.null(names(groups))){
		name = ifelse(nzchar(names(groups)), names(groups), name)
	}
	list(name = unname(name), features = unname(features), names_in_X = unname(names_in_X))
}

#' Print the importance of the variables
#'
#' @param x 			The result of \code{\link{YARF_importance}}
#' @param num_rows 	How many of the variables or groups to print, the most important first. The default is 20.
#' @param digits 	The number of significant digits
#' @param ... 		Not used
#' @method print YARF_importance
#' @return 			\code{x}, invisibly
#'
#' @author Adam Kapelner
#' @export
print.YARF_importance = function(x, num_rows = 20, digits = 3, ...){
	cat("Importance (", x$type, "), in units of the ", x$unit, ", which is ", signif(x$loss, digits), " out of bag\n", sep = "")
	shown = utils::head(x$table, num_rows)
	as_text = function(values) vapply(signif(values, digits), format, character(1), scientific = FALSE, digits = digits + 10)
	table = data.frame(importance = as_text(shown$importance))
	if (!all(is.na(x$table$standard_error))){
		table$standard_error = as_text(shown$standard_error)
	}
	print(cbind(" " = format(shown$name), table), row.names = FALSE)
	if (nrow(x$table) > num_rows){
		cat("... and ", nrow(x$table) - num_rows, " more in $table\n", sep = "")
	}
	invisible(x)
}

#' Plot the importance of the variables
#'
#' A bar for each variable or group, the most important on top. If there are standard errors, a line goes two of them to each side.
#'
#' @param x 			The result of \code{\link{YARF_importance}}
#' @param num_bars 	How many of the variables or groups to show, the most important first. The default is 20.
#' @param ... 		Not used
#' @method plot YARF_importance
#' @return 			The plot, a ggplot object, invisibly
#'
#' @examples
#' fit = YARF(iris[, 2:5], iris$Sepal.Length, num_trees = 100, seed = 1, verbose = FALSE)
#' plot(YARF_importance(fit, num_subsamples = 20))
#'
#' @author Adam Kapelner
#' @export
plot.YARF_importance = function(x, num_bars = 20, ...){
	assertCount(num_bars, positive = TRUE)
	table = x$table
	picture = importance_picture(cpp_importance_bars(enc2utf8(table$name), table$importance, as.numeric(table$standard_error), x$type, x$unit, as.integer(num_bars)))
	print(picture)
	invisible(picture)
}
