#' Plot where a feature is split
#'
#' A histogram of the cutoffs of a feature in all splits of the forest. Many splits at one place point to a jump of the response there, and splits everywhere to a smooth effect. Note
#' that there are also more splits where there are more observations.
#'
#' The levels of a factor each have a bar. With \code{factors = "dummies"}, it is the number of splits that ask for this level. With \code{factors = "ordered"}, it is
#' the number of splits that send the level left, where the observations with lower responses go (for more than two classes: see \code{\link{YARF}}), so levels with similar bars are treated alike. The cutoffs of an ordered factor are between
#' its levels. Splits on whether the value is missing, and custom splits, are not in the histogram but counted below the title. Weights of the observations do not count.
#'
#' @param yarf_mod			The YARF model
#' @param covariate			The name or the number of a column of \code{X}
#' @param num_bins			About how many bins the histogram has, with round borders. The default, \code{NULL}, is for one for five splits, but at most 30. Not for factors.
#' @return 					The plot, a ggplot object, invisibly
#'
#' @seealso \code{\link{plot_first_depths}} for how early a feature is split, \code{\link{query_variable_counts}} for how often
#' @examples
#' fit = YARF(iris[, 2:5], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' plot_split_values(fit, "Petal.Length")
#' plot_split_values(fit, "Species")
#'
#' @author Adam Kapelner
#' @export
plot_split_values = function(yarf_mod, covariate, num_bins = NULL){
	assertClass(yarf_mod, "YARF")
	assert(checkString(covariate), checkCount(covariate, positive = TRUE))
	assertCount(num_bins, positive = TRUE, null.ok = TRUE)
	features = feature_columns(yarf_mod, covariate)
	if (length(features) == 0){
		stop("The column ", covariate, " has no values, so no tree can split it.")
	}
	column = training_columns(yarf_mod)[[if (is.character(covariate)) match(covariate, names(yarf_mod$X)) else covariate]]
	if (!is.null(num_bins) && !is.null(column$levels)){
		stop("'num_bins' is for numbers, and ", column$name, " is a factor: each of its levels has a bar.")
	}
	picture = split_values_picture(cpp_split_values(forest_pointer(yarf_mod), features, as.character(column$levels), if (is.null(num_bins)) 0L else as.integer(num_bins), column$name))
	print(picture)
	invisible(picture)
}

#' Plot how early features are split
#'
#' For each feature, a bar with the number of trees that split it first at each depth, where the root has depth 1. Important features are split early, as the first splits have the
#' most observations and gain the most.
#'
#' The features are ordered by the mean depth of their first split, which is written beside the bar. In a tree that never splits a feature, it counts as the depth of the
#' deepest leaf, one more than any split of the tree. So these means depend on how deep the trees are, and on \code{mtry}: with \code{mtry = 1}, all
#' features come equally early. A factor is one feature, whose first split is that of any of its levels. All features of a custom split count.
#'
#' @param yarf_mod			The YARF model
#' @param covariates		The names or numbers of columns of \code{X}. The default, \code{NULL}, is for all.
#' @param num_bars			So many features are shown at most, the earliest ones. The default is \code{20}.
#' @return 					The plot, a ggplot object, invisibly
#'
#' @seealso \code{\link{plot_split_values}} for where a feature is split, \code{\link{YARF_importance}} for how much the predictions need it
#' @references Ishwaran, H., Kogalur, U. B., Gorodeski, E. Z., Minn, A. J. and Lauer, M. S. (2010). High-dimensional variable selection for survival data. Journal of the American
#'   Statistical Association 105(489), 205-217, \doi{10.1198/jasa.2009.tm08622}.
#' @examples
#' fit = YARF(iris[, 1:4], iris$Species, num_trees = 50, mtry = 2, seed = 1, verbose = FALSE)
#' plot_first_depths(fit)
#'
#' @author Adam Kapelner
#' @export
plot_first_depths = function(yarf_mod, covariates = NULL, num_bars = 20){
	assertClass(yarf_mod, "YARF")
	assertVector(covariates, strict = TRUE, any.missing = FALSE, min.len = 1, unique = TRUE, null.ok = TRUE)
	assertCount(num_bars, positive = TRUE)
	if (is.null(covariates)){
		covariates = names(yarf_mod$X)
	}
	groups = lapply(covariates, function(covariate) feature_columns(yarf_mod, covariate))
	names = if (is.numeric(covariates)) names(yarf_mod$X)[covariates] else covariates
	picture = first_depths_picture(cpp_first_depths(forest_pointer(yarf_mod), groups, enc2utf8(names), as.integer(num_bars)))
	print(picture)
	invisible(picture)
}

#' Plot the out-of-bag predictions of a forest
#'
#' For a regression, the actual responses and the residuals (actual minus predicted), both against the out-of-bag predictions. The lines show where a prediction is exactly right. For a
#' classification, the confusion matrix: for each actual class, how many of its observations are predicted to be in each class out of bag, and the share of them.
#'
#' The points should lie evenly around the lines. A residual that rises with the prediction is usual for forests: their predictions are averages, so they are too close to the middle
#' at both ends. With weights of the observations, points are as large as their weights. More than 5,000 observations are drawn as squares, which are the darker the more
#' observations they have. The confusion matrix counts observations, whatever their weights, while the share of right predictions above it is weighted, as in
#' \code{\link{YARF_update_with_oob_results}}. Its text is left out if there are too many classes for it.
#'
#' The out-of-bag predictions are computed anew. With an \code{oob_cost_calculation_script}, the errors in the title are still the usual ones.
#'
#' @param x				The YARF model. Its predictions must be single numbers or classes.
#' @param indices		The numbers of the observations to be plotted, such as those that were not set aside for a test. The default, \code{NULL}, is for all.
#' @param ... 			Not used: other arguments are an error
#' @return 				The plot, a ggplot object, invisibly
#'
#' @seealso \code{\link{YARF_update_with_oob_results}} for the same as numbers
#' @examples
#' plot(YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 100, seed = 1, verbose = FALSE))
#' plot(YARF(iris[, 1:4], iris$Species, num_trees = 100, seed = 1, verbose = FALSE))
#'
#' @author Adam Kapelner
#' @export
plot.YARF = function(x, indices = NULL, ...){
	if (...length() > 0){
		stop("plot() of a YARF model has no other arguments than 'indices'.")
	}
	assertIntegerish(indices, lower = 1, upper = x$n, any.missing = FALSE, min.len = 1, null.ok = TRUE)
	if (!is.null(indices)){
		indices = as.integer(indices)
	}
	num_cores = as.integer(get("YARF_NUM_CORES", YARF_globals))
	picture = if (x$pred_type == "regression"){
		diagnostics_picture(cpp_oob_diagnostics(forest_pointer(x), indices, 5000L, num_cores))
	} else {
		confusion_matrix_picture(cpp_confusion_picture(forest_pointer(x), enc2utf8(x$y_levels), indices, threshold_shares(x), threshold_calibration(x), num_cores))
	}
	print(picture)
	invisible(picture)
}

#' Plot the predictions for two features
#'
#' The predictions of the forest over a grid of two features, with all others fixed, and the observations on top. For a classification, this shows the boundaries between the classes.
#'
#' For a regression, a cell is the darker the higher its prediction is, and an observation has the color of its response on the same scale. For a classification, each class has a color. The cells
#' show the predictions of \code{predict()}, and are the paler the less likely the class is by \code{predict(type = "prob")}, which does not use custom functions for the predictions: they are
#' white where the class is not more likely than others, or, with \code{\link{YARF_threshold}}, than its share.
#'
#' All other features are at their median, or their most frequent level, with the weights of the observations if there are any. The observations on top are not at these values, so many
#' of them can lie in cells of another color although the forest predicts them well. The picture is that of the forest only in this slice, and where there are few observations the forest guesses.
#'
#' @param yarf_mod			The YARF model
#' @param covariates		The names or numbers of two columns of \code{X}: those along the x and the y axis. At a factor, observations are spread a little around their level.
#' @param at				A data frame with one row, with the values of other columns if they should not be at their median or most frequent level. It may leave out columns, and \code{NA} is a
#' 							missing value. The default, \code{NULL}, is for none.
#' @param num_cells			The number of cells along an axis with numbers. The default is \code{100}.
#' @param num_points		At most so many observations are drawn, at random but always the same ones. The default is \code{1000}, and \code{0} is for none.
#' @return 					The plot, a ggplot object, invisibly
#'
#' @seealso \code{\link{predict.YARF}}
#' @examples
#' fit = YARF(iris[, 1:4], iris$Species, num_trees = 50, seed = 1, verbose = FALSE)
#' plot_boundaries(fit, c("Petal.Length", "Petal.Width"), num_cells = 40)
#' plot_boundaries(fit, c("Petal.Length", "Petal.Width"), at = data.frame(Sepal.Width = 2),
#'   num_cells = 40, num_points = 0)
#'
#' @author Adam Kapelner
#' @export
plot_boundaries = function(yarf_mod, covariates, at = NULL, num_cells = 100, num_points = 1000){
	assertClass(yarf_mod, "YARF")
	assertVector(covariates, strict = TRUE, any.missing = FALSE, len = 2, unique = TRUE)
	assertDataFrame(at, nrows = 1, null.ok = TRUE)
	assertInt(num_cells, lower = 2, upper = 2000)
	assertCount(num_points)
	columns = if (is.numeric(covariates)) covariates else match(covariates, names(yarf_mod$X))
	if (anyNA(columns) || !all(columns %in% seq_along(yarf_mod$X))){
		stop("'covariates' must be two of the columns of X.")
	}
	training = columns_with_values(yarf_mod, yarf_mod$X)
	values = numeric()
	is_set = integer()
	if (!is.null(at)){
		unknown = setdiff(names(at), names(yarf_mod$X)[-columns])
		if (length(unknown) > 0){
			stop("'at' can only have the other columns of X, not ", paste(unknown, collapse = ", "), ".")
		}
		is_set = as.integer(names(yarf_mod$X) %in% names(at))
		values = rep(NA_real_, length(training))
		for (j in which(is_set == 1)){
			value = at[[names(yarf_mod$X)[j]]]
			levels = training[[j]]$levels
			values[j] = if (is.null(levels)) as.numeric(value) else match(enc2utf8(as.character(value)), levels, incomparables = NA)
			if (is.na(values[j]) && !is.na(value)){
				stop("'at' has a level of ", names(yarf_mod$X)[j], " that is not in the training data: ", value)
			}
			if (is.na(values[j]) && !yarf_mod$use_missing_data){
				stop("'at' has a missing value, which this model cannot use: see 'use_missing_data' in ?YARF.")
			}
		}
	}
	picture = boundaries_picture(cpp_boundaries(forest_pointer(yarf_mod), training, columns[1], columns[2], as.integer(num_cells), values, is_set,
		enc2utf8(as.character(yarf_mod$y_levels)), calibration_of(yarf_mod), threshold_shares(yarf_mod), as.integer(num_points), as.integer(get("YARF_NUM_CORES", YARF_globals))))
	print(picture)
	invisible(picture)
}

#' Plot the importance of the features and their interactions
#'
#' A matrix with the importance of each feature on the diagonal, and how often two features are split right below one another in the other cells. Both together tell more than each alone: two
#' important features are often split below one another without an interaction, only because both are split often.
#'
#' The features are in the order of their importance. Blue cells on the diagonal are the darker the more important the feature is, and white if its importance is not positive. Green cells are the darker the
#' more splits of one of the two features are in a daughter of a node that is split on the other. \code{\link{first_order_interaction_investigator}} counts the trees with such splits instead, which are nearly all trees
#' for most pairs if the trees are deep. It also has the 0/1 columns of a factor one by one:
#' the levels of a factor are one feature here. All features of a custom split count.
#'
#' @param yarf_mod			The YARF model
#' @param importance		The result of \code{\link{YARF_importance}} for this model, if it is there already or should have other settings. It can be for groups of columns. The default,
#' 							\code{NULL}, is for \code{YARF_importance(yarf_mod)}.
#' @param num_features		So many features are shown at most, the most important ones. The default is \code{20}.
#' @return 					The plot, a ggplot object, invisibly
#'
#' @seealso \code{\link{YARF_importance}}, \code{\link{first_order_interaction_investigator}}
#' @references Inglis, A., Parnell, A. and Hurley, C. B. (2022). Visualizing variable importance and variable interaction effects in machine learning models. Journal of Computational and
#'   Graphical Statistics 31(3), 766-778, \doi{10.1080/10618600.2021.2007935}.
#' @examples
#' fit = YARF(iris[, 2:5], iris$Sepal.Length, num_trees = 100, seed = 1, verbose = FALSE)
#' plot_importance_matrix(fit)
#'
#' @author Adam Kapelner
#' @export
plot_importance_matrix = function(yarf_mod, importance = NULL, num_features = 20){
	assertClass(yarf_mod, "YARF")
	assertClass(importance, "YARF_importance", null.ok = TRUE)
	assertCount(num_features, positive = TRUE)
	if (is.null(importance)){
		importance = YARF_importance(yarf_mod)
	}
	table = importance$table
	groups = lapply(table$features, function(columns) feature_columns(yarf_mod, columns))
	picture = importance_matrix_picture(cpp_importance_matrix(forest_pointer(yarf_mod), groups, enc2utf8(table$name), table$importance, importance$type, importance$unit, as.integer(num_features)))
	print(picture)
	invisible(picture)
}
