#' Importance of the variables
#'
#' How much each variable, or group of variables, matters for the predictions of the forest.
#'
#' With \code{type = "permutation"}, the only type so far, the importance of a variable is how much the out-of-bag loss of the forest rises when the values of the variable are permuted among
#' the observations (Breiman, 2001). Permuting takes away what the variable tells, and leaves all else as it is. The loss is the mean squared error for a regression, the misclassification rate for a classification, or
#' the average cost of your \code{oob_cost_calculation_script}. If the model has \code{weights}, the errors are weighted. The trees are not built again, unless you ask for standard errors.
#'
#' Around 0, the forest is as good without the variable. Values can be negative, by chance. A variable that no tree splits on has exactly 0. The size is that of the loss: for a squared error, the root of
#' the importance is in units of the response.
#'
#' @section Correlated variables:
#' Permuting makes observations that cannot exist if variables are correlated, such as homes with 200 square meters and one room. The forest must \emph{extrapolate} there, where it has seen no data, and its errors at such places
#' count as importance (Hooker et al., 2021). Also, correlated variables stand in for each other in the trees, so the importance of what they tell is divided among them. Two remedies: permute
#' them together, as one group, or leave a variable out, build the forest again and compare the errors. \code{\link{cov_importance_test}} tests whether a variable helps at all.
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
#' @param type 				The type of importance. So far, there is only \code{"permutation"}.
#' @param covariates 		The names or numbers of the columns of \code{X} whose importance you want. A list has a group in each element, whose columns are permuted together, and the names of the list are those of the
#'   groups. Groups may overlap. The default, \code{NULL}, is for all columns, each by itself. A factor is one variable.
#' @param num_permutations 	The importance is the mean over so many permutations. More of them give less noise and take longer. The default is 5.
#' @param num_subsamples 	The number of subsamples for standard errors. The default, 0, is for none. 100 is a good number.
#' @param subsample_size 	The number of observations in each subsample. The default, \code{NULL}, is for a fifth of them.
#' @param seed 				A seed for other permutations and subsamples. The default, \code{NULL}, is for the seed of the model, so the same call gives the same result.
#' @return 					A list of class \code{YARF_importance}, the same for all types, with
#'   \itemize{
#'     \item \code{table}: a data frame with a row for each variable or group, from the highest to the lowest importance; ties are in the order of the columns or groups. Its columns are \code{name}, \code{importance},
#'       \code{standard_error} (\code{NA} without subsamples) and \code{features}, a list with the names of the columns of \code{X} in the group;
#'     \item \code{type}: that of the importance;
#'     \item \code{loss}: the out-of-bag loss of the forest as it is, and \code{unit}: what the loss is. The importance is in the same units.
#'   }
#'
#' @seealso \code{\link{plot.YARF_importance}}, \code{\link{cov_importance_test}} for tests, \code{\link{query_variable_counts}} for how often variables are used
#' @references Breiman, L. (2001). Random forests. Machine Learning 45(1), 5-32, \doi{10.1023/A:1010933404324}.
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
#'
#' # the petals as one group, with standard errors
#' YARF_importance(fit, num_subsamples = 20,
#'   covariates = list(petals = c("Petal.Length", "Petal.Width"), sepals = "Sepal.Width"))
#'
#' @author Adam Kapelner
#' @export
YARF_importance = function(yarf_mod, type = "permutation", covariates = NULL, num_permutations = 5, num_subsamples = 0, subsample_size = NULL, seed = NULL){
	assertClass(yarf_mod, "YARF")
	assertChoice(type, cpp_importance_types())
	assertCount(num_permutations, positive = TRUE)
	assertCount(num_subsamples)
	assertCount(subsample_size, positive = TRUE, null.ok = TRUE)
	assertNumber(seed, finite = TRUE, null.ok = TRUE)
	if (num_subsamples == 0 && !is.null(subsample_size)){
		stop("'subsample_size' has no effect without 'num_subsamples'.")
	}
	if (num_subsamples == 1){
		stop("Standard errors need at least two subsamples.")
	}
	if (num_subsamples > 0 && (!samples_are_drawn(yarf_mod) || !is.null(yarf_mod$other_indices))){
		stop("The 'bootstrap_indices' or 'other_indices' of this model were given or come from a file, so YARF cannot draw samples from a part of the observations: there are no standard errors.")
	}
	
	if (is.null(covariates)){
		covariates = names(yarf_mod$X)
	}
	groups = if (is.list(covariates)) covariates else as.list(covariates)
	assertList(groups, min.len = 1)
	features = lapply(groups, function(group){
		assertVector(group, strict = TRUE, any.missing = FALSE, min.len = 1, unique = TRUE, .var.name = "covariates")
		columns = feature_columns(yarf_mod, group)
		attr(columns, "names_in_X") = if (is.numeric(group)) names(yarf_mod$X)[group] else as.character(group)
		columns
	})
	names_in_X = lapply(features, attr, "names_in_X")
	name = vapply(names_in_X, paste, character(1), collapse = ", ")
	if (!is.null(names(groups))){
		name = ifelse(nzchar(names(groups)), names(groups), name)
	}
	
	result = cpp_importance(forest_pointer(yarf_mod), type, lapply(features, as.integer), as.integer(num_permutations), as.integer(num_subsamples),
		if (is.null(subsample_size)) 0L else as.integer(subsample_size), if (is.null(seed)) yarf_mod$forest$settings$seed else floor(seed),
		as.integer(get("YARF_NUM_CORES", YARF_globals)))
	unknown_as_NA = function(x) replace(x, is.nan(x), NA)
	table = data.frame(name = unname(name[result$group]), importance = unknown_as_NA(result$value), standard_error = unknown_as_NA(result$standard_error), stringsAsFactors = FALSE)
	table$features = unname(names_in_X[result$group])
	structure(list(table = table, type = type, loss = unknown_as_NA(result$loss), unit = result$unit), class = "YARF_importance")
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
