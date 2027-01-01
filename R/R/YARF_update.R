#' Update a model with other observations
#'
#' Adds observations to the training data of a model, takes some out, or both, and gives the forest for these data. The result is the same as if \code{\link{YARF}} had been called with all of them, first the old ones that
#' stay, in their order, and then the new ones, and with the \code{seed} and the settings of the model. It is not an approximation, and does not depend on how often a model is updated.
#'
#' @section What is computed again:
#' Whatever \code{\link{YARF}} takes from the data: the levels of the factors, the defaults of \code{mtry} and the like if you did not choose them, the size of the samples if it is a share of the observations, weights and
#' sizes that are \code{"balanced"}, the correction of \code{\link{YARF_calibrate}}, and the shares of the classes for \code{\link{YARF_threshold}} if you did not give them. New levels of a factor come after the known ones, unless the new column is a factor that has all known levels in the same order: then
#' the order is that of the new one, as it matters for ordered factors. \code{alpha} and \code{lambda} of \code{\link{prune_YARF_model}} and \code{\link{YARF_shrink}} stay as they are. To choose \code{lambda} again, call
#' \code{\link{YARF_shrink}} for the result.
#'
#' For a time series, with \code{blocks} or \code{oob_gap}, the order of the observations matters: the new ones must be those that come after all others. If you take out some in the middle, those before and after them
#' become neighbors, as in \code{\link{YARF}} for these data. There is no check of \code{times}.
#'
#' @section The number of trees:
#' It stays the same. A model that converged (\code{fit_until_convergence = TRUE}) is built until it converges again. One with a time limit, or that was halted by \code{\link{YARF_stop}}, gets as many trees as it has, without
#' a limit.
#'
#' @section Time:
#' In general, the forest is built again, which takes as long as \code{\link{YARF}}. For models with \code{poisson_bootstrap = TRUE} (and \code{draws_by_node = TRUE}, which is then the default), only what changes in the trees is, which is faster if there are
#' few changes and takes about as long if there are many. The result is the same to the last digit, and you need not choose. The out-of-bag results
#' are only computed again where they change, too. The first update after the model was built or loaded takes longer than the next ones, for which something is kept: see the next section. This is for regressions with squared errors and numbers, 0/1 columns or \code{factors = "dummies"} as features, without missing values, \code{weights}, custom functions,
#' \code{honest}, \code{max_leaves}, \code{min_leaf_size}, \code{split_rule}, constraints, \code{feature_weights}, \code{always_try}, pruning or shrinking. \code{nodesize}, \code{mtry}, \code{max_depth}, \code{sample_fraction} and
#' \code{redraw_constant} can be chosen.
#'
#' @section Memory:
#' A model that is updated in this way keeps about 4 bytes for each value of \code{X} and 1.5 for each observation and tree, and after an update up to 30 more for each observation and tree: a gigabyte for 500 trees and 64,000
#' observations. It is there as long as the model is, and is not saved with it. \code{stream_max_memory_cache} is the limit, by default that of the model, which is 2 gigabytes if you did not choose another one in
#' \code{\link{YARF}}. Above it, the model keeps this for some trees only. The others are updated too, not built again, and all have the same result as without a limit. Only the time differs. Most of the gain of an update
#' comes from the old trees and not from this memory, so a low limit, or \code{0} for none of it, still leaves an update much faster than a new forest if little has changed. The limit is that of each model: if you keep the
#' old one too, it has its own.
#'
#' @section Models that cannot be updated:
#' It is an error if the settings of a model do not say what its trees would be for other observations: if you gave the samples (\code{bootstrap_indices}, as \code{\link{YARFCART}} does too, or \code{other_indices}), if you
#' pruned the trees with a function of your own, or if missing values were replaced by averages (\code{replace_missing_data_with_x_j_bar = TRUE}), as the model does not know any more which values these are. The same holds if a class comes or goes and you gave \code{\link{YARF_threshold}} numbers for the classes. If the model has
#' \code{weights}, \code{strata}, \code{clusters} or \code{Xother}, those of the new observations are needed.
#'
#' Models of \code{\link{YARF_boost_once}}, \code{\link{YARF_offset}}, \code{\link{YARF_mixed}} and \code{\link{YARF_local_linear}} cannot be updated yet, nor can the forests in them that are fitted to what another part leaves over. Fit them again with all observations.
#'
#' With a formula that learns something from the data, such as \code{y ~ scale(x)}, the new observations are transformed as those of the model were, as in predictions.
#'
#' @section Models with \code{draws_by_node} and \code{poisson_bootstrap}:
#' If both are \code{TRUE}, an observation keeps its number when others are taken out, and new ones get the numbers after the last one that the model had. How often an observation is in the sample of a tree depends on its
#' number. So if you only add observations, the result is that of \code{\link{YARF}} for all of them, as always. If you took some out, it is that of \code{\link{YARF}} for observations with these numbers, which is another
#' forest than for the numbers 1, 2, ..., but as random as this one: the samples do not depend on the data.
#'
#' @param yarf_mod 		The YARF model, which must be complete. It stays as it is.
#' @param X_new 		A data frame with the new observations. It needs the columns of the training data, in any order; others are ignored with a warning. For a model from a formula, the data with its variables.
#' 						\code{NULL}: there are none.
#' @param y_new 		Their responses. For a model from a formula, they can be left out if \code{X_new} has the response.
#' @param remove 		The numbers of the observations to take out, as rows of the training data \code{yarf_mod$X}, or \code{NULL}
#' @param weights_new,strata_new,clusters_new,Xother_new 	For the new observations what \code{weights}, \code{strata}, \code{clusters} and \code{Xother} of \code{\link{YARF}} are for the others. Needed if the model has
#' 						them, and only then
#' @param stream_max_memory_cache 	How much memory the new model may keep for its next update, in gigabytes: see the section on memory. \code{NULL}: as much as \code{yarf_mod}. The new model remembers it
#' @return 				A new model with its out-of-bag results
#'
#' @references Gehrke, J., Ganti, V., Ramakrishnan, R. and Loh, W.-Y. (1999). BOAT: optimistic decision tree construction. Proceedings of the 1999 ACM SIGMOD International Conference on Management of Data, 169-180,
#'   \doi{10.1145/304182.304197}, for growing again only what has changed, and the bounds that tell where the best split can be.
#'
#'   Alsabti, K., Ranka, S. and Singh, V. (1998). CLOUDS: a decision tree classifier for large datasets. Proceedings of the 4th International Conference on Knowledge Discovery and Data Mining, 2-8, and
#'
#'   Jin, R. and Agrawal, G. (2003). Efficient decision tree construction on streaming data. Proceedings of the 9th ACM SIGKDD International Conference on Knowledge Discovery and Data Mining, 571-576,
#'   \doi{10.1145/956750.956821}, for looking only at the splits that these bounds leave.
#'
#'   Utgoff, P. E. (1994). An improved algorithm for incremental induction of decision trees. Machine Learning Proceedings 1994, 318-325, \doi{10.1016/B978-1-55860-335-6.50046-5}, for moving a cut.
#'
#'   Brophy, J. and Lowd, D. (2020). DART: data addition and removal trees. \href{https://arxiv.org/abs/2009.05567v1}{arXiv:2009.05567v1}, and
#'
#'   Wang, S., Shen, Z., Qiao, X., Zhang, T. and Zhang, M. (2025). DynFrs: an efficient framework for machine unlearning in random forest. International Conference on Learning Representations,
#'   \href{https://arxiv.org/abs/2410.01588}{arXiv:2410.01588}, for random forests with exact insertion and deletion.
#'
#' @seealso \code{\link{YARF_add_trees}} for more trees instead of more observations
#' @examples
#' fit = YARF(iris[1:100, 2:4], iris$Sepal.Length[1:100], num_trees = 50, seed = 1, verbose = FALSE)
#' more = YARF_update(fit, iris[101:150, 2:4], iris$Sepal.Length[101:150])
#' at_once = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' identical(more$y_oob, at_once$y_oob)
#'
#' # only the last 100 observations: new ones come in and the oldest ones go
#' fit = YARF(iris[1:100, 2:4], iris$Sepal.Length[1:100], num_trees = 50, seed = 1, verbose = FALSE)
#' moved = YARF_update(fit, iris[101:120, 2:4], iris$Sepal.Length[101:120], remove = 1:20)
#' moved$n
#'
#' @author Adam Kapelner
#' @export
YARF_update = function(yarf_mod, X_new = NULL, y_new = NULL, remove = NULL, weights_new = NULL, strata_new = NULL, clusters_new = NULL, Xother_new = NULL, stream_max_memory_cache = NULL){
	check_is_a_forest(yarf_mod)
	arguments = given()
	if (is.data.frame(X_new) && nrow(X_new) > 0){
		if (is.null(y_new)) arguments$y_new = response_from_formula(X_new, yarf_mod)
		arguments$X_new = as.data.frame(features_from_formula(X_new, yarf_mod))
		for (name in intersect(names(arguments$X_new), names(yarf_mod$X))) arguments$X_new[[name]] = texts_like(arguments$X_new[[name]], yarf_mod$X[[name]])
		if (!is.null(yarf_mod$y_levels)) arguments["y_new"] = list(texts_like(arguments$y_new, factor(yarf_mod$y_levels, levels = yarf_mod$y_levels)))
	}
	for (name in intersect(c("X_new", "Xother_new"), names(arguments))) if (is.data.frame(arguments[[name]]) && nrow(arguments[[name]]) == 0) arguments[name] = list(NULL)
	pointer = engine_model("update", arguments, list(yarf_mod))
	
	#the features with the types that they had
	data = cpp_of_model("data", pointer, NULL, list(), caller_for(list()))
	kept = setdiff(seq_len(yarf_mod$n), remove)
	X = Map(function(old, new, name) if (is.factor(old)) structure(new, class = class(old)) else if (is.null(arguments$X_new)) old[kept] else
		c(old[kept], if (is.character(old)) as.character(arguments$X_new[[name]]) else arguments$X_new[[name]]), as.list(yarf_mod$X), data, names(data))
	updated = like_model(pointer, yarf_mod, structure(X, class = "data.frame", row.names = .set_row_names(length(data[[1]]))))
	if (is.null(yarf_mod$prob_oob) || !is.null(updated$prob_oob)) updated else YARF_update_with_oob_results(updated, probabilities = TRUE)
}

##private: stops for models that have a forest but are more than that
check_is_a_forest = function(yarf_mod){
	made_by = c(YARF_boosted_once = "YARF_boost_once", YARF_offset = "YARF_offset", YARF_mixed = "YARF_mixed", YARF_local_linear = "YARF_local_linear")[class(yarf_mod)[1]]
	if (!is.na(made_by)){
		stop("This is no model of YARF(), but of ", made_by, "(), and YARF_update() cannot update these yet. Fit the model again with all observations.", call. = FALSE)
	}
	forest_pointer(yarf_mod) #or an error
}

##private: characters as factors, with the levels of the model and the new ones in the order that R gives them: sorted if the column of the model has characters too, which the engine does not know, and otherwise the new ones last
texts_like = function(new, old){
	if (!is.character(new) && !(is.character(old) && is.factor(new))){
		return(new)
	}
	new = as.character(new)
	factor(new, levels = if (is.factor(old)) union(levels(old), sort(unique(new))) else levels(factor(c(old, new))))
}

##private: the response of a model from a formula in new data
response_from_formula = function(X_new, yarf_mod){
	formula = yarf_mod$formula
	if (is.null(formula)){
		return(NULL)
	}
	unknown = setdiff(all.vars(formula[[2]]), names(X_new))
	if (length(unknown) > 0){
		stop("'X_new' does not have the response of the formula (", paste(unknown, collapse = ", "), "), so give 'y_new'.", call. = FALSE)
	}
	plain_columns(eval(formula[[2]], X_new, environment(formula)), "y")[[1]]
}
