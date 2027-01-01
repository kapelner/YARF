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
#' @section The number of trees:
#' It stays the same. A model that converged (\code{fit_until_convergence = TRUE}) is built until it converges again. One with a time limit, or that was halted by \code{\link{YARF_stop}}, gets as many trees as it has, without
#' a limit.
#'
#' @section Time:
#' In general, the forest is built again, which takes as long as \code{\link{YARF}}. For models with \code{poisson_bootstrap = TRUE} (and \code{draws_by_node = TRUE}, which is then the default), only what changes in the trees is, which is faster if there are
#' few changes and takes about as long if there are many. The result is the same to the last digit, and you need not choose. Data, out-of-bag results and
#' levels of factors are only gone through again where they change, too. The first update after the model was built or loaded takes longer than the next ones, for which something is kept: see the next section. This is for regressions with squared errors and numbers, 0/1 columns or \code{factors = "dummies"} as features, without missing values, \code{weights}, custom functions,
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
#' Models of \code{\link{YARF_boost_once}}, \code{\link{YARF_offset}} and \code{\link{YARF_mixed}} cannot be updated yet, nor can the forests in them that are fitted to what another part leaves over. Fit them again with all observations.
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
	assertClass(yarf_mod, "YARF")
	assertDataFrame(X_new, null.ok = TRUE)
	assertDataFrame(Xother_new, null.ok = TRUE)
	assertNumber(stream_max_memory_cache, lower = 0, null.ok = TRUE)
	n = yarf_mod$n
	assertIntegerish(remove, lower = 1, upper = n, any.missing = FALSE, unique = TRUE, null.ok = TRUE)
	status = status_with_trees(yarf_mod)
	check_can_be_updated(yarf_mod)
	num_new = if (is.null(X_new)) 0L else nrow(X_new)
	if (num_new == 0 && length(remove) == 0){
		stop("There is nothing to update: give new observations in 'X_new' and 'y_new', or the numbers of those to take out in 'remove'.")
	}
	if (num_new == 0 && length(y_new) > 0){
		stop("'y_new' has responses, but 'X_new' has no observations for them.")
	}
	kept = setdiff(seq_len(n), remove)
	if (length(kept) + num_new == 0){
		stop("No observations are left.")
	}

	#the training data
	X = if (length(remove) == 0) yarf_mod$X else yarf_mod$X[kept, , drop = FALSE]
	y = yarf_mod$y[kept]
	classification = yarf_mod$pred_type == "classification"
	if (classification){
		y = factor(y, levels = seq_along(yarf_mod$y_levels), labels = yarf_mod$y_levels)
	}
	if (num_new > 0){
		if (is.null(y_new)){
			y_new = response_from_formula(X_new, yarf_mod)
		}
		if (length(y_new) != num_new){
			stop("'y_new' must have a response for each of the ", num_new, " new observations.")
		}
		if (classification && !(is.factor(y_new) || is.character(y_new))){
			stop("This model is a classification, so 'y_new' must be a factor, or have the names of the classes.")
		}
		if (!classification && !(is.numeric(y_new) && !is.factor(y_new))){
			stop("This model is a regression, so 'y_new' must be numeric.")
		}
		X = append_rows(X, as.data.frame(features_from_formula(X_new, yarf_mod)), "X_new")
		y = append_values(y, y_new, "y_new")
	}
	Xother = if (!is.null(yarf_mod$Xother)) yarf_mod$Xother[kept, , drop = FALSE]
	for_each = function(old, new, argument){
		if (is.null(old)){
			if (!is.null(new)){
				stop("'", argument, "_new' is given, but the model has no '", argument, "'.", call. = FALSE)
			}
			return(NULL)
		}
		if (num_new == 0){
			return(old[kept])
		}
		if (length(new) != num_new){
			stop("The model has '", argument, "', so '", argument, "_new' is needed, with a value for each of the ", num_new, " new observations.", call. = FALSE)
		}
		append_values(old[kept], new, paste0(argument, "_new"))
	}
	if (is.null(Xother) != is.null(Xother_new) && num_new > 0){
		stop(if (is.null(Xother)) "'Xother_new' is given, but the model has no 'Xother'." else "The model has 'Xother', so 'Xother_new' is needed, with a row for each new observation.")
	}
	if (!is.null(Xother) && num_new > 0){
		if (nrow(Xother_new) != num_new){
			stop("'Xother_new' must have a row for each of the ", num_new, " new observations.")
		}
		Xother = append_rows(Xother, Xother_new, "Xother_new")
	}
	groups_of = function(old, new, argument) for_each(if (!is.null(old)) as.character(old), if (!is.null(new)) as.character(new), argument)
	strata = groups_of(yarf_mod$strata, strata_new, "strata")
	if (!is.null(strata)){ #their order is that of the levels, on which the samples depend
		levels_of_strata = join_levels(levels(yarf_mod$strata), strata_new, "strata_new")
		strata = factor(strata, levels = levels_of_strata[levels_of_strata %in% strata])
	}
	clusters = groups_of(yarf_mod$clusters, clusters_new, "clusters")
	if (!is.null(clusters)){
		levels_of_clusters = join_levels(levels(yarf_mod$clusters), clusters_new, "clusters_new")
		clusters = factor(clusters, levels = levels_of_clusters[levels_of_clusters %in% clusters])
	}

	#the settings
	forest = yarf_mod$forest
	settings = forest$settings
	is_partial = status$stopped && !status$converged #by YARF_stop() or max_seconds
	sample_sizes = if (isTRUE(yarf_mod$balanced_sample_sizes)) "balanced" else yarf_mod$sample_sizes
	updated = if (!is_partial) prepare_quickly(yarf_mod, X, y, kept, num_new)
	if (is.null(updated)) utils::capture.output(updated <- prepare_YARF(
		X = X, y = y, Xother = Xother, allow_missingness_in_y = yarf_mod$allow_missingness_in_y,
		num_trees = if (is_partial) status$num_trees_completed else yarf_mod$num_trees,
		n_max_per_tree = n_max_per_tree_of(yarf_mod), replace = !isFALSE(yarf_mod$replace), sample_fraction = yarf_mod$sample_fraction, strata = strata, sample_sizes = sample_sizes, clusters = clusters,
		poisson_bootstrap = isTRUE(yarf_mod$poisson_bootstrap), honest = isTRUE(yarf_mod$honest),
		mtry = if (!is.null(yarf_mod$mtry) && yarf_mod$mtry == yarf_mod$p) "all" else yarf_mod$mtry, #the number of features can change with the levels of factors
		nodesize = yarf_mod$nodesize,
		max_leaves = yarf_mod$max_leaves, max_depth = yarf_mod$max_depth, min_leaf_size = yarf_mod$min_leaf_size, factors = if (is.null(yarf_mod$factors)) "dummies" else yarf_mod$factors,
		split_rule = yarf_mod$split_rule, num_random_splits = yarf_mod$num_random_splits, monotone = yarf_mod$monotone, interaction_constraints = yarf_mod$interaction_constraints,
		feature_penalty = yarf_mod$feature_penalty, weights = for_each(yarf_mod$weights, weights_new, "weights"), class_weights = yarf_mod$class_weights, feature_weights = yarf_mod$feature_weights,
		always_try = yarf_mod$always_try, redraw_constant = isTRUE(yarf_mod$redraw_constant), draws_by_node = isTRUE(yarf_mod$draws_by_node), trees_per_round = yarf_mod$trees_per_round,
		output_names = yarf_mod$output_names, shared_scripts = yarf_mod$shared_scripts,
		mtry_script = forest$scripts$mtry, split_vals_script = forest$scripts$split_vals, make_node_to_leaf_script = forest$scripts$make_node_to_leaf,
		cost_single_node_calc_script = forest$scripts$cost_single_node, cost_both_children_calc_script = forest$scripts$cost_both_children, node_assign_script = forest$scripts$node_assign,
		after_node_birth_function_script = forest$scripts$after_node_birth, leaf_predict_script = forest$scripts$leaf_predict, split_candidates_script = forest$scripts$split_candidates,
		split_direction_script = forest$scripts$split_direction, choose_split_script = forest$scripts$choose_split, split_priority_script = forest$scripts$split_priority,
		prepare_tree_script = forest$scripts$prepare_tree, convergence_script = if (!is_partial) forest$scripts$converged, missing_direction_script = forest$scripts$missing_direction,
		aggregation_script = forest$scripts$aggregation, oob_cost_calculation_script = forest$scripts$oob_cost,
		use_missing_data = yarf_mod$use_missing_data, no_missing_data_split_rule = yarf_mod$no_missing_data_split_rule,
		serialize = FALSE, seed = settings$seed, fit_until_convergence = yarf_mod$fit_until_convergence && !is_partial, tolerance = yarf_mod$tolerance, verbose = FALSE
	))
	for (name in c("seed", "verbose", "serialize", "debug_log", "formula", "formula_predictors")){
		updated[name] = list(.subset2(yarf_mod, name))
	}
	updated$wait = TRUE
	updated$threshold = threshold_for(yarf_mod$threshold, updated$y_levels) #NULL if there is none
	#what prepare_YARF() does not know: a merged forest has other seeds, and the leaves may be changed after all trees are built
	updated$forest$settings$tree_seeds = settings$tree_seeds[seq_len(updated$num_trees)]
	updated$forest$settings[c("trim_alpha", "shrink_lambda")] = settings[c("trim_alpha", "shrink_lambda")]
	updated["row_numbers"] = list(numbers_of_rows(yarf_mod, kept, num_new))
	updated$stream_max_memory_cache = if (is.null(stream_max_memory_cache)) cache_limit_of(yarf_mod) else stream_max_memory_cache
	updated$forest$pointer = new_forest_pointer(updated)
	cpp_forest_update_from(updated$forest$pointer, forest_pointer(yarf_mod), kept) #if that is possible, the engine takes over what is the same in the old trees. The result does not depend on it

	cpp_forest_build(updated$forest$pointer, as.integer(get("YARF_NUM_CORES", YARF_globals)), TRUE)
	check_output_names(updated)
	if (!is.null(yarf_mod$calibration)){
		updated = fit_calibration(updated, yarf_mod$calibration$method)
	}
	YARF_update_with_oob_results(updated, updated$oob_cost_calculation_script, probabilities = !is.null(yarf_mod$prob_oob)) #with serialize = TRUE, this saves the trees too
}

##private: What prepare_YARF() makes of these data and the settings of the model, for models whose trees the engine updates: only the new rows are made numbers, and all else is taken over. This is the same as
##long as the columns of the matrix are, so NULL if the levels of a factor change. It is also NULL whenever something else could be different; then all is prepared again. The arguments were checked before.
prepare_quickly = function(yarf_mod, X, y, kept, num_new){
	forest = yarf_mod$forest
	settings = forest$settings
	n = nrow(X)
	if (is.null(forest$components) || !cpp_forest_is_plain(forest_pointer(yarf_mod)) || !identical(yarf_mod$factors, "dummies") || !isTRUE(yarf_mod$use_missing_data) || anyNA(y) ||
			!is.null(yarf_mod$Xother) || !is.null(yarf_mod$max_seconds) || isTRUE(yarf_mod$fit_until_convergence) || (!is.null(yarf_mod$nodesize) && yarf_mod$nodesize >= n)){
		return(NULL)
	}
	columns = training_columns(yarf_mod)
	for (j in seq_along(columns)){
		if (is.null(columns[[j]]$levels)){
			next
		}
		levels_now = if (is.factor(X[[j]])){
			if (nlevels(X[[j]]) > length(columns[[j]]$levels)) X[[j]] = factor(X[[j]]) #without those that the new rows know but do not have
			levels(X[[j]])[tabulate(X[[j]], nlevels(X[[j]])) > 0]
		} else {
			levels(as.factor(X[[j]])) #characters, whose order is that of this session
		}
		if (!identical(enc2utf8(levels_now), columns[[j]]$levels)){
			return(NULL)
		}
	}
	matrix = yarf_mod$model_matrix_training_data
	if (length(kept) < nrow(matrix)){
		matrix = matrix[kept, , drop = FALSE]
	}
	if (num_new > 0){
		matrix = rbind(matrix, cpp_model_matrix(columns_with_values(yarf_mod, X[seq(n - num_new + 1, n), , drop = FALSE]), num_new))
	}
	updated = unclass(yarf_mod)[intersect(forest$components, names(yarf_mod))] #without the results, and one that is NULL may be missing
	updated$X = X
	updated$y = y
	updated$n = n
	updated$model_matrix_training_data = matrix
	updated$validation_test_indices = cpp_validation_order(n, settings$seed, integer())
	updated$t0 = Sys.time()
	updated$forest = new.env(parent = emptyenv())
	updated$forest$components = forest$components
	updated$forest$scripts = forest$scripts
	settings$sample_size = sample_size_of(n, n_max_per_tree_of(yarf_mod), yarf_mod$sample_fraction, TRUE, NULL, FALSE) #the engine has said that it is not honest
	updated$forest$settings = settings
	class(updated) = "YARF"
	updated
}

##private: stops for models that have a forest but are more than that
check_is_a_forest = function(yarf_mod){
	made_by = c(YARF_boosted_once = "YARF_boost_once", YARF_offset = "YARF_offset", YARF_mixed = "YARF_mixed")[class(yarf_mod)[1]]
	if (!is.na(made_by)){
		stop("Must inherit from class 'YARF'. YARF_update() cannot update models of ", made_by, "() yet. Fit the model again with all observations.", call. = FALSE)
	}
}

##private: stops if the settings of a model do not say what its trees would be for other observations
check_can_be_updated = function(yarf_mod){
	if (!is.null(yarf_mod$part_of)){
		stop("This forest is a part of a model of ", yarf_mod$part_of, "(). Its responses are what the other part leaves over, which would be something else with other observations, so YARF_update() cannot update it. Fit the whole model again.", call. = FALSE)
	}
	if (cpp_forest_status(forest_pointer(yarf_mod))$pruned_by_hand){
		stop("The trees were pruned by a function of your own, and those for other observations would not be. Update the model first, and prune then.", call. = FALSE)
	}
	if (!samples_are_drawn(yarf_mod) || !is.null(yarf_mod$other_indices)){
		stop("The samples of this model were given ('bootstrap_indices' or 'other_indices', as YARFCART() does too), so there are none for other observations. Build it again with new ones.", call. = FALSE)
	}
	if (isTRUE(yarf_mod$replace_missing_data_with_x_j_bar)){
		stop("Missing values of this model were replaced by averages, which would be others now, and the model does not know any more where they were. Build it again.", call. = FALSE)
	}
}

##private: the threshold of YARF_threshold() for other classes than those of the model. Shares that were given are for certain classes, and nobody has said what they are for others
threshold_for = function(threshold, y_levels){
	if (!is.numeric(threshold)){
		return(threshold)
	}
	if (!setequal(names(threshold), y_levels)){
		stop("The threshold of this model has numbers for the classes ", paste(names(threshold), collapse = ", "), ", but the classes would be ", paste(y_levels, collapse = ", "), 
			". Remove it first, with YARF_threshold(model, \"none\"), and set it again for the new model.", call. = FALSE)
	}
	threshold[y_levels]
}

##private: the argument n_max_per_tree, NULL if it was not given. Models of older versions only know the size of the samples.
n_max_per_tree_of = function(yarf_mod){
	if (!is.null(yarf_mod$n_max_per_tree)){
		return(yarf_mod$n_max_per_tree)
	}
	settings = yarf_mod$forest$settings
	usual = sample_size_of(yarf_mod$n, NULL, yarf_mod$sample_fraction, !isFALSE(yarf_mod$replace), if (length(settings$stratum_sizes) > 0) settings$stratum_sizes, isTRUE(yarf_mod$honest))
	if (settings$sample_size != usual) settings$sample_size
}

##private: With draws_by_node, how often an observation is in a Poisson bootstrap sample depends on its number, so that it does not change if others are taken out. The new observations get the numbers after
##the last one. NULL: the numbers are 1, 2, ..., or do not matter.
numbers_of_rows = function(yarf_mod, kept, num_new){
	if (!isTRUE(yarf_mod$draws_by_node) || !isTRUE(yarf_mod$poisson_bootstrap)){
		return(NULL)
	}
	numbers = if (is.null(yarf_mod$row_numbers)) seq_len(yarf_mod$n) else yarf_mod$row_numbers
	if (utils::tail(numbers, 1) > .Machine$integer.max - num_new){
		stop("The observations of this model have used up all numbers. Build it again.", call. = FALSE)
	}
	numbers = c(numbers[kept], utils::tail(numbers, 1) + seq_len(num_new))
	if (!identical(as.integer(numbers), seq_along(numbers))) as.integer(numbers)
}

##private: the response of a model from a formula in new data
response_from_formula = function(X_new, yarf_mod){
	formula = yarf_mod$formula
	if (is.null(formula)){
		stop("'y_new' is missing: the responses of the new observations.", call. = FALSE)
	}
	unknown = setdiff(all.vars(formula[[2]]), names(X_new))
	if (length(unknown) > 0){
		stop("'X_new' does not have the response of the formula (", paste(unknown, collapse = ", "), "), so give 'y_new'.", call. = FALSE)
	}
	plain_columns(eval(formula[[2]], X_new, environment(formula)), "y")[[1]]
}

##private: old and new levels in one order. The new values are a factor whose order counts, if it has all old levels in their order, or anything else.
join_levels = function(old, new, argument){
	if (is.factor(new)){
		known = levels(new)[levels(new) %in% old]
		if (identical(known, old)){
			return(levels(new))
		}
	}
	new_levels = if (is.factor(new)) levels(new) else sort(unique(as.character(new)))
	c(old, setdiff(new_levels, old))
}

##private: a column with new values. argument: which one it is, for messages
append_values = function(old, new, argument){
	wrong = function() stop("'", argument, "' has values of class ", class(new)[1], ", and those of the model are of class ", class(old)[1], ".", call. = FALSE)
	if (all(is.na(new)) && is.logical(new)){ #NA fits everywhere
		return(old[c(seq_along(old), rep(NA_integer_, length(new)))])
	}
	if (is.character(old)){
		if (!is.character(new) && !is.factor(new)) wrong()
		return(c(old, as.character(new)))
	}
	if (is.factor(old)){
		if (!is.character(new) && !is.factor(new)) wrong()
		unknown = setdiff(as.character(new[!is.na(new)]), levels(old))
		all_levels = join_levels(levels(old), new, argument)
		if (is.ordered(old) && length(unknown) > 0 && !(is.factor(new) && identical(all_levels, levels(new)))){
			stop("'", argument, "' has levels that the model does not know (", paste(unknown, collapse = ", "), "), and their place in the order is not known. Make it an ordered factor with all levels.", call. = FALSE)
		}
		return(structure(c(match(levels(old), all_levels)[as.integer(old)], match(as.character(new), all_levels)), levels = all_levels, class = class(old)))
	}
	if (is.numeric(old) || is.logical(old)){
		if (!is.numeric(new) && !is.logical(new)) wrong()
		return(c(old, new))
	}
	if (!identical(class(old), class(new))) wrong()
	c(old, new)
}

##private: a data frame with new rows. Columns are found by their names.
append_rows = function(old, new, argument){
	unknown = setdiff(names(old), names(new))
	if (length(unknown) > 0){
		stop("'", argument, "' does not have these columns of the training data: ", paste(unknown, collapse = ", "), ".", call. = FALSE)
	}
	ignored = setdiff(names(new), names(old))
	if (length(ignored) > 0){
		warning("'", argument, "' has columns that the training data do not have, which are ignored: ", paste(ignored, collapse = ", "), ".", call. = FALSE)
	}
	columns = Map(function(column, name) append_values(column, new[[name]], paste0(argument, "$", name)), unname(as.list(old)), names(old))
	structure(stats::setNames(columns, names(old)), class = "data.frame", row.names = .set_row_names(nrow(old) + nrow(new)))
}
