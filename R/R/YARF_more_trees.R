#' Add trees to a model
#'
#' Builds more trees with the settings of a model. The result is the same as if all trees had been built at once: every tree gets its random numbers from the \code{seed} of the model and its own number, whether you gave a
#' \code{seed} or not.
#'
#' @section What happens with:
#' \describe{
#'   \item{\code{fit_until_convergence} and \code{max_seconds}}{The new model has the trees that there are and \code{num_trees} more, as if this number had been asked for. It has neither a rule for convergence nor a time limit any more.}
#'   \item{A model that was halted}{by \code{\link{YARF_stop}}: trees that were given up on the way are built too, and count among the new ones.}
#'   \item{Samples that you gave}{with \code{bootstrap_indices} or \code{other_indices}: those for the new trees are needed too, unless there were more than enough from the start.}
#'   \item{\code{\link{YARF_shrink}} and \code{prune = "alpha"}}{The new trees are pruned and shrunk with the same \code{alpha} and \code{lambda}. These were chosen for fewer trees: to choose \code{lambda} again, call
#'     \code{\link{YARF_shrink}} for the result.}
#'   \item{Trees that you pruned with a function of your own}{This is an error, as the new trees would not be pruned.}
#'   \item{A \code{prepare_tree_script}}{The rounds go on. Only if the last round of trees is complete, as otherwise the new trees would be prepared at another time than if all were built at once.}
#' }
#'
#' @param yarf_mod 			The YARF model, which must be complete. It stays as it is.
#' @param num_trees 			How many trees to add
#' @param bootstrap_indices 	Only for a model whose samples you gave: a list with the indices for each new tree, as in \code{\link{YARF}}
#' @param other_indices 		The same for the other indices, if the model has them
#' @return 					A new model with all trees and its out-of-bag results
#'
#' @seealso \code{\link{YARF_merge}} for models that were built apart, and \code{\link{YARF_update}} for more observations
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' more = YARF_add_trees(fit, 50)
#' at_once = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 100, seed = 1, verbose = FALSE)
#' identical(more$y_oob, at_once$y_oob)
#'
#' @author Adam Kapelner
#' @export
YARF_add_trees = function(yarf_mod, num_trees, bootstrap_indices = NULL, other_indices = NULL){
	assertClass(yarf_mod, "YARF")
	assertCount(num_trees, positive = TRUE)
	assertList(bootstrap_indices, null.ok = TRUE)
	assertList(other_indices, null.ok = TRUE)
	completed = completed_trees(yarf_mod)
	if (cpp_forest_status(forest_pointer(yarf_mod))$pruned_by_hand){
		stop("The trees were pruned by a function of your own, and the new ones would not be. Add trees first, and prune then.")
	}
	total = length(completed) + num_trees
	completed = completed[completed <= total] #of a model that was halted, the last ones can have higher numbers
	
	settings = as.list(yarf_mod$forest$settings)
	known = length(settings$tree_seeds)
	settings$tree_seeds = if (total <= known) settings$tree_seeds[seq_len(total)] else c(settings$tree_seeds, cpp_tree_seeds(settings$seed, total)[(known + 1) : total])
	#the indices of all trees, from those of the model and the new ones
	all_indices = function(old, new, name){
		if (is.null(new)){
			if (length(old) < total){
				stop("You gave '", name, "' for the trees of this model, so those for the new trees are needed too.")
			}
			return(old[seq_len(total)])
		}
		if (length(new) < num_trees){
			stop("'", name, "' must have an element for each of the ", num_trees, " new trees.")
		}
		valid = vapply(new[seq_len(num_trees)], function(rows) testIntegerish(rows, lower = 1, upper = yarf_mod$n, any.missing = FALSE), logical(1))
		if (!all(valid)){
			stop("The elements of '", name, "' must be numbers of observations, from 1 to ", yarf_mod$n, ".")
		}
		c(old[seq_len(total - num_trees)], new[seq_len(num_trees)])
	}
	samples = NULL
	if (!samples_are_drawn(yarf_mod)){
		samples = all_indices(.subset2(yarf_mod, "bootstrap_indices"), bootstrap_indices, "bootstrap_indices")
	} else if (!is.null(bootstrap_indices)){
		stop("The samples of this model are drawn, not given, so 'bootstrap_indices' cannot be given for new trees.")
	}
	others = NULL
	if (!is.null(yarf_mod$other_indices)){
		others = all_indices(yarf_mod$other_indices, other_indices, "other_indices")
	} else if (!is.null(other_indices)){
		stop("This model has no 'other_indices', so new trees cannot have them.")
	}
	assemble_model(yarf_mod, total, settings, samples, others, list(list(from = yarf_mod, which = completed, to = completed)))
}

#' Merge models of the same data
#'
#' Puts the trees of several models into one, for example of models that were built on several computers. The models must have the same data and settings, and different seeds.
#'
#' \code{num_trees}, \code{fit_until_convergence} and \code{max_seconds} may differ. The merged model has all completed trees, and neither a rule for convergence nor a time limit. Everything else that decides about the trees must be the same,
#' also the custom functions, and the \code{alpha} and \code{lambda} of \code{\link{prune_YARF_model}} and \code{\link{YARF_shrink}}: merge first, and choose these then. Models whose samples you gave can be merged with each other. Models with a
#' \code{prepare_tree_script} cannot, since their trees belong together.
#'
#' The merged model has no \code{seed} of its own. Ties between classes are broken as in the first model.
#'
#' @param ... 		Two or more YARF models, or one list of them. All must be complete. They stay as they are.
#' @return 		A new model with all trees and its out-of-bag results
#'
#' @seealso \code{\link{YARF_add_trees}}, and \code{\link{YARF_export}} for bringing models from other computers
#' @examples
#' first = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' second = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 2, verbose = FALSE)
#' both = YARF_merge(first, second)
#' both$num_trees
#' both$rmse_oob
#'
#' @author Adam Kapelner
#' @export
YARF_merge = function(...){
	models = list(...)
	if (length(models) == 1 && is.list(models[[1]]) && !inherits(models[[1]], "YARF")){
		models = models[[1]]
	}
	if (length(models) < 2 || !all(vapply(models, inherits, logical(1), "YARF"))){
		stop("Give two or more YARF models.")
	}
	first = models[[1]]
	if (!is.null(first$prepare_tree_script)){
		stop("Models with a 'prepare_tree_script' cannot be merged, as their trees depend on each other.")
	}
	#what must be the same, and how to say that it is not
	parts = function(mod){
		settings = mod$forest$settings
		scripts = Filter(Negate(is.null), mod$forest$scripts)
		scripts$converged = NULL
		sampling = sampling_of(mod)
		list(
			"features" = unname(mod$model_matrix_training_data), "names of the features" = mod$training_data_features,
			"levels of the factors" = lapply(training_columns(mod), `[[`, "levels"), "responses" = as.numeric(mod$y),
			"classes" = mod$y_levels, "kind of model" = mod$pred_type, "weights" = as.numeric(mod$weights), "clusters" = sampling$clusters, "Xother" = mod$Xother,
			"mtry" = settings$mtry, "nodesize" = settings$nodesize, "max_leaves" = or_zero(mod$max_leaves), "max_depth" = or_zero(mod$max_depth),
			"min_leaf_size" = if (is.null(mod$min_leaf_size)) 1 else as.numeric(mod$min_leaf_size), "class_weights" = as.numeric(settings$class_weights),
			"feature_weights" = as.numeric(settings$feature_weights), "always_try" = as.integer(settings$always_try), "no_missing_data_split_rule" = mod$no_missing_data_split_rule,
			"samples" = c(sampling[c("replace", "poisson", "by_class", "strata", "stratum_sizes", "row_numbers")], drawn = samples_are_drawn(mod), size = settings$sample_size), 
			"other_indices" = is.null(mod$other_indices), "custom functions" = scripts[order(names(scripts))], "shared_scripts" = mod$shared_scripts, "output_names" = mod$output_names,
			"factors" = identical(mod$factors, "ordered"), "split_rule" = splitting_of(mod)$split_rule, "num_random_splits" = splitting_of(mod)$num_random_splits, "monotone" = splitting_of(mod)$monotone,
			"interaction_constraints" = lapply(splitting_of(mod)$interaction_groups, as.integer), "feature_penalty" = splitting_of(mod)$feature_penalties, "redraw_constant" = splitting_of(mod)$redraw_constant, "honest" = splitting_of(mod)$honest, "draws_by_node" = sampling$draws_by_node,
			"alpha of prune_YARF_model()" = or_zero(settings$trim_alpha), "lambda of YARF_shrink()" = or_zero(settings$shrink_lambda),
			"method of YARF_calibrate()" = mod$calibration$method, "threshold of YARF_threshold()" = mod$threshold
		)
	}
	expected = parts(first)
	for (k in seq_along(models)[-1]){
		found = parts(models[[k]])
		differs = !mapply(identical, found, expected)
		if (any(differs)){
			stop("Model ", k, " cannot be merged with the first one, as it has another value of: ", paste(names(expected)[differs], collapse = ", "), ".")
		}
	}
	completed = lapply(models, completed_trees)
	ends = cumsum(lengths(completed))
	of_completed = function(part) unlist(Map(function(mod, which) part(mod)[which], models, completed), recursive = FALSE)
	settings = as.list(first$forest$settings)
	settings$tree_seeds = of_completed(function(mod) mod$forest$settings$tree_seeds)
	given = !samples_are_drawn(first)
	samples = if (given) of_completed(function(mod) mod$bootstrap_indices)
	#two trees with the same seed are the same tree, unless their samples were given and differ
	for (t in which(duplicated(settings$tree_seeds))){
		twin = match(settings$tree_seeds[t], settings$tree_seeds)
		if (!given || identical(as.integer(samples[[t]]), as.integer(samples[[twin]]))){
			stop("These models have trees in common, which would count twice, as they were built with the same seed.")
		}
	}
	others = if (!is.null(first$other_indices)) of_completed(function(mod) mod$other_indices)
	sources = Map(function(mod, which, end) list(from = mod, which = which, to = seq_len(length(which)) + end - length(which)), models, completed, ends)
	merged = first
	merged["seed"] = list(NULL)
	assemble_model(merged, sum(lengths(completed)), settings, samples, others, sources)
}

##private: the numbers of the trees that there are
completed_trees = function(yarf_mod){
	status_with_trees(yarf_mod)
	which(!is.na(cpp_forest_tree_sizes(forest_pointer(yarf_mod))$num_nodes))
}

##private: the status of a model, which must have trees and not be under construction
status_with_trees = function(yarf_mod){
	status = cpp_forest_status(forest_pointer(yarf_mod))
	if (status$building){
		stop("The model is still being built. Wait for it with YARF_wait(), or halt it with YARF_stop().")
	}
	if (nzchar(status$error) || status$num_trees_completed == 0){
		stop("The model has no trees", if (nzchar(status$error)) paste0(", as its construction failed: ", status$error), ".")
	}
	status
}

##private: a model like yarf_mod with copies of trees of other forests, and those built that are missing then.
##sources: lists with the model `from`, `which` of its trees and the places `to` in the new one
assemble_model = function(yarf_mod, num_trees, settings, bootstrap_indices, other_indices, sources){
	yarf_mod$num_trees = num_trees
	yarf_mod["bootstrap_indices"] = list(bootstrap_indices)
	yarf_mod["other_indices"] = list(other_indices)
	yarf_mod[c("max_seconds", "convergence_script")] = list(NULL)
	yarf_mod$fit_until_convergence = FALSE
	yarf_mod$wait = TRUE
	yarf_mod$t0 = Sys.time()
	forest = new.env(parent = emptyenv())
	forest$scripts = yarf_mod$forest$scripts
	forest$scripts["converged"] = list(NULL)
	forest$settings = settings
	yarf_mod$forest = forest
	forest$pointer = new_forest_pointer(yarf_mod)
	for (source in sources){
		cpp_forest_copy_trees(forest$pointer, forest_pointer(source$from), source$which, source$to)
	}
	cpp_forest_build(forest$pointer, as.integer(get("YARF_NUM_CORES", YARF_globals)), TRUE)
	check_output_names(yarf_mod)
	if (!is.null(yarf_mod$calibration)){
		yarf_mod = fit_calibration(yarf_mod)
	}
	YARF_update_with_oob_results(yarf_mod, yarf_mod$oob_cost_calculation_script) #with serialize = TRUE, this saves the trees too
}
