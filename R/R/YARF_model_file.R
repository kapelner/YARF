#' Write a model to a file or read it
#'
#' \code{YARF_export()} writes all of a model to one file: the training data, the settings, the text of the custom functions and the trees.
#' \code{YARF_import()} makes the model from it, in any later session and on any computer. Unlike a file of \code{saveRDS()}, it does not depend on R
#' and needs no \code{serialize = TRUE}. Its format is described in the file \code{model_file_format.md} of the package.
#'
#' Out-of-bag results are computed again when the model is read, for all observations. Columns of \code{X} and \code{Xother} come back as numbers, integers,
#' logicals, characters and (ordered) factors. Other classes, such as dates, become numbers.
#'
#' @param yarf_mod 			The model. It must be completely built.
#' @param file 				The path of the file. \code{YARF_export()} replaces a file that exists.
#' @param custom_functions 	Whether the code (C++ or JavaScript) of custom functions in the file may be compiled and run. If a model has such code and this is
#' 							\code{FALSE}, the default, reading it is an error. The same is true for a formula that transforms features, as in \code{y ~ log(a)}. Say \code{TRUE} only for files that you trust: the code can do anything that you can.
#' @return 					\code{YARF_export()} returns the path, invisibly, and \code{YARF_import()} the model.
#'
#' @seealso \code{\link{YARF_serialize}} for \code{saveRDS()}
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' file = tempfile(fileext = ".yarf")
#' YARF_export(fit, file)
#' again = YARF_import(file)
#' identical(predict(again, iris[1:5, 2:4]), predict(fit, iris[1:5, 2:4]))
#'
#' # a model with custom functions, whose code is run only if you allow it
#' YARF_set_aggregation_method(fit,
#'   js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }"))
#' YARF_export(fit, file)
#' try(YARF_import(file))
#' again = YARF_import(file, custom_functions = TRUE)
#' unlink(file)
#'
#' @author Adam Kapelner
#' @export
YARF_export = function(yarf_mod, file){
	assertClass(yarf_mod, "YARF")
	assertString(file)
	
	forest = yarf_mod$forest
	settings = forest$settings
	sampling = sampling_of(yarf_mod)
	trees = cpp_forest_serialize(forest_pointer(yarf_mod))
	scripts = Filter(Negate(is.null), forest$scripts)
	types = function(data) vapply(data, function(x){
		if (is.ordered(x)) "ordered" else if (is.factor(x)) "factor" else if (is.character(x)) "character" else if (is.logical(x)) "logical" else if (is.integer(x)) "integer" else "double"
	}, character(1))
	options = list(X_types = types(yarf_mod$X), Xother_types = if (!is.null(yarf_mod$Xother)) types(yarf_mod$Xother), 
		t0 = as.numeric(yarf_mod$t0), has_oob_results = !is.null(yarf_mod$y_oob), has_oob_probabilities = !is.null(yarf_mod$prob_oob),
		balanced_classes = identical(yarf_mod$class_weights, "balanced"))
	options$calibration_scores = if (!is.null(yarf_mod$calibration)) unlist(yarf_mod$calibration$scores, use.names = FALSE)
	options$threshold = yarf_mod$threshold
	options[model_file_options] = yarf_mod[model_file_options]
	options = Filter(Negate(is.null), c(options, formula_to_options(yarf_mod)))
	
	bytes = cpp_write_model(list(
		X = columns_with_values(yarf_mod, yarf_mod$X),
		Xother = if (is.null(yarf_mod$Xother)) list() else data_columns(yarf_mod$Xother),
		y = as.numeric(yarf_mod$y),
		y_levels = if (yarf_mod$pred_type == "classification") enc2utf8(yarf_mod$y_levels) else character(),
		mtry = settings$mtry, nodesize = settings$nodesize, 
		stop_at_convergence = yarf_mod$fit_until_convergence, tolerance = yarf_mod$tolerance,
		missing_by_quantile = yarf_mod$no_missing_data_split_rule == "CONDITIONAL_ON_QUANTILE",
		max_leaves = if (is.null(yarf_mod$max_leaves)) 0L else yarf_mod$max_leaves,
		trees_per_round = if (is.null(yarf_mod$trees_per_round)) 1L else yarf_mod$trees_per_round,
		max_seconds = if (is.null(yarf_mod$max_seconds)) 0 else yarf_mod$max_seconds,
		trim_alpha = or_zero(settings$trim_alpha), shrink_lambda = or_zero(settings$shrink_lambda),
		sample_size = if (samples_are_drawn(yarf_mod)) settings$sample_size else 0L,
		replace = sampling$replace, stratify_by_class = sampling$by_class, stratum_sizes = sampling$stratum_sizes,
		strata = data_columns(Filter(Negate(is.null), list(strata = yarf_mod$strata))),
		clusters = data_columns(Filter(Negate(is.null), list(clusters = yarf_mod$clusters))),
		max_depth = if (is.null(yarf_mod$max_depth)) 0L else yarf_mod$max_depth, min_leaf_size = if (is.null(yarf_mod$min_leaf_size)) 1L else yarf_mod$min_leaf_size,
		feature_weights = as.numeric(settings$feature_weights), always_try = as.integer(settings$always_try), class_weights = as.numeric(settings$class_weights),
		splitting = splitting_of(yarf_mod),
		blocks = sampling$blocks,
		calibration = calibration_of(yarf_mod),
		weights = as.numeric(yarf_mod$weights),
		seed = settings$seed, tree_seeds = settings$tree_seeds,
		bootstrap_indices = yarf_mod$bootstrap_indices[1 : yarf_mod$num_trees],
		other_indices = if (is.null(yarf_mod$other_indices)) list() else yarf_mod$other_indices[1 : yarf_mod$num_trees],
		hooks = as.character(names(scripts)), codes = enc2utf8(as.character(scripts)),
		shared_scripts = if (is.null(yarf_mod$shared_scripts)) "" else enc2utf8(yarf_mod$shared_scripts),
		output_names = enc2utf8(as.character(yarf_mod$output_names)),
		r_options = vapply(options, option_to_text, character(1)),
		trees = trees
	))
	writeBin(bytes, file)
	invisible(file)
}

#' @rdname YARF_export
#' @export
YARF_import = function(file, custom_functions = FALSE){
	assertString(file)
	assertFlag(custom_functions)
	if (!file.exists(file)){
		stop("There is no file \"", file, "\".")
	}
	model = cpp_read_model(readBin(file, "raw", file.size(file)))
	specs = custom_function_specs()
	unknown = setdiff(model$hooks, names(specs))
	if (length(unknown) > 0){
		stop("This model has custom functions that this version of YARF does not know: ", paste(unknown, collapse = ", "))
	}
	if (length(model$hooks) > 0 && !custom_functions){
		stop("This model has custom functions (", paste(vapply(specs[model$hooks], `[[`, character(1), "arg"), collapse = ", "), 
			"), whose code would be run. If you trust the file, read it with custom_functions = TRUE.")
	}
	options = lapply(as.list(model$r_options), text_to_option)
	formula = formula_from_options(options, custom_functions)
	X = columns_to_data(model$X, options$X_types)
	scripts = stats::setNames(as.list(model$codes), model$hooks)
	classification = length(model$y_levels) > 0
	model_matrix_training_data = cpp_model_matrix(model$X, length(model$y))
	
	#the components of prepare_YARF(), in the same order
	yarf_mod = list(X = X, y = model$y, Xother = if (length(model$Xother) > 0) columns_to_data(model$Xother, options$Xother_types))
	yarf_mod["formula"] = list(formula$formula)
	yarf_mod["formula_predictors"] = list(formula$predictors)
	yarf_mod["allow_missingness_in_y"] = list(options$allow_missingness_in_y)
	yarf_mod$num_trees = if (is.null(options$num_trees)) length(model$tree_seeds) else options$num_trees
	yarf_mod["bootstrap_indices"] = list(model$bootstrap_indices)
	yarf_mod$replace = model$replace
	yarf_mod["sample_fraction"] = list(options$sample_fraction)
	for (name in c("strata", "clusters")){
		yarf_mod[name] = list(if (length(model[[name]]) > 0) columns_to_data(model[[name]], "factor")[[1]])
	}
	yarf_mod["blocks"] = list(if (model$blocks$length > 0) model$blocks$length)
	yarf_mod$circular_blocks = model$blocks$circular
	yarf_mod$oob_gap = model$blocks$gap
	yarf_mod["sample_sizes"] = list(if (length(model$stratum_sizes) > 0) sizes_of_strata(model, yarf_mod$strata))
	yarf_mod["other_indices"] = list(if (length(model$other_indices) > 0) model$other_indices)
	yarf_mod$honest = model$splitting$honest
	yarf_mod[c("mtry", "nodesize")] = list(options$mtry, options$nodesize)
	for (hook in names(specs)){
		if (!(hook %in% c("prune_if", "prox_single_node", "print_at_split_node", "print_at_leaf", "predict_if"))){
			yarf_mod[specs[[hook]]$arg] = list(scripts[[hook]])
		}
	}
	yarf_mod["shared_scripts"] = list(if (nzchar(model$shared_scripts)) model$shared_scripts)
	for (name in setdiff(model_file_options, names(yarf_mod))){
		yarf_mod[name] = list(options[[name]])
	}
	yarf_mod$pred_type = if (classification) "classification" else "regression"
	yarf_mod$t0 = as.POSIXct(if (is.null(options$t0)) Sys.time() else options$t0, origin = "1970-01-01")
	yarf_mod["y_levels"] = list(if (classification) model$y_levels)
	yarf_mod$num_y_levels = length(model$y_levels)
	yarf_mod$n = nrow(X)
	yarf_mod$p = ncol(model_matrix_training_data)
	yarf_mod$model_matrix_training_data = model_matrix_training_data
	yarf_mod$training_data_features = colnames(model_matrix_training_data)
	yarf_mod$training_columns = lapply(model$X, function(column){
		column$values = numeric()
		column
	})
	yarf_mod$predictors_which_are_factors = names(which(sapply(X, is.factor)))
	yarf_mod$no_missing_data_split_rule = if (model$missing_by_quantile) "CONDITIONAL_ON_QUANTILE" else "RANDOM"
	yarf_mod["weights"] = list(if (length(model$weights) > 0) model$weights)
	yarf_mod["output_names"] = list(if (length(model$output_names) > 0) model$output_names)
	yarf_mod["trees_per_round"] = list(if ("prepare_tree" %in% model$hooks) model$trees_per_round)
	yarf_mod["max_seconds"] = list(if (model$max_seconds > 0) model$max_seconds)
	yarf_mod["max_leaves"] = list(if (model$max_leaves > 0) model$max_leaves)
	yarf_mod["max_depth"] = list(if (model$max_depth > 0) model$max_depth)
	yarf_mod["min_leaf_size"] = list(if (model$min_leaf_size > 1) model$min_leaf_size)
	yarf_mod$factors = if (is.null(options$factors)) "dummies" else options$factors
	yarf_mod["split_rule"] = list(if (model$splitting$split_rule > 0) names(split_rules)[match(model$splitting$split_rule, split_rules)])
	yarf_mod["num_random_splits"] = list(if (model$splitting$num_random_splits > 1) model$splitting$num_random_splits)
	#those that were given: for each class and column of X
	first_features = match(seq_along(X), cpp_feature_columns(yarf_mod$training_columns)) #of each column; NA if it has none
	monotone = stats::setNames(model$splitting$monotone[first_features], names(X))
	yarf_mod["monotone"] = list(if (any(monotone %in% c(-1L, 1L))) monotone[monotone %in% c(-1L, 1L)])
	yarf_mod["class_weights"] = list(if (isTRUE(options$balanced_classes)) "balanced" else if (length(model$class_weights) > 0) stats::setNames(model$class_weights, model$y_levels))
	of_column = cpp_feature_columns(yarf_mod$training_columns)
	groups = lapply(model$splitting$interaction_groups, function(features) names(X)[sort(unique(of_column[features + 1]))])
	yarf_mod["interaction_constraints"] = list(if (length(groups) > 0) groups[lengths(groups) > 1])
	penalties = stats::setNames(model$splitting$feature_penalties[first_features], names(X))
	yarf_mod["feature_penalty"] = list(if (length(model$splitting$feature_penalties) > 0) penalties_of_columns(ifelse(is.na(penalties), 0, penalties), X, NULL))
	yarf_mod["feature_weights"] = list(if (length(model$feature_weights) > 0) stats::setNames(model$feature_weights[first_features], names(X)))
	yarf_mod["always_try"] = list(if (length(model$always_try) > 0) names(X)[first_features %in% (model$always_try + 1)])
	yarf_mod$fit_until_convergence = model$stop_at_convergence
	yarf_mod$tolerance = model$tolerance
	
	yarf_mod$forest = new.env(parent = emptyenv())
	yarf_mod$forest$scripts = scripts
	yarf_mod$forest$settings = model[c("mtry", "nodesize", "tree_seeds", "seed", "stratify_by_class", "stratum_sizes", "trim_alpha", "shrink_lambda", "class_weights", "feature_weights", "always_try")]
	yarf_mod$forest$bytes = model$trees #so the model can also be saved by saveRDS()
	class(yarf_mod) = "YARF"
	if (model$sample_size > 0){ #do not keep the samples if they can be drawn again
		drawn = yarf_mod
		drawn["bootstrap_indices"] = list(NULL)
		drawn$forest$settings$sample_size = model$sample_size
		if (identical(drawn_samples(drawn), model$bootstrap_indices)){
			yarf_mod = drawn
		} else {
			drawn$forest$settings$sample_size = NULL
		}
	}
	pointer = new_forest_pointer(yarf_mod)
	cpp_forest_deserialize(pointer, model$trees)
	yarf_mod$forest$pointer = pointer
	
	if (!is.null(model$calibration)){
		scores = matrix(options$calibration_scores, 2, dimnames = list(c("before", "after"), c("log_score", "brier_score")))
		yarf_mod$calibration = list(method = names(calibration_methods)[match(model$calibration$method, calibration_methods)], curves = model$calibration$curves, scores = as.data.frame(scores), num_prunings = 0)
	}
	yarf_mod["threshold"] = list(if (is.numeric(options$threshold)) stats::setNames(options$threshold, model$y_levels) else options$threshold)
	if (isTRUE(options$has_oob_results)){
		serialize = yarf_mod$serialize
		yarf_mod$serialize = FALSE #its bytes are there already
		yarf_mod = YARF_update_with_oob_results(yarf_mod, scripts$oob_cost, probabilities = isTRUE(options$has_oob_probabilities))
		yarf_mod["serialize"] = list(serialize)
	}
	yarf_mod
}

##private: components of a model that only R needs
model_file_options = c("allow_missingness_in_y", "num_trees", "sample_fraction", "mtry", "nodesize", "use_missing_data", "replace_missing_data_with_x_j_bar", 
	"serialize", "seed", "wait", "verbose", "debug_log", "validation_test_indices", "poisson_bootstrap", "factors", "redraw_constant")

##private: the argument sample_sizes of a model in a file, whose numbers belong to the levels of y if these are the strata
sizes_of_strata = function(model, strata){
	if (!model$stratify_by_class){
		return(stats::setNames(model$stratum_sizes, levels(strata)))
	}
	there = seq_along(model$y_levels) %in% model$y
	stats::setNames(model$stratum_sizes, model$y_levels)[there]
}

##private: a vector without missing values as text, "type:value,value,...", and back. No text from a file is ever evaluated.
option_to_text = function(x){
	values = if (is.double(x)) sprintf("%.17g", x) else as.character(x)
	paste0(typeof(x), ":", paste(values, collapse = ","))
}
text_to_option = function(text){
	type = sub(":.*", "", text)
	if (!(type %in% c("double", "integer", "logical", "character"))){
		stop("The model file is damaged: it has an option of an unknown type.", call. = FALSE)
	}
	as.vector(strsplit(sub("^[a-z]*:", "", text), ",", fixed = TRUE)[[1]], type)
}

##private: the opposite of data_columns()
columns_to_data = function(columns, types){
	data = lapply(seq_along(columns), function(j){
		column = columns[[j]]
		type = if (length(types) == length(columns)) types[j] else if (is.null(column$levels)) "double" else if (column$ordered) "ordered" else "factor"
		if (type %in% c("factor", "ordered", "character")){
			if (type == "character"){
				column$levels[column$values]
			} else {
				factor(column$values, levels = seq_along(column$levels), labels = column$levels, ordered = type == "ordered")
			}
		} else {
			as.vector(column$values, type)
		}
	})
	names(data) = vapply(columns, `[[`, character(1), "name")
	structure(data, class = "data.frame", row.names = .set_row_names(length(data[[1]])))
}
