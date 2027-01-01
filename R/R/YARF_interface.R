#How R calls the engine. All checks, defaults, warnings and computations are in the C++ interface that all languages share (src/yarf.hpp). R only gives it the arguments by their names, and its results the types of R.

##private: the arguments that the function which calls this was given, by their names. What is left out gets its default from the engine; the defaults in R's functions are there to be read.
given = function(without = "yarf_mod"){
	frame = parent.frame()
	names = setdiff(names(formals(sys.function(sys.parent()))), c(without, "..."))
	names = names[!vapply(names, function(name) eval(call("missing", as.name(name)), frame), logical(1))]
	others = if ("..." %in% names(formals(sys.function(sys.parent())))) eval(quote(list(...)), frame)
	arguments = c(mget(names, envir = frame), others)
	if (length(others) > 0 && (is.null(names(others)) || !all(nzchar(names(others))))){
		stop("The arguments in '...' need their names.", call. = FALSE)
	}
	if (anyDuplicated(names(arguments))){
		stop("The argument '", names(arguments)[anyDuplicated(names(arguments))], "' is there twice.", call. = FALSE)
	}
	arguments
}
##private: predict() must accept '...', so a misspelled argument would silently give plain predictions
no_others = function(...){
	if (...length() == 0){
		return(invisible())
	}
	names = names(match.call(expand.dots = FALSE)$...)
	stop("predict() for this model does not know ", if (any(nzchar(names))) paste0("the argument(s) ", paste0("'", names[nzchar(names)], "'", collapse = ", ")) else "an argument without a name", ".",
		if ("newdata" %in% names) " The data are 'new_data'.", " See its help page.", call. = FALSE)
}
##private: calls the function `what` of a model
engine = function(what, yarf_mod, arguments = list(), on_step = NULL) cpp_of_model(what, forest_pointer(yarf_mod), corrections_of(yarf_mod), with_factors(arguments), caller_for(arguments, on_step))
##private: calls a function that needs no model, or several
engine_function = function(what, arguments = list(), on_step = NULL, models = list()) cpp_of_engine(what, lapply(models, forest_pointer), with_factors(arguments), caller_for(arguments, on_step))
##private: calls a function that makes a model, and returns the pointer to it
engine_model = function(what, arguments = list(), models = list()){
	scripts = unlist(lapply(models, function(yarf_mod) as.list(yarf_mod$forest$scripts)))
	cpp_new_model(what, lapply(models, forest_pointer), lapply(models, corrections_of), with_factors(arguments), caller_for(c(arguments, scripts)))
}
##private: what belongs to a copy of a model, and not to its trees
corrections_of = function(yarf_mod) list(calibration = .subset2(yarf_mod, "calibration"), threshold = .subset2(yarf_mod, "threshold"))
##private: characters in tables and groups as factors, whose levels R sorts by the locale
with_factors = function(arguments){
	as_factors = function(table){
		table = as.data.frame(table, optional = TRUE)
		texts = vapply(table, is.character, logical(1))
		table[texts] = lapply(table[texts], as.factor)
		table
	}
	for (name in names(arguments)){
		if (is.data.frame(arguments[[name]]) && !identical(name, "results")){
			arguments[[name]] = as_factors(arguments[[name]])
		} else if (name %in% c("strata", "clusters") && is.character(arguments[[name]])){
			arguments[[name]] = factor(arguments[[name]])
		} else if (is.list(arguments[[name]]) && inherits(arguments[[name]], c("YARF_importance", "YARF_rules"))){
			arguments[[name]] = unclass(arguments[[name]])
		}
	}
	arguments
}
##private: what R does for the engine, see Caller in src/yarf.hpp
caller_for = function(arguments, on_step = NULL, has_code = has_scripts(arguments)){
	list(
		num_cores = as.integer(get("YARF_NUM_CORES", YARF_globals)),
		print = function(text) cat(text),
		warn = function(text) warning(text, call. = FALSE),
		draw_seed = function() floor(runif(1, 0, 2^31)), #so that set.seed() makes models reproducible
		show = function(text) message(text, appendLF = FALSE),
		on_step = on_step,
		toolchain = if (has_code) list(compiler = custom_functions_compiler(), depends = custom_functions_depends(), header_dir = system.file("include", package = "YARF"),
			cache_dir = path.expand(getOption("YARF.cache.dir", tools::R_user_dir("YARF", "cache"))), temp_dir = tempdir(), animate = can_spin())
	)
}
##private: is there a custom function that may have to be compiled? The settings of the compiler take longer to read than a small forest takes to grow
has_scripts = function(arguments) any(vapply(names(arguments), function(name)
	if (grepl("_scripts?$", name)) is.character(arguments[[name]]) && any(nzchar(arguments[[name]])) else name == "second" && has_scripts(arguments[[name]]), logical(1)))
##private: tables as data frames, also those in lists
table_names = c("table", "tried", "conditions", "penalties", "history", "points", "squares", "lines", "corners", "bars", "parts", "cells", "bins", "medians", "nodes", "panels", "marks", "items", "scores")
as_tables = function(x, names = table_names){
	for (name in intersect(names(x), names)){
		if (is.list(x[[name]]) && length(unique(lengths(x[[name]]))) <= 1) x[[name]] = as_table(x[[name]])
	}
	for (name in setdiff(names(x), names)){
		if (is.list(x[[name]]) && !is.data.frame(x[[name]]) && !is.null(names(x[[name]]))) x[[name]] = as_tables(x[[name]], names)
	}
	x
}
as_table = function(columns){
	columns = lapply(columns, function(column) if (is.null(column)) list() else column)
	structure(columns, class = "data.frame", row.names = .set_row_names(if (length(columns) == 0) 0L else length(columns[[1]])))
}

##private: the model in R. The forest is in an environment, so that all copies of the model share it. X: the features as the user knows them; formula: what data_from_formula() returned, or NULL
as_yarf = function(pointer, X, from_formula = NULL){
	forest = new.env(parent = emptyenv())
	forest$pointer = pointer
	yarf_mod = structure(list(forest = forest), class = "YARF")
	about = engine("describe", yarf_mod)
	scripts = grep("_script$", names(about), value = TRUE)
	forest$scripts = Filter(Negate(is.null), about[scripts])
	forest$settings = list(mtry = about$mtry_used, nodesize = about$nodesize_used, tree_seeds = about$tree_seeds, seed = about$model_seed, sample_size = about$sample_size, class_weights = about$class_weights_used)
	data = engine("data", yarf_mod)
	yarf_mod$X = as_given(X, data)
	yarf_mod$y = as.numeric(engine("responses", yarf_mod))
	yarf_mod["formula"] = list(from_formula$formula)
	yarf_mod["formula_predictors"] = list(from_formula$predictors)
	yarf_mod["bootstrap_indices"] = list(if (is.null(about$sample_size)) engine("bootstrap_indices", yarf_mod))
	yarf_mod["other_indices"] = list(engine("other_indices", yarf_mod))
	about$t0 = as.POSIXct(about$t0, origin = "1970-01-01")
	for (name in setdiff(names(about), c("mtry_used", "nodesize_used", "class_weights_used", "sample_size", "tree_seeds", "model_seed"))) yarf_mod[name] = list(about[[name]])
	yarf_mod$model_matrix_training_data = engine("features", yarf_mod)
	corrections = cpp_of_model("corrections", pointer, NULL, list(), caller_for(list())) #its own, as R knows none yet
	yarf_mod["calibration"] = list(as_calibration(corrections$calibration))
	yarf_mod["threshold"] = list(corrections$threshold)
	yarf_mod
}
##private: the features with the types that they had, without unused levels, and with the missing values that the engine has filled in
as_given = function(X, data){
	X = as.data.frame(X, optional = TRUE)[names(data)]
	for (name in names(data)){
		if (is.factor(X[[name]])) X[[name]] = factor(X[[name]])
		filled = is.na(X[[name]]) & !is.na(data[[name]])
		if (any(filled)) X[[name]][filled] = if (is.factor(data[[name]])) as.character(data[[name]])[filled] else data[[name]][filled]
	}
	X
}
as_calibration = function(calibration){
	if (is.null(calibration)){
		return(NULL)
	}
	calibration$scores = as.data.frame(calibration$scores)
	rownames(calibration$scores) = c("before", "after") #which the engine loses when it gets them back
	calibration
}
##private: the pointer to the model. If it comes from a file of saveRDS(), its forest is put into memory again.
forest_pointer = function(yarf_mod){
	if (!inherits(yarf_mod, "YARF")){
		stop("This is no model of YARF(), but of the class ", class(yarf_mod)[1], ".", call. = FALSE)
	}
	forest = .subset2(yarf_mod, "forest")
	if (!is.environment(forest)){
		stop("This model was built by YARF 1.x, whose Java objects cannot be read any more. Please build it again.", call. = FALSE)
	}
	if (cpp_is_dead(forest$pointer)){
		if (is.null(forest$bytes)){
			stop("This YARF object was loaded from an R image but was not serialized.\n  Please build YARF using the option \"serialize = TRUE\" next time.\n")
		}
		if (!identical(rawToChar(utils::head(forest$bytes, 7)), "YARFMOD")){
			stop("This model was saved by an earlier version of YARF. Load it there and write it to a file with YARF_export(), which this version reads with YARF_import().", call. = FALSE)
		}
		forest$pointer = cpp_import_model(forest$bytes, list(custom_functions = TRUE), caller_for(list(), has_code = TRUE))$model
	}
	forest$pointer
}
##private: are the bootstrap samples drawn by the engine, tree by tree? Then the model does not hold them.
samples_are_drawn = function(yarf_mod) is.null(.subset2(yarf_mod, "bootstrap_indices"))

#' Components of a YARF model
#' 
#' A model is a list, and its components are read as those of any list. Only the bootstrap samples, \code{bootstrap_indices}, are not kept in it
#' unless they were given to \code{\link{YARF}}: they are drawn again from the seeds of the trees whenever they are asked for. This gives the same samples
#' each time, but takes time and memory if there are many trees. It has a sample for each of the \code{num_trees} trees that the model may have, even if
#' fewer were built because it converged. With \code{honest = TRUE}, these are both halves of each sample together.
#' 
#' @param x 			A YARF model object
#' @param name,i 		The name of the component (or for \code{[[} also its number)
#' @param ... 			Passed on to the usual \code{[[}
#' @return 				The component, or \code{NULL} if there is none with this name
#' @name YARF_components
#' @export
`$.YARF` = function(x, name){
	value = .subset2(x, name, exact = FALSE)
	if (is.null(value) && name == "bootstrap_indices") engine("bootstrap_indices", x) else value
}

#' @rdname YARF_components
#' @export
`[[.YARF` = function(x, i, ...){
	value = .subset2(x, i, ...)
	if (is.null(value) && identical(i, "bootstrap_indices")) engine("bootstrap_indices", x) else value
}
##private: the arguments of YARF(), with what a formula in X stands for
without_formula = function(arguments){
	if (!inherits(arguments$X, "formula")){
		if (!is.null(arguments$data)){
			stop("'data' is for a formula: YARF(y ~ ., data = data). Without one, give 'X' and 'y', or 'Xy'.")
		}
		arguments["data"] = NULL
		return(list(arguments = arguments))
	}
	if (is.data.frame(arguments$y) && is.null(arguments$data)){ #YARF(price ~ ., homes)
		arguments$data = arguments$y
		arguments["y"] = NULL
	}
	if (!is.null(arguments$y) || !is.null(arguments$Xy)){
		stop("With a formula, 'data' has the response and the features, so 'y' and 'Xy' cannot be given.")
	}
	found = data_from_formula(arguments$X, arguments$data)
	formula = arguments$X
	arguments["data"] = NULL
	arguments["X"] = list(found$X)
	arguments["y"] = list(found$y)
	list(arguments = arguments, formula = formula, predictors = found$predictors)
}
##private: the features in these arguments
features_in = function(arguments) if (!is.null(arguments$X)) arguments$X else arguments$Xy[-length(arguments$Xy)]
##private: scripts, which a model keeps
set_custom_functions = function(yarf_mod, scripts){
	engine("set_custom_functions", yarf_mod, scripts)
	for (name in names(scripts)) yarf_mod$forest$scripts[[name]] = scripts[[name]]
	invisible(save_again(yarf_mod))
}


##private: saves the trees and computes the out-of-bag results, if they are wanted
finish_model = function(yarf_mod, calculate_oob_error, verbose = FALSE){
	if (!is.null(yarf_mod$max_seconds) && yarf_mod$wait){
		yarf_mod$num_trees_completed = engine("status", yarf_mod)$num_trees_completed
	}
	if (yarf_mod$serialize){
		YARF_serialize(yarf_mod)
	}
	if (calculate_oob_error){
		if (verbose) cat("Calculating OOB error...")
		yarf_mod = YARF_update_with_oob_results(yarf_mod, oob_cost_calculation_script = yarf_mod$oob_cost_calculation_script)
		if (verbose) cat("done.\n")
	}
	yarf_mod
}
##private: the arguments without a formula, with what it was
on_known_data = function(arguments) without_formula(arguments)$arguments
##private: models of several forests in R. found: from cpp_of_engine(); arguments: those of the user
as_combined = function(found, arguments, class){
	from_formula = without_formula(arguments)
	X = features_in(from_formula$arguments)
	results = found$results
	kept = attr(results, "rows")
	forests = lapply(found$models, function(pointer){
		n = cpp_of_model("status", pointer, NULL, list(), caller_for(list()))
		yarf_mod = as_yarf(pointer, rows_of_forest(X, results), from_formula)
		finish_model(yarf_mod, !isFALSE(arguments$calculate_oob_error))
	})
	model = if (class == "YARF_boosted_once") list(forests = stats::setNames(forests, c("first", "second"))) else list(forest = forests[[1]])
	if (is.list(results$y_oob)) results$y_oob = as_table(results$y_oob) #of known and of new clusters
	structure(c(model, as_tables(results)), class = class)
}
##private: YARF_mixed() leaves out the rows without a response
rows_of_forest = function(X, results) if (is.null(results$random_effects)) X else X[!is.na(results$y), , drop = FALSE]
##private: predictions and texts of such models
of_combined = function(what, model, arguments = list()){
	forests = if (is.null(model$forests)) list(model$forest) else unname(model$forests)
	if (!is.null(arguments$new_data)){
		arguments$new_data = features_from_formula(arguments$new_data, forests[[1]])
	}
	arguments$results = unclass(model)[setdiff(names(model), c("forest", "forests"))]
	engine_function(what, arguments, models = forests)
}
##private: this copy of the model with the corrections that calibrate() or threshold() give it
corrected_by = function(what, yarf_mod, arguments) with_corrections(yarf_mod, cpp_of_model("corrections", engine_model(what, arguments, list(yarf_mod)), NULL, list(), caller_for(list())))
with_corrections = function(yarf_mod, corrections){
	yarf_mod["calibration"] = list(as_calibration(corrections$calibration))
	yarf_mod["threshold"] = list(corrections$threshold)
	yarf_mod
}
##private: draws what the engine says that a plot shows
show_picture = function(picture_of_tables, what, yarf_mod, arguments){
	picture = picture_of_tables(for_drawing(engine(what, yarf_mod, arguments)))
	print(picture)
	invisible(picture)
}
##private: the tables of the engine, without the empty texts among the labels
for_drawing = function(tables){
	tables = as_tables(tables, c(table_names, "best"))
	tables$labels = labels_of(tables$labels)
	tables
}
labels_of = function(labels) Filter(function(text) !is.null(text) && nzchar(text), as.list(labels))
##private: the model after its leaves have changed. The saved form is kept up to date
with_new_leaves = function(yarf_mod, component, found){
	if (!is.null(found$results)) found$results = as_table(found$results)
	yarf_mod = YARF_update_with_oob_results(save_again(yarf_mod), yarf_mod$oob_cost_calculation_script)
	yarf_mod[[component]] = found
	yarf_mod
}
save_again = function(yarf_mod){
	if (!is.null(yarf_mod$forest$bytes)){
		yarf_mod$forest$bytes = cpp_export_model(forest_pointer(yarf_mod), corrections_of(yarf_mod), character())
	}
	yarf_mod
}
##private: the classes of single trees out of bag are numbers
numbers_of_trees = function(y_hats) if (is.factor(y_hats)) matrix(as.numeric(y_hats), nrow(y_hats)) else y_hats
##private: draws results that R has already
show_results = function(picture_of_tables, what, results, arguments = list()){
	picture = picture_of_tables(for_drawing(engine_function(what, c(list(results = results), arguments))))
	print(picture)
	invisible(picture)
}
##private: the model in R for a forest with the data of another model
like_model = function(pointer, yarf_mod){
	result = as_yarf(pointer, yarf_mod$X, list(formula = yarf_mod$formula, predictors = yarf_mod$formula_predictors))
	YARF_update_with_oob_results(result, result$oob_cost_calculation_script)
}
##private: the leaf of each observation (rows) in each tree (columns), NA for trees that are not completed and, if `only_oob`, whose sample has the row
leaves_of = function(yarf_mod, X, only_oob){
	arguments = list(only_oob = only_oob)
	if (!is.null(X)) arguments$new_data = features_from_formula(X, yarf_mod)
	ids = engine("node_ids", yarf_mod, arguments)
	replace(ids, ids < 0, NA)
}


##private: YARF() and its presets
fit_yarf = function(what, arguments){
	from_formula = without_formula(arguments)
	arguments = from_formula$arguments
	yarf_mod = as_yarf(engine_model(what, arguments), features_in(arguments), from_formula)
	finish_model(yarf_mod, !isFALSE(arguments$calculate_oob_error) && yarf_mod$wait, yarf_mod$verbose)
}
##private: the result of a permutation test, with its plot
show_test = function(result, plot){
	result = as_tables(result)
	if (plot) result$plot = show_results(permutation_picture, "plot_importance_test", result)
	invisible(result[setdiff(names(result), c("covariates", "error_kind"))])
}
##private: the out-of-bag results of a part of the observations, printed
show_part = function(yarf_mod, rows, probabilities, title){
	yarf_mod = YARF_update_with_oob_results(yarf_mod, yarf_mod$oob_cost_calculation_script, rows, probabilities)
	cat(title)
	print(yarf_mod)
	yarf_mod
}
##private: prints results by the text of the engine
show_summary = function(what, x, num_rows, digits){
	cat(engine_function(what, list(results = unclass(x)[setdiff(names(x), "yarf_mod")], num_rows = num_rows, digits = digits)))
	invisible(x)
}
##private: for each custom function its argument and the name of the function in the code
custom_function_specs = function() engine_function("custom_functions")
