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
	types = function(data) vapply(data, function(x){
		if (is.ordered(x)) "ordered" else if (is.factor(x)) "factor" else if (is.character(x)) "character" else if (is.logical(x)) "logical" else if (is.integer(x)) "integer" else "double"
	}, character(1))
	options = Filter(Negate(is.null), c(list(X_types = types(yarf_mod$X), Xother_types = if (!is.null(yarf_mod$Xother)) types(yarf_mod$Xother),
		has_oob_results = !is.null(yarf_mod$y_oob), has_oob_probabilities = !is.null(yarf_mod$prob_oob)), formula_to_options(yarf_mod)))
	writeBin(cpp_export_model(forest_pointer(yarf_mod), corrections_of(yarf_mod), vapply(options, option_to_text, character(1))), file)
	invisible(file)
}

#' @rdname YARF_export
#' @export
YARF_import = function(file, custom_functions = FALSE){
	if (!file.exists(file)){
		stop("There is no file \"", file, "\".")
	}
	bytes = readBin(file, "raw", file.size(file))
	found = cpp_import_model(bytes, list(custom_functions = custom_functions), caller_for(list(), has_code = TRUE))
	options = lapply(found$for_r, text_to_option)
	formula = formula_from_options(options, custom_functions)
	data = cpp_of_model("data", found$model, NULL, list(), caller_for(list()))
	yarf_mod = as_yarf(found$model, columns_to_data(data, options$X_types), formula)
	yarf_mod$forest$bytes = bytes #so the model can also be saved by saveRDS()
	if (isTRUE(options$has_oob_results)){
		serialize = yarf_mod$serialize
		yarf_mod$serialize = FALSE #its bytes are there already
		yarf_mod = YARF_update_with_oob_results(yarf_mod, yarf_mod$oob_cost_calculation_script, probabilities = isTRUE(options$has_oob_probabilities))
		yarf_mod["serialize"] = list(serialize)
	}
	yarf_mod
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
##private: the table of the engine with the types that the columns had
columns_to_data = function(columns, types){
	data = Map(function(x, type) switch(type, character = as.character(x), logical = as.logical(x), integer = as.integer(x), x), columns, if (length(types) == length(columns)) types else rep("", length(columns)))
	structure(data, names = names(columns), class = "data.frame", row.names = .set_row_names(length(data[[1]])))
}
