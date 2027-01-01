#Formulas such as YARF(price ~ ., data = homes). They choose columns and transform them. The model keeps how each feature is computed, for new data.

##private: the features and the response that a formula takes from a data frame, and how to make the features from new data
data_from_formula = function(formula, data){
	if (is.null(data)){
		stop("A formula needs 'data', the data frame that has its variables.")
	}
	data = as.data.frame(data)
	if (length(formula) != 3){
		stop("The formula needs the response on its left side, as in price ~ .")
	}
	#"." is for all columns but those of the response, also if that is transformed
	parts = terms(formula, data = data[setdiff(names(data), all.vars(formula[[2]]))])
	if (any(attr(parts, "order") > 1)){
		stop("The formula has the interaction ", attr(parts, "term.labels")[attr(parts, "order") > 1][1], 
			". Trees find interactions themselves, so give only the features, with + between them. For a product as a feature write I(a * b).")
	}
	if (!is.null(attr(parts, "offset"))){
		stop("Formulas with offset() are not supported.")
	}
	if (length(attr(parts, "term.labels")) == 0){
		stop("The formula has no features on its right side.")
	}
	is_used = rowSums(attr(parts, "factors")) > 0 #not those that were taken out with -
	is_used[attr(parts, "response")] = FALSE
	variables = as.list(attr(parts, "variables"))[-1]
	unknown = setdiff(vapply(Filter(is.name, variables[is_used]), as.character, character(1)), names(data))
	if (length(unknown) > 0){
		stop("The formula has features that are not in 'data': ", paste(unknown, collapse = ", "), ".")
	}
	frame = stats::model.frame(parts, data, na.action = stats::na.pass)
	
	y = plain_columns(frame[[attr(parts, "response")]], "y")
	if (length(y) != 1){
		stop("The response of the formula must be one column.")
	}
	#the same calls with what they have learned from these data, such as the center of scale()
	calls = as.list(attr(attr(frame, "terms"), "predvars"))[-1][is_used]
	predictors = list(names = names(frame)[is_used], calls = calls, variables = intersect(unlist(lapply(calls, all.vars)), names(data)))
	list(X = predictor_columns(predictors, frame[is_used], nrow(data)), y = y[[1]], predictors = predictors)
}

##private: a column of a data frame as a list of plain columns. A matrix, as poly() returns it, has several.
plain_columns = function(values, name){
	if (is.matrix(values) || is.data.frame(values)){
		number = if (is.null(colnames(values))) seq_len(ncol(values)) else colnames(values)
		names = if (ncol(values) == 1) name else paste0(name, ".", number)
		columns = lapply(seq_len(ncol(values)), function(j) if (is.matrix(values)) as.vector(values[, j]) else values[[j]])
	} else {
		names = name
		class(values) = setdiff(oldClass(values), "AsIs") #of I()
		columns = list(values)
	}
	stats::setNames(columns, names)
}

##private: the values of the predictors as a data frame
predictor_columns = function(predictors, values, num_rows){
	columns = unlist(Map(plain_columns, unname(as.list(values)), predictors$names), recursive = FALSE)
	wrong = names(columns)[lengths(columns) != num_rows]
	if (length(wrong) > 0){
		stop("'", wrong[1], "' in the formula does not give a value for each of the ", num_rows, " rows of the data.")
	}
	structure(columns, class = "data.frame", row.names = .set_row_names(num_rows))
}

##private: new data as the features of a model that was made from a formula. The data have the variables of the formula, or the features already, as mod$X has.
#Data that have been through this once stay as they are.
features_from_formula = function(new_data, yarf_mod){
	forest_pointer(yarf_mod) #or an error
	predictors = .subset2(yarf_mod, "formula_predictors")
	if (is.null(predictors)){
		return(new_data)
	}
	new_data = as.data.frame(new_data)
	features = names(yarf_mod$X)
	unknown = setdiff(predictors$variables, names(new_data))
	if (length(unknown) > 0){
		if (all(features %in% names(new_data))){
			return(new_data[features])
		}
		stop("The formula of the model needs columns that the new data do not have: ", paste(unknown, collapse = ", "), ".")
	}
	computed = predictor_columns(predictors, lapply(predictors$calls, eval, new_data, environment(yarf_mod$formula)), nrow(new_data))
	computed[intersect(features, names(computed))]
}

##private: a formula and its predictors as options of a model file, and back. The options have commas between their values, so the texts are encoded.
formula_to_options = function(yarf_mod){
	if (is.null(yarf_mod$formula_predictors)){
		return(NULL)
	}
	as_text = function(code, numbers) paste(deparse(code, width.cutoff = 500L, backtick = TRUE, control = c("keepNA", "keepInteger", "niceNames", "showAttributes", numbers)), collapse = "\n")
	encode = function(texts) vapply(enc2utf8(texts), utils::URLencode, character(1), reserved = TRUE, USE.NAMES = FALSE)
	list(
		formula = encode(as_text(yarf_mod$formula, "digits17")),
		formula_names = encode(yarf_mod$formula_predictors$names),
		#what poly() and the like have learned must be the same numbers again. R without long doubles does not read all decimal numbers exactly
		formula_calls = encode(vapply(yarf_mod$formula_predictors$calls, as_text, character(1), "hexNumeric")),
		formula_variables = encode(yarf_mod$formula_predictors$variables)
	)
}

#A transformation is code that predictions run, so it needs the same permission as custom functions. Nothing is evaluated here.
formula_from_options = function(options, allow_code){
	if (is.null(options$formula)){
		return(list(formula = NULL, predictors = NULL))
	}
	decode = function(texts) vapply(texts, function(text){
		text = utils::URLdecode(text)
		Encoding(text) = "UTF-8"
		text
	}, character(1), USE.NAMES = FALSE)
	parsed = function(text){
		code = parse(text = text, keep.source = FALSE, encoding = "UTF-8")
		if (length(code) != 1){
			stop("The model file is damaged: it has a formula that is none.", call. = FALSE)
		}
		code[[1]]
	}
	formula = parsed(decode(options$formula))
	calls = lapply(decode(options$formula_calls), parsed)
	if (!is.call(formula) || !identical(formula[[1]], as.name("~")) || length(calls) != length(options$formula_names)){
		stop("The model file is damaged: it has a formula that is none.", call. = FALSE)
	}
	is_code = !vapply(calls, is.name, logical(1))
	if (any(is_code) && !allow_code){
		stop("The formula of this model transforms features (", paste(decode(options$formula_names)[is_code], collapse = ", "), 
			"), and predictions would run this code. If you trust the file, read it with custom_functions = TRUE.", call. = FALSE)
	}
	#the attributes of the formula are set without evaluating it
	attributes(formula) = list(class = "formula", .Environment = globalenv())
	list(formula = formula, predictors = list(names = decode(options$formula_names), calls = calls, variables = decode(options$formula_variables)))
}
