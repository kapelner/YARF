##private: the columns of a data frame for the engine (see src/rcpp_convert.h): numbers, or the numbers of the levels and the levels.
##Characters become factors. Ordered factors are numbers, unless `ordered_as_factor`. Without `values`, only names and levels.
##grouped: are the levels of factors split in groups, so that a factor is one feature?
data_columns = function(data, ordered_as_factor = FALSE, values = TRUE, grouped = FALSE){
	lapply(seq_along(data), function(j){
		x = data[[j]]
		if (is.character(x)){
			x = as.factor(x)
		}
		list(
			name = enc2utf8(names(data)[j]),
			values = if (values) as.numeric(x) else numeric(),
			levels = if (is.factor(x)) enc2utf8(levels(x)),
			ordered = is.ordered(x) && !ordered_as_factor,
			grouped = grouped && is.factor(x) && (!is.ordered(x) || ordered_as_factor)
		)
	})
}

##private function for filling in missing data with averages for cont. vars and modes for cat. vars. Columns with nothing but missing
##numbers are dropped, and characters are left as they are.
imputeMatrixByXbarjContinuousOrModalForBinary = function(X_with_missing, X_for_calculating_avgs){
	columns = names(X_with_missing)[!vapply(X_with_missing, is.character, logical(1))]
	imputed = cpp_impute(data_columns(X_with_missing[columns], TRUE), data_columns(X_for_calculating_avgs[columns], TRUE))
	for (name in columns){
		missing = is.na(X_with_missing[[name]])
		if (!(name %in% names(imputed))){
			X_with_missing[[name]] = NULL
		} else if (any(missing)){
			values = imputed[[name]][missing]
			X_with_missing[missing, name] = if (is.factor(X_with_missing[[name]])) levels(X_with_missing[[name]])[values] else values
		}
	}
	X_with_missing
}

##private: the names, types and levels of the columns that a model was trained with. They are stored with the model: the levels of
##characters must not be made again, as another locale sorts them in another order.
training_columns = function(yarf_mod){
	if (is.null(yarf_mod$training_columns)) data_columns(yarf_mod$X, values = FALSE) else yarf_mod$training_columns
}

##private: the same columns with the values of data like X. The levels are those of the model: characters are not sorted again
columns_with_values = function(yarf_mod, data){
	Map(function(x, column){
		column$values = if (is.null(column$levels)) as.numeric(x) else as.numeric(match(enc2utf8(as.character(x)), column$levels, incomparables = NA))
		column
	}, unname(as.list(data)), training_columns(yarf_mod))
}

##private function that handles all pre-processing (dummification, missing data, etc.)
pre_process_data = function(data, grouped = FALSE){
	columns = data_columns(data, grouped = grouped)
	factor_lengths = vapply(columns, function(column) if (column$ordered || column$grouped) 0L else length(column$levels), integer(1))
	list(data = cpp_model_matrix(columns, nrow(data)), factor_lengths = factor_lengths[factor_lengths > 0])
}

##private: the matrix of new data, with the features of the training data
pre_process_new_data = function(new_data, yarf_mod){
	new_data = as.data.frame(features_from_formula(new_data, yarf_mod))
	training = training_columns(yarf_mod)
	#the same type as in the training data
	for (column in training){
		name = column$name
		if (is.null(column$levels) || !(name %in% names(new_data))){
			next
		}
		values = enc2utf8(as.character(new_data[[name]]))
		#a level NA, as addNA() makes, is a missing value here as it is in training
		new_data[[name]] = if (column$ordered) match(values, column$levels, incomparables = NA) else factor(values)
	}
	matched = cpp_match_new_data(data_columns(new_data), nrow(new_data), training)
	if (length(matched$ignored) > 0){
		warning("The following features were found in records for prediction which were not found in the original training data:\n    ", paste(matched$ignored, collapse = ", "), "\n  These features will be ignored during prediction.\n")
	}
	matched$data
}
