##private: the columns of a data frame for the engine (see src/rcpp_convert.h): numbers, or the numbers of the levels and the levels.
##Characters become factors. Ordered factors are numbers, unless `ordered_as_factor`. Without `values`, only names and levels.
data_columns = function(data, ordered_as_factor = FALSE, values = TRUE){
	lapply(seq_along(data), function(j){
		x = data[[j]]
		if (is.character(x)){
			x = as.factor(x)
		}
		list(
			name = enc2utf8(names(data)[j]),
			values = if (values) as.numeric(x) else numeric(),
			levels = if (is.factor(x)) enc2utf8(levels(x)),
			ordered = is.ordered(x) && !ordered_as_factor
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

##private function that handles all pre-processing (dummification, missing data, etc.)
pre_process_data = function(data){
	columns = data_columns(data)
	factor_lengths = vapply(columns, function(column) if (column$ordered) 0L else length(column$levels), integer(1))
	list(data = cpp_model_matrix(columns, nrow(data)), factor_lengths = factor_lengths[factor_lengths > 0])
}

##private: the matrix of new data, with the features of the training data
pre_process_new_data = function(new_data, yarf_mod){
	new_data = as.data.frame(new_data)
	X = yarf_mod$X
	#the same type as in the training data
	for (name in intersect(names(new_data), names(X))){
		if (is.ordered(X[[name]])){
			new_data[[name]] = match(as.character(new_data[[name]]), levels(X[[name]]))
		} else if (is.factor(X[[name]]) || is.character(X[[name]])){
			if (!is.factor(new_data[[name]]) || is.ordered(new_data[[name]])){
				new_data[[name]] = factor(as.character(new_data[[name]]))
			}
		}
	}
	matched = cpp_match_new_data(data_columns(new_data), nrow(new_data), data_columns(X, values = FALSE))
	if (length(matched$ignored) > 0){
		warning("The following features were found in records for prediction which were not found in the original training data:\n    ", paste(matched$ignored, collapse = ", "), "\n  These features will be ignored during prediction.\n")
	}
	matched$data
}
