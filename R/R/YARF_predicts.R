#' Computes a response prediction for new data observation(s). 
#' 
#' Predictions are an aggregation from each of the 
#' individual trees' predictions based on the function passed into the model creation step. The default 
#' aggregation is the sample average for regression and the modal class for classification. You can set
#' a custom aggregation method via the \code{YARF_set_aggregation_method} function.
#' 
#' @param object 					A YARF model object.
#' @param new_data 					A n* x p matrix where each row is an observation you wish to predict for. Here,
#' 									p is the same length as the original training data.
#' @param ... 						Other methods passed to predict
#' @method predict YARF
#' @return 							The yhat prediction for the \code{new_data} record(s). If the forest predicts several numbers for each record 
#' 									(see \code{\link{YARF_custom_functions}}), a matrix with a column for each of them.
#' 
#' @author Kapelner
#' @export
predict.YARF = function(object, new_data, ...){
	assertClass(object, "YARF")
	assertDataFrame(new_data)
	
	new_data = prepare_new_data(object, new_data)
	
	num_cores = as.integer(get("YARF_NUM_CORES", YARF_globals))
	
	y_hats = cpp_forest_predict(forest_pointer(object), new_data, num_cores)
	native_predictions(object, y_hats)
	
	###needs type = raw and type = prob
	
	###needs impurity measures of var importance
}

##private: new data as the matrix of the features that the trees know
prepare_new_data = function(object, new_data){
	#cast it just to make sure (doesn't work with tbl_df's e.g.) but ensure it keeps the same column names. Casting using data.frame 
	#changes "(Intercept)" to "X.Intercept." for some terrrrrrible reason.
	original_col_names = colnames(new_data)
	new_data = data.frame(new_data)
	colnames(new_data) = original_col_names
	
	#now we take the columns from the training set	
	if (!isTRUE(all.equal(colnames(new_data), colnames(object$X)))){
		warning("Prediction set column names did not match training set column names.\nAttempting to subset to training set columns.\n")
		
		tryCatch(
			{new_data = new_data[, colnames(object$X)]},
			error = function(e){
				stop("one or more features in the training data are not found in the prediction set")
			},
			finally = {}
		)
	}
	### we should now pull out the columns that are in new_data and then if there
	#are any left over, make NA cols - this is a convenience for the user
	
	if (!object$use_missing_data){
		nrow_before = nrow(new_data)
		new_data = na.omit(new_data)
		if (nrow_before > nrow(new_data)){
			cat(nrow_before - nrow(new_data), "rows omitted due to missing data. Try using the missing data feature when building YARF to be able to predict on all observations.\n")
		}
	}
	
	if (nrow(new_data) == 0){
		stop("No rows to predict.\n")
	}
	
	#now process and make dummies if necessary
	pre_process_new_data(new_data, object)
}

##private: for classification, predictions 1, 2, ... become a factor again. Several numbers for each row stay a matrix.
native_predictions = function(object, y_hats){
	y_hats = name_outputs(object, y_hats)
	if (is.matrix(y_hats)){
		return(y_hats)
	}
	if (object$pred_type == "classification"){
		y_hats = factor(y_hats, labels = object$y_levels, levels = 1 : length(object$y_levels))
	}
	y_hats
}

#' Predicts with only the trees that pass a test
#' 
#' Like \code{\link{predict.YARF}}, but the prediction for each row is aggregated only from the trees that pass a test of your own,
#' for example those where the row lands in a leaf with many observations, or those that never split on a certain feature.
#' 
#' The test is asked about the leaf where the row lands, and through \code{leaf.tree} about the whole tree. As its answer can only depend on
#' these, it is run once for each leaf, however many rows land there. See \code{\link{YARF_custom_functions}} for what a node offers. Note that
#' \itemize{
#'   \item \code{leaf.nodeSize()} counts the observations of the bootstrap sample, so one that was drawn twice counts twice;
#'   \item \code{leaf.tree->splits_on(j)} is about feature \code{j} counted from 0 in \code{yarf_mod$training_data_features}, where a factor has one
#'     feature for each level.
#' }
#' The trees that pass are aggregated as in \code{predict}: by the average, the modal class, or the method given to 
#' \code{\link{YARF_set_aggregation_method}}. The model itself does not change.
#' 
#' @param yarf_mod 				A YARF model object.
#' @param new_data 				A data frame where each row is an observation you wish to predict for, as in \code{\link{predict.YARF}}.
#' @param predict_if_script		A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) which decides whether a tree
#' 								takes part in the prediction of the rows that land in this leaf:
#' 
#' 								bool predictIf(Node& leaf)\{
#' 
#' 									...
#' 
#' 									return boolean //true if this tree is to be used
#' 								\}
#' 
#' @return 						The predictions for the \code{new_data} record(s). They are \code{NA}, with a warning, for rows without any tree that passes.
#' 								If the forest predicts several numbers for each record, a matrix as from \code{\link{predict.YARF}}.
#' 
#' @seealso \code{\link{predict.YARF}}, \code{\link{YARF_predict_all_trees}}
#' @examples
#' \dontrun{
#' # only trees where the row lands in a leaf with at least 10 observations
#' predict_if(yarf_mod, X_new, "bool predictIf(Node& leaf) { return leaf.nodeSize() >= 10; }")
#' 
#' # only trees that never split on the first feature
#' predict_if(yarf_mod, X_new, "bool predictIf(Node& leaf) { return !leaf.tree->splits_on(0); }")
#' }
#' 
#' @author Adam Kapelner
#' @export
predict_if = function(yarf_mod, new_data, predict_if_script){
	assertClass(yarf_mod, "YARF")
	assertDataFrame(new_data)
	assertCharacter(predict_if_script)
	
	new_data = prepare_new_data(yarf_mod, new_data)
	
	set_custom_functions(yarf_mod, list(predict_if = predict_if_script))
	on.exit(set_custom_functions(yarf_mod, list(predict_if = NULL)))
	
	num_cores = as.integer(get("YARF_NUM_CORES", YARF_globals))
	y_hats = cpp_forest_predict_if(forest_pointer(yarf_mod), new_data, num_cores) #a matrix
	y_hats[is.nan(y_hats)] = NA
	none = rowSums(is.na(y_hats)) == ncol(y_hats)
	if (any(none)){
		warning("No tree passed the test for ", sum(none), " of ", length(none), " rows: their predictions are NA.", call. = FALSE)
	}
	native_predictions(yarf_mod, y_hats)
}

#' Computes a response prediction for new data observation(s) for all trees (unaggregated). 
#' 
#' @param yarf_mod 					A YARF model object.
#' @param new_data 					A n* x p data frame where each row is an observation you wish to predict for. Here,
#' 									p is the same length as the original training data and \code{new_data} has the same
#' 									column names. If a matrix object is passed in, it is automatically cast to a data frame. 
#' 									This may not always give you what you want. 
#' @return 							A matrix of yhat predictions for the \code{new_data} record(s) for all trees 
#' 									(size n* x num_trees), or an array (n* x num_trees x K) if each tree predicts K > 1 numbers.
#' 
#' @author Adam Kapelner
#' @export
YARF_predict_all_trees = function(yarf_mod, new_data){
	assertClass(yarf_mod, "YARF")
	assertDataFrame(new_data)
	
	if (!yarf_mod$use_missing_data){
		nrow_before = nrow(new_data)
		new_data = na.omit(new_data)
		if (nrow_before > nrow(new_data)){
			cat(nrow_before - nrow(new_data), "rows omitted due to missing data. Try using the missing data feature when building YARF to be able to predict on all observations.\n")
		}
	}
	
	if (nrow(new_data) == 0){
		stop("No rows to predict.\n")
	}
	
	#now process and make dummies if necessary
	new_data = pre_process_new_data(new_data, yarf_mod)
	
	num_cores = as.integer(get("YARF_NUM_CORES", YARF_globals))
	y_hats = cpp_forest_predict_all_trees(forest_pointer(yarf_mod), new_data, FALSE, num_cores)
	y_hats[is.nan(y_hats)] = NA #trees that are not completed
	if (length(dim(y_hats)) == 3){
		return(name_outputs(yarf_mod, y_hats))
	}
	if (yarf_mod$pred_type == "classification"){ #convert back to the native factor representation
		y_hats = factor(y_hats, labels = yarf_mod$y_levels, levels = 1 : length(yarf_mod$y_levels))
	}
	y_hats
}

##private: predictions with the names of their numbers in the last dimension. A matrix with one column becomes a vector.
name_outputs = function(yarf_mod, y_hats){
	check_output_names(yarf_mod)
	dims = dim(y_hats)
	if (length(dims) == 2 && dims[2] == 1){
		return(as.vector(y_hats))
	}
	#an aggregation may give other numbers than the trees
	if (!is.null(yarf_mod$output_names) && dims[length(dims)] == length(yarf_mod$output_names)){
		dimnames(y_hats) = c(vector("list", length(dims) - 1), list(yarf_mod$output_names))
	}
	y_hats
}

##private: the number of names must be that of the numbers that a tree predicts, which is known once there is a tree
check_output_names = function(yarf_mod){
	if (is.null(yarf_mod$output_names)){
		return(invisible(NULL))
	}
	num_outputs = cpp_forest_num_outputs(forest_pointer(yarf_mod))
	if (!is.na(num_outputs) && (num_outputs == 1 || num_outputs != length(yarf_mod$output_names))){
		stop("'output_names' has ", length(yarf_mod$output_names), " name(s), but the trees predict ", num_outputs, 
			if (num_outputs == 1) " number, which needs no name." else " numbers.", call. = FALSE)
	}
}

#' Sets the Tree Aggregation Method
#' 
#' This function sets custom code to be run when the Forest is making a decision from its many trees. This function should be run
#' before you run \code{predict} or \code{YARF_update_with_oob_results} so that your custom aggregation can be employed. This function 
#' is optional as the default aggregation method corresponds to (a) the sample average for regression and (b) the modal category 
#' for classification. One further note of warning: once this script has been set, it will be retained in the YARF model until 
#' this function is run again for this YARF model object with a new aggregation script. Set \code{aggregation_script = NULL} if you
#' wish to reset. 
#' 
#' @param yarf_mod 					The yarf model object
#' @param aggregation_script		A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) which aggregates the predictions in the trees for one observations 
#' 									into one scalar prediction (see below), or several numbers. With the arguments \code{(MatrixXd& y_hats, const Query& query, Forest& yarf)}, it
#' 									can also use the observation and its leaves: see \code{\link{YARF_custom_functions}}. 
#' 
#' 									double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf)\{ //y_hats has the predictions of the trees
#' 										//and yarf provides access to the entire random forest if needed
#' 
#' 										...
#' 
#' 										return double //this is the final predicted value aggregated from all tree predictions
#' 
#' 									\}
#' @return 							The yarf model object (invisibly)
#' 
#' @author Adam Kapelner
#' @export
YARF_set_aggregation_method = function(yarf_mod, aggregation_script){
	assertClass(yarf_mod, "YARF")
	assertCharacter(aggregation_script, null.ok = TRUE)
	
	set_custom_functions(yarf_mod, list(aggregation = aggregation_script))
	
	yarf_mod["aggregation_script"] = list(yarf_mod$forest$scripts$aggregation)
	invisible(yarf_mod)
}


