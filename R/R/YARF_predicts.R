#' Predict new observations
#'
#' The predictions of the trees are aggregated: by default, to their average for a regression, and to the class that most of them predict for a classification.
#' An \code{aggregation_script} (see \code{\link{YARF}} and \code{\link{YARF_set_aggregation_method}}) can do something else.
#'
#' For the training data, this uses all trees, also those that were built with an observation, so the errors look too small. Use the out-of-bag
#' predictions \code{y_oob} instead: see \code{\link{YARF_update_with_oob_results}}.
#'
#' @section Class probabilities:
#' With \code{type = "prob"}, a classification gives the probability of each class: the share of the class among the training observations in the leaf of a new observation, averaged over
#' the trees (Malley et al., 2012). If the model has \code{weights}, they count in these shares. The class with the highest probability is not always the prediction of \code{type = "response"}, for which each
#' tree has one vote.
#' After \code{\link{YARF_calibrate}}, these are the corrected probabilities.
#'
#' The probabilities are often better if the leaves are not too small: with \code{nodesize = 1}, the default for a classification, most leaves have one class only, and the probabilities are then little more
#' than the shares of the votes. Try a \code{nodesize} of 10 or more, and compare the log scores or Brier scores of \code{\link{YARF_update_with_oob_results}} with \code{probabilities = TRUE}, which also gives the
#' out-of-bag probabilities.
#'
#' They depend on the trees, their observations and responses only. So a \code{node_assign_script}, a \code{leaf_predict_script} and a custom aggregation, which replace the predictions of
#' the leaves or of the forest, play no role, and there is a warning if the model has one. Such a function can give probabilities of its own with \code{type = "response"}. Observations in \code{other_indices} do not count.
#' With \code{\link{predict_if}}, only the trees that pass its test are averaged.
#'
#' @section SHAP values:
#' With \code{type = "shap"}, each prediction is divided up among the columns of the data: the SHAP value of a column tells by how much it has moved the prediction away from the baseline, the average prediction for
#' the samples of the trees (Lundberg et al., 2020). They are the exact Shapley values of a game whose players are the columns. If only some columns are known, a tree goes both ways at a split on another one, and
#' both predictions count by their shares of the sample of the tree (the "path-dependent" version). For each row, the values and the baseline add up to the prediction.
#'
#' For a classification, they explain the probabilities of the classes, the average over the trees of the shares of the classes in the leaf, and not the class with most votes. So there is a value for each class, and those of
#' all classes add up to 0. A factor has one value, not one for each level. With \code{weights}, the shares are those of the weights.
#'
#' Models with several columns in a custom split, or a custom function for the aggregation, for predictions in a leaf, for several numbers or for the leaves of a classification have no SHAP values: this is an error.
#'
#' @param object 		The YARF model object
#' @param new_data 	A data frame with a row for each observation, and the columns of the training data. A matrix is not accepted. Columns in another order, or more of them, give a
#'   warning, and those of the training data are taken. Values may be missing if the model was built with \code{use_missing_data = TRUE}, the
#'   default; otherwise, rows with missing values are left out, with a message.
#' @param type 		\code{"response"} for the predictions, \code{"prob"} for the probabilities of the classes of a classification, or \code{"shap"} for how much each column has moved the predictions (see below)
#' @param ... 			Not used
#' @method predict YARF
#' @return 			With \code{type = "prob"}, a matrix with a row for each observation and a column for each class, in the order of the levels of the response. Its rows add up to 1. With \code{type = "shap"}, for a regression a matrix with a row for each
#'   observation and a column for each column of the training data, and for a classification an array with the classes as the third dimension. The attribute \code{baseline} has the average prediction, or that of each class. Otherwise the predictions: a numeric vector for a regression, and a factor with the levels of the response for a classification. If the forest predicts several numbers for each observation
#'   (see \code{\link{YARF_custom_functions}}), a matrix with a column for each of them.
#'
#' @seealso \code{\link{YARF_predict_all_trees}}, \code{\link{predict_if}}, \code{\link{prediction_nodes}}
#' @references Breiman, L. (2001). Random forests. Machine Learning 45(1), 5-32, \doi{10.1023/A:1010933404324}.
#'
#'   Lundberg, S. M., Erion, G., Chen, H., DeGrave, A., Prutkin, J. M., Nair, B., Katz, R., Himmelfarb, J., Bansal, N. and Lee, S.-I. (2020). From local
#'   explanations to global understanding with explainable AI for trees. Nature Machine Intelligence 2, 56-67, \doi{10.1038/s42256-019-0138-9}.
#'
#'   Malley, J. D., Kruppa, J., Dasgupta, A., Malley, K. G. and Ziegler, A. (2012). Probability machines: consistent probability estimation using
#'   nonparametric learning machines. Methods of Information in Medicine 51(1), 74-81, \doi{10.3414/ME00-01-0052}.
#'
#' @examples
#' train = c(1:40, 51:90, 101:140)
#' fit = YARF(iris[train, 1:4], iris$Species[train], num_trees = 50, seed = 1, verbose = FALSE)
#' predicted = predict(fit, iris[-train, 1:4])
#' table(predicted, actual = iris$Species[-train])
#'
#' # missing values are fine
#' new = iris[c(1, 51), 1:4]
#' new$Petal.Length = NA
#' predict(fit, new)
#'
#' # the probabilities of the classes, from larger leaves
#' fit = YARF(iris[train, 1:4], iris$Species[train], num_trees = 50, nodesize = 10, seed = 1,
#'   verbose = FALSE)
#' predict(fit, iris[c(71, 107, 120), 1:4], type = "prob")
#'
#' # how much each column has moved the predictions
#' fit = YARF(iris[, 2:5], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' shap = predict(fit, iris[c(1, 51), 2:5], type = "shap")
#' shap
#' attr(shap, "baseline") + rowSums(shap)
#' predict(fit, iris[c(1, 51), 2:5])
#'
#' @author Adam Kapelner
#' @export
predict.YARF = function(object, new_data, type = "response", ...){
	assertClass(object, "YARF")
	assertDataFrame(new_data)
	assertChoice(type, c("response", "prob", "shap"))
	if (type == "prob"){
		check_probabilities(object)
	}
	
	new_data = prepare_new_data(object, new_data)
	
	num_cores = as.integer(get("YARF_NUM_CORES", YARF_globals))
	
	if (type == "shap"){
		if (!is.null(object$calibration)){
			warning("The SHAP values explain the probabilities before their correction by YARF_calibrate().", call. = FALSE)
		}
		return(shap_values(object, new_data, num_cores))
	}
	if (type == "prob"){
		calibration = calibration_of(object)
		probabilities = cpp_forest_probabilities(forest_pointer(object), new_data, object$num_y_levels, FALSE, num_cores)
		return(name_classes(object, if (is.null(calibration)) probabilities else cpp_calibrate(probabilities, calibration)))
	}
	y_hats = cpp_forest_predict(forest_pointer(object), new_data, num_cores)
	native_predictions(object, y_hats)
	
	###needs impurity measures of var importance
}

##private: new_data: the matrix of the features
shap_values = function(object, new_data, num_cores){
	storage.mode(new_data) = "double"
	shap = cpp_shap_values(forest_pointer(object), new_data, if (object$pred_type == "classification") object$num_y_levels else 0L, num_cores)
	columns = vapply(training_columns(object), `[[`, character(1), "name")
	if (object$pred_type == "regression"){
		return(structure(matrix(shap$values, nrow(new_data), dimnames = list(NULL, columns)), baseline = shap$baseline))
	}
	structure(array(shap$values, c(nrow(new_data), length(columns), object$num_y_levels), list(NULL, columns, object$y_levels)), baseline = stats::setNames(shap$baseline, object$y_levels))
}

##private: can the model give class probabilities? A warning if it has custom functions that do not matter for them
check_probabilities = function(yarf_mod){
	if (yarf_mod$pred_type != "classification"){
		stop("Only a classification has class probabilities, and this model is a regression.", call. = FALSE)
	}
	scripts = yarf_mod$forest$scripts
	unused = custom_function_specs()[intersect(c("node_assign", "leaf_predict", "aggregation"), names(Filter(Negate(is.null), scripts)))]
	if (length(unused) > 0){
		warning("The probabilities are the shares of the classes in the leaves. They do not use your ", paste(vapply(unused, `[[`, character(1), "arg"), collapse = " and "), ".", call. = FALSE)
	}
}

##private: probabilities with the names of the classes
name_classes = function(yarf_mod, probabilities){
	probabilities[is.nan(probabilities)] = NA
	dimnames(probabilities) = list(NULL, yarf_mod$y_levels)
	probabilities
}

##private: new data as the matrix of the features that the trees know
prepare_new_data = function(object, new_data){
	new_data = features_from_formula(new_data, object)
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
#' @param yarf_mod 				The YARF model object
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
#' @param type 					\code{"response"} for the predictions, or \code{"prob"} for the probabilities of the classes, as in \code{\link{predict.YARF}}
#' @return 						The predictions for the \code{new_data} record(s). They are \code{NA}, with a warning, for rows without any tree that passes.
#' 								If the forest predicts several numbers for each record, a matrix as from \code{\link{predict.YARF}}.
#' 
#' @seealso \code{\link{predict.YARF}}, \code{\link{YARF_predict_all_trees}}
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#'
#' # only trees where the row lands in a leaf with at least 10 observations. JavaScript needs no
#' # compiler
#' predict_if(fit, iris[1:5, 2:4],
#'   js("function predictIf(leaf) { return leaf.nodeSize() >= 10; }"))
#'
#' # only trees that never split on the first feature. There may be none
#' small = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, max_leaves = 4, seed = 1,
#'   verbose = FALSE)
#' predict_if(small, iris[1:5, 2:4],
#'   js("function predictIf(leaf) { return !leaf.tree.splits_on(0); }"))
#'
#' \dontrun{
#' # the same in C++, which needs a compiler
#' predict_if(fit, iris[1:5, 2:4], "bool predictIf(Node& leaf) { return leaf.nodeSize() >= 10; }")
#' predict_if(small, iris[1:5, 2:4], "bool predictIf(Node& leaf) { return !leaf.tree->splits_on(0); }")
#' }
#' 
#' @author Adam Kapelner
#' @export
predict_if = function(yarf_mod, new_data, predict_if_script, type = "response"){
	assertClass(yarf_mod, "YARF")
	assertDataFrame(new_data)
	assertCharacter(predict_if_script)
	assertChoice(type, c("response", "prob"))
	if (type == "prob"){
		check_probabilities(yarf_mod)
		if (!is.null(yarf_mod$calibration)){
			warning("The probabilities are not corrected: the correction of YARF_calibrate() is for those of all trees together.", call. = FALSE)
		}
	}
	
	new_data = prepare_new_data(yarf_mod, new_data)
	
	set_custom_functions(yarf_mod, list(predict_if = predict_if_script))
	on.exit(set_custom_functions(yarf_mod, list(predict_if = NULL)))
	
	num_cores = as.integer(get("YARF_NUM_CORES", YARF_globals))
	#a matrix
	y_hats = if (type == "prob"){
		cpp_forest_probabilities(forest_pointer(yarf_mod), new_data, yarf_mod$num_y_levels, TRUE, num_cores)
	} else {
		cpp_forest_predict_if(forest_pointer(yarf_mod), new_data, num_cores)
	}
	y_hats[is.nan(y_hats)] = NA
	none = rowSums(is.na(y_hats)) == ncol(y_hats)
	if (any(none)){
		warning("No tree passed the test for ", sum(none), " of ", length(none), " rows: their predictions are NA.", call. = FALSE)
	}
	if (type == "prob") name_classes(yarf_mod, y_hats) else native_predictions(yarf_mod, y_hats)
}

#' Predictions of every tree
#'
#' The predictions of the single trees for new observations, before they are aggregated.
#'
#' @param yarf_mod 	The YARF model object
#' @param new_data 	A data frame with a row for each observation, and the columns of the training data, as in \code{\link{predict.YARF}}. A matrix is not accepted.
#' @return 			A matrix with a row for each observation and a column for each tree, \code{NA} for trees that are not completed. For a classification, it is a factor with the
#'   dimensions of a matrix and the levels of the response. \code{apply()} and \code{votes[i, ]} work with it, but \code{votes == "a"} loses the dimensions, as
#'   for any factor: use \code{matrix(as.character(votes), nrow(votes)) == "a"}. If each tree predicts K > 1 numbers, an array (number of observations x num_trees x K).
#'
#' @seealso \code{\link{predict.YARF}}, and \code{\link{YARF_all_oob_results_matrix}} for the training data
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' new = iris[c(1, 51, 101), 2:4]
#' trees = YARF_predict_all_trees(fit, new)
#' dim(trees)
#' all.equal(rowMeans(trees), predict(fit, new))
#'
#' # classification: the proportions of the trees that predict each class
#' fit = YARF(iris[, 1:4], iris$Species, num_trees = 50, seed = 1, verbose = FALSE)
#' new = iris[c(1, 71, 120), 1:4]
#' votes = YARF_predict_all_trees(fit, new)
#' t(apply(votes, 1, function(row) table(factor(row, levels(votes))) / length(row)))
#'
#' @author Adam Kapelner
#' @export
YARF_predict_all_trees = function(yarf_mod, new_data){
	assertClass(yarf_mod, "YARF")
	assertDataFrame(new_data)
	new_data = features_from_formula(new_data, yarf_mod)
	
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
		size = dim(y_hats)
		y_hats = factor(y_hats, labels = yarf_mod$y_levels, levels = 1 : length(yarf_mod$y_levels))
		dim(y_hats) = size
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

#' Set how the predictions of the trees are aggregated
#'
#' Replaces the average (regression) or the modal class (classification) by a function of your own, for \code{predict()} and for the out-of-bag results. It stays with the model until you
#' set another. Renew the out-of-bag results after it with \code{\link{YARF_update_with_oob_results}}.
#'
#' @param yarf_mod 			The YARF model object. It is changed itself, and so are all copies of it, since they share their forest.
#' @param aggregation_script	A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) that makes one prediction, or several numbers, from those of the trees for one observation.
#'   \code{NULL} is for the default again.
#'
#'   \preformatted{
#'   double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { // y_hats has the predictions of the trees
#'     ...
#'     return double; // the prediction of the forest
#'   }
#'   }
#'
#'   With the arguments \code{(MatrixXd& y_hats, const Query& query, Forest& yarf)}, it can also use the observation, its leaves and the weights of the training
#'   observations for it, as in quantile regression forests (Meinshausen, 2006) and generalized random forests (Athey et al., 2019): see \code{\link{YARF_custom_functions}}.
#' @return 					The model (invisibly)
#'
#' @seealso \code{\link{predict.YARF}}, and the argument \code{aggregation_script} of \code{\link{YARF}}
#' @references Athey, S., Tibshirani, J. and Wager, S. (2019). Generalized random forests. The Annals of Statistics 47(2), 1148-1178,
#'   \doi{10.1214/18-AOS1709}.
#'
#'   Meinshausen, N. (2006). Quantile regression forests. Journal of Machine Learning Research 7(35), 983-999,
#'   \url{https://www.jmlr.org/papers/v7/meinshausen06a.html}.
#'
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' predict(fit, iris[1:3, 2:4])
#'
#' # the median of the trees. JavaScript needs no compiler
#' YARF_set_aggregation_method(fit,
#'   js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }"))
#' predict(fit, iris[1:3, 2:4])
#'
#' # the average again
#' YARF_set_aggregation_method(fit, NULL)
#'
#' \dontrun{
#' # the same in C++, which needs a compiler
#' YARF_set_aggregation_method(fit,
#'   "double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { return median(y_hats); }")
#' }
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


