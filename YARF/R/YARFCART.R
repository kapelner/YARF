#' A convenience method to build a CART model via YARF. There are many customizations available.
#' 
#' @inheritParams YARF
#' @param X 								The data frame of training data
#' @param y 								The vector of training responses
#' @param Xy 								The data frame of training data where the last column is responses
#' @param Xother 							Other data that is used in the training but the RF doesn't split on it
#' @param allow_missingness_in_y			If \code{TRUE}, missingness in the response variable, \code{y}, is allowed. If this is not
#' 											handled in the custom functions, YARF will crash. Default is \code{FALSE}.
#'  
#' @param bootstrap_indices 				A list with keys 1, 2, ..., num_trees where each value is the indices of the training data
#' 											you wish to use for each tree. The default is \code{NULL} indicating the default algorithm 
#' 											of sampling \code{1, ..., n} with replacement (i.e. the non-parametric bootstrap default). Needless
#' 											to say indices specified here will not be part of the out-of-bag collection of indices.	You may
#' 											specify more than enough (i.e. more than \code{num_trees}) elements in this list. Only the first
#' 											\code{num_trees} will be used. No warning message will be displayed if you include too many.
#' @param other_indices						An optional list with keys 1,2,..., num_trees where each value is indices of the training data
#' 											you wish to use in some custom way for each tree using a custom function. If not custom function
#' 											is specified which makes use of this, it will be ignored. However, indices specified here will not be part of 
#' 											the out-of-bag collection of indices. If this is not your wish, the elements in the vectors
#' 											specified in this list's values should be a subset of those in the values of \code{bootstrap_indices}.
#' 											The default is \code{NULL} indicating you do not wish to specify any "other" data records. 
#' @param mtry 								The number of variables tried at every split. The default is \code{NULL} which indicates
#' 											the out-of-box RF default which is floor(p / 3) for regression and floor(sqrt(p)) for
#' 											classification. If you want a custom function, leave this NULL and see next parameter. 
#' @param mtry_script						A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) which selects the variables to be greedily searched (see below)
#' 											The default is \code{NULL} which employs the \code{mtry} argument. If you specify your function
#' 											please randomize the order of the returned attributes to arbitrate ties.
#' 
#' 											  std::vector<int> tryVars(Node& node)\{
#' 
#' 											    ...
#' 
#' 											    return a vector of ints //a subset of 0,...,p-1, indices indicating the variables to perform the exhaustive search on
#' 
#' 											  \}
#' 
#' @param split_vals_script					A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) which selects the split values to be greedily searched in feature j.
#' 											The default is \code{NULL} which employs the midpoints of all sorted values.
#' 
#' 											  std::vector<double> tryVals(Node& node, int j)\{ //j is the feature number in 0,...,p-1
#' 
#' 											    ...
#' 
#' 											    return a vector of doubles //a vector of split vals to greedily assess
#' 
#' 											  \}
#' 
#' @param nodesize							The minimum number of observations in a node. YARF will stop splitting at this point.
#' 											If \code{NULL} the out-of-the-box default of 5 for regression and 1 for classification 
#' 											will be used.
#' @param make_node_to_leaf_script			A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) to be used to calculate nodesize (see below).
#' 											The default is \code{NULL} where nodesize will be calculated as a static constant (see the 
#' 											\code{nodesize} argument).
#' 
#' 											  bool makeNodeIntoLeaf(Node& node)\{
#' 
#' 											    ...
#' 
#' 											    return boolean //where true makes this node into a leaf
#' 
#' 											  \}
#' 			
#' @param cost_single_node_calc_script		A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) for the cost of a potential node (when considering a split, see below). 
#' 											The default is \code{NULL} which means the out-of-the-box default of sum of squared error relative
#' 											to the sample average (if regression) and the Gini impurity (if classification). You may find it 
#' 											convenient to also make the node assignment here, by setting \code{node.y_pred}. If so, let the node assignment
#' 											function return that value: \code{double assignYhatToNode(Node& node) \{ return node.y_pred; \}}.
#' 
#' 											  double nodeCost(Node& node)\{
#' 
#' 											    ...
#' 
#' 											    return double //where a higher number indicates a higher cost
#' 
#' 											  \}
#' 
#' @param cost_both_children_calc_script	A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) for the cost of an entire split considering both the putative left and right children
#' 											nodes (see below). The default is \code{NULL} which means the out-of-the-box default for Random Forests which is
#' 											sum of left and right nodes' costs for regression and average of left and right nodes' cost (weighted by
#' 											the number of observations in each node) for classification. So a custom \code{cost_single_node_calc_script}
#' 											for regression should return a total over the observations of the node, not a mean.
#' 
#' 											  double totalChildrenCost(Node& leftNode, Node& rightNode)\{
#' 
#' 											    ...
#' 
#' 											    return double //where a higher number indicates a higher cost
#' 
#' 											  \}
#' 
#' 
#' @param node_assign_script				A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) for the prediction of a node (see below). This function is run after RF greedily finds the 
#' 											"lowest cost" split. The default is \code{NULL} corresponding to the sample average of the node responses 
#' 											in regression or the modal class during classification. 
#' 
#' 											  double assignYhatToNode(Node& node)\{
#' 
#' 											    ...
#' 
#' 											    return double //assigned as this node's predicted value ("y_hat")
#' 
#' 											  \}
#' 
#' @param after_node_birth_function_script	A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) which is executed after a node is given birth to. The default is 
#' 											\code{NULL} which implies nothing special is done, the Random Forest default. This is particularly
#' 											useful to record extra information in the node (e.g.
#' 											\code{node.other_info["name"] = \{1.5, 2\};}).
#' 
#' 											  void nodeAfterNodeBirth(Node& node)\{
#' 
#' 											    ...
#' 
#' 											  \}
#' 
#' @param shared_scripts					C++ code, as a string or a file (see \code{\link{YARF_custom_functions}}), that all your custom functions can use, e.g. helper functions. 
#' 											The default is \code{NULL} for no shared scripts. 
#' @param use_missing_data					Use the "missing-incorporated-in-attributes" strategy to fit data with missingness. The 
#' 											default is \code{TRUE}.	
#' @param replace_missing_data_with_x_j_bar Replace missing predictor values with their training-column means before fitting.
#' @param serialize 						Should the YARF model be saved? The default is \code{FALSE} as this is costly in processing
#' 											time and memory. This can only be set to \code{TRUE} if \code{wait = TRUE}. If \code{TRUE},
#' 											we will automatically serialize after other operations that add data (such as the OOB evaluation).
#' @param seed								Set a random seed for reproducibility. Every tree gets random numbers of its own from it. By default, R's random numbers
#' 											give the seed, so \code{set.seed()} works as well.
#' @param calculate_oob_error				Should we also calculate the OOB error? Default is \code{TRUE}. Automatically is turned off if
#' 											\code{wait} becomes \code{FALSE}.
#' @param oob_cost_calculation_script		This parameter will determine the out-of-bag cost of the RF forest model. Default is \code{NULL}. If
#' 											it is \code{NULL}, then the cost will be 1-R^2 for regression models and misclassification error for classification 
#' 											models.
#' 
#' 											If non-null, an optional custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) which calculates the cost of a prediction given the true
#' 											value of the prediction (see below). If is likely similar to \code{cost_single_node_calc_script}. It
#' 											is recommended to share code between them by writing a function included in the \code{shared_scripts} argument  
#' 											which can be referenced when calculating OOB results.
#' 
#' 											  double oobCost(double y_hat, double y)\{ //y_hat is the predicted value and y is the true value (both are of type double)
#' 
#' 											    ...
#' 
#' 											    return double //where a larger number indicates a higher cost to the error between y and y_hat.
#' 
#' 											  \}
#' 
#' 											If this script is specified (i.e. the argument is non-\code{NULL}), this will also affect the output of the 
#' 											\code{\link{YARF_update_with_oob_results}} function. This script can be reset after the model is built if necessary.
#'
#' @param verbose 							Should we print out messages verbosely during construction? Default is \code{FALSE}.
#' @param debug_log							Should we print out debug messages? Ignored since version 2.0: there is no log any more.
#' 
#' @return									A list that (a) reiterates all ob the above arguments passed in and (b) \code{pred_type} is the 
#' 											guess as to modeling type: regression or classification (c) \code{forest} holds the C++ forest
#' 											(d) \code{y_levels} is the unique values of the response variable (e) \code{model_matrix_training_data}
#' 											is the data matrix with factor variables converted to dummies that is fed into YARF as the X variables
#' 											(f) \code{training_data_features} is the names of the features (g) \code{predictors_which_are_factors}
#' 											is a list of the variables that are factors and (h) \code{n} and \code{p} which are the dimensions of
#' 											the training data model matrix and (i) various other convenient data and internal data of use to 
#' 											other functions in this package.
#' 
#' @author Adam Kapelner
#' @export
YARFCART = function(
		#data arguments
		X = NULL, y = NULL, Xy = NULL, Xother = NULL,
		allow_missingness_in_y = FALSE,
		#customizable bootstrap
		bootstrap_indices = NULL, #if you want to specify data indices for the trees
		other_indices = NULL, #other indices you pass to the tree which will NOT be included in the OOB
		mtry = NULL,
		nodesize = NULL,
		#all custom scripts/functions
		mtry_script = NULL,
		split_vals_script = NULL,
		make_node_to_leaf_script = NULL,
		cost_single_node_calc_script = NULL,
		cost_both_children_calc_script = NULL,
		node_assign_script = NULL,
		after_node_birth_function_script = NULL,
		leaf_predict_script = NULL,
		output_names = NULL,
		split_candidates_script = NULL,
		split_direction_script = NULL,
		choose_split_script = NULL,
		split_priority_script = NULL,
		max_leaves = NULL,
		weights = NULL,
		missing_direction_script = NULL,
		aggregation_script = NULL,
		shared_scripts = NULL, 
		#everything that has to do with possible missing values (MIA stuff)
		use_missing_data = TRUE,
		replace_missing_data_with_x_j_bar = FALSE,
		no_missing_data_split_rule = "RANDOM",
		#other arguments
		serialize = FALSE,
		seed = NULL,
		calculate_oob_error = TRUE,
		oob_cost_calculation_script = NULL,
		verbose = TRUE,
		debug_log = FALSE
){
    if (is.null(bootstrap_indices)) {
	    bootstrap_indices = list()
	    bootstrap_indices[[1]] = 1 : nrow(X)
    }
	YARF(
			#data arguments
			X = X, y = y, Xother = Xother,
			allow_missingness_in_y = allow_missingness_in_y,
			#pick the trees		
			num_trees = 1,
			#customizable bootstrap
			bootstrap_indices = bootstrap_indices, #if you want to specify data indices for the trees
			other_indices = other_indices, #other indices you pass to the tree which will NOT be included in the OOB
			mtry = "all",
			nodesize = nodesize,
			#all custom scripts/functions
			mtry_script = mtry_script,
			split_vals_script = split_vals_script,
			make_node_to_leaf_script = make_node_to_leaf_script,
			cost_single_node_calc_script = cost_single_node_calc_script,
			cost_both_children_calc_script = cost_both_children_calc_script,
			node_assign_script = node_assign_script,
			after_node_birth_function_script = after_node_birth_function_script,
			leaf_predict_script = leaf_predict_script,
			output_names = output_names,
			split_candidates_script = split_candidates_script,
			split_direction_script = split_direction_script,
			choose_split_script = choose_split_script,
			split_priority_script = split_priority_script,
			max_leaves = max_leaves,
			weights = weights,
			missing_direction_script = missing_direction_script,
			aggregation_script = aggregation_script,
			shared_scripts = shared_scripts, 
			#everything that has to do with possible missing values (MIA stuff)
			use_missing_data = use_missing_data,
			replace_missing_data_with_x_j_bar = replace_missing_data_with_x_j_bar,
			no_missing_data_split_rule = no_missing_data_split_rule,
			#other arguments
			serialize = serialize,
			seed = seed,
			wait = TRUE,
			calculate_oob_error = calculate_oob_error,
			oob_cost_calculation_script = oob_cost_calculation_script,
			verbose = verbose,
			debug_log = debug_log
		)
}
