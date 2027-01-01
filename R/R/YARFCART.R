#' Build one CART tree
#'
#' A single tree (Breiman et al., 1984) on all observations, where all features are tried at each split by default. This is \code{\link{YARF}} with one tree, \code{mtry = "all"} and no bootstrap, and its other arguments mean the same.
#'
#' The tree is grown until its nodes are smaller than \code{nodesize}, and is not pruned by cross-validation as in the book, so it usually overfits. \code{max_leaves}, \code{max_depth}, \code{min_leaf_size}, a larger \code{nodesize} or
#' \code{\link{prune_YARF_model}} make it smaller. As the tree uses all observations, none is out of bag, and there are no out-of-bag results unless you choose \code{bootstrap_indices}.
#'
#' @inheritParams YARF
#' @param mtry				The number of features tried at each split, drawn at random. The default, \code{NULL}, is for all of them, as is \code{"all"}.
#' @param bootstrap_indices A list with one element: the indices of the observations to build the tree from. The default, \code{NULL}, is for each observation once.
#' @param other_indices	A list with one element: the indices of observations that your custom functions use in some other way: see \code{\link{YARF}}. With \code{honest = TRUE}, they estimate the leaves. The default is \code{NULL} for none.
#' @param honest			If \code{TRUE}, one half of the observations, drawn at random, chooses the splits, and the other one estimates the leaves: see \code{\link{YARF}}. The default is \code{FALSE}.
#' @inherit YARF return
#' @inheritSection YARF Missing values
#' @inheritSection YARF Formulas
#'
#' @seealso \code{\link{YARF}}, \code{\link{YARFBAG}}, \code{\link{illustrate_trees}}, \code{\link{YARF_custom_functions}}
#' @references Breiman, L., Friedman, J. H., Olshen, R. A. and Stone, C. J. (1984). Classification and Regression Trees. Wadsworth,
#'   \doi{10.1201/9781315139470}.
#'
#'   Twala, B. E. T. H., Jones, M. C. and Hand, D. J. (2008). Good methods for coping with missing data in decision trees. Pattern
#'   Recognition Letters 29(7), 950-956, \doi{10.1016/j.patrec.2008.01.010}.
#'
#'   Kapelner, A. and Bleich, J. (2015). Prediction with missing data via Bayesian additive regression trees. Canadian Journal of
#'   Statistics 43(2), 224-239, \doi{10.1002/cjs.11248}.
#'
#'   Wager, S. and Athey, S. (2018). Estimation and inference of heterogeneous treatment effects using random forests. Journal of the
#'   American Statistical Association 113(523), 1228-1242, \doi{10.1080/01621459.2017.1319839}.
#'
#' @examples
#' train = seq(1, 150, by = 2)
#' tree = YARFCART(iris[train, 1:4], iris$Species[train], max_leaves = 4, verbose = FALSE)
#' get_tree_num_nodes_leaves_max_depths(tree)$num_leaves
#' table(predicted = predict(tree, iris[-train, 1:4]), actual = iris$Species[-train])
#'
#' @author Adam Kapelner
#' @export
YARFCART = function(
		#data arguments
		X = NULL, y = NULL, Xy = NULL, Xother = NULL, data = NULL,
		allow_missingness_in_y = FALSE,
		#customizable bootstrap
		bootstrap_indices = NULL, #if you want to specify data indices for the trees
		other_indices = NULL, #other indices you pass to the tree which will NOT be included in the OOB
		honest = FALSE, #one half of the sample of a tree chooses the splits, the other one estimates the leaves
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
		max_depth = NULL,
		min_leaf_size = NULL,
		factors = "dummies",
		split_rule = NULL,
		num_random_splits = NULL,
		monotone = NULL,
		interaction_constraints = NULL,
		feature_penalty = NULL,
		weights = NULL,
		class_weights = NULL,
		feature_weights = NULL,
		always_try = NULL,
		redraw_constant = FALSE,
		draws_by_node = FALSE,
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
	    bootstrap_indices[[1]] = seq_len(NROW(if (is.null(X)) Xy else if (!inherits(X, "formula")) X else if (is.null(data)) y else data))
    }
	YARF(
			#data arguments
			X = X, y = y, Xy = Xy, Xother = Xother, data = data,
			allow_missingness_in_y = allow_missingness_in_y,
			#pick the trees		
			num_trees = 1,
			#customizable bootstrap
			bootstrap_indices = bootstrap_indices, #if you want to specify data indices for the trees
			other_indices = other_indices, #other indices you pass to the tree which will NOT be included in the OOB
			honest = honest,
			mtry = if (is.null(mtry)) "all" else mtry,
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
			max_depth = max_depth,
			min_leaf_size = min_leaf_size,
			factors = factors,
			split_rule = split_rule,
			num_random_splits = num_random_splits,
			monotone = monotone,
			interaction_constraints = interaction_constraints,
			feature_penalty = feature_penalty,
			weights = weights,
			class_weights = class_weights,
			feature_weights = feature_weights,
			always_try = always_try,
			redraw_constant = redraw_constant,
			draws_by_node = draws_by_node,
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
