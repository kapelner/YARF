#' Build bagged trees
#'
#' Bagging (Breiman, 1996) is a random forest without the random choice of features: all features are tried at each split, so the trees are more alike. It averages
#' many CART trees, built from bootstrap samples or from samples that you choose. This is \code{\link{YARF}} with \code{mtry = "all"}, and
#' its other arguments mean the same.
#'
#' @inheritParams YARF
#' @param feature_weights	A number for each column of \code{X}, or numbers with the names of some of them, as in \code{\link{YARF}}. As all features are tried at each split, only a weight of 0 has an effect: the column is
#'   never tried. The default is \code{NULL} for none.
#' @param always_try		Has no effect here, which a warning says, as all features are always tried
#' @param redraw_constant	Has no effect here, as all features are always tried
#' @inherit YARF return
#' @inheritSection YARF Missing values
#' @inheritSection YARF Honest trees
#' @inheritSection YARF Time series
#' @inheritSection YARF Formulas
#' @inheritSection YARF Building in the background
#'
#' @seealso \code{\link{YARF}}, \code{\link{YARFCART}} for one tree, \code{\link{YARF_custom_functions}}
#' @references Breiman, L. (1996). Bagging predictors. Machine Learning 24(2), 123-140, \doi{10.1007/BF00058655}.
#'
#'   Twala, B. E. T. H., Jones, M. C. and Hand, D. J. (2008). Good methods for coping with missing data in decision trees. Pattern
#'   Recognition Letters 29(7), 950-956, \doi{10.1016/j.patrec.2008.01.010}.
#'
#'   Kapelner, A. and Bleich, J. (2015). Prediction with missing data via Bayesian additive regression trees. Canadian Journal of
#'   Statistics 43(2), 224-239, \doi{10.1002/cjs.11248}.
#'
#'   Lopes, M. E. (2019). Estimating the algorithmic variance of randomized ensembles via the bootstrap. The Annals of Statistics
#'   47(2), 1088-1112, \doi{10.1214/18-AOS1707}.
#'
#'   Oza, N. C. and Russell, S. (2001). Online bagging and boosting. Proceedings of the Eighth International Workshop on Artificial
#'   Intelligence and Statistics, PMLR R3, 229-236, \url{https://proceedings.mlr.press/r3/oza01a.html}.
#'
#'   Wager, S. and Athey, S. (2018). Estimation and inference of heterogeneous treatment effects using random forests. Journal of the
#'   American Statistical Association 113(523), 1228-1242, \doi{10.1080/01621459.2017.1319839}.
#'
#' @examples
#' bag = YARFBAG(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' forest = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' c(bagging = bag$rmse_oob, random_forest = forest$rmse_oob)
#' predict(bag, iris[1:5, 2:4])
#'
#' @author Adam Kapelner
#' @export
YARFBAG = function(
		#data arguments
		X = NULL, y = NULL, Xy = NULL, Xother = NULL, data = NULL,
		allow_missingness_in_y = FALSE,
		#pick the trees
		num_trees = NULL,
		max_seconds = NULL,
		#customizable bootstrap
		bootstrap_indices = NULL, #if you want to specify data indices for the trees
		n_max_per_tree = NULL,
		replace = !honest,
		sample_fraction = NULL,
		strata = NULL,
		sample_sizes = NULL,
		clusters = NULL,
		blocks = NULL, #for observations in the order of time: samples of blocks of so many that follow each other
		circular_blocks = FALSE,
		oob_gap = if (is.null(blocks)) 0 else blocks - 1,
		times = NULL,
		poisson_bootstrap = FALSE,
		other_indices = NULL, #other indices you pass to the tree which will NOT be included in the OOB
		honest = FALSE, #one half of the sample of a tree chooses the splits, the other one estimates the leaves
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
		prepare_tree_script = NULL,
		trees_per_round = NULL,
		convergence_script = NULL,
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
		wait = TRUE,
		calculate_oob_error = TRUE,
		fit_until_convergence = FALSE,
		oob_cost_calculation_script = NULL,
		tolerance = NULL,
		verbose = TRUE,
		debug_log = FALSE
){
	YARF(
		#data arguments
		X = X, y = y, Xy = Xy, Xother = Xother, data = data,
		allow_missingness_in_y = allow_missingness_in_y,
		#pick the trees		
		num_trees = num_trees,
		max_seconds = max_seconds,
		#customizable bootstrap
		bootstrap_indices = bootstrap_indices, #if you want to specify data indices for the trees
		n_max_per_tree = n_max_per_tree,
		replace = replace,
		sample_fraction = sample_fraction,
		strata = strata,
		sample_sizes = sample_sizes,
		clusters = clusters,
		blocks = blocks,
		circular_blocks = circular_blocks,
		oob_gap = oob_gap,
		times = times,
		poisson_bootstrap = poisson_bootstrap,
		other_indices = other_indices, #other indices you pass to the tree which will NOT be included in the OOB
		honest = honest,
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
		prepare_tree_script = prepare_tree_script,
		trees_per_round = trees_per_round,
		convergence_script = convergence_script,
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
		wait = wait,
		calculate_oob_error = calculate_oob_error,
		fit_until_convergence = fit_until_convergence,
		oob_cost_calculation_script = oob_cost_calculation_script,
		tolerance = tolerance,
		verbose = verbose,
		debug_log = debug_log
	)
}
