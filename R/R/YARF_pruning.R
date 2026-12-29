#' Prune the trees of a model
#'
#' Turns every node that passes a test of your own into a leaf: its daughters are deleted, and it predicts as a leaf of the model does. This cannot be undone,
#' and it changes \code{yarf_mod} itself and all copies of it, since they share their trees. To keep the full trees, make a new model with \code{\link{yarf_duplicate}} first.
#'
#' @section Alpha-trimming:
#' With \code{prune = "alpha"}, no function is needed (Surjanovic et al., 2024). From the leaves up, a split is undone unless it lowers an information criterion, a modified BIC whose penalty is multiplied by \code{alpha}. So
#' trees become small where there is little signal and stay deep where there is much, which one \code{nodesize} for all cannot do. If there are several values of \code{alpha}, the one with the lowest out-of-bag error is
#' taken; 0 leaves the trees as they are. The criterion is about squared errors and averages, so this is only for regressions without custom functions for the predictions. A custom out-of-bag cost and a
#' custom aggregation are used for the choice. The authors grow the trees with \code{nodesize = 3}. As in their method, the errors with which \code{alpha} is chosen are those of the same forest, so the
#' lowest one is slightly too low.
#'
#' One detail differs. In the small nodes of a bootstrap sample, a split often leaves no errors at all, and would be infinitely good. So the variance of the errors is taken to be at least that of the whole tree.
#'
#' @section Order:
#' Prune before you shrink: pruning a model after \code{\link{YARF_shrink}} is an error, and so is trimming it twice. A model that was trimmed can be tested with \code{\link{cov_importance_test}} and copied, since the
#' new trees are trimmed with the same \code{alpha}. Not so a model that was pruned with a function of your own: the test is an error, and \code{\link{yarf_duplicate}} gives the full trees.
#'
#' @param yarf_mod 		The YARF model whose trees are to be pruned
#' @param prune_if_script	A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) that decides whether a node is pruned. The default, \code{NULL}, is only for \code{prune = "alpha"}.
#'
#'   \preformatted{
#'   bool pruneIf(Node& node) {
#'     ...
#'     return boolean; // true if this node is to be pruned
#'   }
#'   }
#' @param trees_to_prune 	The numbers of the trees to prune. The default is \code{NULL}, which means all of them.
#' @param prune 			\code{"script"}, the default, prunes with your function, and \code{"alpha"} by an information criterion: see below
#' @param alpha 			Only for \code{prune = "alpha"}: the values to try, at least 0, or one value to use. Larger ones prune more. The default is that of the authors, 0, 0.1, ..., 3.
#' @return 				The model, invisibly. With \code{prune = "script"}, the out-of-bag results in it are still those of the full trees: renew them with
#'   \code{\link{YARF_update_with_oob_results}}. With \code{prune = "alpha"}, they are those of the pruned trees, and there is a component \code{pruning}, a list with the \code{alpha} that was used and
#'   \code{results}, a data frame with the out-of-bag error for each: the root mean squared error, or the average custom cost.
#'
#' @seealso \code{\link{get_tree_num_nodes_leaves_max_depths}}, and the arguments \code{nodesize} and \code{max_leaves} of \code{\link{YARF}} for trees that do not grow so large
#' @references Breiman, L., Friedman, J. H., Olshen, R. A. and Stone, C. J. (1984). Classification and Regression Trees. Wadsworth,
#'   \doi{10.1201/9781315139470}.
#'
#'   Surjanovic, N., Henrey, A. and Loughin, T. M. (2024). Alpha-trimming: Locally adaptive tree pruning for random forests. Preprint,
#'   \url{https://arxiv.org/abs/2408.07151}.
#'
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' max(get_tree_num_nodes_leaves_max_depths(fit)$max_depths)
#'
#' # JavaScript needs no compiler
#' prune_YARF_model(fit, js("function pruneIf(node) { return node.depth >= 4; }"))
#' max(get_tree_num_nodes_leaves_max_depths(fit)$max_depths)
#' fit = YARF_update_with_oob_results(fit)
#'
#' # by an information criterion: little signal, small trees
#' set.seed(1)
#' X = data.frame(a = runif(300), b = runif(300))
#' fit = YARF(X, X$a + rnorm(300), num_trees = 100, nodesize = 3, seed = 1, verbose = FALSE)
#' pruned = prune_YARF_model(yarf_duplicate(fit), prune = "alpha")
#' pruned$pruning$alpha
#' c(full = fit$rmse_oob, pruned = pruned$rmse_oob)
#'
#' \dontrun{
#' # the same in C++, which needs a compiler
#' prune_YARF_model(fit, "bool pruneIf(Node& node) { return node.depth >= 4; }")
#' }
#'
#' @author Adam Kapelner
#' @export
prune_YARF_model = function(yarf_mod, prune_if_script = NULL, trees_to_prune = NULL, prune = "script", alpha = seq(0, 3, 0.1)){
	assertClass(yarf_mod, "YARF")
	assertCharacter(prune_if_script, null.ok = TRUE)
	assertChoice(prune, c("script", "alpha"))
	if (prune == "alpha"){
		if (!is.null(prune_if_script) || !is.null(trees_to_prune)){
			stop("With prune = \"alpha\", all trees are pruned by an information criterion: 'prune_if_script' and 'trees_to_prune' cannot be given.")
		}
		return(invisible(choose_leaves(yarf_mod, "alpha", alpha)))
	}
	if (!missing(alpha)){
		stop("'alpha' has no effect without prune = \"alpha\".")
	}
	if (is.null(prune_if_script)){
		stop("'prune_if_script' is needed to prune")
	}
	set_custom_functions(yarf_mod, list(prune_if = prune_if_script))
	
	if (is.null(trees_to_prune)){
		trees_to_prune = 1 : yarf_mod$num_trees
	}
	
	#error check on trees_to_prune
	if (length(setdiff(trees_to_prune, 1 : yarf_mod$num_trees)) > 0){
		stop("\"trees_to_prune\" must be a subset of {1, 2, ..., num_trees}")
	}
	
	cpp_forest_prune(forest_pointer(yarf_mod), as.integer(trees_to_prune) - 1L)
	if (!is.null(yarf_mod$forest$bytes)){ #keep the saved form up to date
		yarf_mod$forest$bytes = cpp_forest_serialize(forest_pointer(yarf_mod))
	}
	yarf_mod$forest$num_prunings = or_zero(yarf_mod$forest$num_prunings) + 1
	if (!is.null(yarf_mod$calibration)){
		yarf_mod = fit_calibration(yarf_mod)
	}
	invisible(yarf_mod)
}
