#' Prune the trees of a model
#'
#' Turns every node that passes a test of your own into a leaf: its daughters are deleted, and it predicts as a leaf of the model does. This cannot be undone,
#' and it changes \code{yarf_mod} itself and all copies of it, since they share their trees. To keep the full trees, make a new model with \code{\link{yarf_duplicate}} first.
#'
#' @param yarf_mod 		The YARF model whose trees are to be pruned
#' @param prune_if_script	A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) that decides whether a node is pruned:
#'
#'   \preformatted{
#'   bool pruneIf(Node& node) {
#'     ...
#'     return boolean; // true if this node is to be pruned
#'   }
#'   }
#' @param trees_to_prune 	The numbers of the trees to prune. The default is \code{NULL}, which means all of them.
#' @return 				The model, invisibly. The out-of-bag results in it are still those of the full trees: renew them with
#'   \code{\link{YARF_update_with_oob_results}}.
#'
#' @seealso \code{\link{get_tree_num_nodes_leaves_max_depths}}, and the arguments \code{nodesize} and \code{max_leaves} of \code{\link{YARF}} for trees that do not grow so large
#' @references Breiman, L., Friedman, J. H., Olshen, R. A. and Stone, C. J. (1984). Classification and Regression Trees. Wadsworth,
#'   \doi{10.1201/9781315139470}.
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
#' \dontrun{
#' # the same in C++, which needs a compiler
#' prune_YARF_model(fit, "bool pruneIf(Node& node) { return node.depth >= 4; }")
#' }
#'
#' @author Adam Kapelner
#' @export
prune_YARF_model = function(yarf_mod, prune_if_script, trees_to_prune = NULL){
	assertClass(yarf_mod, "YARF")
	assertCharacter(prune_if_script, null.ok = TRUE)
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
	invisible(yarf_mod)
}
