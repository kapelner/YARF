#' Shrink the leaves of a regression forest
#'
#' Hierarchical shrinkage (Agarwal et al., 2022) moves the prediction of each leaf towards those of the nodes above it. The prediction of a tree is the average of the root, plus a step for each node on the way to the leaf: the
#' difference between its average and that of the node above. Each step is divided by \code{1 + lambda / N}, where N is the number of observations in the node above. So steps in small nodes, which are mostly noise,
#' shrink most. The trees keep their splits, and nothing is fitted again.
#'
#' If there are several values of \code{lambda}, the one with the lowest out-of-bag error is taken. As this error is that of the same forest, it is slightly too low.
#'
#' It is only for regressions whose leaves predict averages, not for models with a \code{node_assign_script}, \code{leaf_predict_script} or \code{prepare_tree_script}. A custom out-of-bag cost and a custom aggregation are used for the
#' choice. With \code{weights}, the averages are weighted, but N is the number of observations.
#'
#' @section Order:
#' If you want to prune the trees too, do it first: \code{\link{prune_YARF_model}} is an error for a model that is shrunk. Shrinking again starts from the original averages, so it replaces the first \code{lambda}. Models that are
#' built from this one, by \code{\link{yarf_duplicate}} or \code{\link{cov_importance_test}}, are shrunk with the same \code{lambda}.
#'
#' @param yarf_mod 	The YARF model object. It is changed itself, and so are all copies of it, since they share their trees. \code{lambda = 0} undoes this.
#' @param lambda 		The values to try, at least 0, or one value to use. Larger ones shrink more. The default is that of the authors' program.
#' @return 			The model with its new out-of-bag results, invisibly. Its component \code{shrinkage} is a list with the \code{lambda} that was used and \code{results}, a data frame with the out-of-bag error for each: the root
#'   mean squared error, or the average custom cost. Assign it, as the errors in \code{yarf_mod} are still the old ones.
#'
#' @seealso \code{\link{prune_YARF_model}}
#' @references Agarwal, A., Tan, Y. S., Ronen, O., Singh, C. and Yu, B. (2022). Hierarchical shrinkage: Improving the accuracy and interpretability of tree-based
#'   models. Proceedings of the 39th International Conference on Machine Learning, PMLR 162, 111-135. \url{https://arxiv.org/abs/2202.00858}
#'
#' @examples
#' # little signal
#' set.seed(1)
#' X = data.frame(a = runif(300), b = runif(300))
#' fit = YARF(X, X$a + rnorm(300), num_trees = 100, seed = 1, verbose = FALSE)
#' shrunk = YARF_shrink(yarf_duplicate(fit))
#' shrunk$shrinkage
#' c(full = fit$rmse_oob, shrunk = shrunk$rmse_oob)
#'
#' @author Adam Kapelner
#' @export
YARF_shrink = function(yarf_mod, lambda = c(0, 0.1, 1, 10, 50, 100, 500)){
	invisible(with_new_leaves(yarf_mod, "shrinkage", engine("shrink", yarf_mod, given())))
}

