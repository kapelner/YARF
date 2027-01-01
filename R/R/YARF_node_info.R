#' The leaves that make the predictions
#'
#' Returns, for each observation and each tree, the leaf where the observation lands.
#'
#' @param yarf_mod 	The YARF model object
#' @param X 			A data frame with a row for each observation, and the columns of the training data. A matrix is not accepted. The default, \code{NULL},
#'   is for the training data of the model.
#' @param oob_only 	Only for the training data (\code{X = NULL}): \code{TRUE}, the default, returns only the leaves of the trees for which the
#'   observation is out of bag.
#' @return 			A list with an element for each row of \code{X}, which is a list with a \code{YARFNode} for each tree (see Details). With \code{oob_only}, the element of a tree
#'   whose sample has the observation is \code{NULL}, and the list ends with the last tree for which it is out of bag.
#'
#' @details A \code{YARFNode} is a list with the \code{tree} number, the \code{id} of the node in the tree, \code{location} (\code{"P"} for the root, otherwise the way from
#' the root such as \code{"LRL"}), \code{depth} (the root has 1), \code{is_leaf}, \code{split_attribute} (the column number in
#' \code{model_matrix_training_data}), \code{split_value} (at most this value goes left; with \code{factors = "ordered"}, a split of a factor has \code{left_levels} instead, the levels that go left), \code{split_on_missing}, \code{send_missing_data_right}, \code{y_pred},
#' \code{cost}, \code{parent_cost} and \code{size}, the number of observations of the sample of the tree in it. For a classification, \code{y_pred} is the number of the class. A node with a split of your own (see \code{split_candidates_script} of \code{\link{YARF}}) has \code{NA} as its
#' \code{split_attribute}, and the numbers of its columns and its values in \code{custom_features} and \code{custom_values}. Also, \code{node$parent}, \code{node$left} and \code{node$right} are the nodes
#' around it (\code{NULL} if there is none) and \code{node$indices} the rows of the training data in it. A row that the bootstrap sample has twice is there twice.
#' With \code{honest = TRUE}, the observations, sizes and costs are those of the half of the sample that estimates the leaves.
#'
#' @seealso \code{\link{proximity_info}} for the way to the leaf, \code{\link{illustrate_trees}}
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' nodes = prediction_nodes(fit, iris[1:2, 2:4])
#' leaf = nodes[[1]][[3]] # of the first observation in the third tree
#' leaf
#' leaf$y_pred
#' leaf$parent
#' leaf$indices
#'
#' @author Adam Kapelner
#' @export
prediction_nodes = function(yarf_mod, X = NULL, oob_only = TRUE){
	only_oob = is.null(X) && oob_only
	ids = leaves_of(yarf_mod, X, only_oob)
	nodes = matrix(list(), nrow(ids), ncol(ids))
	for (t in seq_len(ncol(ids))){
		known = which(!is.na(ids[, t]))
		leaves = unique(ids[known, t])
		if (length(known) > 0) nodes[known, t] = cpp_yarf_nodes(forest_pointer(yarf_mod), yarf_mod$forest, t - 1L, leaves)[match(ids[known, t], leaves)]
	}
	#out of bag, the lists end with the last tree that has the observation
	lapply(seq_len(nrow(nodes)), function(i) as.list(nodes[i, seq_len(if (only_oob) max(0, which(!is.na(ids[i, ]))) else ncol(ids))]))
}

#' @export
`$.YARFNode` = function(x, name){
	if (name %in% c("parent", "left", "right", "indices")){
		forest = attr(x, "forest")
		id = .subset2(x, "id")
		t = .subset2(x, "tree")
		of_tree = function(what, ...) cpp_of_model(what, forest$pointer, NULL, list(tree = t, ...), caller_for(list()))
		if (name == "indices"){
			return(of_tree("node_rows", node = id)$rows)
		}
		table = of_tree("tree_nodes")
		other = table[[name]][match(id, table$id)]
		return(if (is.na(other)) NULL else cpp_yarf_nodes(forest$pointer, forest, t - 1L, other)[[1]])
	}
	.subset2(x, name)
}

#' @export
print.YARFNode = function(x, ...){
	cat("YARF node ", x$location, " of tree ", x$tree, ": ", if (x$is_leaf) "leaf" else "split node", ", depth ", x$depth, 
		", ", x$size, " observations, cost ", format(x$cost), if (x$is_leaf) paste0(", prediction ", format(x$y_pred)), "\n", sep = "")
	invisible(x)
}

#' Proximity of observations in each tree
#'
#' For all pairs of observations from two data sets, or from one, compares the leaves where the two land in each tree: how far they are from each other in the tree,
#' and from the last node that they share. The usual proximity of random forests is the proportion of the trees where the two land in the same leaf
#' (Shi and Horvath, 2006), which \code{\link{tree_average_proximity_info}} calculates from this result.
#'
#' The result has several nodes for each tree and pair, so it is large: use few observations.
#'
#' @param yarf_mod 	The YARF model object
#' @param X1 			A data frame with a row for each observation. A matrix is not accepted. The default, \code{NULL}, is for the training data of the model.
#' @param X2 			The same for the second observation of each pair
#' @param oob_only_1 	Only if \code{X1} is \code{NULL}: \code{TRUE}, the default, leaves out the trees whose sample has the first observation.
#' @param oob_only_2 	Only if \code{X2} is \code{NULL}: \code{TRUE}, the default, leaves out the trees whose sample has the second observation.
#' @param verbose		Whether to print the progress. The default is \code{TRUE}.
#' @return 			A list: \code{result[[i]][[j]][[t]]} is about row i of \code{X1}, row j of \code{X2} and tree t. If both data sets are the same, only pairs with j < i are calculated, so \code{result[[1]]} is empty.
#'   Each is a list with
#'   \itemize{
#'     \item \code{node1}, \code{node2} and \code{shared_node}: the leaves of both and the last node on the way to both, as \code{YARFNode} objects (see \code{\link{prediction_nodes}});
#'     \item \code{same_node}: whether both land in the same leaf;
#'     \item \code{node1_location}, \code{node2_location} and \code{shared_node_location}: the ways from the root, such as \code{"LRL"};
#'     \item \code{node1_depth}, \code{node2_depth} and \code{shared_node_depth}, and \code{node1_depth_diff} and \code{node2_depth_diff}: the numbers of
#'       steps from the shared node to the leaves, 0 in the same leaf;
#'     \item \code{node1_cost}, \code{node1_parent_cost} and \code{node1_size}, and the same for \code{node2} and \code{shared_node}: the costs of the nodes and of their parents, and
#'       their numbers of observations.
#'   }
#'
#' @seealso \code{\link{tree_average_proximity_info}}, \code{\link{proximity_info}}
#' @references Shi, T. and Horvath, S. (2006). Unsupervised learning with random forest predictors. Journal of Computational and Graphical
#'   Statistics 15(1), 118-138, \doi{10.1198/106186006X94072}.
#'
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' raw = compute_raw_proximity_info(fit, iris[1:2, 2:4], iris[3:5, 2:4], verbose = FALSE)
#' pair = raw[[1]][[2]][[1]] # rows 1 and 4 in the first tree
#' pair$same_node
#' pair$shared_node
#'
#' @author Adam Kapelner
#' @export
compute_raw_proximity_info = function(yarf_mod, X1 = NULL, X2 = NULL, oob_only_1 = TRUE, oob_only_2 = TRUE, verbose = TRUE){
	first = leaves_of(yarf_mod, X1, is.null(X1) && oob_only_1)
	second = leaves_of(yarf_mod, X2, is.null(X2) && oob_only_2)
	#only the pairs below the diagonal if both are the same
	columns_in = function(X) as.list(if (is.null(X)) yarf_mod$X else features_from_formula(X, yarf_mod))
	cpp_forest_pairs(forest_pointer(yarf_mod), yarf_mod$forest, first, second, identical(columns_in(X1), columns_in(X2)), verbose)
}

#' Proximity of observations, averaged over the trees
#'
#' @param raw 			The result of \code{\link{compute_raw_proximity_info}}
#' @return 			A list: \code{result[[i]][[j]]} is about row i of \code{X1} and row j of \code{X2}. Each is a list of the averages over the trees of the numbers in \code{raw}, with the same names.
#'   \code{same_node} is the proportion of the trees where the two are in the same leaf, the usual proximity of random forests (Shi and Horvath, 2006). The others are the depths, the
#'   differences in depth, the sizes, the costs and the costs of the parents.
#'
#' @seealso \code{\link{compute_raw_proximity_info}}
#' @references Shi, T. and Horvath, S. (2006). Unsupervised learning with random forest predictors. Journal of Computational and Graphical
#'   Statistics 15(1), 118-138, \doi{10.1198/106186006X94072}.
#'
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' raw = compute_raw_proximity_info(fit, iris[c(1, 51), 2:4], iris[c(5, 53, 101), 2:4],
#'   verbose = FALSE)
#' average = tree_average_proximity_info(raw)
#' average[[1]][[1]]$same_node # rows 1 and 5
#'
#' # the proximities as a matrix
#' t(sapply(average, function(row) sapply(row, function(pair) pair$same_node)))
#'
#' @author Adam Kapelner
#' @export
tree_average_proximity_info = function(raw) cpp_average_pairs(raw, c("same_node", "node1_depth", "node2_depth", "shared_node_depth", "node1_depth_diff", "node2_depth_diff", "node1_size", "node2_size", "shared_node_size",
	"node1_cost", "node2_cost", "shared_node_cost", "node1_parent_cost", "node2_parent_cost", "shared_node_parent_cost"))

#' The ways of observations through the trees
#'
#' Returns, for each observation and each tree, the way to its leaf and a value of each node on this way. Proximities of your own can be calculated from these.
#'
#' @param yarf_mod 	The YARF model object
#' @param X 			A data frame with a row for each observation, or \code{NULL} for the training data of the model
#' @param prox_single_node_calc_script	A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) for the value of
#'   each node, \code{double proxNodeCost(Node& node)}. The default is \code{NULL} for the cost of the node.
#' @return 			A list with \code{path}, a matrix with a row for each observation and a column for each tree of the way to the
#'   leaf, e.g. \code{"LRT"} for left, right and terminal, and \code{vals}, for each observation a list
#'   over the trees of the values of the nodes on this way.
#'
#' @seealso \code{\link{compute_raw_proximity_info}} for pairs of observations
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' info = proximity_info(fit, iris[1:3, 2:4])
#' info$path[, 1:3]
#' info$vals[[1]][[1]]
#'
#' # the sizes of the nodes instead of their costs. JavaScript needs no compiler
#' sizes = proximity_info(fit, iris[1:3, 2:4],
#'   js("function proxNodeCost(node) { return node.nodeSize(); }"))
#' sizes$vals[[1]][[1]]
#'
#' @author Matt Olson
#' @export
proximity_info = function(yarf_mod, X, prox_single_node_calc_script = NULL){
	if (!is.null(prox_single_node_calc_script)){
		set_custom_functions(yarf_mod, list(prox_single_node_calc_script = prox_single_node_calc_script))
	}
	stats::setNames(engine("paths", yarf_mod, list(new_data = if (!is.null(X)) features_from_formula(X, yarf_mod))), c("path", "vals"))
}

#' The common beginning of two strings
#'
#' @param s1		The first string
#' @param s2 		The second string
#' @return 		The longest string that both begin with. It is empty if already their first characters differ.
#'
#' @examples
#' shared_initial_substring("money can't buy me love", "money can buy me love")
#'
#' # the location of the last node that two leaves share
#' shared_initial_substring("LRLL", "LRR")
#'
#' @author Adam Kapelner
#' @export
shared_initial_substring = function(s1, s2) engine_function("shared_beginning", list(first = s1, second = s2))
