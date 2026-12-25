#' Returns the leaf nodes that are responsible for predictions for a given dataset. 
#' 
#' @param yarf_mod 					A YARF model object.
#' @param X 				        A n* x p data frame where each row is an observation you wish to obtain prediction information. Here,
#' 									p is the same length as the original training data and the column names match the original training data. 
#' 									If a matrix object is passed in, it is automatically cast to a data frame. This may not always give you what
#' 									you want. If \code{NULL} (the default), 
#' 									then this parameter is set to the model's training data.
#' @param oob_only          		If \code{X} is \code{NULL}, setting this to \code{TRUE} (the default) will only return node information
#' 									for trees where each observation is out-of-bag. If \code{X} is not \code{NULL}, this
#' 									parameter has no effect on output.
#' @return 							A list where values are \code{YARFNode} objects for all the prediction nodes (see Details). The first key 
#' 									indexes the row number in \code{X} and the second, the tree number.
#'                          
#' 
#' @details A \code{YARFNode} is a list with the \code{tree} number, \code{location} (\code{"P"} for the root, otherwise the way from
#' the root such as \code{"LRL"}), \code{depth}, \code{is_leaf}, \code{split_attribute} (the column number in
#' \code{model_matrix_training_data}), \code{split_value}, \code{split_on_missing}, \code{send_missing_data_right}, \code{y_pred},
#' \code{cost}, \code{parent_cost} and \code{size}. A node with a split of your own (see \code{split_candidates_script} of \code{\link{YARF}}) has \code{NA} as its
#' \code{split_attribute}, and the numbers of its columns and its values in \code{custom_features} and \code{custom_values}. Also, \code{node$parent}, \code{node$left} and \code{node$right} are the nodes
#' around it (\code{NULL} if there is none) and \code{node$indices} the rows of the training data in it.
#' 
#' @author Kapelner
#' @export
prediction_nodes = function(yarf_mod, X = NULL, oob_only = TRUE){
	assertClass(yarf_mod, "YARF")
	assertDataFrame(X, null.ok = TRUE)
	assertLogical(oob_only)

	nodes = list()	
	#if the user just wants nodes oob for the training data's prediction nodes
	if (is.null(X) && oob_only){
		nodes_matrix = get_nodes_matrix(yarf_mod$X, yarf_mod, only_oob = TRUE)
		for (i in 1 : nrow(nodes_matrix)){
			oob_nodes = list()
			for (t in 1 : yarf_mod$num_trees){
				if (!is.null(nodes_matrix[i, t][[1]])){
					oob_nodes[[t]] = nodes_matrix[i, t][[1]]
				}
			}
			nodes[[i]] = oob_nodes
		}
	} else { #otherwise give them all nodes for all trees
		
		if (!is.data.frame(X)){		
			X = data.frame(X)
			setNames(X, names(yarf_mod$X))
		}
		if (!yarf_mod$use_missing_data){
			nrow_before = nrow(X)
			X = na.omit(X)
			if (nrow_before > nrow(X)){
				cat(nrow_before - nrow(X), "rows omitted due to missing data. Try using the missing data feature when building YARF to be able to predict on all observations.\n")
			}
		}
		
		if (nrow(X) == 0){
			stop("No rows to predict.\n")
		}
		
		#now process and make dummies if necessary

		nodes_matrix = get_nodes_matrix(X, yarf_mod)
		
		for (i in 1 : nrow(nodes_matrix)){
			nodes[[i]] = as.list(nodes_matrix[i, ])
		}
	}
	
	nodes
}

##private: a matrix of lists with the leaf of every row of X (rows) in every tree (columns), NULL for trees not completed and, if
##`only_oob`, where the row is not out of bag
get_nodes_matrix = function(X, yarf_mod, only_oob = FALSE){	
	num_cores = as.integer(get("YARF_NUM_CORES", YARF_globals))	
	X = pre_process_new_data(X, yarf_mod)
	ids = cpp_forest_node_ids(forest_pointer(yarf_mod), X, only_oob, num_cores)
	nodes = matrix(list(), nrow(ids), ncol(ids))
	for (t in 1 : ncol(ids)){
		known = which(ids[, t] >= 0)
		if (length(known) == 0){
			next
		}
		table = cpp_tree_nodes(forest_pointer(yarf_mod), t - 1L)
		leaves = unique(ids[known, t])
		nodes[known, t] = new_YARFNodes(yarf_mod$forest, t, table, leaves)[match(ids[known, t], leaves)]
	}
	nodes
}

##private: node `id` of tree t (from 1); `table` is the result of cpp_tree_nodes()
new_YARFNode = function(forest, t, table, id){
	if (is.na(id)) NULL else new_YARFNodes(forest, t, table, id)[[1]]
}

##private: a list with a node for each of the `ids`
new_YARFNodes = function(forest, t, table, ids){
	rows = match(ids, table$id)
	split_fields = c("custom_features", "custom_values") #only of nodes with a custom split
	fields = setdiff(names(table), c("parent", "left", "right", split_fields))
	#the values of all fields one after the other, those of a field together
	values = do.call(c, lapply(table[fields], function(column) as.list(unclass(column)[rows])))
	at = length(rows) * (seq_along(fields) - 1L)
	custom = !vapply(unclass(table$custom_features)[rows], is.null, logical(1))
	tree = list(t)
	lapply(seq_along(rows), function(k){
		node = c(tree, values[at + k])
		names(node) = c("tree", fields)
		if (custom[k]){
			node[split_fields] = lapply(table[split_fields], function(column) column[[rows[k]]])
		}
		attr(node, "class") = "YARFNode"
		attr(node, "forest") = forest
		node
	})
}

#' @export
`$.YARFNode` = function(x, name){
	if (name %in% c("parent", "left", "right", "indices")){
		forest = attr(x, "forest")
		id = .subset2(x, "id")
		t = .subset2(x, "tree")
		if (name == "indices"){
			return(cpp_node_indices(forest$pointer, t - 1L, id))
		}
		table = cpp_tree_nodes(forest$pointer, t - 1L)
		return(new_YARFNode(forest, t, table, table[[name]][match(id, table$id)]))
	}
	.subset2(x, name)
}

#' @export
print.YARFNode = function(x, ...){
	cat("YARF node ", x$location, " of tree ", x$tree, ": ", if (x$is_leaf) "leaf" else "split node", ", depth ", x$depth, 
		", ", x$size, " observations, cost ", format(x$cost), if (x$is_leaf) paste0(", prediction ", format(x$y_pred)), "\n", sep = "")
	invisible(x)
}

#' Computes information about the "proximity" of observations within the YARF model. Given two datasets,
#' information is computed for all pairs of observations. Information returned is the prediction nodes (for all trees) 
#' for both objects and their common node in the tree structure plus much information about the nodes.   
#' 
#' @param yarf_mod 					A YARF model object.
#' @param X1 				        A n* x p matrix where each row is an observation. If \code{NULL} (the default), 
#' 									then this parameter is set to the model's training data.
#' @param X2 				        A n x p matrix where each row is an observation. If \code{NULL} (the default), 
#' 									then this parameter is set to the model's training data.
#' @param oob_only_1          		\code{TRUE} (the default) 
#' 									will only return proximity information for trees where each observation is out-of-bag. 
#' 									If \code{X1} is not \code{NULL}, this parameter has no effect on output.
#' @param oob_only_2          		\code{TRUE} (the default) 
#' 									will only return proximity information for trees where each observation is out-of-bag. 
#' 									If \code{X2} is not \code{NULL}, this parameter has no effect on output.
#' @param verbose					Print out periodic messages on progress of the computation of the proximity information.
#' 									The default is \code{TRUE}.
#' @return 							A list indexed by the row number of \code{X1} whose elements are a list indexed by
#' 									the row number of \code{X2} whose elements are a list indexed by tree number whose
#' 									elements are a list consisting of the following information: (a) X1 prediction node 
#' 									(b) X2 prediction node, (c) shared node, (d) locations of all three nodes indicating
#' 									left/right directions, (e) depth differences to shared node where 0 indicates they
#' 									are in the same node, (f) parent node's cost for all three (where the parent cost
#' 									of the root is the null model cost)
#'                          
#' 
#' @author Adam Kapelner
#' @export
compute_raw_proximity_info = function(yarf_mod, X1 = NULL, X2 = NULL, oob_only_1 = TRUE, oob_only_2 = TRUE, verbose = TRUE){
	assertClass(yarf_mod, "YARF")
	assertDataFrame(X1, null.ok = TRUE)
	assertDataFrame(X2, null.ok = TRUE)
	assertLogical(oob_only_1)
	assertLogical(oob_only_2)
	assertLogical(verbose)
	
	#the leaves of the observations: a row for each and a column for each tree, NA for the trees to leave out
	leaves = function(X, oob_only, name){
		if (is.null(X)){
			X = yarf_mod$X
		} else {
			oob_only = FALSE
			if (!yarf_mod$use_missing_data){
				nrow_before = nrow(X)
				X = na.omit(X)
				if (nrow_before > nrow(X)){
					cat(nrow_before - nrow(X), " rows omitted in ", name, " due to missing data. Try using the missing data feature when building YARF to be able to predict on all observations.\n", sep = "")
				}
			}
			if (nrow(X) == 0){
				stop("No rows to return proximity information in ", name, ".\n")
			}
		}
		ids = cpp_forest_node_ids(forest_pointer(yarf_mod), pre_process_new_data(X, yarf_mod), oob_only, as.integer(get("YARF_NUM_CORES", YARF_globals)))
		ids[ids < 0] = NA #trees that are not completed or whose sample has the row
		list(X = X, ids = ids)
	}
	first = leaves(X1, oob_only_1, "X1")
	second = leaves(X2, oob_only_2, "X2")
	X1 = first$X
	X2 = second$X
	
	#check to see if X1 and X2 are the same and if so, only create a diagonal matrix (for efficiency)
	X1_X2_identical = TRUE
	if (nrow(X1) != nrow(X2) || ncol(X1) != ncol(X2)){
		X1_X2_identical = FALSE
	} else {
		for (i in 1 : nrow(X1)){
			if (!identical(X1[i, ], X2[i, ])){
				X1_X2_identical = FALSE
				break
			}
		}
	}
	
	cpp_forest_pairs(forest_pointer(yarf_mod), yarf_mod$forest, first$ids, second$ids, X1_X2_identical, verbose)
}

#' Computes information about the "proximity" of observations within the YARF model. Given two datasets,
#' information is computed for all pairs of observations. Information is averaged over the trees in the model.   
#' 
#' @param raw The information returned from \code{compute_raw_proximity_info()}.
#' @return 							A list indexed by the row number of \code{X1} whose elements are a list indexed by
#' 									the row number of \code{X2} whose elements are an array consisting of the following 
#' 									information: (a) proportion of trees these two observations were in the same node,
#' 									(b) average node 1/2/shared depth (c) average node 1/2/shared cost (d) average node 
#' 									1/2/shared parent cost (e) average node 1/2/shared size (f) average depth difference 
#' 									between node 1/2 and shared
#'                          
#' 
#' @author Kapelner
#' @export
tree_average_proximity_info = function(raw){
	assertList(raw)
	
	cpp_average_pairs(raw, c(
		"same_node",
		"node1_depth", 
		"node2_depth", 
		"shared_node_depth",
		"node1_depth_diff", 
		"node2_depth_diff", 
		"node1_size",
		"node2_size",
		"shared_node_size",
		"node1_cost", 
		"node2_cost", 
		"shared_node_cost",
		"node1_parent_cost", 
		"node2_parent_cost", 
		"shared_node_parent_cost"
	))
}


#' Computes information about the "proximity" of observations within the YARF model. Given two datasets,
#' information is computed for all pairs of observation.
#' 
#' @param yarf_mod 					A YARF model object.
#' @param X 				        A n* x p data frame where each row is an observation. If \code{NULL} (the default), 
#' 									then this parameter is set to the model's training data.
#' @param prox_single_node_calc_script	A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) for the value of
#' 									each node, \code{double proxNodeCost(Node& node)}. The default is \code{NULL} for the cost of the node.
#' @return 							A list with (a) \code{path}, a matrix with a row per observation and a column per tree of the way to the
#' 									leaf, e.g. \code{"LRT"} for left, right and terminal, and (b) \code{vals}, for each observation a list
#' 									over the trees of the values of the nodes on this way.
#' 
#' @author Matt Olson
#' @export
proximity_info = function(yarf_mod, X, prox_single_node_calc_script = NULL){
	assertClass(yarf_mod, "YARF")
	assertDataFrame(X, null.ok = TRUE)
	assertCharacter(prox_single_node_calc_script, null.ok = TRUE)
    
	if (!is.null(prox_single_node_calc_script)){
		set_custom_functions(yarf_mod, list(prox_single_node = prox_single_node_calc_script))
	}

    # preprocess inputs
	if (is.null(X)){
		X = yarf_mod$X
	}
		
    X = pre_process_new_data(X, yarf_mod)

    # calculate node path info for each input matrix
	num_cores = get("YARF_NUM_CORES", YARF_globals)
    cpp_forest_proximity(forest_pointer(yarf_mod), X, as.integer(num_cores))
}

#' Returns the shared initial portion of a string
#' 
#' Given two strings, return the identical portion beginning from the first character and on.
#' 
#' @param s1		The first string 
#' @param s2 		The second string
#' @return 			The shared substring
#' 
#' @author Adam Kapelner
#' @export
#' @examples 
#' shared_initial_substring("money can't buy me love", "money can buy me love") 
#' #> "money can"
shared_initial_substring = function(s1, s2){
	assertCharacter(s1)
	assertCharacter(s2)
	
	for (i in 1 : nchar(s1)){
		if (identical(substr(s1, 1, i), substr(s2, 1, i))){
			next
		} else {
			i = i - 1
			break
		}		
	}
	substr(s1, 1, i)
}
