test_that("prediction nodes describe the leaves", {
	mod = fit(X_reg, y_reg, num_trees = 5)
	nodes = prediction_nodes(mod, X_reg)
	by_tree = YARF_predict_all_trees(mod, X_reg)
	expect_equal(t(sapply(nodes, function(row) sapply(row, function(node) node$y_pred))), by_tree)
	node = nodes[[1]][[1]]
	expect_true(node$is_leaf)
	expect_length(node$indices, node$size)
	expect_null(node$left)
	expect_identical(node$parent$depth, node$depth - 1L)
	while (!is.null(node$parent)) node = node$parent
	expect_identical(node$location, "P")
	expect_output(print(node), "of tree 1")
	#only out-of-bag trees
	oob = prediction_nodes(mod)
	expect_identical(sapply(1 : 5, function(t) length(oob[[1]]) >= t && !is.null(oob[[1]][[t]])), !sapply(mod$bootstrap_indices, function(b) 1 %in% b))
})

test_that("proximity information agrees with the trees", {
	mod = fit(X_reg, y_reg, num_trees = 4)
	raw = compute_raw_proximity_info(mod, X_reg[1:4, ], X_reg[5:8, ], verbose = FALSE)
	p = raw[[2]][[3]][[1]]
	expect_identical(p$same_node, p$node1_location == p$node2_location)
	expect_true(startsWith(p$node1_location, p$shared_node_location) && startsWith(p$node2_location, p$shared_node_location))
	expect_identical(p$node1_depth - p$node1_depth_diff, p$shared_node_depth)
	expect_type(tree_average_proximity_info(raw)[[1]][[1]]$shared_node_cost, "double")
	info = proximity_info(mod, X_reg[1:4, ])
	expect_identical(info$path[2, 1], paste0(p$node1_location, "T"))
	expect_equal(tail(info$vals[[2]][[1]], 1), p$node1_cost)
})

test_that("counts, sizes and illustrations", {
	mod = fit(X_miss, y_reg, num_trees = 6)
	tabs = all_trees(mod)
	expect_equal(unname(query_variable_counts(mod)), unname(sapply(1 : 3, function(j) sum(sapply(tabs, function(t) sum(t$split_attribute == j, na.rm = TRUE))))))
	expect_equal(unname(query_variable_counts(mod, "trees")), unname(sapply(1 : 3, function(j) sum(sapply(tabs, function(t) j %in% t$split_attribute)))))
	sizes = get_tree_num_nodes_leaves_max_depths(mod)
	expect_equal(sizes$num_nodes, sapply(tabs, nrow))
	expect_equal(sizes$num_leaves, sapply(tabs, function(t) sum(t$is_leaf)))
	expect_equal(sizes$max_depths, sapply(tabs, function(t) max(t$depth)))
	title = file.path(tempdir(), "tree")
	illustrate_trees(mod, trees = 1 : 2, max_depth = 4, title = title, font_family = "sans")
	expect_true(all(file.size(paste0(title, "_", 1 : 2, ".png")) > 1000))
	expect_error(illustrate_trees(mod, trees = 1, length_in_px_per_half_split = 5000, title = title), "max_depth")
})

test_that("proximities of the training data, with themselves and out of bag", {
	mod = fit(X_reg[1:12, ], y_reg[1:12], num_trees = 6, nodesize = 3)
	raw = compute_raw_proximity_info(mod, verbose = FALSE)
	expect_identical(lengths(raw), 0:11) #each pair once
	in_bag = sapply(mod$bootstrap_indices, function(b) 1:12 %in% b)
	known = sapply(1:6, function(t) length(raw[[5]][[2]]) >= t && !is.null(raw[[5]][[2]][[t]]))
	expect_identical(known, !in_bag[5, ] & !in_bag[2, ])
	means = tree_average_proximity_info(raw)
	expect_identical(lengths(means), 0:11)
	depths = unlist(lapply(Filter(Negate(is.null), raw[[5]][[2]]), `[[`, "node1_depth"))
	expect_equal(means[[5]][[2]]$node1_depth, if (length(depths)) mean(depths) else NaN)
	expect_output(compute_raw_proximity_info(mod, X_reg[1:2, ], X_reg[3, ]), "Row 2 of 2 i.e. 100% complete.", fixed = TRUE)
})

test_that("the build describes itself", {
	info = YARF_build_info()
	expect_true(info$kernels %in% c("avx2", "portable"))
	expect_type(info$portable, "logical")
})

test_that("nodes made together are those made one by one", {
	#how a node was made before: field by field from its row of the table
	one_by_one = function(mod, t, id){
		table = cpp_tree_nodes(mod$forest$pointer, t - 1L)
		row = match(id, table$id)
		fields = setdiff(names(table), c("parent", "left", "right", if (is.null(table$left_levels[[row]])) "left_levels", if (is.null(table$custom_features[[row]])) c("custom_features", "custom_values")))
		structure(c(list(tree = t), lapply(table[fields], function(column) column[[row]])), class = "YARFNode", forest = mod$forest)
	}
	expect_same = function(mod, X = X_reg[1 : 30, ]){
		ids = cpp_forest_node_ids(mod$forest$pointer, pre_process_new_data(X, mod), FALSE, 1L)
		nodes = prediction_nodes(mod, X)
		for (i in 1 : nrow(X)) for (t in 1 : mod$num_trees) expect_identical(nodes[[i]][[t]], one_by_one(mod, t, ids[i, t]))
		#inner nodes too, up to the root
		node = nodes[[1]][[1]]
		while (!is.null(node$parent)){
			node = node$parent
			expect_identical(node, one_by_one(mod, 1L, node$id))
			expect_identical(node$left, one_by_one(mod, 1L, node$left$id))
		}
		oob = prediction_nodes(mod)
		ids = cpp_forest_node_ids(mod$forest$pointer, mod$model_matrix_training_data, TRUE, 1L)
		for (i in 1 : 20) for (t in seq_along(oob[[i]])) expect_identical(oob[[i]][[t]], if (ids[i, t] >= 0) one_by_one(mod, t, ids[i, t]))
	}
	expect_same(fit(X_miss, y_reg, num_trees = 4))
	expect_same(fit(X_reg, y_cls, num_trees = 4))
	skip_if_no_compiler()
	expect_same(fit(X_reg, y_reg, num_trees = 4, node_assign_script = "std::vector<double> assignYhatToNode(Node& node) { return {node.y_mean(), 1}; }"))
	expect_same(fit(X_reg, y_reg, num_trees = 4, max_leaves = 6,
		split_candidates_script = "std::vector<CustomSplit> trySplits(Node& node) { return {CustomSplit{{0, 1}, {1, 1, double(node.depth) / 3}}}; }",
		split_direction_script = "bool goesRight(const VectorXd& x, const CustomSplit& split) { return x[0] + x[1] > split.values[2]; }"))
})

test_that("a pair of leaves has all that is known about them and the last node that they share", {
	mod = fit(X_miss, y_reg, num_trees = 3)
	raw = compute_raw_proximity_info(mod, X_reg[1 : 12, ], X_reg[10 : 25, ], verbose = FALSE)
	for (i in 1 : 12) for (j in 1 : 16) for (t in 1 : 3){
		pair = raw[[i]][[j]][[t]]
		a = pair$node1; b = pair$node2; shared = a
		while (!(shared$location == "P" && !shared$is_leaf) && !startsWith(b$location, shared$location)) shared = shared$parent
		way = if (shared$location == "P" && !shared$is_leaf) "" else shared$location
		expect_identical(pair, list(
			node1 = a, node2 = b, node1_location = a$location, node2_location = b$location, same_node = identical(a$id, b$id), 
			node1_depth = a$depth, node2_depth = b$depth, node1_cost = a$cost, node2_cost = b$cost, node1_parent_cost = a$parent_cost, node2_parent_cost = b$parent_cost, 
			node1_size = a$size, node2_size = b$size, shared_node_location = way, 
			node1_depth_diff = nchar(a$location) - nchar(way), node2_depth_diff = nchar(b$location) - nchar(way), 
			shared_node = shared, shared_node_depth = shared$depth, shared_node_cost = shared$cost, shared_node_parent_cost = shared$parent_cost, shared_node_size = shared$size
		))
	}
	#changing one object leaves the others, which share their names with it, as they are
	names(raw[[1]][[1]][[1]])[1] = "changed"
	expect_identical(names(raw[[2]][[1]][[1]])[1], "node1")
	expect_error(YARF:::cpp_yarf_nodes(mod$forest$pointer, mod$forest, 0L, c(0L, NA)), "no such node")
})

test_that("nearly equal data are not taken for the same", {
	mod = fit(X_reg, y_reg, num_trees = 3)
	near = X_reg[1 : 3, ]
	near$a = near$a + 1e-12
	pairs = function(X1, X2) lengths(compute_raw_proximity_info(mod, X1, X2, verbose = FALSE))
	expect_identical(pairs(X_reg[1 : 3, ], near), c(3L, 3L, 3L))
	expect_identical(pairs(X_reg[1 : 3, ], X_reg[1 : 3, ]), c(0L, 1L, 2L)) #below the diagonal
})
