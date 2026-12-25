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
