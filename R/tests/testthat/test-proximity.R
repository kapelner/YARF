test_that("proximities of RF-GAP give the out-of-bag predictions", {
	for (weights in list(NULL, rep(c(0, 1, 2.5), 50))){
		mod = fit(X_miss, y_reg, num_trees = 100, weights = weights)
		gap = YARF_proximity(mod, type = "gap")
		expect_equal(drop(gap %*% y_reg), mod$y_oob)
		expect_equal(diag(gap), rep(0, n))
		expect_equal(rowSums(gap), rep(1, n))
		expect_equal(drop(YARF_proximity(mod, X_miss[1 : 5, ], type = "gap") %*% y_reg), predict(mod, X_miss[1 : 5, ]))
	}
	expect_identical(YARF_proximity(mod, type = "gap", rows = c(7, 3)), gap[c(7, 3), ])
	expect_identical(with_cores(3, YARF_proximity(mod, type = "gap")), gap)
	#samples of clusters, and pruned trees, whose leaves are larger
	clustered = fit(X_reg, y_reg, num_trees = 60, clusters = rep(1 : 30, each = 5))
	prune_YARF_model(clustered, js("function pruneIf(node) { return node.depth >= 3; }"))
	clustered = quiet(YARF_update_with_oob_results(clustered))
	expect_equal(drop(YARF_proximity(clustered, type = "gap") %*% y_reg), clustered$y_oob)
	expect_error(YARF_proximity(mod, X2 = X_miss, type = "gap"), "training data")
	#a tree that is given its samples by hand and does not use all rows
	small = fit(X_reg, y_reg, num_trees = 2, calculate_oob_error = FALSE, bootstrap_indices = list(1 : 50, 1 : 100))
	expect_true(all(is.nan(YARF_proximity(small, type = "gap", rows = 1))))
})

test_that("the matrix agrees with the proximities of pairs", {
	mod = fit(X_miss, y_cls, num_trees = 30)
	pairs = function(...) t(sapply(tree_average_proximity_info(compute_raw_proximity_info(mod, ..., verbose = FALSE)), function(row) sapply(row, `[[`, "same_node")))
	expect_equal(YARF_proximity(mod, X_miss[1 : 4, ], X_miss[11 : 13, ]), pairs(X_miss[1 : 4, ], X_miss[11 : 13, ]))
	expect_equal(YARF_proximity(mod, X2 = X_miss[11 : 13, ], type = "oob", rows = 1 : 6), pairs(X2 = X_miss[11 : 13, ])[1 : 6, ])
	expect_equal(diag(YARF_proximity(mod)), rep(1, n))
	expect_error(YARF_proximity(mod, max_gb = 1e-5), "would take")
	expect_error(YARF_proximity(mod, X_miss[0, ]), "no observations")
	expect_error(YARF_proximity(mod, rows = 151))
	#custom splits
	custom = fit(X_reg, y_reg, num_trees = 10, split_candidates_script = js("function trySplits(node) { return [{features: [0, 1], values: [node.tree.rng.rand()]}]; }"),
		split_direction_script = js("function goesRight(x, split) { return x[0] + x[1] > split.values[0]; }"))
	ids = apply(YARF:::cpp_forest_node_ids(YARF:::forest_pointer(custom), custom$model_matrix_training_data, FALSE, 1L), 1, identity)
	expect_equal(YARF_proximity(custom)[3, 9], mean(ids[, 3] == ids[, 9]))
})

test_that("outliers are those of the definition", {
	mod = fit(X_reg, y_cls, num_trees = 100)
	P = YARF_proximity(mod)
	expected = numeric(n)
	for (level in levels(y_cls)){
		of_class = y_cls == level
		raw = n / rowSums(P[of_class, of_class]^2)
		expected[of_class] = (raw - median(raw)) / mad(raw)
	}
	expect_equal(YARF_outliers(mod), expected)
	expect_length(YARF_outliers(fit(X_reg, y_reg), "oob"), n)
	X = rbind(X_reg, data.frame(a = 0, b = 0, c = 1))
	y = factor(c(X_reg$c > 2, TRUE))
	expect_equal(which.max(YARF_outliers(fit(X, y, num_trees = 200))), n + 1)
})

test_that("the map is that of cmdscale(), whose distances are the roots of 1 - proximity", {
	mod = fit(X_reg, y_cls, num_trees = 100)
	map = YARF_map(mod, 3)
	expected = cmdscale(sqrt(1 - YARF_proximity(mod)), 3, eig = TRUE)
	expect_equal(abs(unname(map$points)), abs(unname(expected$points)), tolerance = 1e-5)
	expect_equal(map$eigenvalues, expected$eig[1 : 3])
	expect_equal(sum(map$share), expected$GOF[1])
	expect_true(all(apply(map$points, 2, function(x) x[which.max(abs(x))]) > 0))
	expect_identical(with_cores(3, YARF_map(mod, 3)), map)
	expect_error(YARF_map(mod, n), "smaller")
})
