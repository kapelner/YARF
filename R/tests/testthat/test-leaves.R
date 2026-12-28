set.seed(5)
y_noisy = y_reg / 3 + rnorm(n)
#the prediction of each leaf of a tree by the definition of the authors
shrunk_leaves = function(mod, t, lambda, weights = rep(1, n)){
	tab = tree_table(mod, t)
	means = sapply(tab$id, function(id) stats::weighted.mean(mod$y[node_rows(mod, t, id)], weights[node_rows(mod, t, id)]))
	y_pred = means
	for (r in which(!is.na(tab$parent))){ #parents come first
		up = match(tab$parent[r], tab$id)
		y_pred[r] = y_pred[up] + (means[r] - means[up]) / (1 + lambda / tab$size[up])
	}
	y_pred[tab$is_leaf]
}

test_that("shrinking follows its definition, and can be undone", {
	for (weights in list(NULL, rep(c(0, 1, 2.5), 50))){
		mod = fit(X_miss, y_noisy, weights = weights)
		before = all_trees(mod)
		y_oob = mod$y_oob
		shrunk = YARF_shrink(mod, 10)
		expect_equal(shrunk$shrinkage$lambda, 10)
		for (t in 1 : 3){
			tab = tree_table(mod, t)
			expect_equal(tab$y_pred[tab$is_leaf], shrunk_leaves(mod, t, 10, if (is.null(weights)) rep(1, n) else weights))
		}
		expect_equal(shrunk$y_oob, rowMeans(YARF_all_oob_results_matrix(shrunk), na.rm = TRUE))
		expect_false(identical(shrunk$y_oob, y_oob))
		undone = YARF_shrink(shrunk, 0)
		expect_identical(all_trees(undone), before)
		expect_identical(undone$y_oob, y_oob)
	}
})

test_that("lambda and alpha are chosen by the out-of-bag error", {
	for (cores in c(1, 3)) with_cores(cores, {
		mod = fit(X_reg, y_noisy, num_trees = 60)
		usual = mod$rmse_oob
		mod = YARF_shrink(mod)
		results = mod$shrinkage$results
		expect_equal(results$lambda, c(0, 0.1, 1, 10, 50, 100, 500))
		expect_equal(results$error[1], usual)
		expect_equal(mod$shrinkage$lambda, results$lambda[which.min(results$error)])
		expect_equal(mod$rmse_oob, min(results$error))
		expect_lt(mod$rmse_oob, usual)
		mod = fit(X_reg, y_noisy, num_trees = 60, nodesize = 3)
		num_leaves = function(mod) sum(get_tree_num_nodes_leaves_max_depths(mod)$num_leaves)
		full = num_leaves(mod)
		pruned = prune_YARF_model(mod, prune = "alpha")
		expect_equal(pruned$pruning$results$alpha, seq(0, 3, 0.1))
		expect_equal(pruned$rmse_oob, min(pruned$pruning$results$error))
		#the more alpha, the smaller the trees
		expect_gt(pruned$pruning$alpha, 0)
		most = prune_YARF_model(fit(X_reg, y_noisy, num_trees = 60, nodesize = 3), prune = "alpha", alpha = 3)
		expect_lt(num_leaves(pruned), full)
		expect_lt(num_leaves(most), num_leaves(pruned))
	})
	#a custom cost chooses too
	absolute = js("function oobCost(y_hat, y) { return Math.abs(y_hat - y); }")
	mod = YARF_shrink(fit(X_reg, y_noisy, oob_cost_calculation_script = absolute), c(0, 5, 50))
	expect_equal(mod$y_oob_average_cost, min(mod$shrinkage$results$error))
	expect_equal(mod$y_oob_average_cost, mean(abs(mod$y_oob - y_noisy)))
})

test_that("models that are built from a changed one are changed too", {
	mod = YARF_shrink(prune_YARF_model(fit(X_miss, y_noisy, nodesize = 3), prune = "alpha", alpha = 0.6), 20)
	expect_null(mod$shrinkage$results)
	copy = quiet(yarf_duplicate(mod))
	expect_identical(all_trees(copy), all_trees(mod))
	expect_identical(copy$y_oob, mod$y_oob)
	expect_identical(copy$pruning, mod$pruning)
	#a permuted feature that no tree uses changes nothing, if the refits are changed as the model was
	X = cbind(X_miss, constant = 1)
	mod = YARF_shrink(prune_YARF_model(fit(X, y_noisy), prune = "alpha", alpha = 0.6), 20)
	expect_equal(unique(quiet(cov_importance_test(mod, "constant", 3, plot = FALSE))$permutation_samples_of_error), mod$pseudo_rsq_oob)
	file = tempfile(fileext = ".yarf")
	YARF_export(mod, file)
	again = YARF_import(file)
	expect_identical(again$y_oob, mod$y_oob)
	expect_identical(all_trees(quiet(yarf_duplicate(again))), all_trees(mod))
	expect_error(YARF_shrink(again, 0), NA)
	quiet(YARF_serialize(mod))
	mod = YARF_shrink(mod, 3) #the saved form is kept up to date
	saveRDS(mod, file)
	expect_identical(predict(readRDS(file), X[1 : 9, ]), predict(mod, X[1 : 9, ]))
})

test_that("wrong orders and kinds of models are errors", {
	mod = YARF_shrink(fit(X_reg, y_reg), 1)
	expect_error(prune_YARF_model(mod, prune = "alpha"), "before you shrink")
	expect_error(prune_YARF_model(mod, js("function pruneIf(node) { return true; }")), "before you shrink")
	mod = prune_YARF_model(YARF_shrink(mod, 0), prune = "alpha", alpha = 1)
	expect_error(prune_YARF_model(mod, prune = "alpha"), "already")
	prune_YARF_model(mod, js("function pruneIf(node) { return node.depth >= 3; }"))
	expect_error(quiet(cov_importance_test(mod, "a", 2, plot = FALSE)), "function of your own")
	expect_error(YARF_shrink(fit(X_reg, y_cls)), "regression")
	expect_error(YARF_shrink(fit(X_reg, y_reg, node_assign_script = js("function assignYhatToNode(node) { return 1; }"))), "custom function")
	expect_error(prune_YARF_model(fit(X_reg, y_reg, prepare_tree_script = js("function prepareTree(tree, yarf) {}")), prune = "alpha"), "prepare_tree_script")
	expect_error(prune_YARF_model(mod), "is needed")
	expect_error(prune_YARF_model(mod, "x", prune = "alpha"), "cannot be given")
	expect_error(prune_YARF_model(mod, js("function pruneIf(node) { return true; }"), alpha = 1), "no effect")
	expect_error(YARF_shrink(mod, -1))
	tree = quiet(YARFCART(X_reg, y_reg, verbose = FALSE, calculate_oob_error = FALSE))
	expect_error(YARF_shrink(tree), "out of bag")
	expect_error(YARF_shrink(fit(X_reg, y_reg, num_trees = 1e5, wait = FALSE), 1), "still being built")
})
