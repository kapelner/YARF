#the nodes of a copied tree have other numbers, but the same places
shapes = function(mod) lapply(all_trees(mod), function(tab) tab[setdiff(names(tab), c("id", "parent", "left", "right"))])
expect_same_model = function(a, b){
	expect_identical(shapes(a), shapes(b))
	expect_identical(a$y_oob, b$y_oob)
	expect_identical(a$num_trees, b$num_trees)
	expect_identical(a$num_trees_completed, b$num_trees_completed)
	expect_identical(predict(a, a$X[1 : 9, ]), predict(b, b$X[1 : 9, ]))
}

test_that("adding trees gives the forest that is built at once", {
	for (arguments in list(list(X_miss, y_reg, weights = rep(1 : 3, 50)), list(X_miss, y_cls, sample_sizes = "balanced"), list(X_reg, y_reg, clusters = rep(1 : 30, 5), max_leaves = 5))){
		few = do.call(fit, c(arguments, num_trees = 7))
		before = all_trees(few)
		all = do.call(fit, c(arguments, num_trees = 30))
		for (cores in c(1, 3)) expect_same_model(with_cores(cores, YARF_add_trees(few, 23)), all)
		expect_same_model(YARF_add_trees(YARF_add_trees(few, 3), 20), all)
		expect_identical(all_trees(few), before)
	}
	#copies and files of the result
	more = YARF_add_trees(few, 23)
	expect_same_model(quiet(yarf_duplicate(more)), all)
	file = tempfile(fileext = ".yarf")
	YARF_export(few, file)
	expect_same_model(YARF_add_trees(YARF_import(file), 23), all)
	#without a seed the model still knows its random numbers
	set.seed(3)
	few = quiet(YARF(X_reg, y_reg, num_trees = 5, verbose = FALSE))
	set.seed(3)
	expect_same_model(YARF_add_trees(few, 5), quiet(YARF(X_reg, y_reg, num_trees = 10, verbose = FALSE)))
})

test_that("models that converged, ran out of time or were halted get exactly so many more trees", {
	converged = quiet(YARF_wait(fit(X_reg, y_reg, fit_until_convergence = TRUE, tolerance = 0.02, num_trees = 1000)))
	k = converged$num_trees_completed
	more = YARF_add_trees(converged, 15)
	expect_same_model(more, fit(X_reg, y_reg, num_trees = k + 15))
	expect_false(more$fit_until_convergence)
	limited = fit(X_reg, y_reg, num_trees = 1e5, max_seconds = 0.01)
	expect_same_model(YARF_add_trees(limited, 4), fit(X_reg, y_reg, num_trees = limited$num_trees_completed + 4))
	halted = with_cores(3, {
		mod = fit(X_reg, y_reg, num_trees = 1e5, wait = FALSE)
		while (YARF_progress(mod, console_message = FALSE)$num_trees_completed < 5) Sys.sleep(0.01)
		YARF_stop(mod, verbose = FALSE)
	})
	expect_error(YARF_add_trees(fit(X_reg, y_reg, num_trees = 1e5, wait = FALSE), 1), "still being built")
	halted = quiet(YARF_wait(halted))
	more = YARF_add_trees(halted, 3)
	expect_same_model(more, fit(X_reg, y_reg, num_trees = halted$num_trees_completed + 3))
	scripted = quiet(YARF_wait(fit(X_reg, y_reg, num_trees = 50, fit_until_convergence = TRUE, convergence_script = js("function hasConverged(oob_costs, yarf) { return oob_costs.length >= 8; }"))))
	expect_same_model(YARF_add_trees(scripted, 2), fit(X_reg, y_reg, num_trees = 10))
})

test_that("samples that were given are needed for new trees too", {
	samples = lapply(1 : 12, function(t) (1 : n * (2 * t + 1)) %% n + 1)
	few = fit(X_reg, y_reg, num_trees = 5, bootstrap_indices = samples[1 : 5])
	all = fit(X_reg, y_reg, num_trees = 12, bootstrap_indices = samples)
	expect_error(YARF_add_trees(few, 7), "are needed too")
	expect_error(YARF_add_trees(few, 7, samples[6 : 7]), "each of the 7")
	expect_error(YARF_add_trees(few, 1, list(151)), "from 1 to 150")
	expect_same_model(YARF_add_trees(few, 7, samples[6 : 12]), all)
	expect_same_model(YARF_add_trees(fit(X_reg, y_reg, num_trees = 5, bootstrap_indices = samples), 7), all)
	expect_error(YARF_add_trees(fit(X_reg, y_reg), 1, samples), "drawn")
	expect_error(YARF_add_trees(few, 1, samples[6], other_indices = list(1)), "no 'other_indices'")
	honest = function(num_trees) fit(X_reg, y_reg, num_trees = num_trees, other_indices = samples[1 : num_trees], node_assign_script = js("function assignYhatToNode(node) { return node.nodeSize(); }"))
	expect_error(YARF_add_trees(honest(4), 3), "are needed too")
	expect_same_model(YARF_add_trees(honest(4), 3, other_indices = samples[5 : 7]), honest(7))
})

test_that("new trees are trimmed, shrunk and prepared as the others", {
	change = function(mod) YARF_shrink(prune_YARF_model(mod, prune = "alpha", alpha = 0.5), 10)
	expect_same_model(YARF_add_trees(change(fit(X_reg, y_reg, num_trees = 5)), 5), change(fit(X_reg, y_reg, num_trees = 10)))
	pruned = prune_YARF_model(fit(X_reg, y_reg, num_trees = 5), js("function pruneIf(node) { return node.depth >= 3; }"))
	expect_error(YARF_add_trees(pruned, 5), "Add trees first")
	boosting = function(num_trees) fit(X_reg, y_reg, num_trees = num_trees, trees_per_round = 2, max_leaves = 4, prepare_tree_script = js("
		function prepareTree(tree, yarf) {
			const r = Array.from(yarf.data.y), first = tree.tree_num - tree.tree_num % 2;
			for (let t = 0; t < first; t++) { const f = yarf.fitted(t); for (let i = 0; i < r.length; i++) r[i] -= 0.1 * f[i]; }
			tree.y = r;
		}"))
	expect_same_model(YARF_add_trees(boosting(6), 5), boosting(11))
	expect_error(YARF_add_trees(boosting(5), 5), "complete rounds")
})

test_that("a merged model has the trees of all", {
	for (y in list(y_reg, y_cls)){
		models = lapply(1 : 3, function(seed) fit(X_miss, y, num_trees = 4 + seed, seed = seed, serialize = TRUE))
		merged = YARF_merge(models)
		expect_equal(merged$num_trees, 18)
		expect_identical(shapes(merged), unlist(lapply(models, shapes), recursive = FALSE))
		expect_identical(merged$bootstrap_indices, unlist(lapply(models, function(mod) mod$bootstrap_indices), recursive = FALSE))
		expect_identical(YARF_predict_all_trees(merged, X_miss)[, 6 : 11], YARF_predict_all_trees(models[[2]], X_miss)[, ])
		expect_identical(YARF_merge(models[[1]], models[[2]], models[[3]])$y_oob, merged$y_oob)
		file = tempfile()
		saveRDS(merged, file)
		expect_identical(predict(readRDS(file), X_miss), predict(merged, X_miss))
		expect_equal(YARF_add_trees(merged, 2)$num_trees_completed, 20)
	}
	#its permutation tests fit all trees again
	reg = YARF_merge(lapply(1 : 2, function(seed) fit(cbind(X_reg, one = 1), y_reg, seed = seed)))
	expect_equal(unique(quiet(cov_importance_test(reg, "one", 2, plot = FALSE))$permutation_samples_of_error), reg$pseudo_rsq_oob)
	limited = lapply(1 : 2, function(seed) fit(X_reg, y_reg, num_trees = 1e5, max_seconds = 0.01, seed = seed))
	merged = YARF_merge(limited)
	expect_equal(merged$num_trees_completed, limited[[1]]$num_trees_completed + limited[[2]]$num_trees_completed)
	expect_null(merged$max_seconds)
	given = lapply(1 : 2, function(k) fit(X_reg, y_reg, num_trees = 3, bootstrap_indices = rep(list(k : 100), 3)))
	expect_equal(lengths(YARF_merge(given)$bootstrap_indices), rep(100 : 99, each = 3))
	expect_error(YARF_merge(given[[1]], given[[1]]), "count twice")
})

test_that("models that differ cannot be merged", {
	mod = fit(X_reg, y_reg)
	expect_error(YARF_merge(mod), "two or more")
	expect_error(YARF_merge(mod, fit(X_reg, y_reg)), "count twice")
	expect_error(YARF_merge(mod, fit(X_reg, y_reg + 1, seed = 2)), "value of: responses.", fixed = TRUE)
	expect_error(YARF_merge(mod, fit(X_miss, y_reg, seed = 2)), "features")
	expect_error(YARF_merge(mod, fit(X_reg, y_reg, seed = 2, mtry = 2, nodesize = 9)), "mtry, nodesize")
	expect_error(YARF_merge(mod, fit(X_reg, y_reg, seed = 2, sample_fraction = 0.5)), "samples")
	expect_error(YARF_merge(mod, YARF_shrink(fit(X_reg, y_reg, seed = 2), 5)), "lambda")
	expect_error(YARF_merge(mod, fit(X_reg, y_reg, seed = 2, node_assign_script = js("function assignYhatToNode(node) { return 1; }"))), "custom functions")
	boosted = function(seed) fit(X_reg, y_reg, seed = seed, prepare_tree_script = js("function prepareTree(tree, yarf) {}"))
	expect_error(YARF_merge(boosted(1), boosted(2)), "depend on each other")
})
