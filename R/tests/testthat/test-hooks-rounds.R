residuals_script = "void prepareTree(Tree& tree, Forest& yarf) {
	VectorXd r = yarf.data.y;
	for (int s = 0; s < tree.tree_num; s++) if (yarf.trees[s]->completed) r -= 0.1 * yarf.fitted(s);
	tree.y.assign(r.data(), r.data() + r.size());
}"
sum_script = "double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { return 0.1 * y_hats.sum(); }"
#only trees of the rounds before
by_round = function(num) sprintf("void prepareTree(Tree& tree, Forest& yarf) {
	const int first = tree.tree_num / %d * %d;
	VectorXd r = yarf.data.y;
	for (int s = 0; s < yarf.num_trees; s++) {
		if (yarf.trees[s]->completed != (s < first)) throw std::runtime_error(\"a tree of this round is completed, or one before is not\");
		if (s < first) r -= 0.1 * yarf.fitted(s);
	}
	tree.y.assign(r.data(), r.data() + r.size());
}", num, num)

test_that("boosting is residuals and a sum", {
	skip_if_no_compiler()
	X = X_reg["a"]
	mod = fit(X, y_reg, num_trees = 30, bootstrap_indices = same_rows(30), prepare_tree_script = residuals_script, aggregation_script = sum_script, serialize = TRUE)
	expected = numeric(n)
	errors = numeric()
	for (t in 1 : 30){
		tree = fit(X, y_reg - expected, num_trees = 1, bootstrap_indices = same_rows(1))
		expected = expected + 0.1 * predict(tree, X)
		errors[t] = sum((y_reg - expected)^2)
	}
	expect_equal(predict(mod, X), expected)
	expect_true(all(diff(errors) < 0))
	by_tree = YARF_predict_all_trees(mod, X)
	expect_equal(colSums((y_reg - 0.1 * t(apply(by_tree, 1, cumsum)))^2), errors)
	
	#the changed responses are in the nodes, also after saving
	first_y = "std::string printAtLeaf(Node& node) { return std::to_string(node.y_mean()); }"
	file = tempfile()
	saveRDS(mod, file)
	back = readRDS(file)
	expect_identical(predict(back, X), predict(mod, X))
	YARF:::set_custom_functions(mod, list(print_at_leaf = first_y))
	invisible(predict(back, X))
	YARF:::set_custom_functions(back, list(print_at_leaf = first_y))
	for (t in c(1, 30)){
		tab = tree_table(mod, t)
		texts = YARF:::cpp_tree_node_texts(mod$forest$pointer, t - 1L, tab$id)[tab$is_leaf]
		expect_equal(as.numeric(texts), tab$y_pred[tab$is_leaf], tolerance = 1e-4)
		expect_identical(YARF:::cpp_tree_node_texts(back$forest$pointer, t - 1L, tree_table(back, t)$id)[tab$is_leaf], texts)
	}
	expect_identical(predict(quiet(yarf_duplicate(mod)), X), predict(mod, X))
	YARF_export(mod, file)
	imported = YARF_import(file, custom_functions = TRUE)
	expect_identical(predict(imported, X), predict(mod, X))
	expect_identical(all_trees(quiet(yarf_duplicate(imported))), all_trees(mod))
	#refits: the residuals are those of the permuted responses
	boosted = fit(X_reg, y_reg, num_trees = 50, prepare_tree_script = residuals_script, aggregation_script = "double aggregateYhatsIntoOneYhat(MatrixXd& y_hats, const Query& query, Forest& yarf) { return 0.1 * y_hats.mean() * yarf.num_trees; }")
	result = quiet(cov_importance_test(boosted, num_permutation_samples = 3, plot = FALSE))
	expect_gt(result$observed_error_estimate, max(result$permutation_samples_of_error) + 0.3)
	
	pruned = prune_YARF_model(back, "bool pruneIf(Node& node) { return node.tree->tree_num == 1; }", 2)
	expect_equal(YARF_predict_all_trees(pruned, X)[, 2], rep(mean(y_reg - 0.1 * by_tree[, 1]), n))
})

test_that("rounds give the same forest on 1 and 4 cores", {
	skip_if_no_compiler()
	for (size in c(1, 5, 7)){
		build = function(cores) with_cores(cores, fit(X_miss, y_reg, num_trees = 23, prepare_tree_script = by_round(size), aggregation_script = sum_script, trees_per_round = size))
		one = build(1)
		for (i in 1 : 3) expect_identical(all_trees(build(4)), all_trees(one))
	}
	expect_equal(one$trees_per_round, 7)
	#trees of the same round do not see each other: with all in one round, the trees are those of a random forest
	expect_identical(all_trees(fit(X_miss, y_reg, prepare_tree_script = by_round(20), trees_per_round = 20)), all_trees(fit(X_miss, y_reg)))
})

test_that("a tree may get other observations and weights", {
	skip_if_no_compiler()
	first_50 = "void prepareTree(Tree& tree, Forest& yarf) { tree.bootstrap_indices.clear(); for (int i = 0; i < 50; i++) tree.bootstrap_indices.push_back(i); }"
	mod = fit(X_reg, y_reg, prepare_tree_script = first_50, serialize = TRUE)
	file = tempfile()
	saveRDS(mod, file)
	for (m in list(mod, readRDS(file))){
		expect_identical(sapply(YARF:::cpp_forest_is_oob(YARF:::forest_pointer(m), 0L), isTRUE), 1 : n > 50)
		expect_equal(is.na(m$y_oob), 1 : n <= 50)
		oob = prediction_nodes(m)
		expect_length(oob[[1]], 0)
		expect_length(oob[[51]], 20)
		expect_true(all(node_rows(m, 1, 0) <= 50))
	}
	#the model keeps what the user gave, and refits begin with it
	expect_identical(mod$bootstrap_indices, fit(X_reg, y_reg)$bootstrap_indices)
	one_more = "void prepareTree(Tree& tree, Forest& yarf) { tree.bootstrap_indices.push_back(tree.bootstrap_indices.size()); }"
	mod = fit(X_reg, y_reg, bootstrap_indices = lapply(1 : 20, function(t) 1 : 40), prepare_tree_script = one_more)
	expect_equal(tree_table(mod)$size[1], 41)
	set.seed(1)
	result = quiet(cov_importance_test(mod, "a", num_permutation_samples = 1, plot = FALSE))
	given = fit(X_reg, y_reg, bootstrap_indices = lapply(1 : 20, function(t) 1 : 41))
	set.seed(1)
	expect_equal(result$permutation_samples_of_error, quiet(cov_importance_test(given, "a", num_permutation_samples = 1, plot = FALSE))$permutation_samples_of_error)
	
	others = "void prepareTree(Tree& tree, Forest& yarf) { tree.other_indices = {0, 1, 2}; }"
	mod = fit(X_reg, y_reg, prepare_tree_script = others)
	expect_setequal(YARF:::cpp_node_other_indices(mod$forest$pointer, 3L, 0L), 1 : 3)
	expect_false(any(YARF:::cpp_forest_is_oob(mod$forest$pointer, 3L)[1 : 3]))
	
	weights = "void prepareTree(Tree& tree, Forest& yarf) { for (int i = 0; i < yarf.data.n; i++) tree.weights.push_back(i % 3 + 1); }"
	mod = fit(X_miss, y_reg, prepare_tree_script = weights, trees_per_round = 20)
	expect_identical(all_trees(mod), all_trees(fit(X_miss, y_reg, weights = rep(1 : 3, n / 3))))
	
	#one script with all of them, as each new one is compiled
	wrong = c("tree.bootstrap_indices = {-1};", "tree.bootstrap_indices = {yarf.data.n};", "tree.bootstrap_indices.clear();", "tree.other_indices = {-1};", "tree.y = {1, 2};",
		"tree.weights = {1};", "tree.weights.assign(yarf.data.n, -1);", "tree.is_a_regression = false;", "yarf.fitted(0);", "yarf.fitted(-1);",
		"if (tree.tree_num == 7) throw std::runtime_error(\"boom\");")
	script = paste0("void prepareTree(Tree& tree, Forest& yarf) { switch ((int) yarf.data.Xother(0, 0)) { ", paste0("case ", seq_along(wrong), ": ", wrong, " break;", collapse = "\n"), " } }")
	for (i in seq_along(wrong)) expect_error(with_cores(4, fit(X_reg, y_reg, Xother = data.frame(case = rep(i, n)), prepare_tree_script = script)), 
		if (i == length(wrong)) "prepare_tree_script: boom" else "prepare_tree_script", info = wrong[i])
	expect_error(fit(X_reg, y_reg, trees_per_round = 5), "trees_per_round.*prepare_tree_script")
})

test_that("trees of a classification may be regressions", {
	skip_if_no_compiler()
	#boosting of two classes with the squared error: 0.1 times the sum of the trees is the probability of the second
	two = factor(ifelse(y_reg > 1, "yes", "no"))
	script = "void prepareTree(Tree& tree, Forest& yarf) {
		VectorXd r = yarf.data.y.array() - 1;
		for (int s = 0; s < tree.tree_num; s++) r -= 0.1 * yarf.fitted(s);
		tree.y.assign(r.data(), r.data() + r.size());
		tree.is_a_regression = true;
	}"
	mod = fit(X_reg, two, num_trees = 60, nodesize = 10, bootstrap_indices = same_rows(60), prepare_tree_script = script, serialize = TRUE,
		aggregation_script = "double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { return 0.1 * y_hats.sum() > 0.5 ? 2 : 1; }")
	expect_gt(mean(predict(mod, X_reg) == two), 0.95)
	expect_equal(tree_table(mod)$cost[1], sse(as.integer(two) - 1))
	file = tempfile()
	saveRDS(mod, file)
	back = readRDS(file)
	expect_identical(predict(back, X_reg), predict(mod, X_reg))
	#the leaves that pruning makes are means too
	expect_equal(YARF_predict_all_trees(fit(X_reg, two), X_reg)[1], YARF_predict_all_trees(fit(X_reg, two), X_reg)[1])
	prune_YARF_model(back, "bool pruneIf(Node& node) { return true; }", 1)
	expect_equal(tree_table(back)$y_pred, mean(as.integer(two) - 1))
})

test_that("a model built in rounds can be stopped at any time", {
	skip_if_no_compiler()
	for (size in c(1, 8)){
		mod = with_cores(4, fit(X_reg, y_reg, num_trees = 100000, bootstrap_indices = same_rows(100000), wait = FALSE, trees_per_round = size,
			prepare_tree_script = "void prepareTree(Tree& tree, Forest& yarf) { tree.y.assign(yarf.data.n, tree.tree_num); }"))
		Sys.sleep(0.5)
		quiet(YARF_stop(mod))
		begin = Sys.time()
		while (YARF:::cpp_forest_status(mod$forest$pointer)$building && Sys.time() - begin < 5) Sys.sleep(0.01)
		status = YARF:::cpp_forest_status(mod$forest$pointer)
		expect_false(status$building)
		expect_gt(status$num_trees_completed, 0)
		p = predict(mod, X_reg)
		expect_true(!anyNA(p) && length(unique(p)) == 1)
	}
	#dropping it stops its threads
	mod = with_cores(4, fit(X_reg, y_reg, num_trees = 100000, bootstrap_indices = same_rows(100000), wait = FALSE, prepare_tree_script = residuals_script))
	rm(mod); expect_no_error(gc())
	#it can also converge
	mod = with_cores(4, fit(X_reg, y_reg, num_trees = 1000, fit_until_convergence = TRUE, prepare_tree_script = residuals_script, aggregation_script = sum_script,
		convergence_script = "bool hasConverged(const VectorXd& oob_costs, Forest& yarf) { return oob_costs.size() >= 20; }"))
	YARF:::cpp_forest_wait(mod$forest$pointer)
	expect_true(YARF:::cpp_forest_status(mod$forest$pointer)$converged)
})
