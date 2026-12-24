one_feature = X_reg["a"]
w3 = rep(1 : 3, length.out = n)
#what the trees do with the data, without the rounding errors of the costs
same_trees = function(a, b, columns = c("location", "split_value", "is_leaf", "y_pred")){
	leaf_only = function(tab){ tab$y_pred[!tab$is_leaf] = NA; tab[columns] }
	expect_equal(lapply(all_trees(a), leaf_only), lapply(all_trees(b), leaf_only))
}

test_that("whole weights are repeated rows", {
	repeated = rep(1 : n, w3)
	for (y in list(y_reg, y_cls)){
		weighted = fit(one_feature, y, num_trees = 3, mtry = "all", nodesize = 1, weights = w3, bootstrap_indices = same_rows(3))
		usual = fit(one_feature, y, num_trees = 3, mtry = "all", nodesize = 1, bootstrap_indices = rep(list(repeated), 3))
		same_trees(weighted, usual)
		grid = data.frame(a = seq(-3, 3, 0.01))
		expect_equal(predict(weighted, grid), predict(usual, grid))
		for (t in 1 : 3) expect_equal(tree_table(weighted, t)$cost, tree_table(usual, t)$cost)
	}
})

test_that("weights that are all 1 change nothing", {
	for (y in list(y_reg, y_cls)) for (X in list(one_feature, X_miss)){
		weighted = fit(X, y, weights = rep(1, n))
		usual = fit(X, y)
		same_trees(weighted, usual)
		for (part in c("y_oob", "rmse_oob", "mae_oob", "pseudo_rsq_oob", "L1_err_oob", "L2_err_oob", "misclassification_error", "confusion_matrix"))
			expect_equal(weighted[[part]], usual[[part]], info = part)
		same_trees(fit(X, y, weights = rep(0.5, n)), usual)
	}
})

test_that("rows with weight 0 are as if they were not there", {
	w = ifelse(1 : n %% 4 == 0, 0, w3)
	used = which(w > 0)
	for (y in list(y_reg, y_cls)) for (X in list(one_feature, X_miss)){
		with = fit(X, y, weights = w, nodesize = 1, bootstrap_indices = same_rows(20))
		without = fit(X, y, weights = w, nodesize = 1, bootstrap_indices = rep(list(used), 20))
		grid = data.frame(a = c(NA, seq(-3, 3, length.out = 199)), b = seq(0, 1, length.out = 200), c = rep(c(1 : 4, NA), 40))[names(X)]
		expect_equal(predict(with, grid), predict(without, grid))
		for_nodes(with, trees = 1 : 5, function(node, idx, t) expect_gt(sum(w[idx]), 0))
	}
	expect_error(fit(X_reg, y_reg, weights = as.numeric(1 : n == 1), bootstrap_indices = rep(list(2 : n), 20)), "weight")
})

test_that("costs and predictions are weighted", {
	w = round(seq(0.1, 3, length.out = n), 2)
	wsse = function(y, w) sum(w * (y - weighted.mean(y, w))^2)
	wgini = function(y, w) 1 - sum((tapply(w, y, sum, default = 0) / sum(w))^2)
	mod = fit(X_miss, y_reg, weights = w)
	for_nodes(mod, trees = 1 : 3, function(node, idx, t){
		expect_equal(node$cost, wsse(y_reg[idx], w[idx]))
		if (node$is_leaf) expect_equal(node$y_pred, weighted.mean(y_reg[idx], w[idx]))
	})
	cls = fit(X_miss, y_cls, weights = w, nodesize = 20)
	for_nodes(cls, trees = 1 : 3, function(node, idx, t){
		expect_equal(node$cost, wgini(y_cls[idx], w[idx]))
		if (node$is_leaf) expect_equal(node$y_pred, unname(which.max(tapply(w[idx], y_cls[idx], sum, default = 0))))
	})
	known = !is.na(mod$y_oob)
	r = (y_reg - mod$y_oob)[known]
	expect_equal(mod$residuals[known], r)
	expect_equal(mod$L1_err_oob, sum(w[known] * abs(r)))
	expect_equal(mod$L2_err_oob, sum(w[known] * r^2))
	expect_equal(mod$mae_oob, weighted.mean(abs(r), w[known]))
	expect_equal(mod$rmse_oob, sqrt(weighted.mean(r^2, w[known])))
	expect_equal(mod$pseudo_rsq_oob, 1 - sum(w[known] * r^2) / wsse(y_reg, w))
	known = !is.na(cls$y_oob)
	expect_equal(cls$misclassification_error, weighted.mean((cls$y_oob != y_cls)[known], w[known]))
	expect_equal(sum(cls$confusion_matrix[1 : 3, 1 : 3]), sum(known))
	#the costs while trees are added
	for (y in list(y_reg, y_cls)){
		mod = fit(X_reg, y, weights = w, num_trees = 200, fit_until_convergence = TRUE, tolerance = 0.05)
		YARF:::cpp_forest_wait(mod$forest$pointer)
		mod = quiet(YARF_update_with_oob_results(mod))
		last = tail(YARF:::cpp_forest_oob_costs_by_iteration(mod$forest$pointer), 1)
		if (is.numeric(y)) expect_equal(last, 1 - mod$pseudo_rsq_oob)
		#of all observations, also those without a prediction; ties between classes are broken at random, and otherwise here
		else expect_equal(last, mod$misclassification_error * sum(w[!is.na(mod$y_oob)]) / sum(w), tolerance = 0.2)
	}
	part = quiet(YARF_update_with_oob_validation_results(fit(X_miss, y_reg, weights = w)))
	rows = part$validation_test_indices[1 : 120]
	expect_equal(part$L2_err_oob, sum(w[rows] * (part$y_oob - y_reg[rows])^2, na.rm = TRUE))
})

test_that("weights are in the refits, the copies and the files", {
	w = c(rep(1, 100), rep(0, 50))
	y = y_reg + 1000 * (1 : n > 100) #rows without weight have other responses
	mod = fit(X_reg, y, weights = w)
	expect_lt(max(predict(mod, X_reg)), 100)
	expect_lt(max(predict(quiet(yarf_duplicate(mod)), X_reg)), 100)
	file = tempfile()
	YARF_export(mod, file)
	back = YARF_import(file)
	expect_identical(back$weights, w)
	expect_identical(back$rmse_oob, mod$rmse_oob)
	expect_identical(all_trees(quiet(yarf_duplicate(back))), all_trees(mod))
	#permuting X keeps the pairs of responses and weights: without them the R^2 would be 0 or less
	result = quiet(cov_importance_test(mod, "b", num_permutation_samples = 3, plot = FALSE))
	expect_equal(result$observed_error_estimate, mod$pseudo_rsq_oob)
	expect_gt(min(result$permutation_samples_of_error), 0.3)
	expect_identical(all_trees(with_cores(4, fit(X_miss, y_reg, weights = w3))), all_trees(fit(X_miss, y_reg, weights = w3)))
})

test_that("custom functions get the weights", {
	skip_if_no_compiler()
	mean_script = "double assignYhatToNode(Node& node) { return node.weights().dot(node.node_ys()) / node.weights().sum(); }"
	expect_equal(predict(fit(X_reg, y_reg, weights = w3, node_assign_script = mean_script), X_reg), predict(fit(X_reg, y_reg, weights = w3), X_reg))
	expect_equal(predict(fit(X_reg, y_reg, node_assign_script = mean_script), X_reg), predict(fit(X_reg, y_reg), X_reg))
	#a custom cost that is the weighted one, for a classification too: the daughters are combined by their weights
	wsse = "double nodeCost(Node& node) { VectorXd w = node.weights(), y = node.node_ys(); return (w.array() * (y.array() - w.dot(y) / w.sum()).square()).sum(); }"
	expect_equal(predict(fit(X_reg, y_reg, weights = w3, cost_single_node_calc_script = wsse), X_reg), predict(fit(X_reg, y_reg, weights = w3), X_reg))
	wgini = "double nodeCost(Node& node) { VectorXd w = node.weights(), y = node.node_ys(), c = VectorXd::Zero(4); 
		for (int i = 0; i < y.size(); i++) c[(int) y[i]] += w[i];
		return 1 - (c / w.sum()).squaredNorm(); }"
	#equal costs differ by rounding, so other splits may be chosen of those that are equally good
	a = fit(X_reg, y_cls, weights = w3, cost_single_node_calc_script = wgini, num_trees = 100)
	expect_gt(mean(predict(a, X_reg) == predict(fit(X_reg, y_cls, weights = w3, num_trees = 100), X_reg)), 0.95)
	#also for the leaves that pruning makes
	pruned = prune_YARF_model(fit(X_reg, y_reg, weights = w3), "bool pruneIf(Node& node) { return true; }")
	for_nodes(pruned, trees = 1 : 3, function(node, idx, t) expect_equal(node$y_pred, weighted.mean(y_reg[idx], w3[idx])))
})

test_that("wrong weights are errors", {
	for (w in list(c(NA, rep(1, n - 1)), c(-1, rep(1, n - 1)), rep(1, n - 1), rep(0, n), c(Inf, rep(1, n - 1)), rep("a", n)))
		expect_error(fit(X_reg, y_reg, weights = w), "weights")
})
