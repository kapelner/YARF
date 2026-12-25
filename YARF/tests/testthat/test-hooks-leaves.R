#class probabilities: the proportions of the classes in the leaf
proportions = "std::vector<double> assignYhatToNode(Node& node) {
	std::vector<double> p(3, 0);
	const VectorXd ys = node.node_ys();
	for (int i = 0; i < ys.size(); i++) p[(int) ys[i] - 1] += 1.0 / ys.size();
	return p;
}"
#a line on the first feature in each leaf
line = "double assignYhatToNode(Node& node) {
	const VectorXd x = node.node_Xs_by_feature(0), y = node.node_ys();
	const double b1 = ((x.array() - x.mean()) * (y.array() - y.mean())).sum() / (x.array() - x.mean()).square().sum();
	node.other_info[\"beta\"] = {y.mean() - b1 * x.mean(), b1};
	return y.mean();
}"
on_line = "double predictAtLeaf(const Node& leaf, const VectorXd& x) {
	const std::vector<double>& b = leaf.other_info.at(\"beta\");
	return is_missing(x[0]) ? -1 : b[0] + b[1] * x[0];
}"
classes = levels(y_cls)

test_that("leaves may have several numbers", {
	skip_if_no_compiler()
	mod = fit(X_reg, y_cls, node_assign_script = proportions, output_names = classes, nodesize = 20, serialize = TRUE)
	p = predict(mod, X_reg)
	expect_identical(dim(p), c(as.integer(n), 3L))
	expect_identical(colnames(p), classes)
	expect_equal(rowSums(p), rep(1, n))
	by_tree = YARF_predict_all_trees(mod, X_reg)
	expect_identical(dim(by_tree), c(as.integer(n), 20L, 3L))
	expect_identical(dimnames(by_tree)[[3]], classes)
	#against the leaves, computed in R
	ids = YARF:::cpp_forest_node_ids(mod$forest$pointer, mod$model_matrix_training_data, FALSE, 1L)
	expected = array(0, dim(by_tree))
	for (t in 1 : 20) for (i in 1 : n) expected[i, t, ] = tabulate(as.integer(y_cls)[node_rows(mod, t, ids[i, t])], 3) / length(node_rows(mod, t, ids[i, t]))
	expect_equal(unname(by_tree), expected)
	expect_equal(unname(p), apply(expected, c(1, 3), mean))
	#out of bag
	oob = YARF_all_oob_results_matrix(mod)
	in_bag = sapply(mod$bootstrap_indices, function(b) 1 : n %in% b)
	expect_identical(unname(is.na(oob)), array(in_bag, c(n, 20, 3)))
	expect_equal(unname(mod$y_oob), t(sapply(1 : n, function(i) if (all(in_bag[i, ])) rep(NA, 3) else colMeans(matrix(expected[i, !in_bag[i, ], ], ncol = 3)))))
	expect_identical(colnames(mod$y_oob), classes)
	#y_pred is the first number
	for_nodes(mod, leaves = TRUE, trees = 1 : 3, function(node, idx, t) expect_equal(node$y_pred, mean(y_cls[idx] == classes[1])))
	
	#saving, copies and files
	file = tempfile()
	saveRDS(mod, file)
	expect_identical(predict(readRDS(file), X_reg), p)
	expect_identical(predict(quiet(suppressMessages(yarf_duplicate(mod))), X_reg), p)
	YARF_export(mod, file)
	back = suppressMessages(YARF_import(file, custom_functions = TRUE))
	expect_identical(back$output_names, classes)
	expect_identical(predict(back, X_reg), p)
	expect_identical(predict(with_cores(4, fit(X_reg, y_cls, node_assign_script = proportions, output_names = classes, nodesize = 20)), X_reg), p)
	pruned = prune_YARF_model(mod, "bool pruneIf(Node& node) { return true; }")
	expect_equal(unname(YARF_predict_all_trees(pruned, X_reg)[1, 1, ]), tabulate(as.integer(y_cls)[mod$bootstrap_indices[[1]]], 3) / n)
	
	for (names in list(c("a", "b"), c("a", "a", "b"), 1 : 3)) expect_error(suppressMessages(fit(X_reg, y_cls, node_assign_script = proportions, output_names = names)), "output_names")
	expect_error(fit(X_reg, y_reg, output_names = "a"), "output_names")
	expect_error(suppressMessages(fit(X_reg, y_reg, num_trees = 5, node_assign_script = "std::vector<double> assignYhatToNode(Node& node) { return std::vector<double>(node.nodeSize() % 2 + 2, 1); }")), "same number")
	expect_error(fit(X_reg, y_reg, node_assign_script = "VectorXd assignYhatToNode(Node& node) { return VectorXd(0); }"), "node_assign_script")
	expect_error(quiet(cov_importance_test(mod, num_permutation_samples = 2, plot = FALSE)), "one prediction")
	two = factor(ifelse(y_reg > 1, "pos", "neg"), levels = c("pos", "neg"))
	expect_error(quiet(YARFROC(X_reg, two, num_trees = 5, plot = FALSE, node_assign_script = proportions)), "one prediction")
})

test_that("a model in each leaf predicts from x", {
	skip_if_no_compiler()
	mod = fit(X_reg, y_reg, num_trees = 1, nodesize = 40, node_assign_script = line, leaf_predict_script = on_line, serialize = TRUE)
	leaves = 0
	p = predict(mod, X_reg)
	ids = YARF:::cpp_forest_node_ids(mod$forest$pointer, mod$model_matrix_training_data, FALSE, 1L)
	for_nodes(mod, leaves = TRUE, function(node, idx, t){
		if (length(unique(idx)) < 3) return()
		here = which(ids[, 1] == node$id)
		expect_equal(p[here], unname(predict(lm(y ~ a, data.frame(a = X_reg$a, y = y_reg)[idx, ]), X_reg[here, ])))
		leaves <<- leaves + 1
	})
	expect_gt(leaves, 1)
	oob = !(1 : n %in% mod$bootstrap_indices[[1]])
	expect_equal(mod$y_oob, ifelse(oob, p, NA))
	expect_equal(mod$L2_err_oob, sum((p - y_reg)[oob]^2))
	file = tempfile()
	saveRDS(mod, file)
	expect_identical(predict(readRDS(file), X_reg), p)
	expect_identical(predict(quiet(yarf_duplicate(mod)), X_reg), p)
	#missing values where training had none
	new = X_reg
	new$a[1 : 5] = NA
	expect_identical(predict(mod, new), c(rep(-1, 5), p[6 : n]))
	
	many = fit(X_reg, y_reg, nodesize = 40, node_assign_script = line, leaf_predict_script = on_line)
	expect_equal(predict(many, X_reg), rowMeans(YARF_predict_all_trees(many, X_reg)))
	expect_equal(predict(with_cores(4, fit(X_reg, y_reg, nodesize = 40, node_assign_script = line, leaf_predict_script = on_line)), X_reg), predict(many, X_reg))
	#the refits predict with the lines too: the feature of the lines matters more for them
	set.seed(1)
	result = quiet(cov_importance_test(many, "a", num_permutation_samples = 2, plot = FALSE))
	expect_equal(result$observed_error_estimate, many$pseudo_rsq_oob)
	
	#several numbers, and a vote of the trees
	two = "std::vector<double> predictAtLeaf(const Node& leaf, const VectorXd& x) { return {leaf.y_pred, x[0]}; }"
	mod = suppressMessages(fit(X_reg, y_reg, leaf_predict_script = two, output_names = c("y", "a")))
	expect_equal(predict(mod, X_reg), cbind(y = predict(fit(X_reg, y_reg), X_reg), a = X_reg$a))
	same = "double predictAtLeaf(const Node& leaf, const VectorXd& x) { return leaf.y_pred; }"
	expect_identical(predict(fit(X_reg, y_cls, num_trees = 4, leaf_predict_script = same), X_reg), predict(fit(X_reg, y_cls, num_trees = 4), X_reg))
	expect_error(suppressMessages(fit(X_reg, y_reg, leaf_predict_script = "std::vector<double> predictAtLeaf(const Node& leaf, const VectorXd& x) { return std::vector<double>(x[0] > 0 ? 2 : 3, 0); }")), "same number")
})

test_that("an aggregation may use x, the leaves and the weights of the training data", {
	skip_if_no_compiler()
	script = function(body, type = "double") sprintf("%s aggregateYhatsIntoOneYhat(MatrixXd& y_hats, const Query& query, Forest& yarf) { %s }", type, body)
	usual = fit(X_reg, y_reg)
	mod = fit(X_reg, y_reg, serialize = TRUE, aggregation_script = script("return query.weights().dot(yarf.data.y);"))
	expect_equal(predict(mod, X_reg), predict(usual, X_reg))
	expect_equal(mod$y_oob, usual$y_oob)
	file = tempfile()
	saveRDS(mod, file)
	expect_equal(predict(readRDS(file), X_reg), predict(usual, X_reg))
	
	#the row, x, the trees and their leaves
	checks = "
		if (query.n != yarf.data.n || y_hats.cols() != 1 || y_hats.rows() != (int) query.trees.size() || query.leaves.size() != query.trees.size() || query.x.size() != yarf.data.p) throw std::runtime_error(\"sizes\");
		for (std::size_t k = 0; k < query.trees.size(); k++) {
			if (query.leaves[k]->tree->tree_num != query.trees[k] || query.leaves[k]->y_pred != y_hats(k, 0)) throw std::runtime_error(\"leaves\");
			if (query.row >= 0 && (!yarf.trees[query.trees[k]]->is_oob[query.row] || query.x[1] != yarf.data.X(query.row, 1))) throw std::runtime_error(\"row\");
		}
		if (query.other_weights().sum() != 0 || std::abs(query.weights().sum() - 1) > 1e-9) throw std::runtime_error(\"weights\");"
	mod = fit(X_reg, y_reg, aggregation_script = script(paste(checks, "return query.row;")))
	expect_equal(mod$y_oob[!is.na(mod$y_oob)], (0 : (n - 1))[!is.na(mod$y_oob)])
	expect_equal(predict(mod, X_reg), rep(-1, n))
	#more numbers than the leaves have
	mod = YARF_set_aggregation_method(usual, script("return {y_hats.minCoeff(), query.x[0], y_hats.maxCoeff()};", "std::vector<double>"))
	by_tree = YARF_predict_all_trees(usual, X_reg)
	expect_equal(predict(mod, X_reg), cbind(apply(by_tree, 1, min), X_reg$a, apply(by_tree, 1, max)))
	expect_error(predict(YARF_set_aggregation_method(usual, script("return VectorXd::Ones(query.x[0] > 0 ? 1 : 2);", "VectorXd")), X_reg), "same number")
	#one number from leaves with several, as the class with the highest mean probability
	mod = fit(X_reg, y_cls, node_assign_script = proportions, aggregation_script = script("int k; VectorXd(y_hats.colwise().mean()).maxCoeff(&k); return k + 1;"))
	expect_s3_class(predict(mod, X_reg), "factor")
	expect_lt(mod$misclassification_error, 0.4)
	expect_type(quiet(cov_importance_test(mod, "a", num_permutation_samples = 2, plot = FALSE))$pval, "double")
	#signatures
	expect_error(fit(X_reg, y_cls, node_assign_script = proportions, aggregation_script = "double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { return y_hats[0]; }"),
		"aggregation_script.*3 numbers")
	expect_error(suppressWarnings(fit(X_reg, y_reg, aggregation_script = "double aggregateYhatsIntoOneYhat(int a) { return a; }")), "could not be compiled")
	
	#the other observations as weights
	others = lapply(1 : 20, function(t) which((1 : n + t) %% 5 == 0))
	mod = fit(X_reg, y_reg, other_indices = others, bootstrap_indices = lapply(1 : 20, function(t) which((1 : n + t) %% 5 != 0)),
		aggregation_script = script("return query.other_weights().dot(yarf.data.y);"))
	ids = YARF:::cpp_forest_node_ids(mod$forest$pointer, mod$model_matrix_training_data, FALSE, 1L)
	expected = sapply(1 : 30, function(i){
		of_trees = lapply(1 : 20, function(t) YARF:::cpp_node_other_indices(mod$forest$pointer, t - 1L, ids[i, t]))
		mean(sapply(Filter(length, of_trees), function(rows) mean(y_reg[rows])))
	})
	expect_equal(predict(mod, X_reg[1 : 30, ]), expected)
})

test_that("the out-of-bag cost of several numbers", {
	skip_if_no_compiler()
	two = "std::vector<double> assignYhatToNode(Node& node) { return {node.y_mean(), node.node_X_others().col(0).mean()}; }"
	second = round(X_reg$b * 10 + rnorm(n), 2)
	expect_message(mod <- fit(X_reg, y_reg, Xother = data.frame(second = second), node_assign_script = two), "oob_cost_calculation_script")
	expect_true(all(is.na(mod$y_oob_costs)) && is.na(mod$y_oob_average_cost))
	expect_output(print(mod), "unknown")
	expect_output(quiet(summary(quiet(suppressMessages(YARF_update_with_oob_validation_results(mod))))), NA)
	cost = "double oobCost(const VectorXd& y_hat, int row, const TrainingData& data) {
		return std::abs(y_hat[0] - data.y[row]) + std::abs(y_hat[1] - data.Xother(row, 0)); }"
	expect_no_message(mod <- fit(X_reg, y_reg, Xother = data.frame(second = second), node_assign_script = two, oob_cost_calculation_script = cost), message = "out-of-bag cost")
	known = !is.na(mod$y_oob[, 1])
	expected = abs(mod$y_oob[, 1] - y_reg) + abs(mod$y_oob[, 2] - second)
	expect_equal(mod$y_oob_costs[known], expected[known])
	expect_equal(mod$y_oob_average_cost, mean(expected[known]))
	expect_equal(mod$num_oob_obs_missing, sum(!known))
	validation = quiet(YARF_update_with_oob_validation_results(mod))
	rows = mod$validation_test_indices[1 : 120]
	expect_equal(validation$y_oob, mod$y_oob[rows, ])
	expect_equal(validation$y_oob_average_cost, mean(expected[rows], na.rm = TRUE))
	#the other signature, also for one number
	cost = "double oobCost(const VectorXd& y_hat, double y) { return std::abs(y_hat[0] - y) + y_hat.size(); }"
	mod = fit(X_reg, y_reg, Xother = data.frame(second = second), node_assign_script = two, oob_cost_calculation_script = cost)
	expect_equal(mod$y_oob_costs[known], abs(mod$y_oob[, 1] - y_reg)[known] + 2)
	mod = fit(X_reg, y_reg, oob_cost_calculation_script = cost)
	expect_equal(mod$y_oob_costs[known], abs(mod$y_oob - y_reg)[known] + 1)
	expect_error(fit(X_reg, y_reg, Xother = data.frame(second = second), node_assign_script = two, oob_cost_calculation_script = "double oobCost(double y_hat, double y) { return 0; }"),
		"oob_cost_calculation_script.*2 numbers")
	#convergence needs a cost
	mod = fit(X_reg, y_reg, Xother = data.frame(second = second), node_assign_script = two, num_trees = 200, fit_until_convergence = TRUE)
	expect_error(YARF:::cpp_forest_wait(mod$forest$pointer), "oob_cost_calculation_script")
	mod = fit(X_reg, y_reg, Xother = data.frame(second = second), node_assign_script = two, num_trees = 30, fit_until_convergence = TRUE, oob_cost_calculation_script = cost, tolerance = 1e-9)
	YARF:::cpp_forest_wait(mod$forest$pointer)
	expect_equal(tail(YARF:::cpp_forest_oob_costs_by_iteration(mod$forest$pointer), 1), quiet(YARF_update_with_oob_results(mod, cost))$y_oob_total_cost)
})
