test_that("a small generalized random forest", {
	skip_if_no_compiler()
	#the effect of w depends on a. Splits on one half of the observations, weights of the neighbors of x from the other half,
	#and with them a weighted regression of y on w for each x
	set.seed(4)
	w = rnorm(n)
	y = (X_reg$a > 0) * 2 * w + X_reg$b + rnorm(n, sd = 0.2)
	halves = lapply(1 : 25, function(t) sample(n))
	user_weights = rep(c(1, 2, 0.5), n / 3)
	enough = "int chooseSplit(Node& node, const Candidates& c) {
		int best = -1; double cost = node.cost();
		for (int k = 0; k < c.size(); k++)
			if (c[k].cost < cost && c.left_other_indices(k).size() >= 8 && c.right_other_indices(k).size() >= 8) { cost = c[k].cost; best = k; }
		return best;
	}"
	slope = "std::vector<double> aggregateYhatsIntoOneYhat(MatrixXd& y_hats, const Query& query, Forest& yarf) {
		VectorXd alpha = query.other_weights().array() * Eigen::Map<const VectorXd>(yarf.data.weights.data(), query.n).array();
		alpha /= alpha.sum();
		const VectorXd w = yarf.data.Xother.col(0);
		const double w_mean = alpha.dot(w), y_mean = alpha.dot(yarf.data.y);
		const VectorXd dw = w.array() - w_mean;
		const double effect = (alpha.array() * dw.array() * (yarf.data.y.array() - y_mean)).sum() / (alpha.array() * dw.array().square()).sum();
		return {y_mean - effect * w_mean, effect};
	}"
	fit_grf = function(cores) with_cores(cores, suppressMessages(fit(X_miss, y, num_trees = 25, Xother = data.frame(w = w), weights = user_weights, 
		bootstrap_indices = lapply(halves, function(h) h[1 : 75]), other_indices = lapply(halves, function(h) h[76 : n]), 
		choose_split_script = enough, aggregation_script = slope, serialize = TRUE)))
	mod = fit_grf(1)
	p = predict(mod, X_miss)
	
	ids = YARF:::cpp_forest_node_ids(mod$forest$pointer, mod$model_matrix_training_data, FALSE, 1L)
	expected = t(sapply(1 : n, function(i){
		alpha = rowMeans(sapply(1 : 25, function(t){
			others = YARF:::cpp_node_other_indices(mod$forest$pointer, t - 1L, ids[i, t])
			expect_gte(length(others), 8)
			tabulate(others, n) / length(others)
		}))
		unname(coef(lm(y ~ w, weights = alpha * user_weights)))
	}))
	expect_equal(p, expected)
	expect_gt(mean(p[X_reg$a > 0.5, 2], na.rm = TRUE), mean(p[X_reg$a < -0.5, 2], na.rm = TRUE) + 0.5)
	expect_equal(predict(fit_grf(4), X_miss), p)
	file = tempfile()
	saveRDS(mod, file)
	expect_equal(predict(readRDS(file), X_miss), p)
	YARF_export(mod, file)
	expect_equal(predict(suppressMessages(YARF_import(file, custom_functions = TRUE)), X_miss), p)
})

test_that("boosting with splits of your own, small trees and a rule to stop", {
	skip_if_no_compiler()
	build = function(cores) with_cores(cores, fit(X_reg, y_reg, num_trees = 500, mtry = 2, max_leaves = 4, fit_until_convergence = TRUE,
		prepare_tree_script = "void prepareTree(Tree& tree, Forest& yarf) {
			VectorXd r = yarf.data.y;
			for (int s = 0; s < tree.tree_num; s++) r -= 0.3 * yarf.fitted(s);
			tree.y.assign(r.data(), r.data() + r.size());
		}",
		#out of bag, some trees are missing in the sum: scale it to all that are there
		aggregation_script = "double aggregateYhatsIntoOneYhat(MatrixXd& y_hats, const Query& query, Forest& yarf) { 
			int num = 0;
			for (auto& tree : yarf.trees) num += tree->completed;
			return 0.3 * (query.row < 0 ? y_hats.sum() : y_hats.mean() * num); }",
		split_candidates_script = "std::vector<CustomSplit> trySplits(Node& node) {
			const VectorXd z = node.node_Xs_by_feature(0) + node.node_Xs_by_feature(1);
			return {{{0, 1}, {percentile(z, 25)}}, {{0, 1}, {median(z)}}, {{0, 1}, {percentile(z, 75)}}};
		}",
		split_direction_script = "bool goesRight(const VectorXd& x, const CustomSplit& split) { return x[0] + x[1] > split.values[0]; }",
		convergence_script = "bool hasConverged(const VectorXd& oob_costs, Forest& yarf) { return oob_costs.size() >= 40; }"))
	mod = build(1)
	YARF:::cpp_forest_wait(mod$forest$pointer)
	status = YARF:::cpp_forest_status(mod$forest$pointer)
	expect_true(status$converged)
	expect_identical(status$num_trees_completed, 40L)
	expect_lt(mean((predict(mod, X_reg) - y_reg)^2), 0.2 * var(y_reg))
	expect_equal(max(get_tree_num_nodes_leaves_max_depths(mod)$num_leaves, na.rm = TRUE), 4)
	quiet(YARF_serialize(mod))
	file = tempfile()
	saveRDS(mod, file)
	expect_identical(predict(readRDS(file), X_reg), predict(mod, X_reg))
	YARF_export(mod, file)
	expect_identical(predict(YARF_import(file, custom_functions = TRUE), X_reg), predict(mod, X_reg))
})

test_that("an error in any of the functions is an R error with the name of the argument", {
	skip_if_no_compiler()
	boom = function(declaration) paste(declaration, "{ throw std::runtime_error(\"boom\"); }")
	functions = list(
		node_assign_script = "std::vector<double> assignYhatToNode(Node& node)",
		leaf_predict_script = "VectorXd predictAtLeaf(const Node& leaf, const VectorXd& x)",
		aggregation_script = "double aggregateYhatsIntoOneYhat(MatrixXd& y_hats, const Query& query, Forest& yarf)",
		oob_cost_calculation_script = "double oobCost(const VectorXd& y_hat, int row, const TrainingData& data)",
		split_candidates_script = "std::vector<CustomSplit> trySplits(Node& node)",
		split_direction_script = "bool goesRight(const VectorXd& x, const CustomSplit& split)",
		choose_split_script = "int chooseSplit(Node& node, const Candidates& candidates)",
		missing_direction_script = "int missingDirection(Node& node, int j, double split_value)",
		split_priority_script = "double splitPriority(Node& node, const Candidate& split)",
		convergence_script = "bool hasConverged(const VectorXd& oob_costs, Forest& yarf)",
		prepare_tree_script = "void prepareTree(Tree& tree, Forest& yarf)"
	)
	more = list(
		split_candidates_script = list(split_direction_script = "bool goesRight(const VectorXd& x, const CustomSplit& split) { return true; }"),
		split_direction_script = list(split_candidates_script = "std::vector<CustomSplit> trySplits(Node& node) { return {{{0}, {}}}; }"),
		convergence_script = list(fit_until_convergence = TRUE)
	)
	for (arg in names(functions)){
		args = c(list(X_miss, y_reg), stats::setNames(list(boom(functions[[arg]])), arg), more[[arg]])
		expect_error(with_cores(4, {
			mod = do.call(fit, args)
			YARF:::cpp_forest_wait(mod$forest$pointer) #a model that is fitted until convergence
		}), paste0(arg, ": boom"), info = arg)
	}
})
