test_that("choosing what YARF chooses gives the same forest", {
	skip_if_no_compiler()
	for (X in list(X_reg, X_miss)) for (cores in c(1, 4)) {
		usual = with_cores(cores, fit(X, y_reg, num_trees = 5, bootstrap_indices = same_rows(), cost_single_node_calc_script = sse_cost))
		chosen = with_cores(cores, fit(X, y_reg, num_trees = 5, bootstrap_indices = same_rows(), cost_single_node_calc_script = sse_cost, choose_split_script = first_lowest))
		expect_identical(all_trees(chosen), all_trees(usual))
	}
	expect_identical(quiet(yarf_duplicate(chosen))$choose_split_script, chosen$choose_split_script)
})

test_that("the default costs of the candidates are right", {
	skip_if_no_compiler()
	for (type in c("reg", "cls")){
		y = list(reg = y_reg, cls = y_cls)[[type]]
		mod = fit(X_miss, y, num_trees = 2, mtry = "all", choose_split_script = first_lowest)
		M = mod$model_matrix_training_data
		for_nodes(mod, leaves = FALSE, function(node, idx, t){
			chosen = split_costs[[type]](y[node_rows(mod, t, node$left)], y[node_rows(mod, t, node$right)])
			expect_equal(chosen, lowest_split_cost(M[idx, , drop = FALSE], y[idx], split_costs[[type]]), info = paste(type, t, node$id))
			expect_equal(node$cost, if (type == "reg") sse(y[idx]) else gini(y[idx]))
		})
	}
	#every candidate against its rows; the errors of the script are errors of the model
	checks = "int chooseSplit(Node& node, const Candidates& c) {
		const VectorXd& y = node.data().y;
		auto sse = [&](const std::vector<int>& rows) {
			double sum = 0, squares = 0;
			for (int row : rows) sum += y[row];
			for (int row : rows) squares += std::pow(y[row] - sum / rows.size(), 2);
			return squares;
		};
		int best = -1;
		for (int k = 0; k < c.size(); k++) {
			const std::vector<int> left = c.left_indices(k), right = c.right_indices(k);
			if ((int) left.size() != c[k].num_left || (int) right.size() != c[k].num_right || c[k].num_left + c[k].num_right != node.nodeSize()) throw std::runtime_error(\"sizes\");
			if (std::abs(sse(left) - c[k].left_cost) > 1e-9 || std::abs(sse(right) - c[k].right_cost) > 1e-9) throw std::runtime_error(\"costs\");
			if (std::abs(c[k].left_cost + c[k].right_cost - c[k].cost) > 1e-9) throw std::runtime_error(\"total\");
			for (int row : left) {
				const double x = node.data().X(row, c[k].feature);
				if (is_missing(x) ? c[k].missing_right : !(c[k].on_missing || x <= c[k].value)) throw std::runtime_error(\"rule\");
			}
			if (c[k].custom != nullptr) throw std::runtime_error(\"custom\");
			if (c[k].cost < (best < 0 ? node.cost() : c[best].cost)) best = k;
		}
		return best;
	}"
	expect_s3_class(fit(X_miss, y_reg, num_trees = 3, choose_split_script = checks), "YARF")
	expect_s3_class(fit(X_miss, y_reg, num_trees = 3, choose_split_script = checks, split_vals_script = "std::vector<double> tryVals(Node& node, int j) { return {5, 0.1, is_missing(node.y_pred) ? 0.7 : 0, -9, node.data().X(0, 0)}; }"), "YARF")
})

test_that("the script may choose no split or one that is not the best", {
	skip_if_no_compiler()
	none = fit(X_miss, y_reg, choose_split_script = "int chooseSplit(Node& node, const Candidates& c) { return -1; }")
	expect_equal(get_tree_num_nodes_leaves_max_depths(none)$num_nodes, rep(1, 20))
	expect_error(fit(X_miss, y_reg, choose_split_script = "int chooseSplit(Node& node, const Candidates& c) { return c.size(); }"), "choose_split_script.*candidate")
	expect_error(fit(X_miss, y_reg, choose_split_script = "int chooseSplit(Node& node, const Candidates& c) { return c.left_indices(c.size()).size(); }"), "choose_split_script: there is no candidate")
	
	at_least_10 = "int chooseSplit(Node& node, const Candidates& c) {
		int best = -1; double cost = INFINITY;
		for (int k = 0; k < c.size(); k++)
			if (c.left_indices(k).size() >= 10 && c.right_indices(k).size() >= 10 && c[k].cost < cost) { cost = c[k].cost; best = k; }
		return best;
	}"
	mod = fit(X_miss, y_reg, choose_split_script = at_least_10)
	sizes = unlist(lapply(all_trees(mod), function(tab) tab$size[tab$is_leaf]))
	expect_gte(min(sizes), 10)
	expect_gt(length(sizes), 20)
})

test_that("a node without candidates is a leaf, and the script is not asked", {
	skip_if_no_compiler()
	mod = fit(data.frame(x = rep(1, n)), y_reg, choose_split_script = "int chooseSplit(Node& node, const Candidates& c) { throw std::runtime_error(\"asked\"); }")
	expect_equal(get_tree_num_nodes_leaves_max_depths(mod)$num_nodes, rep(1, 20))
})

test_that("models that are fitted again use the script", {
	skip_if_no_compiler()
	mod = fit(X_reg, y_reg, choose_split_script = "int chooseSplit(Node& node, const Candidates& c) { return -1; }", bootstrap_indices = lapply(1 : 20, function(t) 1 : 100))
	#only the root: the predictions do not depend on X
	result = quiet(cov_importance_test(mod, "a", num_permutation_samples = 3, plot = FALSE))
	expect_equal(result$permutation_samples_of_error, rep(result$observed_error_estimate, 3))
	file = tempfile()
	YARF_export(mod, file)
	expect_identical(YARF_import(file, custom_functions = TRUE)$choose_split_script, mod$choose_split_script)
})
