sse_cost = "double nodeCost(Node& node) {
	VectorXd ys = node.node_ys();
	double sum = 0, sse = 0;
	for (int i = 0; i < ys.size(); i++) sum += ys[i];
	const double mean = sum / ys.size();
	for (int i = 0; i < ys.size(); i++) sse += (ys[i] - mean) * (ys[i] - mean);
	return sse;
}"

test_that("arguments are checked before anything is compiled", {
	expect_error(fit(X_reg, y_reg, cost_single_node_calc_script = "function nodeCost(node){ return 1; }"), "JavaScript")
	expect_error(fit(X_reg, y_reg, cost_single_node_calc_script = "double cost(Node& node) { return 1; }"), "nodeCost")
	expect_error(fit(X_reg, y_reg, cost_single_node_calc_script = "no_such_file.cpp"), "there is no file")
	expect_error(fit(X_reg, y_reg, cost_single_node_calc_script = c("a", "b")), "one character string")
	expect_null(YARF:::read_custom_function(NULL, "mtry_script"))
})

test_that("custom functions that do what YARF does give the same forest", {
	skip_if_no_compiler()
	#all steps as custom functions, in one text file
	file = tempfile(fileext = ".cpp")
	writeLines(c('#include <numeric>', sse_cost, '
		double totalChildrenCost(Node& leftNode, Node& rightNode) {
			return leftNode.cost() + rightNode.cost();
		}
		bool makeNodeIntoLeaf(Node& node) { return node.nodeSize() < 5; }
		double assignYhatToNode(Node& node) {
			VectorXd ys = node.node_ys();
			return std::accumulate(ys.data(), ys.data() + ys.size(), 0.0) / ys.size();
		}
		VectorXd tryVals(Node& node, int j) {
			VectorXd x = node.uniqueXvals(j);
			if (x.size() < 2) return VectorXd(0);
			return (x.head(x.size() - 1) + x.tail(x.size() - 1)) / 2;
		}'), file)
	indices = lapply(1 : 10, function(t) ((1 : n) * t) %% n + 1)
	for (X in list(X_reg, X_miss)){
		for (num_cores in c(1, 4)){
			usual = with_cores(num_cores, fit(X, y_reg, num_trees = 10, bootstrap_indices = indices))
			custom = with_cores(num_cores, fit(X, y_reg, num_trees = 10, bootstrap_indices = indices,
				split_vals_script = file, make_node_to_leaf_script = file, cost_single_node_calc_script = file,
				cost_both_children_calc_script = file, node_assign_script = file))
			expect_equal(all_trees(custom), all_trees(usual))
			expect_equal(custom$y_oob, usual$y_oob)
		}
	}
	#the model keeps the code, not the path
	unlink(file)
	expect_match(custom$split_vals_script, "tryVals")
	expect_s3_class(quiet(yarf_duplicate(custom)), "YARF")
})

test_that("a custom choice of features is used, with random numbers of the tree", {
	skip_if_no_compiler()
	script = "std::vector<int> tryVars(Node& node) { return {1 + node.rng().rand_int(2)}; }"
	one = with_cores(1, fit(X_reg, y_reg, mtry_script = script, bootstrap_indices = rep(list(1 : n), 20)))
	used = query_variable_counts(one)
	expect_true(used[1] == 0 && all(used[2 : 3] > 0))
	four = with_cores(4, fit(X_reg, y_reg, mtry_script = script, bootstrap_indices = rep(list(1 : n), 20)))
	expect_identical(all_trees(one), all_trees(four))
})
