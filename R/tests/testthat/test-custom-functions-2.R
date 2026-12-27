test_that("shared code, medians, other data and information in nodes", {
	skip_if_no_compiler()
	mod = fit(X_reg, y_reg, num_trees = 5, serialize = TRUE, Xother = data.frame(w = y_reg * 2),
		shared_scripts = "double abs_dev(const VectorXd& v, double center) { return (v.array() - center).abs().sum(); }",
		cost_single_node_calc_script = "double nodeCost(Node& node) { node.y_pred = node.y_quantile(50); return abs_dev(node.node_ys(), node.y_pred); }",
		node_assign_script = "double assignYhatToNode(Node& node) { return node.y_pred; }",
		after_node_birth_function_script = "void nodeAfterNodeBirth(Node& node) { node.other_info[\"w\"] = {node.node_X_others().col(0).mean()}; }",
		oob_cost_calculation_script = "double oobCost(double y_hat, double y) { return std::abs(y_hat - y); }")
	tab = tree_table(mod)
	for (r in which(tab$is_leaf)){
		ys = y_reg[YARF:::cpp_node_indices(mod$forest$pointer, 0L, tab$id[r])]
		expect_equal(tab$y_pred[r], median(ys))
		expect_equal(tab$cost[r], sum(abs(ys - median(ys))))
	}
	expect_equal(mod$y_oob_costs, ifelse(is.na(mod$y_oob), 0, abs(mod$y_oob - y_reg)))
	
	aggregation = tempfile(fileext = ".cpp")
	writeLines("double aggregateYhatsIntoOneYhat(const VectorXd& y_hats, const Forest& yarf) { return median(y_hats) + 0 * yarf.num_trees; }", aggregation)
	mod = YARF_set_aggregation_method(mod, aggregation)
	expect_equal(predict(mod, X_reg), apply(YARF_predict_all_trees(mod, X_reg), 1, median))
	
	#print functions, and other_info after a round trip through a file
	texts = "std::string printAtLeaf(Node& node) { return std::to_string(node.other_info[\"w\"].at(0) / 2); }"
	saveRDS(mod, aggregation)
	back = readRDS(aggregation)
	expect_equal(predict(back, X_reg), predict(mod, X_reg))
	YARF:::set_custom_functions(back, list(print_at_leaf = texts))
	leaf = which(tab$is_leaf)[1]
	expect_equal(as.numeric(YARF:::cpp_tree_node_texts(back$forest$pointer, 0L, tree_table(back)$id[leaf])),
		mean(y_reg[YARF:::cpp_node_indices(mod$forest$pointer, 0L, tab$id[leaf])]), tolerance = 1e-5)
	
	mod = YARF_set_aggregation_method(mod, NULL)
	expect_equal(predict(mod, X_reg), rowMeans(YARF_predict_all_trees(mod, X_reg)))
})

test_that("pruning makes leaves", {
	skip_if_no_compiler()
	mod = fit(X_reg, y_reg, num_trees = 4, serialize = TRUE)
	before = all_trees(mod)
	quiet(prune_YARF_model(mod, "bool pruneIf(Node& node) { return node.depth >= 2; }", trees_to_prune = c(1, 4)))
	expect_equal(get_tree_num_nodes_leaves_max_depths(mod)$max_depths[c(1, 4)], c(2, 2))
	expect_identical(all_trees(mod)[2 : 3], before[2 : 3])
	tab = tree_table(mod, 4)
	for (r in which(tab$is_leaf)) expect_equal(tab$y_pred[r], mean(y_reg[YARF:::cpp_node_indices(mod$forest$pointer, 3L, tab$id[r])]))
	file = tempfile(); saveRDS(mod, file)
	expect_equal(predict(readRDS(file), X_reg), predict(mod, X_reg))
})

test_that("errors in custom functions are R errors", {
	skip_if_no_compiler()
	thrower = "double nodeCost(Node& node) { if (node.nodeSize() < 20) throw std::runtime_error(\"too small for me\"); return node.node_ys().squaredNorm(); }"
	expect_error(with_cores(4, fit(X_reg, y_reg, cost_single_node_calc_script = thrower)), "cost_single_node_calc_script: too small for me")
	mod = fit(X_reg, y_reg, cost_single_node_calc_script = thrower, wait = FALSE)
	while (YARF:::cpp_forest_status(mod$forest$pointer)$building) Sys.sleep(0.01)
	expect_warning(quiet(YARF_progress(mod)), "too small for me")
	expect_error(YARF_wait(mod), "cost_single_node_calc_script: too small for me")
	expect_error(fit(X_reg, y_reg, mtry_script = "std::vector<int> tryVars(Node& node) { return {99}; }"), "returned feature 99")
	expect_error(suppressWarnings(fit(X_reg, y_reg, node_assign_script = "double assignYhatToNode(Node& node) { return nonsense; }")), "could not be compiled")
})
