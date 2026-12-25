set.seed(3)
splits = lapply(1 : 20, function(t) sample(1 : n))
half = lapply(splits, function(s) s[1 : 75])
other_half = lapply(splits, function(s) c(s[76 : n], s[76])) #one row twice
other_rows = function(mod, t, id) YARF:::cpp_node_other_indices(YARF:::forest_pointer(mod), t - 1L, id)
#the rows of the matrix that go right at a node
goes_right = function(M, rows, node){
	x = M[rows, node$split_attribute]
	if (node$split_on_missing) is.na(x) else ifelse(is.na(x), node$send_missing_data_right, x > node$split_value)
}
#the other rows of all nodes are those that the rules send there
expect_other_rows = function(mod, given = other_half, trees = 1 : mod$num_trees){
	M = mod$model_matrix_training_data
	for (t in trees){
		tab = tree_table(mod, t)
		expected = list()
		expected[[as.character(tab$id[1])]] = given[[t]]
		for (r in seq_len(nrow(tab))){
			rows = expected[[as.character(tab$id[r])]]
			expect_identical(sort(other_rows(mod, t, tab$id[r])), sort(rows))
			if (!tab$is_leaf[r]){
				right = goes_right(M, rows, tab[r, ])
				expected[[as.character(tab$left[r])]] = rows[!right]
				expected[[as.character(tab$right[r])]] = rows[right]
			}
		}
	}
}

test_that("other indices go down the trees by the same rules", {
	for (X in list(X_reg, X_miss)) for (y in list(y_reg, y_cls)){
		mod = fit(X, y, bootstrap_indices = half, other_indices = other_half)
		expect_other_rows(mod)
		#they change nothing else
		expect_identical(all_trees(mod), all_trees(fit(X, y, bootstrap_indices = half)))
	}
	expect_other_rows(fit(X_miss, y_reg, bootstrap_indices = half, other_indices = other_half, max_leaves = 5))
	expect_other_rows(fit(X_miss, y_reg, bootstrap_indices = half, other_indices = other_half, weights = rep(1 : 2, n / 2)))
	#rows with missing values that the sample does not have
	X = X_reg
	X$a[1 : 60] = NA
	for (rule in c("RANDOM", "CONDITIONAL_ON_QUANTILE"))
		expect_other_rows(fit(X, y_reg, bootstrap_indices = rep(list(61 : n), 20), other_indices = rep(list(1 : 70), 20), no_missing_data_split_rule = rule), rep(list(1 : 70), 20))
	expect_length(other_rows(fit(X, y_reg), 1, 0), 0)
	expect_error(YARF:::cpp_node_other_indices(mod$forest$pointer, 0L, 100000L), "no such node")
})

test_that("leaves can be estimated from the other observations", {
	skip_if_no_compiler()
	honest = "double assignYhatToNode(Node& node) { return node.otherSize() == 0 ? node.y_mean() : node.other_ys().mean(); }"
	Xother = data.frame(u = seq_len(n) / 7, v = -seq_len(n))
	mod = fit(X_miss, y_reg, bootstrap_indices = half, other_indices = other_half, node_assign_script = honest, Xother = Xother, serialize = TRUE)
	expect_other_rows(mod)
	check = function(mod) for_nodes(mod, leaves = TRUE, function(node, idx, t){
		others = other_rows(mod, t, node$id)
		expect_equal(node$y_pred, mean(y_reg[if (length(others) > 0) others else idx]))
	})
	check(mod)
	expect_false(isTRUE(all.equal(predict(mod, X_miss), predict(fit(X_miss, y_reg, bootstrap_indices = half), X_miss))))
	
	#all that a node offers, in nodes that are split already too
	texts = "std::string text(Node& node) {
		const std::vector<int> rows = node.other_node_indices();
		const VectorXd ys = node.other_ys();
		const MatrixXd X = node.other_Xs(), others = node.other_X_others();
		if ((int) rows.size() != node.otherSize() || ys.size() != node.otherSize() || X.rows() != node.otherSize() || X.cols() != 3 || others.cols() != 2) return \"sizes\";
		for (int i = 0; i < node.otherSize(); i++) {
			const double x = node.data().X(rows[i], 1);
			if (ys[i] != node.data().y[rows[i]] || X(i, 1) != x || others(i, 1) != -1 - rows[i]) return \"values\";
		}
		return \"ok\";
	}"
	YARF:::set_custom_functions(mod, list(print_at_leaf = paste(texts, "std::string printAtLeaf(Node& node) { return text(node); }"),
		print_at_split_node = paste(texts, "std::string printAtSplitNode(Node& node) { return text(node); }")))
	for (t in 1 : 5) expect_setequal(YARF:::cpp_tree_node_texts(mod$forest$pointer, t - 1L, tree_table(mod, t)$id), "ok")
	
	#after saving, pruning and in a model file
	file = tempfile()
	saveRDS(mod, file)
	back = readRDS(file)
	expect_other_rows(back)
	expect_identical(predict(back, X_miss), predict(mod, X_miss))
	pruned = prune_YARF_model(back, "bool pruneIf(Node& node) { return node.depth >= 3; }")
	expect_other_rows(pruned)
	check(pruned)
	YARF_export(pruned, file)
	expect_other_rows(YARF_import(file, custom_functions = TRUE), trees = 1 : 3)
	expect_identical(all_trees(quiet(yarf_duplicate(mod))), all_trees(mod))
})

test_that("costs and the choice of a split can use the other observations of the daughters", {
	skip_if_no_compiler()
	enough = "int chooseSplit(Node& node, const Candidates& c) {
		int best = -1; double cost = node.cost();
		for (int k = 0; k < c.size(); k++)
			if (c[k].cost < cost && c.left_other_indices(k).size() >= 5 && c.right_other_indices(k).size() >= 5) { cost = c[k].cost; best = k; }
		return best;
	}"
	size_of_leaves = function(mod){
		sizes = integer()
		for_nodes(mod, leaves = TRUE, function(node, idx, t) sizes <<- c(sizes, length(other_rows(mod, t, node$id))))
		sizes
	}
	mod = fit(X_miss, y_reg, bootstrap_indices = half, other_indices = other_half, choose_split_script = enough)
	expect_other_rows(mod)
	expect_gte(min(size_of_leaves(mod)), 5)
	expect_gt(length(size_of_leaves(mod)), 40)
	expect_lt(min(size_of_leaves(fit(X_miss, y_reg, bootstrap_indices = half, other_indices = other_half))), 5)
	#without other observations there is no such split
	expect_equal(max(get_tree_num_nodes_leaves_max_depths(fit(X_miss, y_reg, choose_split_script = enough))$num_nodes), 1)
	#the same with a cost that is infinite for daughters with fewer
	cost = "double nodeCost(Node& node) { VectorXd ys = node.node_ys(); return node.depth > 1 && node.otherSize() < 5 ? INFINITY : (ys.array() - ys.mean()).square().sum(); }"
	for (rule in c("RANDOM", "CONDITIONAL_ON_QUANTILE")){
		by_cost = fit(X_miss, y_reg, bootstrap_indices = half, other_indices = other_half, cost_single_node_calc_script = cost, no_missing_data_split_rule = rule)
		expect_other_rows(by_cost)
		expect_gte(min(size_of_leaves(by_cost)), 5)
	}
})

test_that("a script sees the other observations where they will be, also those with values that only they miss", {
	skip_if_no_compiler()
	X = X_reg
	X$a[1 : 60] = NA
	remember = "int chooseSplit(Node& node, const Candidates& c) {
		int best = -1; double cost = node.cost();
		for (int k = 0; k < c.size(); k++) if (c[k].cost < cost) { cost = c[k].cost; best = k; }
		if (best >= 0) node.other_info[\"left\"] = {(double) c.left_other_indices(best).size(), (double) c.right_other_indices(best).size()};
		return best;
	}"
	compare = "std::string printAtSplitNode(Node& node) {
		return node.left->otherSize() == node.other_info[\"left\"][0] && node.right->otherSize() == node.other_info[\"left\"][1] ? \"ok\" : \"wrong\";
	}"
	direction = "int missingDirection(Node& node, int j, double split_value) { return node.depth % 2 == 0 ? 1 : 0; }"
	for (script in list(NULL, direction)){
		mod = fit(X, y_reg, bootstrap_indices = rep(list(61 : n), 20), other_indices = rep(list(1 : 70), 20), choose_split_script = remember, 
			missing_direction_script = script, no_missing_data_split_rule = "CONDITIONAL_ON_QUANTILE")
		expect_other_rows(mod, rep(list(1 : 70), 20), trees = 1 : 5)
		YARF:::set_custom_functions(mod, list(print_at_split_node = compare))
		for (t in 1 : 20) expect_setequal(YARF:::cpp_tree_node_texts(mod$forest$pointer, t - 1L, tree_table(mod, t)$id), c("ok", ""))
	}
})
