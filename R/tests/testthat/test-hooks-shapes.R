#ordinary thresholds on the first feature as custom splits
thresholds = "std::vector<CustomSplit> trySplits(Node& node) {
	std::vector<CustomSplit> splits;
	const VectorXd x = node.uniqueXvals(0);
	for (int i = 0; i + 1 < x.size(); i++) splits.push_back({{0}, {(x[i] + x[i + 1]) / 2}});
	return splits;
}"
above = "bool goesRight(const VectorXd& x, const CustomSplit& split) { return !(x[split.features[0]] <= split.values[0]); }"
#a + b <= t
sums = "std::vector<CustomSplit> trySplits(Node& node) {
	std::vector<CustomSplit> splits;
	VectorXd z = node.node_Xs_by_feature(0) + node.node_Xs_by_feature(1);
	std::sort(z.data(), z.data() + z.size());
	for (int i = 0; i + 1 < z.size(); i++) if (z[i] < z[i + 1]) splits.push_back({{0, 1}, {1, 1, (z[i] + z[i + 1]) / 2}});
	return splits;
}"
oblique = "bool goesRight(const Eigen::Ref<const VectorXd>& x, const CustomSplit& split) {
	return split.values[0] * x[split.features[0]] + split.values[1] * x[split.features[1]] > split.values[2];
}"
only_custom = function(X, y, try = thresholds, right = above, ...) fit(X, y, ..., mtry = 0, split_candidates_script = try, split_direction_script = right)

test_that("thresholds as custom splits give the usual trees", {
	skip_if_no_compiler()
	for (y in list(y_reg, y_cls)){
		custom = only_custom(X_reg, y)
		usual = fit(X_reg["a"], y, mtry = "all")
		if (is.numeric(y)){ #leaves with tied classes draw one, after other random numbers
			expect_equal(predict(custom, X_reg), predict(usual, X_reg["a"]))
			expect_equal(custom$y_oob, usual$y_oob)
		}
		for (t in 1 : 20){
			a = tree_table(custom, t); b = tree_table(usual, t)
			expect_equal(a[c("location", "size", "is_leaf", "cost")], b[c("location", "size", "is_leaf", "cost")])
			expect_true(all(is.na(a$split_attribute)))
			expect_equal(unlist(a$custom_values), b$split_value[!b$is_leaf])
			expect_true(all(unlist(a$custom_features) == 1) && all(lengths(a$custom_features) == !a$is_leaf))
		}
		expect_identical(all_trees(with_cores(4, only_custom(X_reg, y))), all_trees(custom))
	}
	#with weights, custom costs and best-first growth
	w = rep(1 : 3, n / 3)
	expect_equal(predict(only_custom(X_reg, y_reg, weights = w), X_reg), predict(fit(X_reg["a"], y_reg, weights = w), X_reg["a"]))
	expect_equal(predict(only_custom(X_reg, y_reg, cost_single_node_calc_script = sse_cost), X_reg), predict(fit(X_reg["a"], y_reg), X_reg["a"]))
	expect_equal(predict(only_custom(X_reg, y_reg, max_leaves = 5), X_reg), predict(fit(X_reg["a"], y_reg, max_leaves = 5), X_reg["a"]))
	expect_equal(predict(only_custom(X_reg, y_reg, max_leaves = 5, split_priority_script = "double splitPriority(Node& node, const Candidate& split) { 
		if (split.custom == nullptr || split.feature != -1 || split.custom->values.size() != 1) throw std::runtime_error(\"no custom split\"); return node.cost() - split.cost; }"), X_reg),
		predict(fit(X_reg["a"], y_reg, max_leaves = 5), X_reg["a"]))
	expect_equal(predict(only_custom(X_reg, y_reg, choose_split_script = first_lowest), X_reg), predict(fit(X_reg["a"], y_reg), X_reg["a"]), tolerance = 0.01)
})

test_that("splits on a combination of features", {
	skip_if_no_compiler()
	y = as.numeric(X_reg$a + X_reg$b > 0.5)
	mod = only_custom(X_reg, y, sums, oblique, serialize = TRUE)
	for (tab in all_trees(mod)) expect_equal(tab$cost[tab$depth == 2], c(0, 0))
	expect_equal(predict(mod, X_reg)[abs(X_reg$a + X_reg$b - 0.5) > 0.1], y[abs(X_reg$a + X_reg$b - 0.5) > 0.1])
	#they compete with the usual ones
	both = fit(X_reg, y, mtry = "all", split_candidates_script = sums, split_direction_script = oblique)
	expect_true(all(sapply(all_trees(both), function(tab) is.na(tab$split_attribute[1]))))
	usual_is_better = fit(X_reg, as.numeric(X_reg$b > 0.5), mtry = "all", split_candidates_script = sums, split_direction_script = oblique)
	expect_true(all(sapply(all_trees(usual_is_better), function(tab) tab$split_attribute[1] == 2)))
	
	#everything that reads trees
	X_mixed = X_miss[c("b", "a", "c")]
	mixed = fit(X_mixed, y_reg, mtry = 1, split_candidates_script = sums, split_direction_script = oblique, serialize = TRUE)
	tabs = all_trees(mixed)
	expect_true(any(is.na(unlist(lapply(tabs, function(tab) tab$split_attribute[!tab$is_leaf])))) && !all(is.na(unlist(lapply(tabs, `[[`, "split_attribute")))))
	used = function(tab) lapply(which(!tab$is_leaf), function(r) if (is.na(tab$split_attribute[r])) tab$custom_features[[r]] else tab$split_attribute[r])
	expect_equal(unname(query_variable_counts(mixed)), sapply(1 : 3, function(j) sum(unlist(lapply(tabs, used)) == j)))
	expect_equal(unname(query_variable_counts(mixed, "trees")), sapply(1 : 3, function(j) sum(sapply(tabs, function(tab) j %in% unlist(used(tab))))))
	expect_gt(first_order_interaction_investigator(mod, plot = FALSE)$interaction_counts[1, 2] + sum(first_order_interaction_investigator(mixed, plot = FALSE)$interaction_counts), 0)
	p = predict(mixed, X_mixed)
	nodes = prediction_nodes(mixed, X_mixed)
	expect_equal(rowMeans(t(sapply(nodes, function(row) sapply(row, function(node) node$y_pred)))), p)
	#a node with a custom split, by both ways to get nodes
	pair = compute_raw_proximity_info(mod, X_reg[1 : 2, ], X_reg[3 : 4, ], verbose = FALSE)[[1]][[1]][[1]]
	root = pair$node1
	while (!is.null(root$parent)) root = root$parent
	expect_true(is.na(root$split_attribute) && identical(root$custom_features, 1 : 2) && length(root$custom_values) == 3)
	if (!pair$shared_node$is_leaf) expect_identical(pair$shared_node$custom_features, 1 : 2)
	expect_null(pair$node1$custom_features)
	info = proximity_info(mixed, X_mixed)
	expect_identical(info$path[1, 1], paste0(sub("P", "", nodes[[1]][[1]]$location), "T"))
	expect_length(compute_raw_proximity_info(mixed, X_mixed[1 : 3, ], verbose = FALSE), 3)
	title = file.path(tempdir(), "custom")
	illustrate_trees(mixed, trees = 1, max_depth = 4, title = title, font_family = "sans")
	expect_gt(file.size(paste0(title, "_01.png")), 1000)
	expect_match(YARF:::label_nodes(YARF:::layout_tree(YARF:::cpp_tree_nodes(mod$forest$pointer, 0L), -1), c("a", "b", "c"))[1], "^a, b: custom \\(1\\.00, 1\\.00, 0\\.[45]")
	
	#saving, copies and pruning
	file = tempfile()
	saveRDS(mixed, file)
	back = readRDS(file)
	expect_identical(predict(back, X_mixed), p)
	expect_identical(lapply(all_trees(back), `[[`, "custom_values"), lapply(tabs, `[[`, "custom_values"))
	expect_identical(predict(quiet(yarf_duplicate(mixed)), X_mixed), p)
	YARF_export(mod, file)
	imported = YARF_import(file, custom_functions = TRUE)
	expect_identical(predict(imported, X_reg), predict(mod, X_reg))
	expect_identical(all_trees(quiet(yarf_duplicate(imported))), all_trees(mod))
	expect_equal(max(get_tree_num_nodes_leaves_max_depths(prune_YARF_model(back, "bool pruneIf(Node& node) { return node.depth >= 3; }"))$max_depths), 3)
	expect_false(anyNA(predict(back, X_mixed)))
	#permuting b matters: the refits have the splits
	expect_lt(max(quiet(cov_importance_test(mod, 1 : 2, num_permutation_samples = 3, plot = FALSE))$permutation_samples_of_error), mod$pseudo_rsq_oob)
})

test_that("splits on groups of categories", {
	skip_if_no_compiler()
	X = data.frame(x = X_reg$b, f = factor(rep(c("u", "v", "w", "z", "u"), n / 5)), chr = rep(c("p", "q"), n / 2), stringsAsFactors = FALSE)
	y = ifelse(X$f %in% c("u", "w"), 10, 0)
	subsets = "std::vector<CustomSplit> trySplits(Node& node) {
		const TrainingData& data = node.data();
		if (data.feature_groups.size() != 3 || data.feature_group_names[1] != \"f\" || data.feature_group_names[2] != \"chr\") throw std::runtime_error(\"groups\");
		for (std::size_t g = 0; g < 3; g++) for (int j : data.feature_groups[g]) 
			if (data.feature_names[j].rfind(data.feature_group_names[g], 0) != 0) throw std::runtime_error(\"names\");
		const std::vector<int>& dummies = data.feature_groups[1];
		std::vector<CustomSplit> splits;
		for (int bits = 1; bits < (1 << dummies.size()) - 1; bits++) {
			CustomSplit split;
			for (std::size_t k = 0; k < dummies.size(); k++) if (bits >> k & 1) split.features.push_back(dummies[k]);
			splits.push_back(split);
		}
		return splits;
	}"
	in_group = "bool goesRight(const VectorXd& x, const CustomSplit& split) { for (int j : split.features) if (x[j] == 1) return true; return false; }"
	mod = only_custom(X, y, subsets, in_group)
	for (tab in all_trees(mod)) expect_equal(tab$cost[tab$depth == 2], c(0, 0))
	expect_equal(predict(mod, X), y)
	file = tempfile()
	YARF_export(mod, file)
	expect_equal(predict(quiet(yarf_duplicate(YARF_import(file, custom_functions = TRUE))), X), y)
})

test_that("missing values go where the function sends them", {
	skip_if_no_compiler()
	new = X_reg
	new$a[] = NA
	right = only_custom(X_reg, y_reg, num_trees = 1)
	left = only_custom(X_reg, y_reg, num_trees = 1, right = "bool goesRight(const VectorXd& x, const CustomSplit& split) { return x[0] > split.values[0]; }")
	extreme = function(mod, step) { tab = tree_table(mod); tab$y_pred[tab$is_leaf & grepl(paste0("^", step, "+$"), tab$location)] }
	expect_equal(predict(right, new), rep(extreme(right, "R"), n))
	expect_equal(predict(left, new), rep(extreme(left, "L"), n))
	#in training, and for the other observations
	set.seed(2)
	others = lapply(1 : 20, function(t) sample(n, 60))
	mod = only_custom(X_miss, y_reg, other_indices = others)
	ids = YARF:::cpp_forest_node_ids(mod$forest$pointer, mod$model_matrix_training_data, FALSE, 1L)
	for_nodes(mod, leaves = TRUE, function(node, idx, t){
		expect_true(all(ids[idx, t] == node$id))
		expect_setequal(YARF:::cpp_node_other_indices(mod$forest$pointer, t - 1L, node$id), intersect(which(ids[, t] == node$id), others[[t]]))
	})
})

test_that("wrong custom splits are errors", {
	skip_if_no_compiler()
	expect_error(fit(X_reg, y_reg, split_candidates_script = thresholds), "split_candidates_script.*split_direction_script")
	expect_error(fit(X_reg, y_reg, split_direction_script = above), "split_candidates_script.*split_direction_script")
	expect_error(fit(X_reg, y_reg, mtry = 0), "split_candidates_script.*split_direction_script")
	for (j in c(-1, 3)) expect_error(only_custom(X_reg, y_reg, sprintf("std::vector<CustomSplit> trySplits(Node& node) { return {{{%d}, {}}}; }", j)), "split_candidates_script")
	expect_error(only_custom(X_reg, y_reg, right = "bool goesRight(const VectorXd& x, const CustomSplit& split) { throw std::runtime_error(\"boom\"); }"), "split_direction_script: boom")
	#no candidates, or splits that send all to one side: a leaf
	expect_equal(get_tree_num_nodes_leaves_max_depths(only_custom(X_reg, y_reg, "std::vector<CustomSplit> trySplits(Node& node) { return {}; }"))$num_nodes, rep(1, 20))
	expect_equal(get_tree_num_nodes_leaves_max_depths(only_custom(X_reg, y_reg, right = "bool goesRight(const VectorXd& x, const CustomSplit& split) { return true; }"))$num_nodes, rep(1, 20))
})
