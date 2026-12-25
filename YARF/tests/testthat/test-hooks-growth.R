leaves_of = function(mod) sapply(all_trees(mod), function(tab) sum(tab$is_leaf))

test_that("max_leaves limits the leaves of each tree", {
	for (y in list(y_reg, y_cls)){
		expect_equal(leaves_of(fit(X_miss, y, max_leaves = 4)), rep(4, 20))
		expect_equal(leaves_of(fit(X_miss, y, max_leaves = 1)), rep(1, 20))
	}
	expect_error(fit(X_reg, y_reg, max_leaves = 0), "max_leaves")
	expect_error(fit(X_reg, y_reg, max_leaves = 2.5), "max_leaves")
	four = with_cores(4, fit(X_miss, y_reg, max_leaves = 6))
	expect_identical(all_trees(four), all_trees(fit(X_miss, y_reg, max_leaves = 6)))
	expect_identical(all_trees(quiet(yarf_duplicate(four))), all_trees(four))
	expect_equal(leaves_of(quiet(YARFCART(X_reg, y_reg, max_leaves = 3, verbose = FALSE))), 3)
	file = tempfile()
	YARF_export(four, file)
	back = YARF_import(file)
	expect_identical(back$max_leaves, 6L)
	expect_identical(all_trees(quiet(yarf_duplicate(back))), all_trees(four))
})

test_that("best-first growth without a limit gives the usual trees", {
	leaves = function(mod) lapply(all_trees(mod), function(tab){
		tab = tab[tab$is_leaf, c("location", "size", "y_pred")]
		tab = tab[order(tab$location), ]
		rownames(tab) = NULL
		tab
	})
	usual = fit(X_reg["a"], y_reg)
	best_first = fit(X_reg["a"], y_reg, max_leaves = n)
	expect_identical(leaves(best_first), leaves(usual))
	expect_identical(predict(best_first, X_reg["a"]), predict(usual, X_reg["a"]))
})

test_that("the split that lowers the cost most is made first", {
	#the gain is the total over the observations: the costs of classifications are means
	gain = list(
		reg = function(x, y) sse(y) - lowest_split_cost(cbind(x), y, split_costs$reg),
		cls = function(x, y) length(y) * (gini(y) - lowest_split_cost(cbind(x), y, split_costs$cls))
	)
	for (type in names(gain)){
		y = list(reg = y_reg, cls = y_cls)[[type]]
		mod = fit(X_reg["a"], y, max_leaves = 3)
		second = character()
		for (t in 1 : 20){
			tab = tree_table(mod, t)
			gains = sapply(c(tab$left[1], tab$right[1]), function(id){ rows = node_rows(mod, t, id); gain[[type]](X_reg$a[rows], y[rows]) })
			second = c(second, tab$location[!tab$is_leaf & tab$depth == 2])
			expect_identical(second[t], c("L", "R")[which.max(gains)])
		}
		expect_setequal(second, c("L", "R"))
	}
})

test_that("a script gives the order of the splits", {
	skip_if_no_compiler()
	priority = function(result) sprintf("double splitPriority(Node& node, const Candidate& split) { return %s; }", result)
	#by depth: all leaves are on one level
	mod = fit(data.frame(x = 1 : n), 1 : n / 1, max_leaves = 4, split_priority_script = priority("-node.depth"))
	for (tab in all_trees(mod)) expect_true(all(tab$depth[tab$is_leaf] == 3))
	for (none in c("-INFINITY", "NAN")) expect_equal(leaves_of(fit(X_reg, y_reg, split_priority_script = priority(none))), rep(1, 20))
	#only splits with a gain; the number of leaves is known while the tree grows
	mod = fit(X_miss, y_reg, split_priority_script = priority("node.cost() - split.cost > 5 && node.tree->num_leaves < 7 ? 1 / split.cost : -INFINITY"))
	expect_true(all(leaves_of(mod) < leaves_of(fit(X_miss, y_reg))))
	for_nodes(mod, leaves = FALSE, function(node, idx, t) expect_gt(node$cost - sse(y_reg[node_rows(mod, t, node$left)]) - sse(y_reg[node_rows(mod, t, node$right)]), 5))
	expect_identical(quiet(yarf_duplicate(mod))$split_priority_script, mod$split_priority_script)
	expect_identical(all_trees(quiet(yarf_duplicate(mod))), all_trees(mod))
})

test_that("a script decides when there are enough trees", {
	skip_if_no_compiler()
	script = "bool hasConverged(const VectorXd& oob_costs, Forest& yarf) {
		int num = 0;
		for (int t = 0; t < yarf.num_trees; t++) num += yarf.trees[t]->completed;
		if (num != oob_costs.size() || !(oob_costs[num - 1] >= 0)) throw std::runtime_error(\"wrong costs\");
		return oob_costs.size() >= 7;
	}"
	mod = fit(X_reg, y_reg, num_trees = 1000, fit_until_convergence = TRUE, convergence_script = script)
	YARF:::cpp_forest_wait(mod$forest$pointer)
	status = YARF:::cpp_forest_status(mod$forest$pointer)
	expect_true(status$converged)
	expect_identical(status$num_trees_completed, 7L)
	expect_false(anyNA(predict(mod, X_reg)))
	copy = quiet(yarf_duplicate(mod))
	expect_identical(YARF:::cpp_forest_status(copy$forest$pointer)$num_trees_completed, 7L)
	expect_error(fit(X_reg, y_reg, convergence_script = script), "convergence_script.*fit_until_convergence")
})
