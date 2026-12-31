test_that("every argument reaches the wrappers", {
	args = setdiff(names(formals(YARF)), c("Xy", "data", "mtry"))
	expect_true("aggregation_script" %in% args)
	expect_setequal(setdiff(args, names(formals(YARFBAG))), character())
	expect_setequal(setdiff(args, names(formals(YARFCART))), c("num_trees", "max_seconds", "n_max_per_tree", "poisson_bootstrap", "replace", "sample_fraction", "strata", "sample_sizes", "clusters", "blocks", "circular_blocks", "oob_gap", "times", "wait", "fit_until_convergence", "tolerance", "convergence_script", "prepare_tree_script", "trees_per_round"))
	#the wrappers pass on all they have, and yarf_duplicate() all but what it decides itself
	passed = function(f) names(Find(function(e) is.call(e) && identical(e[[1]], quote(YARF)), all_calls(body(f))))
	all_calls = function(e) if (is.call(e)) c(list(e), unlist(lapply(as.list(e)[-1], all_calls), recursive = FALSE)) else list()
	for (f in list(YARFBAG, YARFCART)) expect_true("data" %in% passed(f))
	for (f in list(YARFBAG, YARFCART)) expect_length(setdiff(names(formals(f)), passed(f)), 0)
	expect_setequal(setdiff(args, passed(yarf_duplicate)), "times") #which were checked, and are not kept
	expect_identical(formals(YARF:::prepare_YARF), formals(YARF))
})

test_that("an aggregation given at the start is used and copied", {
	skip_if_no_compiler()
	largest = "double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { return y_hats.maxCoeff(); }"
	mod = fit(X_reg, y_reg, num_trees = 5, aggregation_script = largest)
	expect_equal(predict(mod, X_reg), apply(YARF_predict_all_trees(mod, X_reg), 1, max))
	oob = suppressWarnings(apply(YARF_all_oob_results_matrix(mod), 1, max, na.rm = TRUE))
	expect_equal(mod$y_oob, ifelse(is.infinite(oob), NA, oob))
	dup = quiet(yarf_duplicate(mod))
	expect_equal(predict(dup, X_reg), apply(YARF_predict_all_trees(dup, X_reg), 1, max))
	expect_identical(dup$aggregation_script, mod$aggregation_script)
	expect_equal(predict(YARF_set_aggregation_method(mod, NULL), X_reg), rowMeans(YARF_predict_all_trees(mod, X_reg)))
})

test_that("one file for two arguments may have helpers", {
	skip_if_no_compiler()
	file = tempfile(fileext = ".cpp")
	writeLines("double h() { return 7; }
		double assignYhatToNode(Node& node) { return h(); }
		bool makeNodeIntoLeaf(Node& node) { return node.nodeSize() < 10 * h(); }", file)
	mod = fit(X_reg, y_reg, num_trees = 3, node_assign_script = file, make_node_to_leaf_script = file)
	expect_equal(predict(mod, X_reg), rep(7, n))
	tab = tree_table(mod)
	expect_true(all(tab$size[!tab$is_leaf] >= 70))
})
