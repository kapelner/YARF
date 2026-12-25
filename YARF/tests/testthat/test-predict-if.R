#the average (or the vote) over the trees that pass, computed in R: `passes` is n* x num_trees
size_of_leaves = function(mod, X){
	ids = YARF:::cpp_forest_node_ids(YARF:::forest_pointer(mod), YARF:::pre_process_new_data(X, mod), FALSE, 1L)
	sapply(1 : mod$num_trees, function(t){
		nodes = tree_table(mod, t)
		nodes$size[match(ids[, t], nodes$id)]
	})
}
in_large_leaf = "bool predictIf(Node& leaf) { return leaf.nodeSize() >= 7; }"

test_that("only trees where the row is in a large leaf predict", {
	skip_if_no_compiler()
	mod = fit(X_miss, y_reg)
	passes = size_of_leaves(mod, X_reg) >= 7
	expect_true(any(passes) && !all(passes))
	expected = rowSums(YARF_predict_all_trees(mod, X_reg) * passes) / rowSums(passes)
	expected[rowSums(passes) == 0] = NA
	y_hats = suppressWarnings(predict_if(mod, X_reg, in_large_leaf))
	expect_equal(y_hats, expected)
	expect_identical(suppressWarnings(with_cores(4, predict_if(mod, X_reg, in_large_leaf))), y_hats)
})

test_that("only trees that never split on a feature predict", {
	skip_if_no_compiler()
	mod = fit(X_reg, y_reg, num_trees = 60, nodesize = 60, mtry = 1)
	uses_b = sapply(all_trees(mod), function(nodes) 2 %in% nodes$split_attribute)
	expect_true(any(uses_b) && !all(uses_b))
	y_hats = predict_if(mod, X_reg, "bool predictIf(Node& leaf) { return !leaf.tree->splits_on(1); }")
	expect_equal(y_hats, rowMeans(YARF_predict_all_trees(mod, X_reg)[, !uses_b]))
	expect_error(predict_if(mod, X_reg, "bool predictIf(Node& leaf) { return leaf.tree->splits_on(3); }"), "there is no feature 3")
})

test_that("if all trees pass the predictions are those of predict(), which predict_if() does not change", {
	skip_if_no_compiler()
	all_pass = "bool predictIf(Node& leaf) { return true; }"
	for (y in list(y_reg, y_cls)){
		mod = fit(X_reg, y)
		before = predict(mod, X_reg)
		scripts = Filter(Negate(is.null), mod$forest$scripts)
		expect_identical(predict_if(mod, X_reg, all_pass), before)
		suppressWarnings(predict_if(mod, X_reg, in_large_leaf))
		expect_identical(predict(mod, X_reg), before)
		expect_identical(Filter(Negate(is.null), mod$forest$scripts), scripts)
	}
})

test_that("trees that pass vote for a class", {
	skip_if_no_compiler()
	mod = fit(X_reg, y_cls, num_trees = 21)
	y_hats = suppressWarnings(predict_if(mod, X_reg, "bool predictIf(Node& leaf) { return leaf.tree->tree_num == 4; }"))
	expect_identical(y_hats, factor(matrix(as.character(YARF_predict_all_trees(mod, X_reg)), n)[, 5], levels = levels(y_cls)))
})

test_that("rows without any tree are NA, with a warning", {
	skip_if_no_compiler()
	none = "bool predictIf(Node& leaf) { return false; }"
	expect_warning(y_hats <- predict_if(fit(X_reg, y_reg), X_reg[1 : 3, ], none), "3 of 3")
	expect_identical(y_hats, rep(NA_real_, 3))
	expect_warning(y_hats <- predict_if(fit(X_reg, y_cls), X_reg[1 : 3, ], none), "3 of 3")
	expect_identical(y_hats, factor(rep(NA, 3), levels = levels(y_cls)))
})

test_that("a custom aggregation gets the trees that pass", {
	skip_if_no_compiler()
	mod = fit(X_reg, y_reg)
	YARF_set_aggregation_method(mod, "double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { return y_hats.size(); }")
	expect_equal(predict_if(mod, X_reg, "bool predictIf(Node& leaf) { return leaf.tree->tree_num < 6; }"), rep(6, n))
})

test_that("predict_if() works for a model from a file, and takes a file with code", {
	skip_if_no_compiler()
	mod = fit(X_reg, y_reg, serialize = TRUE)
	rds = tempfile(); cpp = tempfile(fileext = ".cpp")
	saveRDS(mod, rds)
	writeLines(in_large_leaf, cpp)
	expect_identical(suppressWarnings(predict_if(readRDS(rds), X_reg, cpp)), suppressWarnings(predict_if(mod, X_reg, in_large_leaf)))
})

test_that("mistakes give clear errors", {
	mod = fit(X_reg, y_reg)
	expect_error(predict_if(mod, X_reg, NULL), "predict_if_script")
	expect_error(predict_if(mod, X_reg, "bool somethingElse(Node& leaf) { return true; }"), "must contain the C\\+\\+ function predictIf")
	skip_if_no_compiler()
	expect_error(predict_if(mod, X_reg, "bool predictIf(Node& leaf) { throw std::runtime_error(\"oh no\"); }"), "predict_if_script: oh no")
})

test_that("predict_if() works with leaves that predict several numbers", {
	skip_if_no_compiler()
	two = "std::vector<double> assignYhatToNode(Node& node) { return {node.y_mean(), node.node_ys().maxCoeff()}; }"
	mod = fit(X_reg, y_reg, node_assign_script = two, output_names = c("mean", "max"))
	y_hats = predict_if(mod, X_reg, "bool predictIf(Node& leaf) { return leaf.tree->tree_num < 6; }")
	expect_equal(y_hats, apply(YARF_predict_all_trees(mod, X_reg)[, 1 : 6, ], c(1, 3), mean))
	expect_warning(none <- predict_if(mod, X_reg[1 : 3, ], "bool predictIf(Node& leaf) { return false; }"), "3 of 3")
	expect_true(all(is.na(none)))
	expect_identical(dim(none), c(3L, 2L))
})

test_that("predict_if() works with custom splits, whose features splits_on() knows", {
	skip_if_no_compiler()
	mod = fit(X_reg, y_reg, max_leaves = 4,
		split_candidates_script = "std::vector<CustomSplit> trySplits(Node& node) { return {CustomSplit{{0, 1}, {1, 1, 0.5}}}; }",
		split_direction_script = "bool goesRight(const VectorXd& x, const CustomSplit& split) { return x[0] + x[1] > 0.5; }",
		mtry_script = "std::vector<int> tryVars(Node& node) { return {}; }")
	expect_equal(predict_if(mod, X_reg, "bool predictIf(Node& leaf) { return leaf.tree->splits_on(0) && leaf.tree->splits_on(1) && !leaf.tree->splits_on(2); }"), predict(mod, X_reg))
})
