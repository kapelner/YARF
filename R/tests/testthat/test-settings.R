X_set = data.frame(a = X_miss$a, b = X_reg$b, f = factor(rep(c("u", "v", "w"), n / 3)), c = X_reg$c)

test_that("the depth and the size of the leaves are limited", {
	for (y in list(y_reg, y_cls)){
		mod = fit(X_set, y, max_depth = 4, min_leaf_size = 6)
		expect_identical(max(get_tree_num_nodes_leaves_max_depths(mod)$max_depths), 4L)
		sizes = unlist(lapply(all_trees(mod), function(tree) tree$size))
		expect_identical(min(sizes), 6L)
		expect_identical(predict(with_cores(4, fit(X_set, y, max_depth = 4, min_leaf_size = 6)), X_set), predict(mod, X_set))
	}
	expect_true(all(get_tree_num_nodes_leaves_max_depths(fit(X_set, y_reg, max_depth = 1))$num_nodes == 1))
	expect_equal(predict(fit(X_set, y_reg, max_depth = 100, min_leaf_size = 1), X_set), predict(fit(X_set, y_reg), X_set))
	expect_error(fit(X_set, y_reg, max_depth = 0), "max_depth")
	expect_error(fit(X_set, y_reg, min_leaf_size = 0), "min_leaf_size")
	#the wrappers
	tree = quiet(YARFCART(X_set, y_reg, max_depth = 3, min_leaf_size = 10, calculate_oob_error = FALSE, verbose = FALSE))
	expect_identical(get_tree_num_nodes_leaves_max_depths(tree)$max_depths, 3L)
	expect_lte(max(get_tree_num_nodes_leaves_max_depths(quiet(YARFBAG(X_set, y_reg, num_trees = 5, max_depth = 3, verbose = FALSE)))$max_depths), 3)
})

test_that("class weights", {
	w = rep(c(0.5, 2, 1), n / 3)
	weights_of_class = c(high = 3, low = 1, mid = 0.5)
	mod = fit(X_set, y_cls, weights = w, class_weights = weights_of_class[c("mid", "high")]) #`low` has 1
	expect_identical(mod$class_weights, weights_of_class)
	by_hand = fit(X_set, y_cls, weights = w * weights_of_class[as.character(y_cls)])
	expect_identical(predict(mod, X_set), predict(by_hand, X_set))
	#the errors have only the weights of the observations
	expect_equal(mod$misclassification_error, sum(w * (mod$y_oob != y_cls)) / sum(w))
	expect_false(isTRUE(all.equal(mod$misclassification_error, by_hand$misclassification_error)))

	balanced = fit(X_set, y_cls, class_weights = "balanced")
	expect_equal(balanced$forest$settings$class_weights, unname(n / (3 * c(table(y_cls)))))
	heavy = fit(X_set, y_cls, class_weights = c(high = 50))
	expect_gt(sum(predict(heavy, X_set) == "high"), sum(predict(fit(X_set, y_cls), X_set) == "high") - 1)
	expect_error(fit(X_set, y_reg, class_weights = "balanced"), "regression")
	expect_error(fit(X_set, y_cls, class_weights = c(1, 2, 3)), "class_weights")
	expect_error(fit(X_set, y_cls, class_weights = c(hight = 2)), "hight")
	expect_error(fit(X_set, y_cls, class_weights = c(high = 0)), "class_weights")
	bag = quiet(YARFBAG(X_set, y_cls, num_trees = 20, seed = 1, class_weights = "balanced", verbose = FALSE))
	expect_identical(bag$class_weights, "balanced")
})

test_that("feature weights and features that are always tried", {
	noise = round(sin((1 : n)^2), 3) #nothing matters, so any feature that is tried can be split
	used = function(...) query_variable_counts(fit(X_set, noise, num_trees = 100, mtry = 1, max_depth = 2, ...), type = "trees")
	expect_identical(unname(used(feature_weights = c(1, 0, 1, 1))["b"]), 0L)
	expect_identical(unname(used(feature_weights = c(b = 0))["b"]), 0L)
	only_f = used(feature_weights = c(a = 0, b = 0, c = 0))
	expect_identical(sum(only_f[c("a", "b", "c")]), 0L)
	expect_true(all(only_f[c("f_u", "f_v", "f_w")] > 0)) #all levels of the factor
	expect_gt(used(feature_weights = c(a = 20))["a"], 2 * used()["a"])
	always = fit(X_set, y_reg, mtry = 1, num_trees = 50, max_depth = 2, always_try = c("a", "b"))
	expect_identical(always$always_try, c("a", "b"))
	expect_true(all(query_variable_counts(always, "trees")[c("a", "b")] > 0))
	expect_identical(predict(fit(X_set, y_reg, always_try = c(2, 1)), X_set), predict(fit(X_set, y_reg, always_try = c("a", "b")), X_set))
	expect_error(fit(X_set, y_reg, always_try = "zzz"), "zzz")
	expect_error(fit(X_set, y_reg, feature_weights = c(1, 2)), "4 columns")
	expect_error(fit(X_set, y_reg, feature_weights = c(zzz = 2)), "zzz")
	expect_error(fit(X_set, y_reg, feature_weights = rep(0, 4)), "zero")
	expect_error(fit(X_set, y_reg, feature_weights = c(a = 2), mtry_script = js("function tryVars(node) { return [0]; }")), "mtry_script")
	expect_warning(fit(X_set, y_reg, mtry = "all", feature_weights = c(a = 2)), "no effect")
	expect_warning(fit(X_set, y_reg, mtry = "all", always_try = "a"), "no effect")
	expect_no_warning(fit(X_set, y_reg, mtry = "all", feature_weights = c(a = 0)))
	tree = quiet(YARFCART(X_set, y_reg, mtry = 1, feature_weights = c(a = 0), always_try = "b", calculate_oob_error = FALSE, seed = 1, verbose = FALSE))
	expect_identical(unname(query_variable_counts(tree)["a"]), 0L)
	bag = function(...) quiet(YARFBAG(X_set, y_reg, num_trees = 5, seed = 1, verbose = FALSE, ...))
	expect_warning(bag(feature_weights = c(a = 2)), "no effect")
	expect_identical(unname(query_variable_counts(bag(feature_weights = c(a = 0)))["a"]), 0L)
})

settings = list(max_depth = 6, min_leaf_size = 4, class_weights = "balanced", feature_weights = c(a = 3, c = 0.5), always_try = "f")
test_that("the new settings outlive files, copies and refits", {
	mod = do.call(fit, c(list(X_set, y_cls), settings))
	copy = quiet(yarf_duplicate(mod))
	back = quiet(round_trip(mod))
	quiet(YARF_serialize(mod))
	file = tempfile(); saveRDS(mod, file)
	for (other in list(copy, back, readRDS(file))){
		for (part in names(settings)) expect_identical(other[[part]], mod[[part]], info = part)
		expect_identical(predict(other, X_set), predict(mod, X_set))
		expect_identical(other$confusion_matrix, mod$confusion_matrix)
	}
	#an imported model is refitted with them too
	expect_identical(quiet(cov_importance_test(back, "b", num_permutation_samples = 3, plot = FALSE)), quiet(cov_importance_test(mod, "b", num_permutation_samples = 3, plot = FALSE)))
	expect_identical(predict(quiet(yarf_duplicate(back)), X_set), predict(mod, X_set))
	named = quiet(round_trip(fit(X_set, y_cls, class_weights = c(low = 2))))
	expect_identical(named$class_weights, c(high = 1, low = 2, mid = 1))

	tuned = do.call(YARF_tune, c(list(X_set, y_cls, num_trees = 50, seed = 1, verbose = FALSE, mtry = c(1, 2)), settings))$model
	expect_lte(max(get_tree_num_nodes_leaves_max_depths(tuned)$max_depths), 6)
	expect_gte(min(unlist(lapply(all_trees(tuned), function(tree) tree$size))), 4)
	until = quiet(YARF_wait(do.call(YARF, c(list(X_set, y_cls, fit_until_convergence = TRUE, tolerance = 0.05, seed = 1, verbose = FALSE), settings))))
	expect_lte(max(get_tree_num_nodes_leaves_max_depths(until)$max_depths, na.rm = TRUE), 6)
	expect_s3_class(YARF_importance(mod, num_subsamples = 3), "YARF_importance")
	y = factor(ifelse(X_reg$a + X_reg$b > 0.5, "pos", "neg"), levels = c("pos", "neg"))
	expect_s3_class(quiet(do.call(YARFROC, c(list(X_set, y, num_trees = 10, desired_interval = 0.5, plot = FALSE), settings))), "data.frame")
})

test_that("a file of the version before the new settings can be read", {
	old = YARF_import(test_path("fixtures", "version_2.yarf")) #written by YARF_export() with weights = rep(1 : 2, 15) and max_leaves = 4
	expect_null(old$max_depth)
	expect_null(old$class_weights)
	expect_identical(old$max_leaves, 4L)
	expect_identical(paste(as.integer(predict(old, iris[, 1 : 4])), collapse = ""), "111111111111111111111111111111111111111111111111112232223222222222222232322223222223232222222222222233333323333333333333333333333333333333333333333333")
})

test_that("custom functions work with the new settings", {
	node_values = js("function assignYhatToNode(node) { return [node.y_mean(), node.nodeSize(), node.depth]; }")
	mod = suppressMessages(fit(X_set, y_reg, node_assign_script = node_values, max_depth = 5, min_leaf_size = 6))
	expect_gte(min(mod$y_oob[, 2]), 6)
	expect_lte(max(mod$y_oob[, 3]), 5)
	weights_seen = js("function assignYhatToNode(node) { return Math.max(...node.weights()); }")
	seen = fit(X_set, y_cls, node_assign_script = weights_seen, class_weights = c(high = 7, low = 7, mid = 7), nodesize = 5, calculate_oob_error = FALSE)
	expect_true(all(unlist(lapply(all_trees(seen), function(tree) tree$y_pred[tree$is_leaf])) == 7))
	skip_if_no_compiler()
	same = fit(X_set, y_reg, cost_single_node_calc_script = sse_cost, max_depth = 5, min_leaf_size = 6, always_try = "a")
	expect_identical(min(unlist(lapply(all_trees(same), function(tree) tree$size))), 6L)
	expect_equal(predict(same, X_set), predict(fit(X_set, y_reg, max_depth = 5, min_leaf_size = 6, always_try = "a"), X_set))
	chosen = fit(X_set, y_reg, choose_split_script = first_lowest, min_leaf_size = 6)
	expect_identical(min(unlist(lapply(all_trees(chosen), function(tree) tree$size))), 6L)
})
