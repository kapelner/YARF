X_split = data.frame(X_miss, f = factor(c("u", "v", "w"))[1 + X_reg$c %% 3])
y_count = pmax(0, round(y_reg + 2))
#what every way to split must do with all the rest. arguments: those that choose the way. shrinks, trims: do the leaves predict averages, and are they chosen by squared errors?
expect_works_together = function(y, arguments, shrinks = TRUE, trims = TRUE, X = X_split){
	make = function(X, ...) do.call(fit, utils::modifyList(c(list(X, y), arguments), list(...)))
	classes = is.factor(y)
	same = function(a, b) expect_identical(predict(a, X, type = if (classes) "prob" else "response"), predict(b, X, type = if (classes) "prob" else "response"))
	mod = make(X = X)
	expect_false(identical(mod$y_oob, fit(X, y)$y_oob))
	settings = list(X = X, max_depth = 5, min_leaf_size = 4, feature_weights = c(a = 3), always_try = "c", max_leaves = 9, weights = rep(c(0, 1, 2.5), 50), clusters = rep(1 : 50, 3))
	if (classes) settings$class_weights = "balanced"
	all = do.call(make, settings)
	for (tab in all_trees(all)){
		expect_lte(max(tab$depth), 5)
		expect_gte(min(tab$size), 4)
		expect_lte(sum(tab$is_leaf), 9)
	}
	for (m in list(mod, all)){
		copy = quiet(yarf_duplicate(m))
		same(copy, m)
		expect_identical(copy$y_oob, m$y_oob)
		expect_identical(copy[names(arguments)], m[names(arguments)])
		back = round_trip(m)
		same(back, m)
		expect_identical(back[names(arguments)], m[names(arguments)])
		same(quiet(yarf_duplicate(back)), m)
		shap = predict(m, X[1 : 20, ], type = "shap")
		if (classes){
			expect_equal(apply(shap, c(1, 3), sum) + rep(attr(shap, "baseline"), each = 20), predict(m, X[1 : 20, ], type = "prob"), ignore_attr = TRUE)
		} else {
			expect_equal(attr(shap, "baseline") + rowSums(shap), predict(m, X[1 : 20, ]))
		}
		importance = YARF_importance(m, num_subsamples = 5)$table
		expect_true(all(is.finite(importance$standard_error)))
		expect_equal(as.character(importance[which.max(importance$importance), 1]) %in% c("a", "b", "c", "f"), TRUE)
	}
	expect_identical(with_cores(3, do.call(make, settings))$y_oob, all$y_oob)
	same(quiet(YARF_add_trees(mod, 5)), make(X = X, num_trees = 25))
	merged = quiet(YARF_merge(mod, make(X = X, seed = 2)))
	expect_equal(merged$num_trees, 40)
	expect_error(YARF_merge(mod, fit(X, y, seed = 2)), names(arguments)[1])
	tuned = quiet(do.call(YARF_tune, c(list(X, y, tune = "mtry", mtry = 1 : 2, num_trees = 30, seed = 1, verbose = FALSE), arguments)))
	same(tuned$model, make(X = X, mtry = tuned$best$mtry, num_trees = 30))
	if (!classes){
		if (shrinks){
			shrunk = YARF_shrink(make(X = X), 5)
			same(quiet(yarf_duplicate(shrunk)), shrunk)
		} else expect_error(YARF_shrink(make(X = X), 5), "split_rule")
		if (trims) expect_error(prune_YARF_model(make(X = X), prune = "alpha", alpha = 1), NA) else expect_error(prune_YARF_model(make(X = X), prune = "alpha"), "split_rule")
	}
	#custom functions
	quiet(prune_YARF_model(copy, js("function pruneIf(node) { return node.depth >= 3; }")))
	listed = make(X = X, choose_split_script = js("function chooseSplit(node, c) { let best = -1, cost = node.cost(); for (let k = 0; k < c.size(); k++) if (c.get(k).cost < cost - 1e-9) { best = k; cost = c.get(k).cost; } return best; }"))
	differ = if (classes) mean(predict(listed, X) != predict(mod, X)) else mean(abs(predict(listed, X) - predict(mod, X)) > 1e-8)
	expect_lt(differ, 0.2) #ties are decided in another way
	invisible(mod)
}

test_that("extremely randomized trees work with everything else", {
	for (y in list(y_reg, y_cls)){
		expect_works_together(y, list(split_rule = "extratrees"))
		mod = expect_works_together(y, list(split_rule = "extratrees", num_random_splits = 4L))
		expect_false(identical(mod$y_oob, fit(X_split, y, split_rule = "extratrees")$y_oob))
	}
	#split values are between the values of the node, but hardly ever in the middle of two
	tab = tree_table(fit(X_reg, y_reg, split_rule = "extratrees", max_depth = 2, mtry = "all", num_trees = 1), 1)
	expect_length(which(tab$split_value[1] * 2 == outer(X_reg[[tab$split_attribute[1]]], X_reg[[tab$split_attribute[1]]], "+")), 0)
	expect_error(quiet(YARFROC(X_reg, factor(y_reg > 0), split_rule = "extratrees", num_trees = 20, desired_interval = 0.5, plot = FALSE, verbose = FALSE)), NA)
	bag = quiet(YARFBAG(X_reg, y_reg, split_rule = "extratrees", num_trees = 5, seed = 1, verbose = FALSE))
	expect_identical(bag$y_oob, fit(X_reg, y_reg, split_rule = "extratrees", num_trees = 5, mtry = "all")$y_oob)
	#a custom cost chooses among the random splits
	custom = fit(X_split, y_reg, split_rule = "extratrees", cost_single_node_calc_script = js("function nodeCost(node) { const ys = node.node_ys(), m = median(ys); return ys.reduce((s, y) => s + Math.abs(y - m), 0); }"))
	expect_true(all(is.finite(predict(custom, X_split))))
	expect_error(fit(X_reg, y_reg, num_random_splits = 2), "no effect")
	expect_error(fit(X_reg, y_reg, split_rule = "extratrees", split_vals_script = js("function tryVals(node, j) { return [0]; }")), "split_vals_script")
	expect_error(fit(X_reg, y_reg, split_rule = "unknown"), "split_rule")
})
