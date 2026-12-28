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
	#nearly the same forest. Equally good splits, of which counts and classes have many, are decided in another way; cpp_tests/test_split_rules.cpp compares the splits
	if (classes) expect_gt(mean(predict(listed, X) == predict(mod, X)), 0.8) else expect_gt(cor(predict(listed, X), predict(mod, X)), 0.97)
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

#a factor with 12 levels whose effects have nothing to do with their order, and characters with missing values
set.seed(9)
effects = sample(12)
X_levels = data.frame(a = X_miss$a, area = factor(sample(paste0("area", 1 : 12), n, TRUE), levels = paste0("area", 1 : 12)), kind = sample(c("p", "q", "r", NA), n, TRUE))
y_levels_reg = effects[X_levels$area] / 4 + X_reg$a + rnorm(n, sd = 0.3)
y_levels_cls = factor(cut(y_levels_reg, 3, labels = c("low", "mid", "high")))

test_that("groups of levels work with everything else", {
	for (y in list(y_levels_reg, y_levels_cls)){
		X = X_levels
		names(X) = c("a", "f", "c")
		for (more in list(list(), list(split_rule = "extratrees"))) expect_works_together(y, c(list(factors = "ordered"), more), X = X)
	}
	mod = fit(X_levels, y_levels_reg, factors = "ordered")
	expect_equal(mod$p, 3)
	expect_identical(mod$training_data_features, c("a", "area", "kind"))
	#one split of the factor in groups tells more than one of a single level
	stump = function(...) fit(X_levels["area"], y_levels_reg, max_depth = 2, num_trees = 100, mtry = "all", ...)$rmse_oob
	expect_lt(stump(factors = "ordered"), stump() - 0.05)
	tab = tree_table(mod)
	split = which(!sapply(tab$left_levels, is.null))
	expect_true(all(unlist(tab$left_levels[tab$split_attribute %in% 2]) %in% levels(X_levels$area)))
	expect_true(all(is.na(tab$split_value[split])))
	#the shares of the observations on both sides agree with the rule
	for (r in head(split, 5)){
		x = as.character(X_levels[[tab$split_attribute[r]]][node_rows(mod, 1, tab$id[r])])
		expect_equal(sum(ifelse(is.na(x), !tab$send_missing_data_right[r], x %in% tab$left_levels[[r]])), tab$size[match(tab$left[r], tab$id)])
	}
	#formulas, wrappers, and models that are saved by R
	expect_identical(fit(y ~ ., data = data.frame(X_levels, y = y_levels_reg), factors = "ordered")$y_oob, mod$y_oob)
	tree = quiet(YARFCART(X_levels, y_levels_reg, factors = "ordered", max_leaves = 4, calculate_oob_error = FALSE, verbose = FALSE))
	file = tempfile()
	quiet(YARF_serialize(mod))
	saveRDS(mod, file)
	expect_identical(predict(readRDS(file), X_levels), predict(mod, X_levels))
	illustrate_trees(tree, trees = 1, title = file, font_family = "sans")
	expect_gt(file.size(paste0(file, "_1.png")), 1000)
	leaf = prediction_nodes(tree, X_levels[1, ])[[1]][[1]]
	expect_true(is.character(leaf$parent$left_levels) || is.numeric(leaf$parent$split_value))
})

test_that("levels that are not in the training data go with most observations", {
	mod = fit(X_levels, y_levels_reg, factors = "ordered", num_trees = 1)
	new = X_levels[1 : 5, ]
	new$area = "elsewhere"
	expect_warning(unseen <- predict(mod, new), "elsewhere")
	tab = tree_table(mod)
	by_hand = sapply(1 : 5, function(i){
		r = 1
		while (!tab$is_leaf[r]){
			j = tab$split_attribute[r]
			x = if (j == 2) NULL else X_levels[i, j]
			larger = tab$size[match(tab$left[r], tab$id)] >= tab$size[match(tab$right[r], tab$id)]
			left = if (j == 2) !tab$split_on_missing[r] && larger || tab$split_on_missing[r] else if (is.na(x)) !tab$send_missing_data_right[r] else tab$split_on_missing[r] ||
				(if (j == 3) x %in% tab$left_levels[[r]] else x <= tab$split_value[r])
			r = match(if (left) tab$left[r] else tab$right[r], tab$id)
		}
		tab$y_pred[r]
	})
	expect_equal(unseen, by_hand)
	#fewer levels, in another order, are matched by their names
	expect_identical(predict(mod, X_levels[7, ]), predict(mod, X_levels)[7])
	expect_identical(predict(mod, transform(X_levels, area = factor(area, levels = rev(levels(area))))), predict(mod, X_levels))
	expect_warning(fit(X_reg, y_reg, factors = "ordered"), "no factors")
	expect_error(fit(X_levels, y_levels_reg, factors = "ordered", split_vals_script = js("function tryVals(node, j) { return [0]; }")), "split_vals_script")
})

test_that("other costs of a regression work with everything else", {
	for (rule in c("poisson", "absolute", "rank")){
		expect_works_together(y_count, list(split_rule = rule), shrinks = rule != "absolute", trims = FALSE)
		expect_works_together(y_count, list(split_rule = rule, factors = "ordered"), shrinks = rule != "absolute", trims = FALSE)
		expect_error(fit(X_split, y_cls, split_rule = rule), "is for a regression")
		expect_error(fit(X_split, y_reg, split_rule = rule, cost_single_node_calc_script = js("function nodeCost(node) { return 1; }")), "cost_single_node_calc_script")
	}
	expect_error(fit(X_split, y_reg, split_rule = "poisson"), "negative")
	#honest leaves and split values of one's own
	other = fit(X_split, y_count, split_rule = "rank", other_indices = same_rows(20), split_vals_script = js("function tryVals(node, j) { return j < 2 ? [0, 0.5] : [2]; }"))
	expect_true(all(unlist(lapply(all_trees(other), `[[`, "split_value")) %in% c(NA, 0, 0.5, 2)))
})

test_that("the splits are the best by their definitions", {
	complete = data.frame(X_reg, d = seq_len(n) %% 7)
	best_root = function(y, cost){ #over all splits of one sample
		splits = do.call(rbind, lapply(names(complete), function(j) data.frame(feature = j, value = head(sort(unique(complete[[j]])), -1))))
		splits$cost = mapply(function(j, v) cost(y[complete[[j]] <= v], y[complete[[j]] > v]), splits$feature, splits$value)
		splits[which.min(splits$cost), ]
	}
	root = function(y, rule){
		tab = tree_table(fit(complete, y, split_rule = rule, mtry = "all", bootstrap_indices = list(1 : n), num_trees = 1, max_depth = 2, calculate_oob_error = FALSE))
		c(tab$split_attribute[1], sum(complete[[tab$split_attribute[1]]] <= tab$split_value[1]))
	}
	expected = function(best) c(match(best$feature, names(complete)), sum(complete[[best$feature]] <= best$value))
	deviance = function(y) 2 * sum(ifelse(y > 0, y * log(y / mean(y)), 0) - (y - mean(y)))
	expect_equal(root(y_count, "poisson"), expected(best_root(y_count, function(l, r) deviance(l) + deviance(r))))
	expect_equal(root(y_reg, "absolute"), expected(best_root(y_reg, function(l, r) sum(abs(l - median(l))) + sum(abs(r - median(r))))))
	#the Kruskal-Wallis statistic of two groups is the square of Wilcoxon's
	expect_equal(root(y_count, "rank"), expected(best_root(y_count, function(l, r) -stats::kruskal.test(list(l, r))$statistic)))
	expect_equal(root(exp(y_count / 2), "rank"), root(y_count, "rank"))
	#leaves predict medians
	mod = fit(X_split, y_reg, split_rule = "absolute", num_trees = 3)
	for_nodes(mod, function(node, rows, t) expect_equal(node$y_pred, median(y_reg[rows])), leaves = TRUE)
	prune_YARF_model(mod, js("function pruneIf(node) { return node.depth >= 3; }"))
	for_nodes(mod, function(node, rows, t) expect_equal(node$y_pred, median(y_reg[rows])), leaves = TRUE)
})
