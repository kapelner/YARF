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

test_that("entropy works with everything else", {
	for (more in list(list(), list(factors = "ordered"))) expect_works_together(y_cls, c(list(split_rule = "entropy"), more))
	expect_error(fit(X_split, y_reg, split_rule = "entropy"), "is for a classification")
	expect_error(fit(X_split, y_cls, split_rule = "entropy", cost_single_node_calc_script = js("function nodeCost(node) { return 1; }")), "cost_single_node_calc_script")
	expect_error(quiet(YARFROC(X_reg, factor(y_reg > 0), split_rule = "entropy", num_trees = 20, desired_interval = 0.5, plot = FALSE, verbose = FALSE)), NA)
	expect_error(quiet(cov_importance_test(fit(X_split, y_cls, split_rule = "entropy"), "a", num_permutation_samples = 2, plot = FALSE)), NA)
	bag = quiet(YARFBAG(X_reg, y_cls, split_rule = "entropy", num_trees = 5, seed = 1, verbose = FALSE))
	expect_identical(bag$y_oob, fit(X_reg, y_cls, split_rule = "entropy", num_trees = 5, mtry = "all")$y_oob)
	#the same tree as rpart
	skip_if_not_installed("rpart")
	mod = fit(X_reg, y_cls, split_rule = "entropy", num_trees = 1, mtry = "all", bootstrap_indices = list(seq_len(n)), nodesize = 20)
	by_rpart = rpart::rpart(y ~ ., data.frame(X_reg, y = y_cls), method = "class", parms = list(split = "information", prior = c(table(y_cls)) / n), control = rpart::rpart.control(cp = -1, minsplit = 20, minbucket = 1, xval = 0))
	expect_equal(predict(mod, X_reg, type = "prob"), predict(by_rpart, X_reg), ignore_attr = TRUE)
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

test_that("only models that split in the same way are merged", {
	X = X_levels
	mod = fit(X, y_levels_reg, factors = "ordered", split_rule = "extratrees", num_random_splits = 2)
	expect_error(YARF_merge(mod, fit(X, y_levels_reg, factors = "ordered", split_rule = "extratrees", seed = 2)), "value of: num_random_splits.", fixed = TRUE)
	expect_error(YARF_merge(mod, fit(X, y_levels_reg, split_rule = "extratrees", num_random_splits = 2, seed = 2)), "factors")
	expect_error(YARF_merge(fit(X, y_count, split_rule = "rank"), fit(X, y_count, split_rule = "poisson", seed = 2)), "value of: split_rule.", fixed = TRUE)
	#the levels of a grouped factor are not in the names of the features, and neither are those of an ordered one
	renamed = X
	levels(renamed$area) = paste0("place", 1 : 12)
	expect_error(YARF_merge(mod, fit(renamed, y_levels_reg, factors = "ordered", split_rule = "extratrees", num_random_splits = 2, seed = 2)), "levels of the factors")
	in_order = function(X) transform(X, area = factor(area, ordered = TRUE))
	expect_error(YARF_merge(fit(in_order(X), y_levels_reg), fit(in_order(renamed), y_levels_reg, seed = 2)), "levels of the factors")
})

#all ways to split a node that fit y; "absolute" is the only one whose forests do not average responses
all_ways = function(y){
	rules = if (is.factor(y)) list(NULL, "extratrees") else list(NULL, "extratrees", "poisson", "absolute", "rank")
	ways = c(lapply(rules, function(rule) list(split_rule = rule, factors = "ordered")), lapply(rules[-1], function(rule) list(split_rule = rule)))
	lapply(ways, function(way) Filter(Negate(is.null), way))
}

test_that("proximities, nodes and chosen trees agree with the predictions", {
	for (y in list(y_count, y_cls)) for (way in all_ways(y)){
		mod = do.call(fit, c(list(X_split, y, weights = rep(c(0, 1, 2), 50), num_trees = 40), way))
		of_trees = YARF_predict_all_trees(mod, X_split)
		expect_identical(predict_if(mod, X_split, js("function predictIf(leaf) { return true; }")), predict(mod, X_split))
		leaves = prediction_nodes(mod, X_split[1 : 4, ])
		for (i in 1 : 4) expect_equal(sapply(leaves[[i]], function(leaf) leaf$y_pred), unname(of_trees[i, ]), ignore_attr = TRUE)
		if (!is.factor(y)){
			large = sapply(1 : 40, function(t){
				tab = tree_table(mod, t)
				tab$size[match(YARF:::cpp_forest_node_ids(YARF:::forest_pointer(mod), mod$model_matrix_training_data, FALSE, 1L)[, t], tab$id)] >= 7
			})
			expect_equal(predict_if(mod, X_split[1 : 50, ], js("function predictIf(leaf) { return leaf.nodeSize() >= 7; }")), rowMeans(ifelse(large, of_trees, NA), na.rm = TRUE)[1 : 50])
			if (!identical(way$split_rule, "absolute")) expect_equal(drop(YARF_proximity(mod, type = "gap") %*% y), mod$y_oob)
		}
	}
})

test_that("SHAP values are the Shapley values, over all sets of features", {
	sets = as.matrix(expand.grid(rep(list(c(FALSE, TRUE)), 4)))
	for (way in all_ways(y_count)){
		if (is.null(way$factors)) next #there the levels of a factor are features of their own: see cpp_tests/test_shap.cpp
		mod = do.call(fit, c(list(X_split, y_count, num_trees = 2, nodesize = 20), way))
		by_hand = Reduce(`+`, lapply(all_trees(mod), function(tab){
			value = function(x, known, r = 1){ #the features that are not known go both ways, by the shares of the observations
				if (tab$is_leaf[r]) return(tab$y_pred[r])
				at = match(c(tab$left[r], tab$right[r]), tab$id)
				j = tab$split_attribute[r]
				if (!known[j]) return(sum(tab$size[at] * c(value(x, known, at[1]), value(x, known, at[2]))) / tab$size[r])
				left = if (is.na(x[[j]])) !tab$send_missing_data_right[r] else tab$split_on_missing[r] ||
					(if (is.null(tab$left_levels[[r]])) x[[j]] <= tab$split_value[r] else as.character(x[[j]]) %in% tab$left_levels[[r]])
				value(x, known, at[if (left) 1 else 2])
			}
			t(sapply(c(1, 25, 45, 100), function(i){
				values = apply(sets, 1, function(known) value(X_split[i, ], known))
				sapply(1 : 4, function(j){
					without = which(!sets[, j])
					with = without + 2^(j - 1)
					sum((values[with] - values[without]) / choose(3, rowSums(sets[without, ])) / 4)
				})
			}))
		})) / 2
		expect_equal(unname(unclass(predict(mod, X_split[c(1, 25, 45, 100), ], type = "shap"))), by_hand, ignore_attr = TRUE)
	}
})

test_that("custom functions for splits work with all ways to split, and none is ignored", {
	hooks = list(
		mtry_script = "function tryVars(node) { return [1]; }",
		missing_direction_script = "function missingDirection(node, j, value) { return 1; }",
		split_priority_script = "function splitPriority(node, split) { return split.feature == 1 ? 2 : 1; }",
		split_candidates_script = "function trySplits(node) { return [{features: [0], values: [0.1234]}]; }",
		make_node_to_leaf_script = "function makeNodeIntoLeaf(node) { return node.depth >= 2; }",
		node_assign_script = "function assignYhatToNode(node) { return 7; }"
	)
	for (way in all_ways(y_count)){
		tables = lapply(names(hooks), function(hook){
			more = c(way, stats::setNames(list(js(hooks[[hook]])), hook), if (hook == "split_priority_script") list(max_leaves = 5), if (hook == "split_candidates_script") list(mtry = 0, split_direction_script = js("function goesRight(x, split) { return x[0] > split.values[0]; }")))
			do.call(rbind, all_trees(do.call(fit, c(list(X_split, y_count, num_trees = 8), more))))
		})
		names(tables) = names(hooks)
		expect_setequal(na.omit(tables$mtry_script$split_attribute), 2)
		inner = tables$missing_direction_script[!tables$missing_direction_script$is_leaf & !tables$missing_direction_script$split_on_missing, ]
		expect_true(all(inner$send_missing_data_right[inner$split_attribute == 1 & inner$depth == 1]))
		expect_lte(max(table(cumsum(tables$split_priority_script$depth == 1), tables$split_priority_script$is_leaf)[, "TRUE"]), 5)
		custom = tables$split_candidates_script
		expect_true(all(unlist(custom$custom_values) == 0.1234) && any(!custom$is_leaf))
		expect_lte(max(tables$make_node_to_leaf_script$depth), 2)
		expect_setequal(tables$node_assign_script$y_pred[tables$node_assign_script$is_leaf], 7)
	}
	#the cost of both daughters is the custom one, of the splits that are tried
	for (way in list(list(factors = "ordered"), list(factors = "ordered", split_rule = "extratrees"))){
		count = do.call(fit, c(list(X_split, y_count, cost_both_children_calc_script = js("function totalChildrenCost(left, right) { return Math.abs(left.nodeSize() - right.nodeSize()) - 1000; }"), mtry = "all", max_depth = 2), way))
		usual = do.call(fit, c(list(X_split, y_count, mtry = "all", max_depth = 2), way))
		gap = function(mod) mean(sapply(all_trees(mod), function(tab) abs(diff(tab$size[2 : 3]))))
		expect_lt(gap(count), gap(usual))
	}
})

test_that("missing responses, if they are allowed, do not disturb the order of levels, and other costs refuse them", {
	X = data.frame(X_reg, f = factor(seq_len(n) %% 40))
	y = replace(y_count, seq(1, n, 3), NA)
	stump = function(rows) tree_table(fit(X["f"], y, factors = "ordered", allow_missingness_in_y = TRUE, bootstrap_indices = list(rows), num_trees = 1, calculate_oob_error = FALSE,
		cost_single_node_calc_script = js("function nodeCost(node) { const ys = node.node_ys().filter(y => !isNaN(y)); const m = ys.reduce((s, y) => s + y, 0) / ys.length; return ys.length ? ys.reduce((s, y) => s + (y - m) * (y - m), 0) : 0; }"),
		node_assign_script = js("function assignYhatToNode(node) { return 1; }"), max_depth = 2))$left_levels[[1]]
	level_means = tapply(y, X$f, mean, na.rm = TRUE)
	left = names(level_means) %in% stump(1 : n)
	expect_lte(max(level_means[left]), min(level_means[!left]))
	expect_s3_class(fit(X, y, factors = "ordered", allow_missingness_in_y = TRUE, calculate_oob_error = FALSE), "YARF")
	for (rule in c("poisson", "absolute", "rank")) expect_error(fit(X, y, split_rule = rule, allow_missingness_in_y = TRUE), "needs all responses")
})
