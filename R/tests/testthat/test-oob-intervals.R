#the interval of each row by the definition of Zhang et al. (2020), from the predictions of the single trees. clusters, weights: of the observations
direct_intervals = function(mod, new, level, clusters = seq_len(mod$n), weights = rep(1, mod$n)){
	trees = YARF_predict_all_trees(mod, mod$X)
	errors = sapply(seq_len(mod$n), function(i){
		without = !vapply(mod$bootstrap_indices, function(sample) any(clusters[sample] == clusters[i]), TRUE)
		mod$y[i] - mean(trees[i, without])
	})
	used = !is.nan(errors) & weights > 0
	errors = errors[used]
	weights = weights[used]
	#the smallest error with at least the share g of the weight at or below it
	quantile_at = function(g) min(errors[vapply(errors, function(d) sum(weights[errors <= d]) / sum(weights) >= g - 1e-9, TRUE)])
	fit = rowMeans(YARF_predict_all_trees(mod, new))
	cbind(fit = fit, lwr = fit + quantile_at((1 - level) / 2), upr = fit + quantile_at((1 + level) / 2))
}
intervals = function(mod, new, ...) predict(mod, new, interval = "oob", ...)
expect_intervals = function(mod, new, level = 0.9, ...){
	found = intervals(mod, new, level = level)
	expect_equal(found, direct_intervals(mod, new, level, ...))
	expect_identical(found[, "fit"], predict(mod, new))
	expect_identical(with_cores(3, intervals(mod, new, level = level)), found)
	invisible(found)
}
new = X_reg[1 : 40, ] + 0.01

test_that("intervals are those of a direct calculation", {
	mod = fit(X_reg, y_reg, num_trees = 60)
	for (level in c(0.5, 0.9, 0.95)) expect_intervals(mod, new, level)
	expect_identical(intervals(mod, new), intervals(mod, new, level = 0.95))
	#rows of the training data, whose fit is that of all trees
	found = expect_intervals(mod, X_reg)
	#the same width everywhere, and the type 1 quantiles of stats
	expect_equal(unname(found[, "lwr"] - found[, "fit"]), rep(unname(quantile(mod$residuals, 0.05, type = 1)), n))
	expect_equal(unname(found[, "upr"] - found[, "fit"]), rep(unname(quantile(mod$residuals, 0.95, type = 1)), n))
	#wider for a higher level
	expect_true(all(intervals(mod, X_reg, level = 0.95)[, "upr"] >= found[, "upr"]))
	#one row, and columns in another order
	expect_equal(dim(intervals(mod, new[1, ])), c(1L, 3L))
	expect_warning(expect_identical(intervals(mod, new[, 3 : 1]), intervals(mod, new)), "column names")
	#not from the out-of-bag results of the model, which may be of other observations, or missing
	other = suppressMessages(YARF_update_with_oob_results(mod, indices = 1 : 10))
	expect_identical(intervals(other, new), intervals(mod, new))
	expect_identical(intervals(fit(X_reg, y_reg, num_trees = 60, calculate_oob_error = FALSE), new), intervals(mod, new))
})

test_that("missing values and factors", {
	mod = fit(X_split, y_reg, num_trees = 60)
	new_split = X_split[c(1 : 30, 145 : 150), ]
	expect_intervals(mod, new_split)
	expect_intervals(fit(X_split, y_reg, num_trees = 60, factors = "ordered"), new_split)
	#responses that are missing have no error
	y = replace(y_reg, 1 : 5, NA)
	mod = suppressWarnings(fit(X_reg, y, num_trees = 60, allow_missingness_in_y = TRUE, calculate_oob_error = FALSE,
		cost_single_node_calc_script = js("function nodeCost(node) { let s = 0, k = 0, c = 0; for (const y of node.node_ys()) if (!isNaN(y)) { s += y; k++; } for (const y of node.node_ys()) if (!isNaN(y)) c += (y - s / k) ** 2; return c; }"),
		node_assign_script = js("function assignYhatToNode(node) { let s = 0, k = 0; for (const y of node.node_ys()) if (!isNaN(y)) { s += y; k++; } return k > 0 ? s / k : 0; }")))
	errors = y - rowMeans(YARF_all_oob_results_matrix(mod), na.rm = TRUE)
	found = intervals(mod, new, level = 0.9)
	expect_equal(unname(found[1, c("lwr", "upr")] - found[1, "fit"]), unname(quantile(errors[-(1 : 5)], c(0.05, 0.95), type = 1)))
})

test_that("weights count in the quantiles", {
	weights = rep(c(0, 1, 2.5), 50)
	mod = fit(X_reg, y_reg, num_trees = 60, weights = weights)
	found = expect_intervals(mod, new, weights = weights)
	#equal weights are none
	expect_equal(intervals(fit(X_reg, y_reg, num_trees = 60, weights = rep(2, n)), new), intervals(fit(X_reg, y_reg, num_trees = 60), new))
})

test_that("clusters are out of bag as a whole", {
	clusters = rep(1 : 50, each = 3)
	mod = fit(X_reg, y_reg, num_trees = 60, clusters = clusters)
	expect_intervals(mod, new, clusters = clusters)
	#also with samples of your own, which take parts of clusters
	set.seed(5)
	samples = replicate(60, sample(n, 50), simplify = FALSE)
	mod = fit(X_reg, y_reg, num_trees = 60, clusters = clusters, bootstrap_indices = samples)
	expect_intervals(mod, new, clusters = clusters)
	without = fit(X_reg, y_reg, num_trees = 60, bootstrap_indices = samples)
	expect_identical(predict(without, new), predict(mod, new))
	expect_intervals(without, new)
	expect_false(identical(intervals(without, new), intervals(mod, new)))
	#the errors of three observations in a cluster are not three independent ones
	expect_warning(intervals(mod, new, level = 0.98), "only 50 clusters, and 99 are needed")
	#clusters that share their noise: new ones are covered, which ignoring the clusters does not do
	set.seed(6)
	id = rep(1 : 60, each = 10)
	x = matrix(round(rnorm(240), 3), 60)
	noise = round(rnorm(60, sd = 2), 3)
	X = as.data.frame(x[id, ])
	covered = function(...){
		mod = fit(X, x[id, 1] + noise[id] + rep(c(-0.1, 0.1), 300), num_trees = 100, ...)
		x_new = matrix(round(rnorm(8000), 3), 2000)
		y_new = x_new[, 1] + round(rnorm(2000, sd = 2), 3)
		found = intervals(mod, as.data.frame(x_new), level = 0.8)
		mean(found[, "lwr"] <= y_new & y_new <= found[, "upr"])
	}
	expect_gt(covered(clusters = id), 0.7)
	expect_lt(covered(), 0.5)
})

test_that("all ways to sample, split and change a forest", {
	region = factor(rep(c("north", "south", "west"), 50))
	for (arguments in list(list(replace = FALSE), list(sample_fraction = 0.4), list(poisson_bootstrap = TRUE), list(strata = region), list(strata = region, sample_sizes = "balanced", sample_fraction = 0.5),
			list(monotone = c(a = 1)), list(split_rule = "rank"), list(split_rule = "extratrees"), list(split_rule = "absolute", min_leaf_size = 5), list(feature_penalty = 0.5, mtry = 2), list(max_leaves = 5))){
		mod = do.call(fit, c(list(X_reg, y_reg, num_trees = 60), arguments))
		found = expect_intervals(mod, new)
		expect_identical(intervals(quiet(yarf_duplicate(mod)), new, level = 0.9), found)
		expect_identical(intervals(round_trip(mod), new, level = 0.9), found)
	}
	mod = fit(X_reg, y_reg, num_trees = 60)
	before = intervals(mod, new)
	#trees that are changed, added and merged
	expect_intervals(quiet(YARF_add_trees(fit(X_reg, y_reg, num_trees = 40), 20)), new)
	expect_identical(intervals(quiet(YARF_add_trees(fit(X_reg, y_reg, num_trees = 40), 20)), new), before)
	expect_equal(intervals(quiet(YARF_merge(mod, fit(X_reg, y_reg, num_trees = 60, seed = 2))), new)[, "fit"], (before[, "fit"] + intervals(fit(X_reg, y_reg, num_trees = 60, seed = 2), new)[, "fit"]) / 2)
	shrunk = YARF_shrink(fit(X_reg, y_reg, num_trees = 60), 20)
	expect_false(identical(expect_intervals(shrunk, new, 0.95), before))
	expect_intervals(prune_YARF_model(fit(X_reg, y_reg, num_trees = 60), prune = "alpha", alpha = 1), new)
	#saved and read
	file = tempfile(fileext = ".rds")
	quiet(YARF_serialize(mod))
	saveRDS(mod, file)
	expect_identical(intervals(readRDS(file), new), before)
	#stopped early: those trees that there are
	expect_equal(dim(suppressWarnings(intervals(fit(X_reg, y_reg, num_trees = 60, max_seconds = 100), new))), c(40L, 3L))
})

test_that("custom functions for leaves and their aggregation", {
	median_of_trees = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }")
	mod = fit(X_reg, y_reg, num_trees = 60, aggregation_script = median_of_trees)
	oob = apply(YARF_all_oob_results_matrix(mod), 1, median, na.rm = TRUE)
	found = intervals(mod, new, level = 0.9)
	expect_equal(found[, "fit"], apply(YARF_predict_all_trees(mod, new), 1, median))
	expect_equal(unname(found[1, 2 : 3] - found[1, 1]), unname(quantile(y_reg - oob, c(0.05, 0.95), type = 1)))
	expect_identical(with_cores(3, intervals(mod, new, level = 0.9)), found)
	expect_identical(intervals(YARF_set_aggregation_method(fit(X_reg, y_reg, num_trees = 60), median_of_trees), new, level = 0.9), found)
	#trees may give several numbers, if the forest gives one
	two = js("function assignYhatToNode(node) { const y = node.node_ys(); let s = 0; for (const v of y) s += v; return [s / y.length, 7]; }")
	one = js("function aggregateYhatsIntoOneYhat(y_hats, query, yarf) { let s = 0; for (let i = 0; i < y_hats.rows(); i++) s += y_hats.get(i, 0); return s / y_hats.rows(); }")
	several = suppressMessages(fit(X_reg, y_reg, num_trees = 60, node_assign_script = two))
	expect_error(intervals(several, new), "2 numbers")
	expect_error(intervals(fit(X_reg, y_reg, prepare_tree_script = js("function prepareTree(tree, yarf) {}")), new), "prepare_tree_script")
})

test_that("few trees and few observations give warnings", {
	mod = fit(X_reg, y_reg, num_trees = 1)
	expect_warning(found <- intervals(mod, new, level = 0.9), "of 150 observations have no out-of-bag prediction")
	expect_equal(found, direct_intervals(mod, new, 0.9))
	#each end needs an error of its own
	mod = fit(X_reg[1 : 39, ], y_reg[1 : 39], num_trees = 60)
	expect_silent(intervals(mod, new))
	expect_warning(intervals(mod, new, level = 0.96), "too narrow for level = 0.96.*only 39 observations, and 49 are needed")
	mod = fit(X_reg[1 : 38, ], y_reg[1 : 38], num_trees = 60)
	expect_warning(found <- intervals(mod, new), "only 38 observations, and 39 are needed")
	expect_equal(unname(found[1, 2 : 3] - found[1, 1]), range(mod$residuals))
})

test_that("what has no intervals is an error", {
	mod = fit(X_reg, y_reg)
	expect_error(predict(mod, new, level = 0.9), "'level' has no effect")
	expect_error(predict(mod, new, interval = "none", level = 0.9), "'level' has no effect")
	expect_identical(predict(mod, new, interval = "none"), predict(mod, new))
	expect_error(predict(mod, new, interval = "confidence"), "interval")
	for (level in list(0, 1, 95, NA, "0.9", c(0.5, 0.9))) expect_error(intervals(mod, new, level = level), "level")
	expect_error(intervals(mod, new, se = TRUE), "two calls")
	for (type in c("shap", "mdi_plus", "prob")) expect_error(intervals(mod, new, type = type), "type = \"response\"")
	expect_error(intervals(fit(X_reg, y_cls), new), "regressions only")
	#no observation is ever out of bag
	expect_error(intervals(quiet(YARFCART(X_reg, y_reg, calculate_oob_error = FALSE, verbose = FALSE)), new), "no observation has an out-of-bag prediction")
	expect_error(intervals(fit(X_reg, y_reg, replace = FALSE, sample_fraction = 1, calculate_oob_error = FALSE), new), "no observation has an out-of-bag prediction")
})

test_that("other arguments of predict() are errors, not ignored", {
	mod = fit(X_reg, y_reg)
	expect_error(predict(mod, new, intervall = "oob"), "does not know the argument(s) 'intervall'", fixed = TRUE)
	expect_error(predict(mod, new, num_cores = 2, digits = 3), "'num_cores', 'digits'")
	expect_error(predict(mod, newdata = new), "'newdata'.*The data are 'new_data'")
	expect_error(predict(mod, new, "response", FALSE, "infjack", FALSE, "oob", 0.9, 0.5, 1), "without a name|se_method")
	expect_error(predict(mod, new, "response", TRUE, "infjack", FALSE, "none", 0.9, 0.5, 0.8, 1, 1), "without a name")
	#arguments that are given by position or in a list still work
	expect_identical(do.call(predict, list(mod, new, type = "response")), predict(mod, new))
	expect_identical(do.call(predict, list(object = mod, new_data = new)), predict(mod, new))
})
