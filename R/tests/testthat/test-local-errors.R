#predict(interval = "local") and type = "local_error": the out-of-bag errors of similar observations

#Straight from the definitions of Lu and Hardin (2021), section 3 and equation 1: for each new row the errors of all observations and their weights. clusters, weights: of the observations. seen: those that a tree has seen
direct_errors = function(mod, new, clusters = seq_len(mod$n), weights = rep(1, mod$n), seen = mod$bootstrap_indices, combine = function(y_hats) mean(y_hats)){
	ids = function(X) YARF:::cpp_forest_node_ids(YARF:::forest_pointer(mod), YARF:::prepare_new_data(mod, X), FALSE, 1L)
	out = sapply(seen, function(rows) !(clusters %in% clusters[rows]))
	of_trees = YARF_predict_all_trees(mod, mod$X)
	errors = mod$y - sapply(seq_len(mod$n), function(i) if (any(out[i, ])) combine(of_trees[i, out[i, ]]) else NA)
	of_training = ids(mod$X)
	of_new = ids(new)
	#in how many trees an observation is out of bag and in the leaf of the row
	together = t(sapply(seq_len(nrow(new)), function(x) rowSums(out & sweep(of_training, 2, of_new[x, ], `==`))))
	together = sweep(together, 2, weights, `*`)
	together[, is.na(errors)] = 0
	list(errors = ifelse(is.na(errors), 0, errors), v = together / rowSums(together))
}
direct_quantile = function(errors, v, g) min(errors[v > 0 & vapply(errors, function(e) sum(v[errors <= e]) >= g - 1e-9, TRUE)])
intervals = function(mod, new, ...) predict(mod, new, interval = "local", ...)
sizes = function(mod, new) predict(mod, new, type = "local_error")
#there are few trees and observations here, so that some rows have few errors
calm = function(expr) withCallingHandlers(expr, warning = function(w) if (grepl("probably too narrow", conditionMessage(w))) invokeRestart("muffleWarning"))
expect_local = function(mod, new, level = 0.8, info = NULL, ...){
	d = direct_errors(mod, new, ...)
	fit = predict(mod, new)
	ends = t(apply(d$v, 1, function(v) c(direct_quantile(d$errors, v, (1 - level) / 2), direct_quantile(d$errors, v, (1 + level) / 2))))
	found = calm(intervals(mod, new, level = level))
	expect_equal(found, cbind(fit = fit, lwr = fit + ends[, 1], upr = fit + ends[, 2]), info = info)
	size = sizes(mod, new)
	expect_equal(size, cbind(fit = fit, bias = -drop(d$v %*% d$errors), mse = drop(d$v %*% d$errors^2)), info = info)
	expect_identical(found[, "fit"], fit)
	expect_identical(with_cores(3, calm(intervals(mod, new, level = level))), found)
	expect_identical(with_cores(3, sizes(mod, new)), size)
	invisible(found)
}
new = X_reg[1 : 40, ] + 0.01

test_that("intervals, biases and squared errors are those of a direct calculation", {
	mod = fit(X_reg, y_reg, num_trees = 60)
	for (level in c(0.5, 0.8, 0.95)) expect_local(mod, new, level)
	expect_local(mod, X_reg) #rows of the training data, whose own error counts
	expect_identical(calm(intervals(mod, new)), calm(intervals(mod, new, level = 0.95)))
	found = calm(intervals(mod, new, level = 0.8))
	#not the same width everywhere
	expect_gt(length(unique(round(found[, "upr"] - found[, "lwr"], 8))), 20)
	#one row, columns in another order, and more rows than are predicted at a time
	expect_identical(calm(intervals(mod, new[1, ], level = 0.8)), found[1, , drop = FALSE])
	expect_identical(sizes(mod, new[1, ]), sizes(mod, new)[1, , drop = FALSE])
	expect_warning(expect_identical(sizes(mod, new[, 3 : 1]), sizes(mod, new)), "column names")
	many = rep(1 : 40, 110)
	expect_identical(with_cores(3, sizes(mod, new[many, ])), sizes(mod, new)[many, ])
	#not from the out-of-bag results of the model
	expect_identical(sizes(fit(X_reg, y_reg, num_trees = 60, calculate_oob_error = FALSE), new), sizes(mod, new))
})

test_that("a single leaf for all gives the errors of all", {
	mod = fit(X_reg, y_reg, num_trees = 60, max_leaves = 1)
	errors = mod$residuals
	out = sapply(mod$bootstrap_indices, function(rows) !(1 : n %in% rows))
	#still weighted by how often they are out of bag
	v = rowSums(out) / sum(out)
	expect_equal(sizes(mod, new)[1, ], c(fit = predict(mod, new)[1], bias = -sum(v * errors), mse = sum(v * errors^2)))
	expect_silent(intervals(mod, new, level = 0.9))
})

test_that("missing values, factors, weights and clusters", {
	new_split = X_split[c(1 : 30, 145 : 150), ]
	expect_local(fit(X_split, y_reg, num_trees = 60), new_split)
	expect_local(fit(X_split, y_reg, num_trees = 60, factors = "ordered"), new_split)
	weights = rep(c(0, 1, 2.5), 50)
	expect_local(fit(X_reg, y_reg, num_trees = 60, weights = weights), new, weights = weights)
	expect_equal(sizes(fit(X_reg, y_reg, num_trees = 60, weights = rep(2, n)), new), sizes(fit(X_reg, y_reg, num_trees = 60), new))
	clusters = rep(1 : 50, each = 3)
	expect_local(fit(X_reg, y_reg, num_trees = 60, clusters = clusters), new, clusters = clusters)
	expect_local(fit(X_reg, y_reg, num_trees = 60, clusters = clusters, weights = weights), new, clusters = clusters, weights = weights)
	#also with samples of your own, which take parts of clusters
	set.seed(5)
	samples = replicate(60, sample(n, 50), simplify = FALSE)
	expect_local(fit(X_reg, y_reg, num_trees = 60, clusters = clusters, bootstrap_indices = samples), new, clusters = clusters)
	expect_local(fit(X_reg, y_reg, num_trees = 60, bootstrap_indices = samples), new)
	#similar observations are counted by clusters
	expect_warning(intervals(fit(X_reg, y_reg, num_trees = 60, clusters = clusters, max_leaves = 1), new, level = 0.98), "40 of 40 rows.*fewer than 99 clusters")
	#responses that are missing have no error
	y = replace(y_reg, 1 : 5, NA)
	mean_of_known = "function assignYhatToNode(node) { let s = 0, k = 0; for (const y of node.node_ys()) if (!isNaN(y)) { s += y; k++; } return k > 0 ? s / k : 0; }"
	mod = suppressWarnings(fit(X_reg, y, num_trees = 60, allow_missingness_in_y = TRUE, calculate_oob_error = FALSE, node_assign_script = js(mean_of_known),
		cost_single_node_calc_script = js("function nodeCost(node) { let s = 0, k = 0, c = 0; for (const y of node.node_ys()) if (!isNaN(y)) { s += y; k++; } for (const y of node.node_ys()) if (!isNaN(y)) c += (y - s / k) ** 2; return c; }")))
	expect_local(mod, new)
})

test_that("honest trees: an observation is out of bag if it is in neither half", {
	mod = fit(X_reg, y_reg, num_trees = 60, honest = TRUE)
	halves = lapply(1 : 60, function(t) YARF:::cpp_samples_of_tree(YARF:::forest_pointer(mod), t - 1L))
	expect_length(intersect(halves[[1]]$bootstrap_indices, halves[[1]]$other_indices), 0)
	expect_gt(length(halves[[1]]$other_indices), 30)
	seen = lapply(halves, function(of_tree) c(of_tree$bootstrap_indices, of_tree$other_indices))
	expect_local(mod, new, seen = seen)
})

test_that("all ways to sample, split and change a forest", {
	region = factor(rep(c("north", "south", "west"), 50))
	for (arguments in list(list(replace = FALSE), list(sample_fraction = 0.4), list(poisson_bootstrap = TRUE), list(strata = region), list(strata = region, sample_sizes = "balanced", sample_fraction = 0.5),
			list(monotone = c(a = 1)), list(split_rule = "rank"), list(split_rule = "extratrees"), list(split_rule = "absolute", min_leaf_size = 5), list(feature_penalty = 0.5, mtry = 2), list(max_leaves = 5))){
		mod = do.call(fit, c(list(X_reg, y_reg, num_trees = 60), arguments))
		found = expect_local(mod, new, info = names(arguments)[1])
		expect_identical(calm(intervals(quiet(yarf_duplicate(mod)), new, level = 0.8)), found)
		expect_identical(calm(intervals(round_trip(mod), new, level = 0.8)), found)
	}
	mod = fit(X_reg, y_reg, num_trees = 60)
	before = sizes(mod, new)
	added = quiet(YARF_add_trees(fit(X_reg, y_reg, num_trees = 40), 20))
	expect_identical(sizes(added, new), before)
	merged = quiet(YARF_merge(mod, fit(X_reg, y_reg, num_trees = 60, seed = 2)))
	expect_local(merged, new)
	shrunk = YARF_shrink(fit(X_reg, y_reg, num_trees = 60), 20)
	expect_local(shrunk, new)
	expect_false(identical(sizes(shrunk, new), before))
	expect_local(prune_YARF_model(fit(X_reg, y_reg, num_trees = 60), prune = "alpha", alpha = 1), new)
	file = tempfile(fileext = ".rds")
	quiet(YARF_serialize(mod))
	saveRDS(mod, file)
	expect_identical(sizes(readRDS(file), new), before)
	expect_equal(dim(sizes(fit(X_reg, y_reg, num_trees = 60, max_seconds = 100), new)), c(40L, 3L))
})

#a cost, a split of two columns, a leaf function and an aggregation
test_that("custom functions in JavaScript", {
	median_of_trees = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }")
	expect_local(fit(X_reg, y_reg, num_trees = 60, aggregation_script = median_of_trees), new, combine = median)
	expect_local(fit(X_reg, y_reg, num_trees = 60, node_assign_script = js("function assignYhatToNode(node) { return median(node.node_ys()); }")), new)
	expect_local(fit(X_reg, y_reg, num_trees = 60, cost_single_node_calc_script = js("function nodeCost(node) { const y = node.node_ys(), m = median(y); let s = 0; for (const v of y) s += Math.abs(v - m); return s; }")), new)
	#trees may give several numbers, if the forest gives one
	two = js("function assignYhatToNode(node) { const y = node.node_ys(); let s = 0; for (const v of y) s += v; return [s / y.length, 7]; }")
	several = suppressMessages(fit(X_reg, y_reg, num_trees = 60, node_assign_script = two))
	expect_error(intervals(several, new), "local errors need one prediction.*2 numbers")
	expect_error(sizes(several, new), "2 numbers")
	expect_error(intervals(fit(X_reg, y_reg, prepare_tree_script = js("function prepareTree(tree, yarf) {}")), new), "no local errors with a 'prepare_tree_script'")
})

test_that("custom functions in C++", {
	skip_if_no_compiler()
	mean_and_1 = "double aggregateYhatsIntoOneYhat(const VectorXd& y_hats, Forest& yarf) { return y_hats.mean() + 1; }"
	mod = fit(X_reg, y_reg, num_trees = 60, aggregation_script = mean_and_1)
	usual = fit(X_reg, y_reg, num_trees = 60)
	#the bias finds the 1, and the intervals take it out
	expect_equal(sizes(mod, new)[, "bias"], sizes(usual, new)[, "bias"] + 1)
	expect_equal(calm(intervals(mod, new, level = 0.8))[, c("lwr", "upr")], calm(intervals(usual, new, level = 0.8))[, c("lwr", "upr")])
	expect_local(fit(X_reg, y_reg, num_trees = 60, cost_single_node_calc_script = sse_cost), new)
	expect_local(fit(X_reg, y_reg, num_trees = 60, choose_split_script = first_lowest), new)
	expect_local(fit(X_reg, y_reg, num_trees = 60, node_assign_script = "double assignYhatToNode(Node& node) { return node.node_ys().maxCoeff(); }"), new)
	expect_local(fit(X_reg, y_reg, num_trees = 60, leaf_predict_script = "double predictAtLeaf(const Node& leaf, const VectorXd& x) { return leaf.y_pred + 0.1 * x[0]; }"), new)
	#splits on the sum of two columns, for which the trees are walked node by node
	oblique = fit(X_reg, y_reg, num_trees = 60, mtry = 0, split_candidates_script = "std::vector<CustomSplit> trySplits(Node& node) {
		std::vector<CustomSplit> splits;
		VectorXd z = node.node_Xs_by_feature(0) + node.node_Xs_by_feature(1);
		std::sort(z.data(), z.data() + z.size());
		for (int i = 0; i + 1 < z.size(); i++) if (z[i] < z[i + 1]) splits.push_back({{0, 1}, {(z[i] + z[i + 1]) / 2}});
		return splits;
	}", split_direction_script = "bool goesRight(const VectorXd& x, const CustomSplit& split) { return x[split.features[0]] + x[split.features[1]] > split.values[0]; }")
	expect_local(oblique, new)
})

test_that("rows with few or no errors give warnings", {
	mod = fit(X_reg, y_reg, num_trees = 1)
	expect_warning(expect_warning(expect_warning(found <- intervals(mod, new, level = 0.5), "of 150 observations have no out-of-bag prediction"), "no out-of-bag error of a similar observation"), "probably too narrow")
	alone = is.na(found[, "lwr"])
	expect_true(any(alone) && !all(alone))
	expect_false(anyNA(found[, "fit"]))
	expect_identical(is.na(found[, "upr"]), alone)
	expect_identical(is.na(suppressWarnings(sizes(mod, new))[, "mse"]), alone)
	expect_silent(intervals(fit(X_reg, y_reg, num_trees = 60, max_leaves = 1), new))
	expect_warning(intervals(fit(X_reg, y_reg, num_trees = 60), new, level = 0.98), "rows are probably too narrow for level = 0.98.*fewer than 99 observations")
})

test_that("what has no local errors is an error", {
	mod = fit(X_reg, y_reg)
	expect_error(predict(mod, new, type = "local_error", level = 0.9), "'level' has no effect")
	expect_error(predict(mod, new, type = "local_error", quantiles = 0.9), "'quantiles' has no effect")
	expect_error(predict(mod, new, type = "local_error", interval = "local"), "type = \"response\"")
	expect_error(predict(mod, new, type = "local_error", se = TRUE), "no standard errors")
	expect_error(intervals(mod, new, se = TRUE), "two calls")
	for (level in list(0, 1, NA, "0.9")) expect_error(intervals(mod, new, level = level), "level")
	expect_error(intervals(fit(X_reg, y_cls), new), "interval = \"local\" is for regressions only")
	expect_error(sizes(fit(X_reg, y_cls), new), "regressions only")
	expect_error(intervals(fit(X_reg, y_reg, replace = FALSE, sample_fraction = 1, calculate_oob_error = FALSE), new), "no observation has an out-of-bag prediction")
	#models around forests
	expect_error(predict(quiet(YARF_offset(X_reg, y_reg, num_trees = 20, seed = 1, verbose = FALSE)), new, interval = "local"), "interval")
	expect_error(predict(quiet(YARF_boost_once(X_reg, y_reg, num_trees = 20, seed = 1, verbose = FALSE)), new, interval = "local"), "interval")
})

test_that("pure noise: the errors are those of new observations, and there is no bias to correct", {
	set.seed(7)
	X = as.data.frame(matrix(round(runif(4000), 3), 1000))
	y = round(rnorm(1000), 3)
	mod = fit(X[1 : 400, ], y[1 : 400], num_trees = 300)
	found = sizes(mod, X[401 : 1000, ])
	actual = y[401 : 1000]
	squares = (actual - found[, "fit"])^2
	expect_equal(mean(found[, "mse"]), mean(squares), tolerance = 4 * sd(squares) / sqrt(600))
	expect_gt(mean((actual - found[, "fit"] + found[, "bias"])^2), mean(squares) - 0.02)
	limits = calm(intervals(mod, X[401 : 1000, ], level = 0.8))
	expect_equal(mean(limits[, "lwr"] <= actual & actual <= limits[, "upr"]), 0.8, tolerance = 0.08)
})

test_that("the width follows the noise", {
	set.seed(8)
	X = as.data.frame(matrix(round(runif(6000), 3), 2000))
	y = round(10 * X[, 1] + ifelse(X[, 1] > 0.5, 3, 0.5) * rnorm(2000), 3)
	mod = fit(X[1 : 1000, ], y[1 : 1000], num_trees = 300)
	new_rows = X[1001 : 2000, ]
	inside = function(limits) tapply(limits[, "lwr"] <= y[1001 : 2000] & y[1001 : 2000] <= limits[, "upr"], new_rows[, 1] > 0.5, mean)
	local = inside(calm(intervals(mod, new_rows, level = 0.9)))
	expect_true(all(abs(local - 0.9) < 0.07))
	expect_lt(inside(predict(mod, new_rows, interval = "oob", level = 0.9))[["TRUE"]], 0.85)
	mse = sizes(mod, new_rows)[, "mse"]
	expect_gt(mean(mse[new_rows[, 1] > 0.6]), 5 * mean(mse[new_rows[, 1] < 0.4]))
})
