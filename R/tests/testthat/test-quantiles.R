#quantile regression forests: predict(type = "quantiles")

#The weights of the training observations for each of these rows, straight from the definition: the average over the trees of the shares in the leaf
forest_weights = function(mod, new, y = mod$y, weights = NULL){
	if (is.null(weights)) weights = rep(1, length(y))
	ids = YARF:::cpp_forest_node_ids(YARF:::forest_pointer(mod), YARF:::prepare_new_data(mod, new), FALSE, 1L)
	t(apply(ids, 1, function(of_row){
		shares = sapply(seq_along(of_row), function(t){
			rows = node_rows(mod, t, of_row[t])
			w = tabulate(rows[!is.na(y[rows])], length(y)) * weights
			w / sum(w)
		})
		rowMeans(shares, na.rm = TRUE) #a leaf without a known response is NaN
	}))
}
#the smallest response with a weight, for which it and all smaller ones have at least the weight alpha
by_hand = function(w, y, alphas) t(apply(w, 1, function(w){
	of_response = tapply(w, y, sum)
	of_response = of_response[of_response > 0]
	sapply(alphas, function(alpha) as.numeric(names(of_response))[which(cumsum(of_response) >= alpha - 1e-9)[1]])
}))
quantiles_of = function(mod, new, alphas = c(0.1, 0.5, 0.9), ...) predict(mod, new, type = "quantiles", quantiles = alphas, ...)

data = data.frame(X_miss, f = factor(c("u", "v", "w"))[1 + X_reg$c %% 3])
train = 1 : 110
new = data[c(1 : 10, 111 : n), ] #rows that the trees have seen, and new ones
alphas = c(0, 0.05, 1 / 3, 0.5, 0.77, 0.95, 1)
observation_weights = rep(c(0, 1, 2.5, 1, 0.3), 22)

test_that("the quantiles are those of a direct calculation, for all kinds of forests", {
	y = y_reg[train] + (data$f[train] == "u")
	id = rep(1 : 22, 5)
	for (arguments in list(list(), list(nodesize = 20), list(weights = observation_weights), list(factors = "ordered", replace = FALSE), list(clusters = id), list(clusters = id, weights = observation_weights),
			list(strata = rep(c("s", "t"), 55), sample_sizes = c(10, 30)), list(poisson_bootstrap = TRUE), list(sample_fraction = 2, min_leaf_size = 6), list(max_seconds = 1000), list(max_leaves = 4),
			list(split_rule = "absolute", nodesize = 10), list(split_rule = "rank"), list(split_rule = "extratrees"), list(num_trees = 1))){
		mod = do.call(fit, c(list(data[train, ], y), arguments))
		w = forest_weights(mod, new, weights = arguments$weights)
		result = quantiles_of(mod, new, alphas)
		expect_equal(unname(result), by_hand(w, y, alphas), info = names(arguments)[1])
		expect_true(all(result %in% y))
		expect_true(all(apply(result, 1, diff) >= 0))
		expect_identical(with_cores(3, quantiles_of(mod, new, alphas)), result)
		#the weights are those of the prediction
		if (!identical(arguments$split_rule, "absolute")) expect_equal(drop(w %*% y), predict(mod, new), info = names(arguments)[1])
	}
	trimmed = prune_YARF_model(fit(data[train, ], y), prune = "alpha", alpha = 0.5)
	expect_equal(unname(quantiles_of(trimmed, new, alphas)), by_hand(forest_weights(trimmed, new), y, alphas))
})

test_that("many rows, which are predicted in blocks", {
	mod = fit(data[train, ], y_reg[train], num_trees = 5)
	many = rep(seq_len(nrow(new)), 20)
	expect_identical(with_cores(3, quantiles_of(mod, new[many, ])), quantiles_of(mod, new)[many, ])
})

test_that("quantiles are named as by quantile(), and are in the order in which they are asked for", {
	mod = fit(X_reg, y_reg)
	expect_identical(colnames(predict(mod, X_reg, type = "quantiles")), c("10%", "50%", "90%"))
	mixed = c(0.9, 0.025, 1 / 3, 0.9)
	result = quantiles_of(mod, X_reg, mixed)
	expect_identical(colnames(result), names(stats::quantile(1, mixed)))
	for (k in seq_along(mixed)) expect_identical(result[, k], quantiles_of(mod, X_reg, mixed[k])[, 1])
	expect_identical(dim(quantiles_of(mod, X_reg[3, ], 0.5)), c(1L, 1L))
	of_formula = fit(y ~ log(b + 1) + a, data = data.frame(X_reg, y = y_reg))
	expect_equal(unname(quantiles_of(of_formula, X_reg)), by_hand(forest_weights(of_formula, X_reg), y_reg, c(0.1, 0.5, 0.9)))
})

test_that("a tree without splits gives the quantiles of its sample, also where the weight is exactly reached", {
	#ten different responses, so each multiple of 0.1 is reached exactly, apart from rounding
	y = c(3, 1, 4, 15, 9, 2, 6, 5, 35, 8)
	stump = function(samples, ...) fit(data.frame(x = 1 : 10), y, max_depth = 1, num_trees = length(samples), bootstrap_indices = samples, calculate_oob_error = FALSE, ...)
	tenths = (0 : 10) / 10
	expect_identical(quantiles_of(stump(list(1 : 10)), data.frame(x = 1), tenths)[1, ], stats::quantile(y, tenths, type = 1))
	#and for the average of three trees
	samples = list(1 : 10, 10 : 1, c(1 : 5, 6 : 10))
	expect_identical(quantiles_of(stump(samples), data.frame(x = 1), tenths)[1, ], stats::quantile(y, tenths, type = 1))
	#one that is drawn twice counts twice, and as often as its weight says
	twice = c(1, 1, 2, 3, 3, 3, 9)
	expect_identical(quantiles_of(stump(list(twice)), data.frame(x = 1), tenths)[1, ], stats::quantile(y[twice], tenths, type = 1))
	w = c(2, 1, 3, 0, 0, 1, 0, 1, 1, 0)
	expect_identical(quantiles_of(stump(list(1 : 10), weights = w), data.frame(x = 1), tenths)[1, ], stats::quantile(rep(y, w), tenths, type = 1))
})

test_that("it is the same as custom functions that do the same", {
	#the example in the help of YARF_custom_functions, with query.weights()
	mod = fit(X_reg, y_reg, nodesize = 20)
	built_in = quantiles_of(mod, X_reg[1 : 30, ])
	custom = yarf_duplicate(mod)
	YARF_set_aggregation_method(custom, js("function aggregateYhatsIntoOneYhat(y_hats, query, yarf) {
		const w = query.weights(), y = yarf.data.y, order = Array.from(y.keys()).sort((i, j) => y[i] - y[j]);
		return [0.1, 0.5, 0.9].map(p => { let sum = 0; for (const i of order) { sum += w[i]; if (sum >= p - 1e-9) return y[i]; } return y[order[order.length - 1]]; });
	}"))
	expect_identical(unname(built_in), predict(custom, X_reg[1 : 30, ]))
	#variants/quantile_regression takes the quantiles of the predictions of the trees. These are those of the responses only if each leaf has one response, here for the median of an odd number of trees
	y = seq_len(n) + 0.5
	of_trees = function(nodesize) fit(data.frame(a = seq_len(n), b = X_reg$b), y, num_trees = 21, nodesize = nodesize)
	median_of_trees = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }")
	pure = of_trees(1)
	medians = quantiles_of(pure, pure$X, 0.5)[, 1]
	expect_identical(predict(YARF_set_aggregation_method(pure, median_of_trees), pure$X), medians)
	large = of_trees(30)
	spread = function(x) mean(x[, 2] - x[, 1])
	expect_gt(spread(quantiles_of(large, large$X, c(0.1, 0.9))), 1.5 * spread(t(apply(YARF_predict_all_trees(large, large$X), 1, stats::quantile, c(0.1, 0.9)))))
})

test_that("models that are copied, saved, merged or extended", {
	mod = fit(data, y_reg, weights = rep(1 : 3, 50))
	result = quantiles_of(mod, new)
	expect_identical(quantiles_of(yarf_duplicate(mod), new), result)
	expect_identical(quantiles_of(round_trip(mod), new), result)
	more = quiet(YARF_add_trees(mod, 10))
	expect_identical(quantiles_of(more, new), quantiles_of(fit(data, y_reg, weights = rep(1 : 3, 50), num_trees = 30), new))
	merged = quiet(YARF_merge(mod, fit(data, y_reg, weights = rep(1 : 3, 50), seed = 2)))
	expect_equal(unname(quantiles_of(merged, new)), by_hand(forest_weights(merged, new, weights = rep(1 : 3, 50)), y_reg, c(0.1, 0.5, 0.9)))
	expect_identical(quantiles_of(mod, new), result) #nothing has changed the model
})

test_that("what changes the predictions but not the quantiles gives a warning", {
	usual = fit(X_reg, y_reg)
	result = quantiles_of(usual, X_reg)
	constant = js("function assignYhatToNode(node) { return 1; }")
	expect_warning(from_leaves <- quantiles_of(fit(X_reg, y_reg, node_assign_script = constant), X_reg), "your node_assign_script")
	expect_identical(from_leaves, result)
	expect_warning(two <- quantiles_of(fit(X_reg, y_reg, node_assign_script = js("function assignYhatToNode(node) { return [1, 2]; }")), X_reg), "your node_assign_script")
	expect_identical(two, result)
	expect_warning(aggregated <- quantiles_of(fit(X_reg, y_reg, aggregation_script = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }")), X_reg), "your aggregation_script")
	expect_identical(aggregated, result)
	shrunk = YARF_shrink(yarf_duplicate(usual), 10)
	expect_warning(of_shrunk <- quantiles_of(shrunk, X_reg), "YARF_shrink")
	expect_identical(of_shrunk, result)
	expect_warning(quantiles_of(round_trip(shrunk), X_reg), "YARF_shrink")
	expect_silent(quantiles_of(YARF_shrink(shrunk, 0), X_reg))
	monotone = fit(X_reg, y_reg, monotone = c(a = 1))
	expect_warning(of_monotone <- quantiles_of(monotone, X_reg), "monotone")
	expect_equal(unname(of_monotone), by_hand(forest_weights(monotone, X_reg), y_reg, c(0.1, 0.5, 0.9)))
})

test_that("custom splits, other responses in the trees and missing responses", {
	mod = fit(X_reg, y_reg, mtry = 0, num_trees = 5, nodesize = 10, split_candidates_script = js("function trySplits(node) { return [{features: [0, 1], values: [2 * node.tree.rng.rand() - 1]}]; }"),
		split_direction_script = js("function goesRight(x, split) { return x[0] + x[1] > split.values[0]; }"))
	expect_equal(unname(quantiles_of(mod, X_reg)), by_hand(forest_weights(mod, X_reg), y_reg, c(0.1, 0.5, 0.9)))
	#the trees see -y, but the quantiles are of y
	mod = fit(X_reg, y_reg, num_trees = 5, nodesize = 10, prepare_tree_script = js("function prepareTree(tree, yarf) { tree.y = yarf.data.y.map(v => -v); }"))
	expect_equal(unname(quantiles_of(mod, X_reg)), by_hand(forest_weights(mod, X_reg), y_reg, c(0.1, 0.5, 0.9)))
	
	y = replace(y_reg, c(3, 50 : 80), NA)
	known_mean = js("function assignYhatToNode(node) { const y = Array.from(node.node_ys()).filter(v => !Number.isNaN(v)); return y.length == 0 ? NaN : y.reduce((a, b) => a + b, 0) / y.length; }")
	cost = js("function nodeCost(node) { return 1 / node.nodeSize(); }")
	some_missing = function(...) suppressWarnings(fit(X_reg, y, allow_missingness_in_y = TRUE, calculate_oob_error = FALSE, node_assign_script = known_mean, cost_single_node_calc_script = cost, ...))
	mod = some_missing(nodesize = 10)
	expect_equal(unname(suppressWarnings(quantiles_of(mod, X_reg))), by_hand(forest_weights(mod, X_reg, y), y, c(0.1, 0.5, 0.9)))
	#nothing is known in any leaf
	mod = some_missing(num_trees = 2, bootstrap_indices = list(50 : 60, 61 : 70))
	expect_true(all(is.na(suppressWarnings(quantiles_of(mod, X_reg)))))
})

test_that("errors", {
	mod = fit(X_reg, y_reg)
	expect_error(predict(mod, X_reg, quantiles = 0.5), "no effect")
	expect_error(predict(mod, X_reg, type = "shap", quantiles = 0.5), "no effect")
	for (wrong in list(-0.1, 1.1, NA_real_, c(0.5, NaN), numeric(), "0.5", NULL)) expect_error(quantiles_of(mod, X_reg, wrong), "quantiles")
	expect_error(quantiles_of(mod, X_reg, se = TRUE), "no standard errors")
	expect_error(quantiles_of(fit(X_reg, y_cls), X_reg), "Only a regression")
	expect_error(quantiles_of(YARF_calibrate(fit(X_reg, y_cls)), X_reg), "Only a regression")
	expect_error(quantiles_of(fit(X_reg, y_cls, class_weights = "balanced"), X_reg), "Only a regression")
	pointer = YARF:::forest_pointer(mod)
	expect_error(YARF:::cpp_forest_quantiles(pointer, as.matrix(X_reg[, 1 : 2]), 0.5, 1L), "3")
	expect_error(YARF:::cpp_forest_quantiles(pointer, as.matrix(X_reg), 2, 1L), "between 0 and 1")
})
