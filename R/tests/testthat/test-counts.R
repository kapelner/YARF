#Two forests for counts with many zeros, and one for counts with exposures, against forests fitted by hand and direct calculations in R

set.seed(21)
n_counts = 150
X_counts = data.frame(a = round(runif(n_counts), 2), b = round(runif(n_counts), 2), f = factor(sample(c("u", "v", "w"), n_counts, TRUE)))
y_counts = ifelse(runif(n_counts) < 0.2 + 0.5 * X_counts$a, 0, 1 + rbinom(n_counts, 6, 0.1 + 0.7 * X_counts$b))
time_counts = sample(c(0.5, 1, 2, 4), n_counts, TRUE)
w_counts = rep(c(1, 2, 0.5), n_counts / 3)
new_counts = data.frame(a = c(0.1, 0.9, 0.5), b = c(0.2, 0.8, 0.5), f = c("u", "v", "w"))
counts_fit = function(X = X_counts, y = y_counts, ..., num_trees = 30, seed = 1) quiet(YARF_counts(X, y, ..., num_trees = num_trees, seed = seed, verbose = FALSE))
is_positive = y_counts > 0
zero_or_not = factor(ifelse(is_positive, "positive", "zero"), levels = c("zero", "positive"))
mean_above = function(z) ifelse(z == 0, 1, z / -expm1(-z))
#the lambda with the largest likelihood
rate_of = function(y, w = rep(1, length(y)), time = rep(1, length(y))){
	if (sum(w * (y - 1)) <= 0) return(0)
	uniroot(function(l) sum(w * (mean_above(l * time) - y)), c(1e-12, 1000), tol = 1e-13)$root
}
unit_deviance = function(y, mu) 2 * (ifelse(y > 0, y * log(y / mu), 0) - (y - mu))
samples_in = function(mod) mod$bootstrap_indices

test_that("it puts together two forests", {
	mod = counts_fit()
	first = fit(X_counts, zero_or_not, num_trees = 30)
	second = fit(X_counts[is_positive, ], y_counts[is_positive], num_trees = 30, seed = 2, split_rule = "poisson")
	expect_identical(mod$forests$zero$y_oob, first$y_oob)
	expect_identical(mod$forests$counts$y_oob, second$y_oob)
	theta = predict(first, new_counts, type = "prob")[, "zero"]
	above = predict(second, new_counts)
	lambda = vapply(above, rate_of, numeric(1))
	expect_equal(predict(mod, new_counts, type = "zero"), theta)
	expect_equal(predict(mod, new_counts), (1 - theta) * above)
	expect_equal(predict(mod, new_counts, type = "rate"), lambda, tolerance = 1e-9)
	expect_equal(predict(mod, new_counts, type = "excess"), pmax(0, (theta - exp(-lambda)) / (1 - exp(-lambda))), tolerance = 1e-8)
	#out of bag: no tree of the second forest has a count of 0
	theta = YARF_update_with_oob_results(first, probabilities = TRUE)$prob_oob[, "zero"]
	above = predict(second, X_counts)
	above[is_positive] = second$y_oob
	expect_equal(mod$zero_oob, theta)
	expect_equal(mod$y_oob, (1 - theta) * above)
	lambda = vapply(above, rate_of, numeric(1))
	expect_equal(mod$rate_oob, lambda, tolerance = 1e-9)
	expect_equal(mod$residuals, y_counts - mod$y_oob)
	expect_equal(mod$rmse_oob, sqrt(mean(mod$residuals^2)))
	expect_equal(mod$mae_oob, mean(abs(mod$residuals)))
	expect_equal(mod$deviance_oob, mean(unit_deviance(y_counts, mod$y_oob)))
	expect_equal(mod$deviance_explained_oob, 1 - mod$deviance_oob / mean(unit_deviance(y_counts, mean(y_counts))))
	probability = ifelse(is_positive, (1 - theta) * dpois(y_counts, lambda) / (1 - dpois(0, lambda)), theta)
	possible = probability > 0
	expect_identical(mod$num_impossible_oob, sum(!possible))
	expect_equal(mod$log_score_oob, -mean(log(ifelse(possible, probability, .Machine$double.eps))), tolerance = 1e-8)
	expect_output(print(mod), "two forests for counts")
	expect_output(print(mod), "deviance")
	compared = c("y_oob", "zero_oob", "rate_oob", "deviance_oob", "log_score_oob")
	expect_identical(unclass(with_cores(3, counts_fit()))[compared], unclass(mod)[compared])
	none = counts_fit(calculate_oob_error = FALSE)
	expect_null(none$y_oob)
	expect_identical(predict(none, new_counts), predict(mod, new_counts))
	expect_output(print(none), "no out-of-bag errors")
})

test_that("a single forest has the Poisson deviance and exposures", {
	mod = counts_fit(zero_forest = FALSE)
	forest = fit(X_counts, y_counts, num_trees = 30, split_rule = "poisson")
	expect_identical(mod$y_oob, forest$y_oob)
	expect_identical(predict(mod, new_counts), predict(forest, new_counts))
	expect_equal(predict(mod, new_counts, type = "zero"), exp(-predict(forest, new_counts)))
	expect_error(predict(mod, new_counts, type = "excess"), "single forest")
	expect_output(print(mod), "Poisson forest")

	mod = counts_fit(zero_forest = FALSE, exposure = time_counts, weights = w_counts, nodesize = 15)
	forest = fit(X_counts, y_counts / time_counts, num_trees = 30, split_rule = "poisson", weights = w_counts * time_counts, nodesize = 15)
	expect_equal(mod$y_oob, forest$y_oob * time_counts)
	expect_equal(mod$rate_oob, forest$y_oob)
	expect_equal(predict(mod, new_counts, exposure = c(1, 2, 3)), predict(forest, new_counts) * 1 : 3)
	expect_equal(predict(mod, new_counts, type = "rate"), predict(forest, new_counts))
	#a leaf has the sum of its counts divided by that of its exposures
	for_nodes(mod$forests$poisson, function(node, rows, t) expect_equal(node$y_pred, sum((w_counts * y_counts)[rows]) / sum((w_counts * time_counts)[rows])), leaves = TRUE, trees = 1 : 3)
	expect_equal(mod$deviance_oob, weighted.mean(unit_deviance(y_counts, mod$y_oob), w_counts))
	expect_equal(mod$deviance_explained_oob, 1 - mod$deviance_oob / weighted.mean(unit_deviance(y_counts, time_counts * sum(w_counts * y_counts) / sum(w_counts * time_counts)), w_counts))
	expect_equal(mod$log_score_oob, weighted.mean(-dpois(y_counts, mod$y_oob, log = TRUE), w_counts))
	#splits: the best one of the root by the deviance of the counts
	stump = counts_fit(X_counts[1 : 2], zero_forest = FALSE, exposure = time_counts, num_trees = 1, max_depth = 2, mtry = 2, bootstrap_indices = list(seq_len(n_counts)), calculate_oob_error = FALSE)
	of_side = function(left) sum(unit_deviance(y_counts[left], time_counts[left] * sum(y_counts[left]) / sum(time_counts[left])))
	costs = lapply(X_counts[1 : 2], function(x) vapply(head(sort(unique(x)), -1), function(v) of_side(x <= v) + of_side(x > v), numeric(1)))
	leaves = Filter(function(rows) length(rows) < n_counts, lapply(0 : 2, function(id) node_rows(stump$forests$poisson, 1, id)))
	expect_equal(sum(vapply(leaves, function(rows) of_side(seq_len(n_counts) %in% rows), numeric(1))), min(unlist(costs)))
})

#the second forest with exposures by hand: the likelihood of the counts above zero that share a leaf, in the trees without the observation or its cluster
direct_rates = function(mod, X, out_of_bag = FALSE, clusters = NULL, w = rep(1, n_counts)){
	forest = mod$forests$counts
	trees = seq_len(forest$num_trees)
	rows_of = lapply(trees, function(t){
		tab = tree_table(forest, t)
		lapply(split(tab$id[tab$is_leaf], tab$id[tab$is_leaf]), function(id) node_rows(forest, t, id))
	})
	positives = which(is_positive)
	samples = samples_in(forest)
	vapply(seq_len(nrow(X)), function(i){
		y = w_all = time = numeric()
		for (t in trees){
			seen = positives[samples[[t]]]
			if (out_of_bag && (i %in% seen || !is.null(clusters) && clusters[i] %in% clusters[seen])) next
			#the leaf of the row: the one whose observations a tree with only its prediction would use
			rows = positives[rows_of[[t]][[as.character(leaf_of(forest, t, X[i, ]))]]]
			y = c(y, y_counts[rows])
			w_all = c(w_all, w[rows] / sum(w[rows]))
			time = c(time, time_counts[rows])
		}
		if (length(y) == 0) NA else rate_of(y, w_all, time)
	}, numeric(1))
}
#walks down a tree by its table
leaf_of = function(forest, t, x){
	tab = tree_table(forest, t)
	x = prepare_new_data(forest, x)
	at = match(TRUE, tab$depth == 1)
	while (!tab$is_leaf[at]){
		goes_left = x[1, tab$split_attribute[at]] <= tab$split_value[at]
		at = match(if (goes_left) tab$left[at] else tab$right[at], tab$id)
	}
	tab$id[at]
}

test_that("exposures in two forests: the likelihood without zeros", {
	names_of_table = names(tree_table(counts_fit(num_trees = 1, calculate_oob_error = FALSE)$forests$counts))
	expect_true(all(c("id", "is_leaf", "depth", "split_value") %in% names_of_table))
	clusters = rep(1 : 50, 3)
	for (args in list(list(), list(weights = w_counts), list(clusters = clusters))){
		mod = do.call(counts_fit, c(list(exposure = time_counts, num_trees = 8, nodesize = 10), args)) |> suppressWarnings()
		w = if (is.null(args$weights)) rep(1, n_counts) else args$weights
		expect_equal(mod$rate_oob, direct_rates(mod, X_counts, TRUE, args$clusters, w), tolerance = 1e-8)
		lambda = direct_rates(mod, new_counts, w = w)
		expect_equal(predict(mod, new_counts, type = "rate"), lambda, tolerance = 1e-8)
		theta = predict(mod$forests$zero, data.frame(new_counts, exposure = 1 : 3), type = "prob")[, "zero"]
		expect_equal(predict(mod, new_counts, exposure = 1 : 3), (1 - theta) * mean_above(1 : 3 * lambda), tolerance = 1e-8)
		expect_equal(predict(mod, new_counts, exposure = 2, type = "zero"), predict(mod$forests$zero, data.frame(new_counts, exposure = 2), type = "prob")[, "zero"])
	}
	#if all are 1, nothing changes
	same = counts_fit(exposure = rep(1, n_counts), zero = list(feature_weights = c(1, 1, 1, 0)), nodesize = 10)
	expect_equal(same$forests$counts$y_oob, counts_fit(nodesize = 10)$forests$counts$y_oob)
	expect_equal(predict(same, new_counts, type = "rate"), predict(counts_fit(nodesize = 10), new_counts, type = "rate"), tolerance = 1e-8)
	#the unit of time does not matter for the counts
	hours = counts_fit(exposure = 64 * time_counts, nodesize = 10)
	days = counts_fit(exposure = time_counts, nodesize = 10)
	expect_equal(hours$y_oob, days$y_oob, tolerance = 1e-8)
	expect_equal(64 * hours$rate_oob, days$rate_oob, tolerance = 1e-8)
})

test_that("clusters stay together, also those with zeros", {
	clusters = c("x", "y", "z", "p", "q")[rep(1 : 5, 30)]
	mod = suppressWarnings(counts_fit(clusters = clusters, num_trees = 12))
	forest = mod$forests$counts
	alone = YARF_predict_all_trees(forest, X_counts)
	seen = vapply(samples_in(forest), function(rows) clusters %in% clusters[which(is_positive)[rows]], logical(n_counts))
	above = vapply(seq_len(n_counts), function(i) mean(alone[i, !seen[i, ]]), numeric(1))
	above[is.nan(above)] = NA
	expect_equal(mod$y_oob, (1 - mod$zero_oob) * above)
	expect_identical(as.character(mod$forests$counts$clusters), clusters[is_positive])
})

test_that("out of bag, nothing knows the count of the observation or of its cluster", {
	clusters = rep(1 : 50, 3)
	check = function(changed, own, ...){
		before = suppressWarnings(counts_fit(...))
		after = suppressWarnings(counts_fit(y = replace(y_counts, changed, 40), ...))
		expect_identical(after$y_oob[own], before$y_oob[own])
		expect_identical(after$rate_oob[own], before$rate_oob[own])
		expect_false(identical(after$y_oob[-own], before$y_oob[-own]))
	}
	for (exposure in list(NULL, time_counts)){
		for (i in which(is_positive)[1 : 5]) check(i, i, exposure = exposure)
		for (cluster in 1 : 5) check(which(clusters == cluster & is_positive), which(clusters == cluster), exposure = exposure, clusters = clusters)
		check(which(is_positive)[1], which(is_positive)[1], exposure = exposure, zero_forest = FALSE)
	}
})

test_that("noise is not predicted out of bag", {
	set.seed(5)
	explained = vapply(1 : 6, function(k){
		X = data.frame(matrix(round(runif(1000), 3), 200))
		time = sample(1 : 5, 200, TRUE)
		y = ifelse(runif(200) < 0.4, 0, rpois(200, 2))
		clusters = rep(1 : 50, 4)
		c(two = counts_fit(X, y, num_trees = 100)$deviance_explained_oob, time = counts_fit(X, rpois(200, time), exposure = time, num_trees = 100, zero_forest = FALSE)$deviance_explained_oob,
			clusters = counts_fit(X, rep(rpois(50, 1), 4), clusters = clusters, num_trees = 100)$deviance_explained_oob)
	}, numeric(3))
	expect_true(all(rowMeans(explained) < 0.01))
})

test_that("with small exposures, rates are not too high", {
	set.seed(6)
	time = rep(c(0.2, 1, 3), 200)
	X = data.frame(a = round(runif(600), 3), b = round(runif(600), 3))
	y = rpois(600, 1.5 * time)
	mod = counts_fit(X, y, exposure = time, num_trees = 100, nodesize = 50)
	expect_equal(mean(mod$rate_oob), 1.5, tolerance = 0.1)
	#a count above zero in a fifth of the time is a rate of at least 5. So the rates of the counts above zero are 1.66 on average
	expect_equal(sum(mean_above(1.5 * c(0.2, 1, 3)) * (1 - exp(-1.5 * c(0.2, 1, 3)))) / sum(c(0.2, 1, 3) * (1 - exp(-1.5 * c(0.2, 1, 3)))), 1.66, tolerance = 0.01)
	expect_gt(mean(predict(mod$forests$counts, X)), 1.1 * mean(mod$rate_oob))
})

test_that("settings, missing values, factors, honest trees and formulas", {
	mod = counts_fit(nodesize = 12, zero = list(num_trees = 11, class_weights = "balanced"), counts = list(nodesize = 20, split_rule = "extratrees"))
	expect_identical(mod$forests$zero$y_oob, fit(X_counts, zero_or_not, num_trees = 11, nodesize = 12, class_weights = "balanced")$y_oob)
	expect_identical(mod$forests$counts$y_oob, fit(X_counts[is_positive, ], y_counts[is_positive], num_trees = 30, nodesize = 20, split_rule = "extratrees", seed = 2)$y_oob)
	X = X_counts
	X$a[1 : 30] = NA
	X$f[20 : 50] = NA
	strata = X_counts$f
	for (args in list(list(factors = "ordered"), list(replace = FALSE, sample_fraction = 0.5), list(poisson_bootstrap = TRUE), list(strata = strata, sample_sizes = c(u = 10, v = 8, w = 9)), list(max_leaves = 6), list(max_seconds = 100),
			list(honest = TRUE), list(honest = TRUE, exposure = time_counts), list(split_rule = NULL, counts = list(split_rule = "absolute"), exposure = time_counts), list(fit_until_convergence = TRUE, tolerance = 0.5, num_trees = 40))){
		mod = suppressWarnings(do.call(counts_fit, c(list(X), args)))
		expect_true(is.finite(mod$deviance_oob))
		predicted = predict(mod, X[1 : 60, ], exposure = if (!is.null(args$exposure)) 1)
		expect_true(all(is.finite(predicted) & predicted >= 0))
	}
	#honest: the leaves have the half that did not choose the splits
	mod = counts_fit(honest = TRUE)
	expect_equal(predict(mod, new_counts), (1 - predict(mod$forests$zero, new_counts, type = "prob")[, 1]) * predict(fit(X_counts[is_positive, ], y_counts[is_positive], honest = TRUE, split_rule = "poisson", num_trees = 30, seed = 2), new_counts))
	#formulas
	data = data.frame(X_counts, count = y_counts)
	by_formula = counts_fit(count ~ a + I(b^2) + f, data)
	by_hand = counts_fit(data.frame(a = X_counts$a, b2 = X_counts$b^2, f = X_counts$f))
	expect_identical(by_formula$y_oob, by_hand$y_oob)
	expect_identical(predict(by_formula, new_counts), predict(by_hand, data.frame(a = new_counts$a, b2 = new_counts$b^2, f = new_counts$f)))
	expect_identical(quiet(YARF_counts(count ~ a + I(b^2) + f, data = data, num_trees = 30, seed = 1, verbose = FALSE))$y_oob, by_hand$y_oob)
	#columns in another order, and others
	expect_silent(shuffled <- predict(by_formula, data[1 : 5, 4 : 1]))
	expect_identical(shuffled, predict(by_formula, data[1 : 5, ]))
	#a mean that only rises
	mod = counts_fit(monotone = c(b = 1), zero = list(monotone = c(a = -1, b = 1)), mtry = 2)
	expect_true(all(diff(predict(mod, data.frame(a = 0.5, b = 0 : 50 / 50, f = "u"))) >= -1e-12))
	expect_true(all(diff(predict(counts_fit(monotone = c(b = 1), zero_forest = FALSE, exposure = time_counts, mtry = 2), data.frame(a = 0.5, b = 0 : 50 / 50, f = "u"), exposure = 1)) >= -1e-12))
	#saved and read again
	file = tempfile(fileext = ".rds")
	mod = counts_fit(exposure = time_counts, serialize = TRUE)
	saveRDS(mod, file)
	expect_identical(predict(readRDS(file), new_counts, exposure = 2), predict(mod, new_counts, exposure = 2))
})

#in JavaScript: what the engine does itself
js_cost = js("function nodeCost(node) { const y = node.node_ys(), w = node.weights(); let s = 0, t = 0, c = 0; for (let i = 0; i < y.length; i++) { s += w[i] * y[i]; t += w[i]; } for (let i = 0; i < y.length; i++) c += w[i] * (y[i] - s / t) ** 2; return c; }")
js_leaf = js("function assignYhatToNode(node) { return 1 + Math.max(...node.node_ys()); }")
js_largest = js("function aggregateYhatsIntoOneYhat(y_hats) { return Math.max(...y_hats); }")

test_that("custom functions in JavaScript work in each forest", {
	#squared errors, which are the usual costs without split_rule
	mod = counts_fit(counts = list(cost_single_node_calc_script = js_cost))
	expect_null(mod$forests$counts$split_rule)
	expect_equal(cor(predict(mod, X_counts), predict(counts_fit(counts = list(split_rule = "extratrees", num_random_splits = 100)), X_counts)) > 0.8, TRUE)
	mod = counts_fit(exposure = time_counts, counts = list(cost_single_node_calc_script = js_cost), calculate_oob_error = FALSE)
	expect_equal(sum(mod$forests$counts$y), sum((y_counts / time_counts)[is_positive]))
	#leaves and their aggregation
	mod = counts_fit(counts = list(node_assign_script = js_leaf, aggregation_script = js_largest))
	forest = fit(X_counts[is_positive, ], y_counts[is_positive], num_trees = 30, seed = 2, split_rule = "poisson", node_assign_script = js_leaf)
	above = apply(YARF_predict_all_trees(forest, new_counts), 1, max)
	expect_equal(predict(mod, new_counts), (1 - predict(mod, new_counts, type = "zero")) * above)
	clusters = rep(1 : 30, 5)
	mod = suppressWarnings(counts_fit(counts = list(node_assign_script = js_leaf, aggregation_script = js_largest), clusters = clusters, num_trees = 10))
	alone = YARF_predict_all_trees(mod$forests$counts, X_counts)
	seen = vapply(samples_in(mod$forests$counts), function(rows) clusters %in% clusters[which(is_positive)[rows]], logical(n_counts))
	i = which(!is_positive & !is.na(mod$y_oob))[1 : 10]
	expect_equal(mod$y_oob[i], (1 - mod$zero_oob[i]) * vapply(i, function(k) max(alone[k, !seen[k, ]]), numeric(1)))
	#for both forests, and only for the zeros
	mod = counts_fit(mtry_script = js("function tryVars(node) { return [0, 1]; }"))
	for (forest in mod$forests) for (t in 1 : 3) expect_true(all(na.omit(tree_table(forest, t)$split_attribute) <= 2))
	mod = counts_fit(zero = list(make_node_to_leaf_script = js("function makeNodeIntoLeaf(node) { return node.depth >= 3; }")))
	expect_lte(max(tree_table(mod$forests$zero)$depth), 3)
	expect_gt(max(tree_table(mod$forests$counts)$depth), 3)
	#a single forest: rates
	mod = counts_fit(zero_forest = FALSE, exposure = time_counts, aggregation_script = js_largest)
	forest = fit(X_counts, y_counts / time_counts, weights = time_counts, split_rule = "poisson", num_trees = 30)
	expect_equal(predict(mod, new_counts, exposure = 3), 3 * apply(YARF_predict_all_trees(forest, new_counts), 1, max))
	#the cost of its own forest
	mod = counts_fit(counts = list(oob_cost_calculation_script = js("function oobCost(y_hat, y) { return Math.abs(y_hat - y); }")))
	expect_equal(mod$forests$counts$y_oob_average_cost, mean(abs(mod$forests$counts$y_oob - y_counts[is_positive]), na.rm = TRUE))
	expect_error(counts_fit(counts = list(aggregation_script = js("function aggregateYhatsIntoOneYhat(y_hats) { return [1, 2]; }"))), "one number")
})

test_that("custom functions in C++ work in each forest", {
	skip_if_no_compiler()
	mod = counts_fit(counts = list(cost_single_node_calc_script = sse_cost, node_assign_script = "double assignYhatToNode(Node& node) { return node.node_ys().maxCoeff(); }",
		aggregation_script = "double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { return y_hats.minCoeff(); }"))
	expect_equal(predict(mod, new_counts), (1 - predict(mod, new_counts, type = "zero")) * apply(YARF_predict_all_trees(mod$forests$counts, new_counts), 1, min))
	expect_equal(sort(unique(YARF_predict_all_trees(mod$forests$counts, new_counts)))[1] %in% y_counts, TRUE)
})

test_that("what cannot be is an error, and functions for forests do not take the model", {
	expect_error(counts_fit(y = y_counts + 0.5), "whole numbers")
	expect_error(counts_fit(y = -y_counts), "whole numbers")
	expect_error(counts_fit(y = replace(y_counts, 1, NA)), "not missing")
	expect_error(counts_fit(y = zero_or_not), "whole numbers")
	expect_error(counts_fit(y = y_counts + 1), "No count is 0")
	expect_error(counts_fit(y = rep(0, n_counts)), "above 0")
	for (wrong in list(0 * time_counts, time_counts[-1], replace(time_counts, 1, NA), "a")) expect_error(counts_fit(exposure = wrong), "positive number")
	expect_error(counts_fit(data.frame(X_counts, exposure = 1), exposure = time_counts), "another name")
	expect_error(counts_fit(mtri = 2), "no argument 'mtri'")
	expect_error(counts_fit(counts = list(mtri = 2)), "no argument 'mtri'")
	expect_error(counts_fit(counts = list(2)), "need their names")
	expect_error(counts_fit(zero = list(weights = w_counts)), "whole model")
	expect_error(counts_fit(zero_forest = FALSE, zero = list(mtry = 1)), "single one")
	expect_error(counts_fit(Xy = X_counts), "not supported")
	expect_error(counts_fit(wait = FALSE), "not supported")
	expect_error(counts_fit(use_missing_data = FALSE), "leaves out rows")
	expect_error(counts_fit(allow_missingness_in_y = TRUE), "no effect")
	expect_error(counts_fit(class_weights = "balanced"), "in 'zero'")
	expect_error(counts_fit(bootstrap_indices = same_rows(30)), "two forests")
	expect_error(counts_fit(data = X_counts), "formula")
	expect_error(counts_fit(aggregation_script = js_largest), "share of zeros")
	expect_error(counts_fit(exposure = time_counts, counts = list(node_assign_script = js_leaf)), "'exposure'")
	expect_error(counts_fit(exposure = time_counts, monotone = c(a = 1)), "monotone")
	expect_error(counts_fit(exposure = time_counts, zero = list(monotone = c(a = 1))), NA)
	#observations in the order of time: only a single forest has all of them
	expect_error(counts_fit(oob_gap = 3), "'clusters' made of blocks")
	expect_error(counts_fit(zero = list(oob_gap = 3)), "'clusters' made of blocks")
	in_blocks = (1 : n_counts - 1) %/% 5
	in_time = suppressWarnings(counts_fit(zero_forest = FALSE, clusters = in_blocks, oob_gap = 4))
	expect_identical(in_time$y_oob, suppressWarnings(fit(X_counts, y_counts, num_trees = 30, split_rule = "poisson", clusters = in_blocks, oob_gap = 4))$y_oob)
	mod = counts_fit(exposure = time_counts)
	expect_error(predict(mod, new_counts), "'exposure'")
	expect_error(predict(mod, new_counts, exposure = 1 : 2), "each of the 3 rows")
	expect_error(predict(mod, new_counts[1 : 2], exposure = 1), "lacks features of the training data: f")
	expect_error(predict(mod, new_counts, exposure = 1, interval = "oob"), "does not know the argument(s) 'interval'", fixed = TRUE)
	expect_error(predict(mod, new_counts, "response", 1, 2), "without a name")
	expect_error(predict(counts_fit(), new_counts, exposure = 1), "without an 'exposure'")
	of_forests = Filter(function(name) identical(names(formals(getExportedValue("YARF", name)))[1], "yarf_mod"), getNamespaceExports("YARF"))
	expect_gt(length(of_forests), 20)
	for (name in of_forests) expect_error(quiet(getExportedValue("YARF", name)(mod)), "no model of YARF()", fixed = TRUE, info = name)
})
