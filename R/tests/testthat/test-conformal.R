#n x trees: which observations are out of bag? With clusters: is the whole cluster?
out_of_bag = function(mod, clusters = NULL){
	used = sapply(mod$bootstrap_indices, function(rows) seq_len(mod$n) %in% rows)
	if (!is.null(clusters)) used = apply(used, 2, function(u) clusters %in% clusters[u])
	!used
}
#the smallest value up to which the weights, which add up to less than 1, reach the level
limit = function(values, weights, level){
	o = order(values)
	reached = which(cumsum(weights[o]) >= level - 1e-9)
	if (length(reached) == 0) Inf else values[o][reached[1]]
}
#each observation has the same weight, or each cluster. The new one, or its cluster, has the rest
weights_of = function(n, clusters = NULL){
	if (is.null(clusters)) return(rep(1 / (n + 1), n))
	as.vector(1 / table(clusters)[as.character(clusters)]) / (length(unique(clusters)) + 1)
}
#algorithm 2 of Kim, Xu and Barber (2020), step by step
direct_intervals = function(mod, X, y, new, level, clusters = NULL, aggregate = mean){
	oob = out_of_bag(mod, clusters)
	of_train = YARF_predict_all_trees(mod, X)
	of_new = YARF_predict_all_trees(mod, new)
	n = length(y)
	limits = sapply(1 : n, function(i){
		if (!any(oob[i, ])) return(rbind(rep(Inf, nrow(new)), Inf))
		error = abs(y[i] - aggregate(of_train[i, oob[i, ]]))
		without = apply(of_new[, oob[i, ], drop = FALSE], 1, aggregate)
		rbind(error - without, without + error)
	}, simplify = "array")
	limits = array(limits, c(2, nrow(new), n))
	w = weights_of(n, clusters)
	cbind(fit = predict(mod, new), lwr = -apply(limits[1, , , drop = FALSE], 2, limit, w, level), upr = apply(limits[2, , , drop = FALSE], 2, limit, w, level))
}
#rows x trees x classes: the shares in the leaves
shares_of = function(mod, X, y, weights = rep(1, length(y))){
	ids = YARF:::cpp_forest_node_ids(YARF:::forest_pointer(mod), YARF:::prepare_new_data(mod, X), FALSE, 1L)
	sapply(levels(y), function(class) sapply(1 : ncol(ids), function(t) sapply(ids[, t], function(id){
		rows = node_rows(mod, t, id)
		sum(weights[rows] * (y[rows] == class)) / sum(weights[rows])
	})), simplify = "array")
}
#the total probability of the classes that are more probable
score = function(p, k) sum(p[p > p[k] + 1e-10])
direct_sets = function(mod, X, y, new, level, clusters = NULL, weights = rep(1, length(y))){
	oob = out_of_bag(mod, clusters)
	of_train = shares_of(mod, X, y, weights)
	of_new = shares_of(mod, new, y, weights)
	w = weights_of(length(y), clusters)
	K = nlevels(y)
	against = matrix(0, nrow(new), K)
	for (i in which(rowSums(oob) > 0)){
		own = score(apply(of_train[i, oob[i, ], , drop = FALSE], 3, mean), as.integer(y[i]))
		for (r in 1 : nrow(new)){
			p = apply(of_new[r, oob[i, ], , drop = FALSE], 3, mean)
			for (k in 1 : K) against[r, k] = against[r, k] + w[i] * (score(p, k) > own + 1e-10)
		}
	}
	structure(against < level - 1e-9, dimnames = list(NULL, levels(y)))
}
conformal = function(mod, new, ...) predict(mod, new, interval = "conformal", ...)
#the same with one and with several cores, and equal to the direct calculation
expect_intervals = function(mod, X, y, new, level = 0.9, ...){
	found = suppressWarnings(conformal(mod, new, level = level))
	expect_identical(suppressWarnings(with_cores(3, conformal(mod, new, level = level))), found)
	expect_equal(found, direct_intervals(mod, X, y, new, level, ...))
	expect_true(all(found[, "lwr"] <= found[, "upr"]))
	invisible(found)
}
expect_sets = function(mod, X, y, new, level = 0.9, ...){
	found = suppressWarnings(conformal(mod, new, level = level))
	expect_identical(suppressWarnings(with_cores(3, conformal(mod, new, level = level))), found)
	expect_identical(found, direct_sets(mod, X, y, new, level, ...))
	expect_true(all(rowSums(found) > 0))
	invisible(found)
}
new = X_miss[c(5, 25, 60 : 72), ]
new$b = rev(new$b)
clusters = rep(c(1 : 30, 1 : 20, rep(31, 5), 32 : 50, 32 : 50, 32 : 50, 32 : 50), length.out = n)

test_that("intervals are those of a direct calculation", {
	mod = fit(X_miss, y_reg, num_trees = 60)
	for (level in c(0.5, 0.8, 0.95)) expect_intervals(mod, X_miss, y_reg, new, level)
	expect_identical(conformal(mod, new), conformal(mod, new, level = 0.95))
	expect_identical(conformal(mod, new)[, "fit"], predict(mod, new))
	expect_identical(conformal(mod, new[3, ]), conformal(mod, new)[3, , drop = FALSE])
	#more rows than are computed together, and rows of the training data: these are predicted like new ones, by the trees without each of the others
	expect_intervals(mod, X_miss, y_reg, X_miss[1 : 70, ])
	#factors
	X = data.frame(X_miss, f = factor(c("u", "v", "w"))[1 + X_reg$c %% 3])
	expect_intervals(fit(X, y_reg, num_trees = 60), X, y_reg, X[c(3, 30, 77), ])
	expect_intervals(fit(X, y_reg, num_trees = 60, factors = "ordered"), X, y_reg, X[c(3, 30, 77), ])
})

test_that("the limits of a constant prediction are the ranks of the paper", {
	#no split: with samples of one observation, each tree predicts its response
	y = c(3, 8, 1, 9, 5, 2, 7, 4, 6)
	X = data.frame(x = 1 : 9)
	samples = rep(as.list(1 : 9), 2)
	mod = fit(X, y, num_trees = 18, bootstrap_indices = samples)
	without = (sum(y) - y) / 8
	errors = abs(y - without)
	found = conformal(mod, X[1 : 2, , drop = FALSE], level = 0.8)
	expect_equal(found[, "upr"], rep(sort(without + errors)[8], 2)) #0.8 x 10
	expect_equal(found[, "lwr"], rep(sort(without - errors)[2], 2))
	#0.9 x 10 is the last rank, and above it there is none
	expect_equal(conformal(mod, X[1, , drop = FALSE], level = 0.9)[, c("lwr", "upr")], c(lwr = min(without - errors), upr = max(without + errors)))
	expect_warning(found <- conformal(mod, X, level = 0.91), "9 observations, which is not enough for the level 0.91: all limits are infinite")
	expect_true(all(found[, "lwr"] == -Inf & found[, "upr"] == Inf & found[, "fit"] == 5))
	for (size in c(18, 19)){
		small = fit(X_reg[1 : size, ], y_reg[1 : size], num_trees = 200)
		expect_equal(suppressWarnings(all(is.finite(conformal(small, X_reg)))), size == 19)
	}
})

test_that("intervals follow the scale of the responses, and are wider for a higher level", {
	mod = fit(X_reg, y_reg, num_trees = 60)
	found = conformal(mod, new)
	expect_equal(conformal(fit(X_reg, 4 * y_reg + 1024, num_trees = 60), new), 4 * found + 1024)
	higher = conformal(mod, new, level = 0.99)
	expect_true(all(higher[, "lwr"] <= found[, "lwr"] & higher[, "upr"] >= found[, "upr"]))
	#mirrored, up to the rounding of ties between splits
	mirrored = conformal(fit(X_reg, -y_reg, num_trees = 60), new)
	expect_equal(mirrored[, "upr"], -found[, "lwr"])
})

test_that("all ways to draw samples and to grow trees", {
	skip_on_cran()
	samples = replicate(60, sample(n, 80, TRUE), simplify = FALSE)
	settings = list(list(replace = FALSE), list(sample_fraction = 0.4), list(poisson_bootstrap = TRUE), list(strata = X_reg$c), list(strata = X_reg$c, sample_sizes = c(10, 20, 30, 10)), list(bootstrap_indices = samples),
		list(weights = rep(c(0, 1, 2.5), 50)), list(split_rule = "absolute", min_leaf_size = 5), list(split_rule = "extratrees"), list(monotone = c(a = 1)), list(max_seconds = 1000), list(max_leaves = 5))
	for (setting in settings){
		mod = do.call(fit, c(list(X_reg, y_reg, num_trees = 60), setting))
		expect_intervals(mod, X_reg, y_reg, new)
	}
	settings = c(settings[c(1 : 6, 9, 11)], list(list(strata = NULL, sample_sizes = "balanced"), list(class_weights = "balanced"), list(split_rule = "entropy")))
	for (setting in settings){
		mod = do.call(fit, c(list(X_reg, y_cls, num_trees = 60, nodesize = 10), setting))
		expect_sets(mod, X_reg, y_cls, new)
	}
	#those of a model that stops early
	converged = quiet(YARF_wait(fit(X_reg, y_reg, num_trees = 5000, fit_until_convergence = TRUE, tolerance = 0.01)))
	expect_true(all(is.finite(conformal(converged, new))))
	#trimmed, shrunk, pruned
	mod = fit(X_reg, y_reg, num_trees = 60)
	expect_intervals(YARF_shrink(prune_YARF_model(mod, prune = "alpha", alpha = 0.5), 10), X_reg, y_reg, new)
	mod = prune_YARF_model(fit(X_reg, y_reg, num_trees = 60), js("function pruneIf(node) { return node.nodeSize() < 20; }"))
	expect_intervals(mod, X_reg, y_reg, new)
})

test_that("added and merged trees, copies and files", {
	for (y in list(y_reg, y_cls)){
		mod = fit(X_miss, y, num_trees = 60)
		more = quiet(YARF_add_trees(mod, 40))
		expect_identical(conformal(more, new), conformal(fit(X_miss, y, num_trees = 100), new))
		other = fit(X_miss, y, num_trees = 40, seed = 2)
		merged = quiet(YARF_merge(mod, other))
		merged$bootstrap_indices = c(mod$bootstrap_indices, other$bootstrap_indices)
		if (is.factor(y)) expect_sets(merged, X_miss, y, new) else expect_intervals(merged, X_miss, y, new)
		expect_identical(conformal(round_trip(merged), new), conformal(merged, new))
		expect_identical(conformal(quiet(yarf_duplicate(mod)), new), conformal(mod, new))
	}
	mod = fit(X_reg, y_reg, num_trees = 60, clusters = clusters)
	expect_identical(conformal(round_trip(mod), new), conformal(mod, new))
})

test_that("clusters are left out as a whole and count the same", {
	mod = fit(X_reg, y_reg, num_trees = 60, clusters = clusters)
	expect_intervals(mod, X_reg, y_reg, new, clusters = clusters)
	mod = fit(X_reg, y_cls, num_trees = 60, nodesize = 10, clusters = clusters)
	expect_sets(mod, X_reg, y_cls, new, clusters = clusters)
	#clusters of one observation are the same as none
	samples = fit(X_reg, y_reg, num_trees = 60)$bootstrap_indices
	for (y in list(y_reg, y_cls)){
		expect_identical(conformal(fit(X_reg, y, num_trees = 60, bootstrap_indices = samples, clusters = n : 1), new), conformal(fit(X_reg, y, num_trees = 60, bootstrap_indices = samples), new))
	}
	#it is the number of clusters that must be large enough
	mod = fit(X_reg, y_reg, num_trees = 200, clusters = rep(1 : 15, 10))
	expect_warning(found <- conformal(mod, new), "15 clusters, which is not enough for the level 0.95")
	expect_true(all(is.infinite(found[, "lwr"])))
	expect_true(all(is.finite(conformal(mod, new, level = 0.9))))
})

test_that("observations that no tree is without can have any error", {
	samples = replicate(60, sample(n, 80, TRUE), simplify = FALSE)
	always = lapply(samples, function(s) c(s, 1 : 5))
	mod = fit(X_reg, y_reg, num_trees = 60, bootstrap_indices = always)
	expect_warning(found <- conformal(mod, new), "5 of 150 observations have no out-of-bag prediction.*wider than they need be.*YARF_add_trees")
	expect_true(all(is.finite(found)))
	expect_intervals(mod, X_reg, y_reg, new)
	expect_warning(found <- conformal(mod, new, level = 0.97), "all limits are infinite")
	expect_true(all(is.infinite(found[, c("lwr", "upr")])))
	mod = fit(X_reg, y_cls, num_trees = 60, bootstrap_indices = always)
	expect_warning(conformal(mod, new), "5 of 150 observations have no")
	expect_sets(mod, X_reg, y_cls, new)
	#one tree has most observations
	expect_warning(found <- conformal(fit(X_reg, y_reg, num_trees = 1), new), "all limits are infinite")
	expect_warning(found <- conformal(fit(X_reg, y_cls, num_trees = 1), new), "all classes are in all sets")
	expect_true(all(found))
	#all trees have all
	expect_error(conformal(fit(X_reg, y_reg, bootstrap_indices = same_rows(20)), new), "all trees have all observations")
	expect_error(conformal(quiet(YARFCART(X_reg, y_cls, verbose = FALSE)), new), "all trees have all observations")
})

test_that("sets are those of a direct calculation", {
	mod = fit(X_miss, y_cls, num_trees = 60, nodesize = 10)
	for (level in c(0.5, 0.8, 0.95)) found = expect_sets(mod, X_miss, y_cls, new, level)
	expect_identical(found, conformal(mod, new))
	expect_identical(dimnames(found), list(NULL, levels(y_cls)))
	expect_type(found, "logical")
	expect_sets(mod, X_miss, y_cls, X_miss[1 : 70, ])
	#small leaves, with many equal probabilities, and two classes
	expect_sets(fit(X_miss, y_cls, num_trees = 60), X_miss, y_cls, new)
	expect_sets(fit(X_miss, factor(y_reg > 1), num_trees = 60), X_miss, factor(y_reg > 1), new)
	weights = rep(c(0.5, 1, 2.5), 50)
	expect_sets(fit(X_miss, y_cls, num_trees = 60, nodesize = 10, weights = weights), X_miss, y_cls, new, weights = weights)
	#larger for a higher level
	expect_true(all(conformal(mod, X_miss, level = 0.99) >= conformal(mod, X_miss, level = 0.8)))
	expect_warning(found <- conformal(fit(X_reg[1 : 12, ], droplevels(y_cls[1 : 12]), num_trees = 100), new), "12 observations, which is not enough")
	expect_true(all(found))
})

test_that("a custom aggregation is asked for the trees without each observation", {
	skip_if_no_compiler()
	mod = fit(X_reg, y_reg, num_trees = 40, aggregation_script = "double aggregateYhatsIntoOneYhat(const VectorXd& y_hats, const Forest& yarf) { return median(y_hats); }")
	expect_intervals(mod, X_reg, y_reg, new, aggregate = stats::median)
})

test_that("custom functions", {
	#the mean by hand
	average = js("function aggregateYhatsIntoOneYhat(yHats, query) { let sum = 0; for (const y of yHats) sum += y; return sum / yHats.length; }")
	expect_equal(conformal(fit(X_reg, y_reg, num_trees = 40, aggregation_script = average), new), conformal(fit(X_reg, y_reg, num_trees = 40), new))
	two = js("function assignYhatToNode(node) { return [1, 2]; }")
	expect_error(conformal(suppressMessages(fit(X_reg, y_reg, num_trees = 40, node_assign_script = two)), new), "several numbers")
	two = js("function aggregateYhatsIntoOneYhat(yHats, query) { return [1, 2]; }")
	expect_error(conformal(fit(X_reg, y_reg, num_trees = 40, aggregation_script = two), new), "several numbers")
	#the sets come from the probabilities
	first = js("function aggregateYhatsIntoOneYhat(yHats, query) { return 1; }")
	expect_warning(found <- conformal(fit(X_reg, y_cls, num_trees = 60, aggregation_script = first), new), "do not use your aggregation_script")
	expect_identical(found, conformal(fit(X_reg, y_cls, num_trees = 60), new))
	expect_error(conformal(fit(X_reg, y_reg, num_trees = 40, prepare_tree_script = js("function prepareTree(tree) { }")), new), "prepare_tree_script")
	expect_error(conformal(fit(X_reg, y_reg, num_trees = 40, mtry = 2, feature_penalty = 0.5), new), "feature_penalty")
})

test_that("arguments that do not go together are errors", {
	mod = fit(X_reg, y_reg, num_trees = 60)
	expect_identical(predict(mod, new, interval = "none"), predict(mod, new))
	expect_error(predict(mod, new, level = 0.9), "'level' has no effect")
	expect_error(predict(mod, new, interval = "jackknife"), "interval")
	for (level in list(0, 1, 95, NA_real_, "0.9", c(0.8, 0.9))) expect_error(conformal(mod, new, level = level), "level")
	expect_error(conformal(mod, new, level = 0.4), "at least 0.5")
	for (type in c("prob", "shap", "mdi_plus")) expect_error(conformal(mod, new, type = type), "only for type")
	expect_error(conformal(mod, new, se = TRUE), "do not go together")
	calibrated = YARF_calibrate(fit(X_reg, y_cls, num_trees = 60, nodesize = 10))
	expect_warning(found <- conformal(calibrated, new), "before their correction")
	expect_identical(found, conformal(fit(X_reg, y_cls, num_trees = 60, nodesize = 10), new))
	expect_error(conformal(mod, X_reg[0, ]), "No rows")
	slow = fit(X_reg, y_reg, num_trees = 100000, wait = FALSE)
	expect_error(conformal(slow, new), "while the forest is being built")
	quiet(YARF_stop(slow))
	#rows with missing values are left out, as for predictions
	strict = fit(X_reg, y_reg, num_trees = 60, use_missing_data = FALSE)
	expect_equal(nrow(quiet(conformal(strict, new))), sum(stats::complete.cases(new)))
})

test_that("intervals and sets have new responses as often as they should", {
	skip_on_cran()
	set.seed(1)
	covered = replicate(20, {
		X = data.frame(a = runif(400), b = runif(400))
		y = 4 * X$a + stats::rt(400, 3)
		class = cut(y, c(-Inf, 1, 3, Inf))
		train = 1 : 100
		intervals = conformal(fit(X[train, ], y[train], num_trees = 100), X[-train, ], level = 0.9)
		sets = conformal(fit(X[train, ], class[train], num_trees = 100), X[-train, ], level = 0.9)
		c(mean(y[-train] >= intervals[, "lwr"] & y[-train] <= intervals[, "upr"]), mean(sets[cbind(1 : 300, as.integer(class[-train]))]))
	})
	#their standard errors are below 0.01
	expect_true(all(rowMeans(covered) > 0.87 & rowMeans(covered) < 0.95))
})
