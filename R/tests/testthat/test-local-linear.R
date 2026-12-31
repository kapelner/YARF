local_fit = function(..., features = NULL, stepwise = FALSE, penalty = "oob", num_trees = 60) YARF_local_linear(fit(..., num_trees = num_trees), features, stepwise, penalty)

#the weights of the training observations for new rows, as a matrix, by a custom aggregation in a copy. (query.weights() leaves out the weights of the observations.)
weights_for = function(forest, new){
	copy = quiet(yarf_duplicate(forest))
	YARF_set_aggregation_method(copy, js("function aggregateYhatsIntoOneYhat(y_hats, query, yarf) {
		const sums = new Array(yarf.data.n).fill(0);
		for (const leaf of query.leaves) {
			const rows = leaf.indices(), w = leaf.weights();
			let total = 0;
			for (const v of w) total += v;
			for (let l = 0; l < rows.length; l++) sums[rows[l]] += total > 0 ? w[l] / total : 1 / rows.length;
		}
		return sums;
	}"))
	unname(predict(copy, new))
}
#the regression for one row x, by its normal equations with an intercept (equation 5 of the paper). M: the features of the training data
direct_local = function(alpha, M, y, x, penalty, w = rep(1, length(y))){
	center = apply(M, 2, function(m) sum((w * m)[!is.na(m)]) / sum(w[!is.na(m)]))
	scale = sapply(seq_len(ncol(M)), function(j) sqrt(sum((w * (M[, j] - center[j])^2)[!is.na(M[, j])]) / sum(w[!is.na(M[, j])])))
	use = alpha > 0 & !is.na(y)
	alpha = alpha[use] / sum(alpha[use])
	M = M[use, , drop = FALSE]
	y = y[use]
	for (j in seq_len(ncol(M))){
		known = !is.na(M[, j])
		mean = if (any(known)) sum((alpha * M[, j])[known]) / sum(alpha[known]) else 0
		M[!known, j] = mean
		if (is.na(x[j])) x[j] = mean
	}
	D = cbind(1, sweep(M, 2, x))
	keep = c(TRUE, scale > 1e-9)
	b = rep(0, ncol(D))
	b[keep] = solve((crossprod(D, alpha * D) + diag(c(0, penalty * scale^2)))[keep, keep], crossprod(D, alpha * y)[keep])
	b
}
expect_local = function(X, y, penalty, new = X[1 : 20, ], features = NULL, ...){
	mod = local_fit(X, y, penalty = penalty, features = features, ...)
	numeric = names(X)[!vapply(X, is.factor, TRUE)]
	expect_identical(mod$features, if (is.null(features)) numeric else intersect(names(X), features))
	M = as.matrix(X[mod$features])
	w = if (length(mod$weights) == 0) rep(1, length(y)) else mod$weights
	of_rows = function(alphas, N) t(sapply(seq_len(nrow(N)), function(i) direct_local(alphas[i, ], M, y, N[i, ], penalty, w)))
	found = of_rows(weights_for(mod$forest, new), as.matrix(new[mod$features]))
	expect_equal(predict(mod, new), found[, 1])
	expect_equal(unname(predict(mod, new, type = "slopes")), unname(found[, -1, drop = FALSE]))
	expect_identical(predict(mod, new, type = "forest"), predict(mod$forest, new))
	#RF-GAP are the weights out of bag
	P = YARF_proximity(mod$forest, type = "gap")
	seen = !is.na(rowSums(P)) & rowSums(P) > 0
	oob = rep(NA_real_, length(y))
	oob[seen] = of_rows(P[seen, ], M[seen, , drop = FALSE])[, 1]
	expect_equal(mod$y_oob, oob)
	known = !is.na(y) & seen
	expect_equal(mod$rmse_oob, sqrt(weighted.mean((y - oob)[known]^2, w[known])))
	expect_equal(mod$mae_oob, weighted.mean(abs(y - oob)[known], w[known]))
	expect_equal(mod$pseudo_rsq_oob, 1 - mod$rmse_oob^2 / weighted.mean((y[known] - weighted.mean(y[known], w[known]))^2, w[known]))
	expect_equal(mod$residuals, y - mod$y_oob)
	invisible(mod)
}
X_all = data.frame(X_miss, constant = 0.1, twice = 2 * X_reg$b, f = factor(c("u", "v", "w"))[1 + X_reg$c %% 3])
some_weights = rep(c(0, 1, 2.5), 50)
some_clusters = c(rep(1 : 20, 5), rep(21, 40), 22 : 31)

test_that("predictions, slopes and out-of-bag predictions are those of a direct calculation", {
	for (penalty in c(0.001, 1)) expect_local(X_reg, y_reg, penalty)
	mod = expect_local(X_all, y_reg, 0.05)
	expect_identical(mod$features, c("a", "b", "c", "constant", "twice"))
	slopes = predict(mod, X_all[1 : 10, ], type = "slopes")
	expect_identical(unname(slopes[, "constant"]), rep(0, 10))
	expect_equal(slopes[, "b"], 2 * slopes[, "twice"])
	expect_local(X_all, y_reg, 0.05, features = c("twice", "a"))
	expect_local(X_all, y_reg, 0.05, new = data.frame(a = c(NA, 3, NA), b = c(0.5, 2, NA), c = c(1, 9, NA), constant = 0.1, twice = 1, f = factor("u")))
	#a value of a feature that was constant has no slope
	expect_local(X_all, y_reg, 0.05, new = data.frame(X_all[1 : 3, 1 : 3], constant = 7, X_all[1 : 3, 5 : 6]))
	expect_local(X_all, y_reg, 0.05, weights = some_weights)
	expect_local(X_all, y_reg, 0.05, clusters = some_clusters)
	expect_local(X_all, y_reg, 0.05, weights = some_weights, clusters = some_clusters)
	#all that decides how the trees grow
	expect_local(X_reg, y_reg, 0.05, honest = TRUE, nodesize = 3)
	expect_local(X_reg, y_reg, 0.05, honest = TRUE, clusters = some_clusters, weights = some_weights)
	expect_local(X_reg, y_reg, 0.05, replace = FALSE, sample_fraction = 0.5)
	expect_local(X_reg, y_reg, 0.05, split_rule = "extratrees", max_leaves = 6)
	expect_local(X_reg, y_reg, 0.05, poisson_bootstrap = TRUE)
	expect_local(X_split, y_count, 0.05, split_rule = "poisson")
	expect_local(X_split, y_reg, 0.05, factors = "ordered", split_rule = "rank")
	expect_local(X_reg, y_reg, 0.05, strata = some_clusters)
	expect_local(X_reg, y_reg, 0.05, bootstrap_indices = rep(list(1 : 100, 51 : 150), 10), num_trees = 20)
})

test_that("missing responses do not count", {
	y = y_reg
	y[c(3, 50, 120)] = NA
	known_mean = js("function assignYhatToNode(node) { const y = node.node_ys().filter(v => !isNaN(v)); return y.length === 0 ? 0 : y.reduce((a, b) => a + b, 0) / y.length; }")
	known_cost = js("function nodeCost(node) { const y = node.node_ys().filter(v => !isNaN(v)), m = y.reduce((a, b) => a + b, 0) / y.length; let s = 0; for (const v of y) s += (v - m) * (v - m); return s; }")
	forest = fit(X_reg, y, num_trees = 50, allow_missingness_in_y = TRUE, node_assign_script = known_mean, cost_single_node_calc_script = known_cost, nodesize = 10)
	expect_warning(mod <- YARF_local_linear(forest, penalty = 0.05), "node_assign_script")
	expect_false(anyNA(mod$y_oob))
	expect_identical(which(is.na(mod$residuals)), c(3L, 50L, 120L))
	expect_lt(mod$rmse_oob, forest$rmse_oob)
})

test_that("without slopes it is the forest", {
	for (arguments in list(list(), list(weights = some_weights), list(honest = TRUE))){
		forest = do.call(fit, c(list(X_reg, y_reg, num_trees = 60), arguments))
		mod = YARF_local_linear(forest, penalty = Inf)
		expect_equal(predict(mod, X_reg), predict(forest, X_reg))
		expect_equal(mod$y_oob, forest$y_oob)
		expect_equal(mod$rmse_oob, forest$rmse_oob)
		expect_equal(mod$rmse_forest_oob, forest$rmse_oob)
		expect_equal(mod$pseudo_rsq_oob, forest$pseudo_rsq_oob)
		expect_true(all(predict(mod, X_reg, type = "slopes") == 0))
	}
	expect_output(print(mod), "no slopes")
})

test_that("a line is found again, also outside of the data, and the units do not matter", {
	set.seed(4)
	X = data.frame(a = round(runif(200), 3), b = round(runif(200), 3))
	y = 5 * X$a - 2 * X$b
	mod = local_fit(X, y, penalty = 1e-8)
	new = data.frame(a = c(0.5, 2), b = c(0, 0.5))
	expect_equal(predict(mod, new), c(2.5, 9), tolerance = 1e-4)
	expect_equal(unname(predict(mod, new, type = "slopes")), cbind(c(5, 5), c(-2, -2)), tolerance = 1e-4)
	expect_lt(mod$rmse_oob, 1e-3)
	other = local_fit(data.frame(a = 1024 * X$a - 5, b = X$b / 64), y, penalty = 0.1)
	mod = local_fit(X, y, penalty = 0.1)
	expect_equal(other$y_oob, mod$y_oob)
	expect_equal(predict(other, data.frame(a = 1024 * new$a - 5, b = new$b / 64)), predict(mod, new))
})

halves = function(errors, order){
	first = seq_len(nrow(errors)) %in% order[seq_len(nrow(errors) / 2)]
	means = rbind(colMeans(errors[first, ]), colMeans(errors[!first, ]))
	max(0, (means[2, which.min(means[1, ])] + means[1, which.min(means[2, ])]) / 2 - mean(means[, which.min(colMeans(errors))]))
}

test_that("the penalty is that with the lowest out-of-bag error", {
	forest = fit(X_all, y_reg, num_trees = 60)
	mod = YARF_local_linear(forest)
	expect_identical(mod$penalties$penalty, c(Inf, 2^seq(4, -10, -2)))
	given = lapply(mod$penalties$penalty, function(penalty) YARF_local_linear(forest, penalty = penalty))
	expect_equal(vapply(given, `[[`, 1, "rmse_oob"), mod$penalties$error)
	at = which.min(mod$penalties$error)
	expect_identical(mod$penalty, mod$penalties$penalty[at])
	expect_identical(mod$y_oob, given[[at]]$y_oob)
	errors = sapply(given, function(m) m$residuals^2)
	expect_equal(mod$rmse_oob_corrected, sqrt(mod$rmse_oob^2 + halves(errors, forest$validation_test_indices)))
	expect_null(given[[1]]$rmse_oob_corrected)
	expect_null(given[[1]]$penalties)
	expect_output(print(mod), "corrected for the choice")
	expect_output(print(mod), "RMSE without slopes")
	expect_output(print(given[[3]]), "as given")
	#a slope gets a small penalty, and noise a large one
	set.seed(2)
	X = as.data.frame(matrix(round(runif(200 * 5), 3), 200))
	noise = round(rnorm(200), 3)
	smooth = local_fit(X, 10 * X$V1 + noise)
	expect_lt(smooth$penalty, 0.1)
	expect_lt(smooth$rmse_oob, 0.95 * smooth$rmse_forest_oob)
	expect_gt(local_fit(X, noise)$penalty, 0.1)
})

test_that("forward selection is that by lm() and BIC, without the fold of the observation", {
	set.seed(3)
	X = as.data.frame(matrix(round(rnorm(120 * 8), 2), 120))
	y = X$V2 + 0.5 * X$V5 + 0.3 * X$V7 + round(rnorm(120), 2)
	direct = function(rows, w = rep(1, 120), units = length(rows)){
		chosen = integer()
		rss = function(which) sum(w[rows] * stats::lm.wfit(cbind(1, as.matrix(X[rows, which, drop = FALSE])), y[rows], w[rows])$residuals^2)
		repeat {
			left = setdiff(1 : 8, chosen)
			if (length(left) == 0) return(sort(chosen))
			errors = vapply(left, function(j) rss(c(chosen, j)), 1)
			if (units * log(rss(chosen) / min(errors)) <= log(units)) return(sort(chosen))
			chosen = c(chosen, left[which.min(errors)])
		}
	}
	w = rep(c(1, 2, 0.5), 40)
	clusters = rep(1 : 40, each = 3)
	for (arguments in list(list(), list(weights = w), list(clusters = clusters))){
		forest = do.call(fit, c(list(X, y, num_trees = 60), arguments))
		mod = YARF_local_linear(forest, stepwise = TRUE, penalty = 0.1)
		of_rows = function(rows) direct(rows, if (is.null(arguments$weights)) rep(1, 120) else w, if (is.null(arguments$clusters)) length(rows) else length(unique(clusters[rows])))
		expect_identical(mod$features, names(X)[of_rows(1 : 120)])
		folds = split(forest$validation_test_indices, rep(1 : 5, each = 24))
		for (rows in folds){
			features = names(X)[of_rows(setdiff(1 : 120, rows))]
			expect_equal(mod$y_oob[rows], YARF_local_linear(forest, features, penalty = 0.1)$y_oob[rows])
		}
		expect_equal(predict(mod, X), predict(YARF_local_linear(forest, mod$features, penalty = 0.1), X))
	}
	expect_output(print(mod), "forward selection")
	#only among those that are named; none may be left, and then there are no slopes
	expect_identical(YARF_local_linear(forest, c("V1", "V2"), stepwise = TRUE)$features, "V2")
	none = YARF_local_linear(fit(X, round(rnorm(120), 1), num_trees = 60), c("V1", "V3"), stepwise = TRUE)
	expect_identical(none$features, character())
	expect_equal(predict(none, X), predict(none$forest, X))
	expect_identical(dim(predict(none, X, type = "slopes")), c(120L, 0L))
	#missing values, constant columns and copies
	expect_false("constant" %in% YARF_local_linear(fit(X_all, y_reg), stepwise = TRUE)$features)
	expect_identical(sum(c("b", "twice") %in% YARF_local_linear(fit(X_all, y_reg), stepwise = TRUE)$features), 1L)
})

test_that("the out-of-bag error does not know the observations", {
	skip_on_cran()
	#pure noise with many columns
	r_squared = vapply(1 : 30, function(seed){
		set.seed(seed)
		X = as.data.frame(matrix(rnorm(40 * 25), 40))
		forest = fit(X, rnorm(40), num_trees = 100, seed = seed)
		c(YARF_local_linear(forest, penalty = 0.01)$pseudo_rsq_oob, YARF_local_linear(forest)$pseudo_rsq_oob, YARF_local_linear(forest, stepwise = TRUE, penalty = 0.01)$pseudo_rsq_oob, YARF_local_linear(forest, stepwise = TRUE)$pseudo_rsq_oob)
	}, numeric(4))
	expect_true(all(rowMeans(r_squared) < 0))
	#clusters that share their noise and their features: without `clusters` the noise is found again
	r_squared = vapply(1 : 10, function(seed){
		set.seed(seed)
		clusters = rep(1 : 20, 5)
		X = as.data.frame(matrix(rnorm(20 * 10), 20))[clusters, ]
		y = rnorm(20)[clusters] + rnorm(100, sd = 0.1)
		of = function(...) local_fit(X, y, stepwise = TRUE, seed = seed, ...)$pseudo_rsq_oob
		c(of(clusters = clusters), of())
	}, numeric(2))
	expect_lt(mean(r_squared[1, ]), 0)
	expect_gt(mean(r_squared[2, ]), 0.5)
})

test_that("intervals come from the out-of-bag errors", {
	new = X_all[1 : 30, ]
	for (w in list(NULL, some_weights)){
		mod = local_fit(X_all, y_reg, penalty = 0.05, weights = w)
		weights = if (is.null(w)) rep(1, n) else w
		quantile_at = function(g) min(mod$residuals[vapply(mod$residuals, function(d) sum(weights[mod$residuals <= d]) / sum(weights) >= g - 1e-9, TRUE) & weights > 0])
		at = predict(mod, new)
		expect_equal(predict(mod, new, interval = "oob", level = 0.9), cbind(fit = at, lwr = at + quantile_at(0.05), upr = at + quantile_at(0.95)))
	}
	expect_warning(predict(mod, new, interval = "oob", level = 0.999), "too narrow")
	expect_warning(predict(local_fit(X_all, y_reg, penalty = 1, clusters = some_clusters), new, interval = "oob"), "31 clusters")
	few = local_fit(X_all, y_reg, penalty = 1, num_trees = 3)
	expect_gt(few$num_oob_obs_missing, 0)
	expect_output(print(few), "missing")
	expect_warning(predict(few, new, interval = "oob", level = 0.8), "no out-of-bag prediction")
	expect_error(predict(mod, new, level = 0.9), "no effect")
	expect_error(predict(mod, new, interval = "conformal"), "oob")
	expect_error(predict(mod, new, interval = "oob", type = "slopes"), "response")
	expect_error(predict(mod, new, interval = "oob", level = 1), "below 1")
})

test_that("formulas, columns in another order, ordered factors, many threads, saving", {
	homes = data.frame(X_all, y = y_reg)
	by_formula = YARF_local_linear(fit(y ~ a + sqrt(b) + f, homes), penalty = 0.05)
	expect_identical(by_formula$features, c("a", "sqrt(b)"))
	X = data.frame(a = homes$a, s = sqrt(homes$b), f = homes$f)
	by_hand = YARF_local_linear(fit(X, y_reg), penalty = 0.05)
	expect_identical(predict(by_formula, homes), predict(by_hand, X))
	expect_warning(expect_equal(predict(by_hand, X[3 : 1]), predict(by_hand, X)), "column names")
	X$f = factor(X$f, ordered = TRUE)
	expect_identical(YARF_local_linear(fit(X, y_reg))$features, c("a", "s", "f"))
	forest = fit(X_all, y_reg, clusters = some_clusters, weights = some_weights, serialize = TRUE)
	mod = YARF_local_linear(forest, stepwise = TRUE)
	other = with_cores(3, YARF_local_linear(forest, stepwise = TRUE))
	expect_identical(other, mod)
	expect_identical(with_cores(3, predict(mod, X_all)), predict(mod, X_all))
	file = tempfile(fileext = ".rds")
	on.exit(unlink(file))
	saveRDS(mod, file)
	expect_identical(predict(readRDS(file), X_all), predict(mod, X_all))
	back = YARF_local_linear(round_trip(forest), stepwise = TRUE)
	expect_identical(back$y_oob, mod$y_oob)
	expect_identical(predict(back, X_all), predict(mod, X_all))
})

test_that("models that were changed", {
	forest = fit(X_reg, y_reg)
	mod = YARF_local_linear(forest, penalty = 0.05)
	more = quiet(YARF_add_trees(forest, 5))
	expect_identical(YARF_local_linear(more, penalty = 0.05)$y_oob, local_fit(X_reg, y_reg, penalty = 0.05, num_trees = 25)$y_oob)
	merged = quiet(YARF_merge(forest, fit(X_reg, y_reg, seed = 2)))
	P = YARF_proximity(merged, type = "gap")
	expect_equal(YARF_local_linear(merged, penalty = Inf)$y_oob, drop(P %*% y_reg))
	#the shrunk predictions have no role, as the weights are the same
	expect_warning(shrunk <- YARF_local_linear(YARF_shrink(fit(X_reg, y_reg), 5), penalty = 0.05), "YARF_shrink")
	expect_identical(shrunk$y_oob, mod$y_oob)
	expect_warning(YARF_local_linear(fit(X_reg, y_reg, split_rule = "absolute"), penalty = 0.05), "medians")
	quiet(prune_YARF_model(forest, js("function pruneIf(node) { return node.depth >= 3; }")))
	expect_error(predict(mod, X_reg), "were changed")
	pruned = YARF_local_linear(forest, penalty = 0.05)
	expect_equal(pruned$y_oob[1 : 5], sapply(1 : 5, function(i) direct_local(YARF_proximity(forest, type = "gap")[i, ], as.matrix(X_reg), y_reg, as.matrix(X_reg)[i, ], 0.05)[1]))
	limited = YARF_local_linear(fit(X_reg, y_reg, num_trees = 1e5, max_seconds = 0.2))
	expect_false(anyNA(limited$y_oob))
	converged = YARF_local_linear(quiet(YARF_wait(fit(X_reg, y_reg, num_trees = 2000, fit_until_convergence = TRUE, tolerance = 0.02))))
	expect_false(anyNA(converged$y_oob))
})

test_that("what is not supported is an error", {
	forest = fit(X_reg, y_reg)
	expect_error(YARF_local_linear(fit(X_reg, y_cls)), "regressions only")
	expect_error(YARF_local_linear(X_reg), "YARF")
	expect_error(YARF_local_linear(fit(X_reg, y_reg, monotone = c(a = 1))), "monotone")
	for (penalty in list(0, -1, NA, "lasso", c(1, 2), NULL)) expect_error(YARF_local_linear(forest, penalty = penalty), "penalty")
	expect_error(YARF_local_linear(forest, "z"), "no column 'z'")
	expect_error(YARF_local_linear(forest, c("a", "a")), "features")
	expect_error(YARF_local_linear(forest, 1), "features")
	expect_error(YARF_local_linear(fit(X_all, y_reg), c("a", "f")), "factor.*'f'")
	expect_error(YARF_local_linear(fit(X_all["f"], y_reg)), "No column is numeric")
	infinite = fit(replace(X_reg, 1, replace(X_reg$a, 1, Inf)), y_reg)
	expect_error(YARF_local_linear(infinite), "infinite")
	expect_identical(YARF_local_linear(infinite, "b")$features, "b")
	everything = fit(X_reg, y_reg, bootstrap_indices = rep(list(1 : n), 20))
	expect_error(YARF_local_linear(everything), "no out-of-bag errors")
	expect_true(is.na(YARF_local_linear(everything, penalty = 1)$rmse_oob))
	mod = YARF_local_linear(forest, penalty = 1)
	expect_error(predict(mod, data.frame(a = -Inf, b = 1, c = 1)), "infinite")
	expect_error(predict(mod, X_reg, se = TRUE), "no standard errors")
	expect_error(predict(mod, X_reg, "response", "none", 0.9, 5), "without a name")
	expect_error(predict(mod, newdata = X_reg), "new_data")
	expect_error(predict(mod, X_reg, type = "shap"), "type")
	#functions for forests would only see a part of the model
	for (f in list(YARF_importance, YARF_update_with_oob_results, YARF_shrink, YARF_calibrate, YARF_threshold, YARF_proximity, YARF_add_trees, YARF_serialize, yarf_duplicate, YARF_predict_all_trees, YARF_wait, prune_YARF_model, illustrate_trees, YARF_local_linear)){
		expect_error(quiet(f(mod)), "Must inherit from class 'YARF'")
	}
	expect_error(YARF_export(mod, tempfile()), "YARF")
	expect_error(YARF_merge(mod, mod), "YARF")
})

#the forest is the one with the functions, and its weights are those of the regressions
expect_custom_local = function(scripts, warns = NA, same_trees = !is.na(warns), ...){
	forest = do.call(fit, c(list(X_reg, y_reg), scripts, list(...)))
	expect_warning(mod <- YARF_local_linear(forest, penalty = 0.05), warns)
	usual = YARF_local_linear(fit(X_reg, y_reg, ...), penalty = 0.05)
	label = paste(names(scripts), collapse = ", ")
	P = YARF_proximity(forest, type = "gap")
	seen = !is.na(rowSums(P)) & rowSums(P) > 0
	expect_equal(mod$y_oob[seen], vapply(which(seen), function(i) direct_local(P[i, ], as.matrix(X_reg), y_reg, as.matrix(X_reg)[i, ], 0.05)[1], 1), label = label)
	expect_identical(identical(mod$y_oob, usual$y_oob), same_trees, label = label)
	expect_false(anyNA(predict(mod, X_reg)), label = label)
	expect_false(identical(predict(mod, X_reg), predict(forest, X_reg)), label = label)
	invisible(mod)
}

test_that("custom functions in JavaScript", {
	for (scripts in list(
		list(mtry_script = js("function tryVars(node) { return [0, node.rng().rand() < 0.5 ? 1 : 2]; }")),
		list(split_vals_script = js("function tryVals(node, j) { return [0, 0.5, 2]; }")),
		list(make_node_to_leaf_script = js("function makeNodeIntoLeaf(node) { return node.nodeSize() < 30; }")),
		list(cost_single_node_calc_script = js("function nodeCost(node) { const y = node.node_ys(), m = median(y); let s = 0; for (const v of y) s += Math.abs(v - m); return s; }")),
		list(cost_both_children_calc_script = js("function totalChildrenCost(l, r) { return Math.max(l.cost(), r.cost()); }")),
		list(split_candidates_script = js("function trySplits(node) { return [{features: [0, 1], values: [node.rng().rand()]}]; }"), split_direction_script = js("function goesRight(x, split) { return x[0] + x[1] > split.values[0]; }")),
		list(choose_split_script = js("function chooseSplit(node, c) { let best = -1, cost = node.cost(); for (let k = 0; k < c.size(); k++) if (c.get(k).cost < cost) { cost = c.get(k).cost; best = k; } return node.depth > 3 ? -1 : best; }")),
		list(split_priority_script = js("function splitPriority(node, split) { return -node.depth; }"), max_leaves = 6)
	)) expect_custom_local(scripts)
	#trees for other responses have other splits, and the regressions are still for the responses of the data
	mod = expect_custom_local(list(prepare_tree_script = js("function prepareTree(tree, yarf) { tree.y = yarf.data.y.map(v => v * v); }")), "prepare_tree_script", FALSE)
	expect_error(predict(mod, X_reg, interval = "oob"), "prepare_tree_script")
	expect_custom_local(list(make_node_to_leaf_script = js("function makeNodeIntoLeaf(node) { return node.nodeSize() < 30; }")), honest = TRUE)
	expect_custom_local(list(node_assign_script = js("function assignYhatToNode(node) { return median(node.node_ys()); }")), "node_assign_script")
	expect_custom_local(list(leaf_predict_script = js("function predictAtLeaf(leaf, x) { return leaf.y_pred + 0.1 * x[0]; }")), "leaf_predict_script")
	expect_custom_local(list(aggregation_script = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }")), "aggregation_script")
})

test_that("a custom cost chooses the penalty", {
	forest = fit(X_reg, y_reg, num_trees = 60, oob_cost_calculation_script = js("function oobCost(y_hat, y) { return y > 0 ? 3 * Math.abs(y - y_hat) : Math.abs(y - y_hat); }"))
	mod = YARF_local_linear(forest)
	cost = function(mod) abs(y_reg - mod$y_oob) * ifelse(y_reg > 0, 3, 1)
	expect_equal(mod$y_oob_costs, cost(mod))
	expect_equal(c(mod$y_oob_average_cost, mod$y_oob_median_cost, mod$y_oob_total_cost), c(mean(cost(mod)), median(cost(mod)), sum(cost(mod))))
	costs = sapply(mod$penalties$penalty, function(penalty) cost(YARF_local_linear(forest, penalty = penalty)))
	expect_equal(mod$penalties$error, colMeans(costs))
	expect_identical(mod$penalty, mod$penalties$penalty[which.min(colMeans(costs))])
	expect_equal(mod$y_oob_average_cost_corrected, mod$y_oob_average_cost + halves(costs, forest$validation_test_indices))
	expect_null(mod$rmse_oob_corrected)
	expect_output(print(mod), "your cost")
})

test_that("custom functions in C++", {
	skip_if_no_compiler()
	expect_custom_local(list(cost_single_node_calc_script = "double nodeCost(Node& node) { VectorXd y = node.node_ys(); double m = median(y), s = 0; for (double v : y) s += std::abs(v - m); return s; }", choose_split_script = first_lowest))
	expect_custom_local(list(node_assign_script = "double assignYhatToNode(Node& node) { return median(node.node_ys()); }", leaf_predict_script = "double predictAtLeaf(const Node& leaf, const VectorXd& x) { return leaf.y_pred + 0.1 * x[0]; }"), "node_assign_script")
	expect_custom_local(list(aggregation_script = "double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { return median(y_hats); }"), "aggregation_script")
	mod = YARF_local_linear(fit(X_reg, y_reg, oob_cost_calculation_script = "double oobCost(double y_hat, double y) { return y; }"))
	expect_equal(mod$y_oob_costs, y_reg)
	expect_identical(mod$penalty, Inf) #of equal costs the first
	#the regression as a custom aggregation: what a user could do before
	by_hand = fit(X_reg, y_reg, aggregation_script = "double aggregateYhatsIntoOneYhat(MatrixXd& y_hats, const Query& query, Forest& yarf) {
		const VectorXd a = query.weights();
		const int n = yarf.data.n, p = yarf.data.p;
		MatrixXd D(n, p + 1);
		for (int j = 0; j < p; j++) {
			const VectorXd x = yarf.data.X.col(j);
			const double sd = std::sqrt((x.array() - x.mean()).square().mean());
			D.col(j + 1) = (x.array() - query.x[j]) / sd;
		}
		D.col(0).setOnes();
		MatrixXd left = D.transpose() * a.asDiagonal() * D;
		for (int j = 1; j <= p; j++) left(j, j) += 0.05;
		VectorXd right = D.transpose() * a.asDiagonal() * yarf.data.y;
		for (int k = p; k > 0; k--) { //elimination from the last to the first
			for (int j = 0; j < k; j++) {
				const double share = left(j, k) / left(k, k);
				left.row(j) -= share * left.row(k);
				right[j] -= share * right[k];
			}
		}
		return right[0] / left(0, 0);
	}")
	mod = YARF_local_linear(fit(X_reg, y_reg), penalty = 0.05)
	expect_equal(predict(mod, X_reg), predict(by_hand, X_reg))
	expect_equal(mod$y_oob, by_hand$y_oob)
})
