#Mixed-effects forests, against the formulas of the paper in R

set.seed(11)
G_mix = 15
cl_mix = rep(paste0("k", 1 : G_mix), rep(c(1, 4, 9, 6, 13), 3))
N_mix = length(cl_mix)
X_mix = data.frame(a = round(rnorm(N_mix), 2), b = round(runif(N_mix), 2), c = sample(1 : 5, N_mix, TRUE))
effect_mix = round(rnorm(G_mix, sd = 2), 2)
slope_mix = round(rnorm(G_mix, sd = 1), 2)
index_mix = match(cl_mix, unique(cl_mix))
y_mix = round(3 * (X_mix$b > 0.5) + X_mix$a + effect_mix[index_mix] + slope_mix[index_mix] * X_mix$a + rnorm(N_mix, sd = 0.5), 2)
mixed = function(..., X = X_mix, y = y_mix, clusters = cl_mix, num_trees = 60, seed = 3, num_folds = 0) suppressWarnings(quiet(YARF_mixed(X, y, clusters, ..., num_folds = num_folds, num_trees = num_trees, seed = seed, verbose = FALSE)))
Z_of = function(X, random) cbind(rep(1, nrow(X)), as.matrix(X[random]))

#one step of the EM algorithm as in the paper, with the inverses of the large matrices V
paper_step = function(e, Z, clusters, D, s){
	parts = split(seq_along(e)[!is.na(e)], factor(clusters, unique(clusters))[!is.na(e)], drop = TRUE)
	sum_D = 0
	sum_s = 0
	b = list()
	for (name in names(parts)){
		i = parts[[name]]
		Z_i = Z[i, , drop = FALSE]
		inverse = solve(Z_i %*% D %*% t(Z_i) + s * diag(length(i)))
		b_i = D %*% t(Z_i) %*% inverse %*% e[i]
		errors = e[i] - Z_i %*% b_i
		sum_s = sum_s + sum(errors^2) + s * (length(i) - s * sum(diag(inverse)))
		sum_D = sum_D + b_i %*% t(b_i) + D - D %*% t(Z_i) %*% inverse %*% Z_i %*% D
		b[[name]] = b_i
	}
	list(D = sum_D / length(parts), s = sum_s / sum(!is.na(e)), b = b)
}
deviance_in_R = function(e, Z, clusters, D, s) sum(vapply(split(seq_along(e), clusters), function(i){
	V = Z[i, , drop = FALSE] %*% D %*% t(Z[i, , drop = FALSE]) + s * diag(length(i))
	length(i) * log(2 * pi) + as.numeric(determinant(V)$modulus) + drop(t(e[i]) %*% solve(V, e[i]))
}, numeric(1)))

test_that("the algorithm is that of the paper, with one EM step for each forest", {
	for (random in list(NULL, "a", c("a", "c"))){
		mod = mixed(random = random, em_steps = 1, max_iterations = 3, em_tolerance = 1e-12)
		Z = Z_of(X_mix, random)
		scaled = Z
		for (j in seq_along(random)) scaled[, j + 1] = (Z[, j + 1] - mean(Z[, j + 1])) / sqrt(mean((Z[, j + 1] - mean(Z[, j + 1]))^2))
		y_star = y_mix
		for (r in 1 : 3){
			forest = fit(X_mix, y_star, num_trees = 60, seed = 3)
			e = y_mix - forest$y_oob
			if (r == 1){ #half of the variance for the errors, half for the scaled effects
				variance = mean((e - mean(e))^2)
				s = variance / 2
				D = diag(variance / 2 / ncol(Z), ncol(Z))
			}
			step = paper_step(e, scaled, cl_mix, D, s)
			D = step$D
			s = step$s
			random_part = vapply(seq_along(e), function(i) sum(scaled[i, ] * step$b[[cl_mix[i]]]), numeric(1))
			fitted_to = y_star
			y_star = y_mix - random_part
			expect_equal(mod$history$residual_variance[r], s)
			expect_equal(mod$history$deviance[r], deviance_in_R(e, scaled, cl_mix, D, s))
			#equation 3.2
			gll = sum((e - random_part)^2) / s + length(e) * log(s) + sum(vapply(step$b, function(b) drop(t(b) %*% solve(D, b)) + as.numeric(determinant(D)$modulus), numeric(1)))
			#log |D| of the effects of the features themselves, which are not scaled
			gll = gll - 2 * G_mix * sum(log(vapply(random, function(name) sqrt(mean((X_mix[[name]] - mean(X_mix[[name]]))^2)), numeric(1))))
			expect_equal(mod$history$gll[r], gll)
		}
		expect_equal(mod$forest$y, fitted_to)
		expect_equal(mod$forest$y_oob, forest$y_oob)
		expect_equal(unname(rowSums(Z * mod$random_effects[cl_mix, , drop = FALSE])), random_part)
		#z'Dz does not depend on the scale
		expect_equal(diag(Z %*% mod$covariance %*% t(Z)), diag(scaled %*% D %*% t(scaled)), ignore_attr = TRUE)
		expect_identical(mod$num_iterations, 3L)
		expect_false(mod$converged)
	}
})

test_that("more steps go to the maximum of the likelihood for the predictions of the forest", {
	mod = mixed(random = "a", em_steps = 20000, em_tolerance = 1e-9, max_iterations = 1)
	e = y_mix - fit(X_mix, y_mix, num_trees = 60, seed = 3)$y_oob
	Z = Z_of(X_mix, "a")
	criterion = function(p){
		L = matrix(c(p[1], p[2], 0, p[3]), 2)
		tryCatch(deviance_in_R(e, Z, cl_mix, L %*% t(L), exp(p[4])), error = function(e) 1e6) #far away, V has no inverse
	}
	best = optim(c(1, 0, 1, 0), criterion, method = "BFGS", control = list(reltol = 1e-13, maxit = 500))
	expect_equal(mod$history$deviance, best$value, tolerance = 1e-6)
	expect_equal(mod$residual_variance, exp(best$par[4]), tolerance = 1e-3)
	#the likelihood of an EM algorithm never falls
	values = vapply(1 : 12, function(steps) mixed(random = "a", em_steps = steps, em_tolerance = 1e-12, max_iterations = 1)$history$deviance, numeric(1))
	expect_true(all(diff(values) < 0))
	expect_gte(min(values), best$value - 1e-6)
})

test_that("predictions add the random effects of known clusters only", {
	mod = mixed(random = "a")
	new = data.frame(a = c(-1, 0, 2, 1), b = c(0.1, 0.9, 0.4, 0.6), c = c(1, 3, 5, 2))
	fixed = predict(mod$forest, new)
	expect_identical(predict(mod, new, random_effects = FALSE), fixed)
	expect_identical(predict(mod, new, clusters = NA), fixed)
	expect_equal(predict(mod, new, c("k2", "never seen", NA, "k5")), fixed + c(mod$random_effects["k2", ] %*% c(1, -1), 0, 0, mod$random_effects["k5", ] %*% c(1, 1)))
	expect_equal(predict(mod, new, "k3"), fixed + mod$random_effects["k3", 1] + new$a * mod$random_effects["k3", 2])
	expect_identical(predict(mod, new, factor(c("k3", "k3", "k1", "k1"))), predict(mod, new, c("k3", "k3", "k1", "k1")))
	expect_warning(predict(mod, new, "K3"), "None of the")
	expect_error(predict(mod, new), "random_effects = FALSE")
	expect_error(predict(mod, new, "k1", random_effects = FALSE), "no effect")
	expect_error(predict(mod, new, c("k1", "k2")), "4 rows")
	expect_error(predict(mod, new, "k1", interval = "oob"), "does not know the argument")
	#a slope is only needed for known clusters
	new$a[1] = NA
	expect_error(predict(mod, new, "k1"), "missing")
	expect_false(anyNA(predict(mod, new, c(NA, "k1", "k1", "k1"))))
	#clusters as numbers
	mod = mixed(clusters = index_mix)
	expect_equal(predict(mod, X_mix[1 : 9, ], index_mix[1 : 9]), predict(mod$forest, X_mix[1 : 9, ]) + mod$random_effects[index_mix[1 : 9], 1], ignore_attr = TRUE)
})

test_that("the honest predictions are of models that did not see the observation, or its cluster", {
	folds = 4
	mod = mixed(random = "a", num_folds = folds, max_iterations = 2)
	expect_equal(mod$rmse_oob, vapply(mod$y_oob, function(y_hat) sqrt(mean((y_mix - y_hat)^2, na.rm = TRUE)), 1))
	#the only observation of a cluster has no other one there
	expect_identical(which(is.na(mod$y_oob$known_cluster)), which(cl_mix %in% names(which(table(cl_mix) == 1))))
	expect_false(anyNA(mod$y_oob$new_cluster))
	#another response of an observation changes neither of its predictions, but others
	for (i in c(3, 20, 70)){
		y = y_mix
		y[i] = y[i] + 50
		other = mixed(random = "a", num_folds = folds, max_iterations = 2, y = y)
		expect_identical(other$y_oob[i, ], mod$y_oob[i, ])
		expect_true(any(other$y_oob$known_cluster != mod$y_oob$known_cluster, na.rm = TRUE))
		#nor do those of its cluster that is new
		expect_identical(other$y_oob$new_cluster[cl_mix == cl_mix[i]], mod$y_oob$new_cluster[cl_mix == cl_mix[i]])
	}
	expect_null(mixed()$rmse_oob)
})

test_that("noise has no honest R^2 above 0", {
	set.seed(5)
	rsq = replicate(12, {
		X = data.frame(a = round(rnorm(120), 2), of_cluster = round(rnorm(20), 2)[rep(1 : 20, 6)])
		y = round(rnorm(120), 2)
		mod = mixed(X = X, y = y, clusters = rep(1 : 20, 6), random = "a", num_folds = 5, num_trees = 50, max_iterations = 6)
		1 - mod$rmse_oob^2 / mean((y - mean(y))^2)
	})
	expect_true(all(rowMeans(rsq) < 2 * apply(rsq, 1, sd) / sqrt(ncol(rsq))))
})

test_that("one thread and several give the same, and so does the same seed", {
	one = mixed(random = "a", num_folds = 3)
	several = with_cores(3, mixed(random = "a", num_folds = 3))
	same = c("random_effects", "covariance", "residual_variance", "history", "y_oob", "converged")
	expect_identical(unclass(one)[same], unclass(several)[same])
	expect_identical(all_trees(one$forest), all_trees(several$forest))
	expect_identical(predict(one, X_mix, cl_mix), predict(several, X_mix, cl_mix))
})

test_that("the unit of the response and the origin of a slope do not matter", {
	mod = mixed(random = "a")
	large = mixed(random = "a", y = y_mix * 1024)
	expect_equal(large$covariance, mod$covariance * 1024^2)
	expect_equal(large$random_effects, mod$random_effects * 1024)
	expect_equal(large$num_iterations, mod$num_iterations)
	#only one forest, as further ones make differences in the last digit larger. The numbers are exact, so all go the same way in the trees
	X = X_mix
	X$a = round(X$a * 64) / 64
	before = X
	mod = mixed(X = before, random = "a", max_iterations = 1)
	X$a = X$a * 4 + 8
	moved = mixed(X = X, random = "a", max_iterations = 1)
	expect_equal(moved$random_effects[, "a"], mod$random_effects[, "a"] / 4)
	expect_equal(predict(moved, X, cl_mix), predict(mod, before, cl_mix))
})

test_that("clusters are found where there are some, and not where there are none", {
	set.seed(2)
	clusters = rep(1 : 40, each = 8)
	X = data.frame(a = round(rnorm(320), 2), b = round(rnorm(320), 2))
	noise = round(rnorm(320), 2)
	effects = round(rnorm(40, sd = 3), 2)
	with = mixed(X = X, y = X$a + noise + effects[clusters], clusters = clusters)
	expect_true(with$converged)
	expect_gt(cor(with$random_effects[, 1], effects), 0.95)
	expect_equal(with$covariance[1], mean(effects^2), tolerance = 0.3)
	without = mixed(X = X, y = X$a + noise, clusters = clusters)
	expect_true(without$converged)
	expect_gte(without$num_iterations, 6)
	#a variance that goes to 0 falls by the same share of itself in each step, which must not keep the algorithm from ending
	iterations = vapply(1 : 6, function(seed) mixed(X = X, y = X$a + noise, clusters = clusters, seed = seed)$num_iterations, numeric(1))
	expect_lt(max(iterations), 30)
	expect_gte(mixed(min_iterations = 11)$num_iterations, 11)
	expect_lt(without$covariance[1], 0.1)
	expect_true(all(without$history$variance >= 0))
	#positive definite with slopes that are nearly the same feature
	X$b = X$a + round(rnorm(320, sd = 0.01), 3)
	both = mixed(X = X, y = X$a + noise + effects[clusters], clusters = clusters, random = c("a", "b"))
	expect_true(all(eigen(both$covariance, symmetric = TRUE)$values > -1e-8 * max(both$covariance)))
	expect_true(all(is.finite(both$random_effects)))
})

test_that("whole clusters can be in the samples of the trees, but usually are not", {
	mod = mixed()
	expect_null(mod$forest$clusters)
	whole = mixed(sample_clusters = TRUE, num_folds = 3)
	expect_identical(as.character(whole$forest$clusters), cl_mix)
	expect_true(all(vapply(whole$forest$bootstrap_indices[1 : 5], function(rows) all(table(cl_mix)[unique(cl_mix[rows])] == table(cl_mix[unique(rows)])[unique(cl_mix[rows])]), logical(1))))
	expect_false(anyNA(whole$y_oob$new_cluster))
})

test_that("missing features, factors and missing responses", {
	X = X_mix
	X$b[1 : 20] = NA
	X$f = factor(sample(c("u", "v"), N_mix, TRUE))
	y = y_mix
	y[c(2, 30)] = NA
	mod = mixed(X = X, y = y, random = "a", num_folds = 3)
	expect_identical(which(is.na(mod$y_oob$new_cluster)), c(2L, 30L))
	direct = mixed(X = X[-c(2, 30), ], y = y[-c(2, 30)], clusters = cl_mix[-c(2, 30)], random = "a", num_folds = 3)
	expect_identical(mod$random_effects, direct$random_effects)
	expect_identical(mod$rmse_oob, direct$rmse_oob)
	expect_false(anyNA(predict(mod, X, cl_mix)))
	expect_output(print(mod), "2 observations without a response")
	grouped = mixed(X = X, factors = "ordered")
	expect_false(anyNA(predict(grouped, X, cl_mix)))
	expect_error(mixed(X = X, random = "b"), "missing")
	expect_error(mixed(X = X, random = "f"), "needs numbers")
	expect_error(mixed(random = "z"), "no column of X")
})

test_that("few out-of-bag predictions", {
	expect_warning(quiet(YARF_mixed(X_mix, y_mix, cl_mix, num_trees = 5, seed = 1, num_folds = 0, verbose = FALSE, em_tolerance = 100)), "no out-of-bag prediction")
	expect_error(mixed(replace = FALSE, sample_fraction = 1), "out-of-bag prediction")
	expect_warning(quiet(YARF_mixed(X_mix, y_mix, cl_mix, num_trees = 60, seed = 1, num_folds = 0, verbose = FALSE, max_iterations = 2)), "did not converge")
})

test_that("a response that never varies", {
	mod = mixed(y = rep(2, N_mix))
	expect_true(mod$converged)
	expect_identical(mod$residual_variance, 0)
	expect_equal(predict(mod, X_mix, cl_mix), rep(2, N_mix))
})

test_that("what is not possible is an error", {
	expect_error(mixed(y = factor(y_mix > 0)), "regressions only")
	expect_error(mixed(clusters = rep(1, N_mix)), "at least two")
	expect_error(mixed(clusters = 1 : N_mix), "only one observation")
	X = X_mix
	X$of_cluster = effect_mix[index_mix]
	expect_error(mixed(X = X, random = "of_cluster"), "constant within each cluster")
	expect_error(mixed(clusters = c(NA, cl_mix[-1])), "none of them missing")
	expect_error(mixed(weights = rep(1, N_mix)), "weights")
	expect_error(mixed(class_weights = "balanced"), "class_weights")
	expect_error(mixed(max_seconds = 1), "max_seconds")
	expect_error(mixed(wait = FALSE), "wait")
	expect_error(mixed(data = X_mix), "formula")
	expect_error(mixed(split_rule = "poisson"), "negative")
	expect_error(mixed(num_tree = 3), "num_tree")
	expect_error(YARF_mixed(X_mix, y_mix, cl_mix, NULL, FALSE, 6, 50, 0.001, 100, 5, 7), "need their names")
	expect_error(mixed(num_folds = 2), "at least 3")
	expect_error(mixed(min_iterations = 10, max_iterations = 9), "at most")
	expect_error(mixed(bootstrap_indices = rep(list(1 : 50), 60), num_folds = 3), "num_folds = 0")
	expect_s3_class(mixed(bootstrap_indices = rep(list(1 : 50), 60)), "YARF_mixed")
	expect_error(mixed(bootstrap_indices = rep(list(1 : 50), 60), y = c(NA, y_mix[-1])), "left out")
	#functions for forests do not take it for one
	mod = mixed()
	for (f in list(YARF_export, YARF_importance, YARF_add_trees, YARF_threshold, YARF_shrink, YARF_proximity, yarf_duplicate, YARF_update_with_oob_results, YARF_predict_all_trees, illustrate_trees, prune_YARF_model, YARF_merge)){
		expect_error(f(mod, 1), "YARF")
	}
	expect_error(YARF_serialize(mod), "YARF")
	#but they take its forest
	expect_s3_class(YARF_importance(mod$forest), "YARF_importance")
})

test_that("settings of the forest", {
	for (arguments in list(list(replace = FALSE), list(strata = X_mix$c), list(poisson_bootstrap = TRUE), list(split_rule = "absolute"), list(split_rule = "extratrees"), list(monotone = c(a = 1)), list(max_leaves = 4),
		list(fit_until_convergence = TRUE, tolerance = 0.05, num_trees = 300))){
		mod = do.call(mixed, c(arguments, list(num_folds = 3, max_iterations = 3)))
		expect_false(anyNA(predict(mod, X_mix, cl_mix)))
		expect_false(anyNA(mod$y_oob$new_cluster))
	}
	expect_lt(mod$forest$num_trees_completed, 300)
})

test_that("models can be saved", {
	mod = mixed(random = "a", serialize = TRUE)
	file = tempfile()
	saveRDS(mod, file)
	again = readRDS(file)
	expect_identical(predict(again, X_mix, cl_mix), predict(mod, X_mix, cl_mix))
	expect_output(print(again), "Correlations")
})

#--- custom functions: the forest must be that of YARF() for the responses without the random effects ---
expect_same_forest = function(mod, ...){
	own = quiet(YARF(X_mix, mod$forest$y, num_trees = mod$forest$num_trees, seed = 3, verbose = FALSE, ...))
	expect_equal(predict(mod$forest, X_mix), predict(own, X_mix))
	expect_equal(mod$forest$y_oob, own$y_oob)
	expect_false(isTRUE(all.equal(mod$forest$y, y_mix)))
}

test_that("custom functions in JavaScript", {
	usual = mixed(num_trees = 30, max_iterations = 3)
	scripts = list(
		list(cost_single_node_calc_script = js("function nodeCost(node) { const ys = node.node_ys(); let m = 0, s = 0; for (const v of ys) m += v / ys.length; for (const v of ys) s += Math.abs(v - m); return s; }")),
		list(node_assign_script = js("function assignYhatToNode(node) { const ys = node.node_ys(); return ys.reduce((a, b) => a + b, 0) / (ys.length + 5); }")),
		list(aggregation_script = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { const s = Array.from(y_hats).sort((a, b) => a - b); return s[Math.floor(s.length / 2)]; }"))
	)
	for (script in scripts){
		mod = do.call(mixed, c(script, list(num_trees = 30, max_iterations = 3, num_folds = 3)))
		do.call(expect_same_forest, c(list(mod), script))
		expect_false(isTRUE(all.equal(predict(mod, X_mix, cl_mix), predict(usual, X_mix, cl_mix))))
		expect_false(anyNA(mod$y_oob$new_cluster))
		expect_identical(with_cores(2, do.call(mixed, c(script, list(num_trees = 30, max_iterations = 3, num_folds = 3))))$y_oob, mod$y_oob)
	}
	#the cost is that of the response itself
	mod = mixed(num_folds = 3, max_iterations = 3, oob_cost_calculation_script = js("function oobCost(y_hat, y) { return Math.abs(y - y_hat); }"))
	expect_equal(mod$cost_oob, vapply(mod$y_oob, function(y_hat) mean(abs(y_mix - y_hat), na.rm = TRUE), 1))
	expect_output(print(mod), "custom cost")
	expect_error(mixed(aggregation_script = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return [1, 2]; }")), "one number")
	expect_error(mixed(node_assign_script = js("function assignYhatToNode(node) { return [1, 2]; }"), output_names = c("u", "v")), "output_names")
})

test_that("every other custom function has its place in the forests", {
	scripts = list(
		list(mtry_script = js("function tryVars(node) { return node.depth % 2 === 0 ? [0] : [1, 2]; }")),
		list(split_vals_script = js("function tryVals(node, j) { return j === 1 ? [0.25, 0.5, 0.75] : [-1, 0, 1, 2, 3]; }")),
		list(make_node_to_leaf_script = js("function makeNodeIntoLeaf(node) { return node.depth > 3; }")),
		list(cost_both_children_calc_script = js("function totalChildrenCost(left, right) { return left.cost() + right.cost() + Math.abs(left.nodeSize() - right.nodeSize()); }")),
		list(choose_split_script = js("function chooseSplit(node, candidates) { return candidates.size() - 1; }")),
		list(after_node_birth_function_script = js("function nodeAfterNodeBirth(node) { node.set_other_info('mean', [node.y_mean()]); }"),
			leaf_predict_script = js("function predictAtLeaf(leaf, x) { return leaf.y_pred + 0.01 * x[0]; }")),
		list(split_candidates_script = js("function trySplits(node) { return [{features: [0, 1], values: [0.5]}, {features: [0, 1], values: [1]}]; }"), split_direction_script = js("function goesRight(x, split) { return x[0] + x[1] > split.values[0]; }")),
		list(split_priority_script = js("function splitPriority(node, split) { return -node.depth; }"), max_leaves = 5),
		list(missing_direction_script = js("function missingDirection(node, j, split_value) { return 1; }")),
		#boosting: the residuals are those of the responses without the random effects
		list(prepare_tree_script = js("function prepareTree(tree, yarf) { const left = yarf.data.y; for (let t = 0; t < tree.tree_num; t++) { const f = yarf.fitted(t); for (let i = 0; i < left.length; i++) left[i] -= 0.1 * f[i]; } tree.y = left; }"),
			aggregation_script = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return 0.1 * y_hats.reduce((a, b) => a + b, 0); }")),
		list(node_assign_script = js("function assignYhatToNode(node) { return shift(node.y_mean()); }"), shared_scripts = js("function shift(y) { return y + 1; }"))
	)
	for (script in scripts){
		mod = do.call(mixed, c(script, list(num_trees = 20, max_iterations = 2, num_folds = 3)))
		do.call(expect_same_forest, c(list(mod), script))
		expect_false(anyNA(mod$y_oob$new_cluster))
	}
	#the function decides about the number of trees of each forest for all rows
	mod = mixed(num_trees = 50, max_iterations = 2, num_folds = 3, fit_until_convergence = TRUE, convergence_script = js("function hasConverged(oob_costs, yarf) { return oob_costs.length >= 12; }"))
	expect_identical(as.integer(mod$forest$num_trees_completed), 12L)
	expect_false(anyNA(mod$y_oob$new_cluster))
})

test_that("custom functions in C++", {
	skip_if_no_compiler()
	scripts = list(
		list(cost_single_node_calc_script = sse_cost, choose_split_script = first_lowest),
		list(node_assign_script = "double assignYhatToNode(Node& node) { VectorXd ys = node.node_ys(); return ys.sum() / (ys.size() + 5.0); }"),
		list(aggregation_script = "double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { return y_hats.maxCoeff(); }")
	)
	for (script in scripts){
		mod = do.call(mixed, c(script, list(num_trees = 30, max_iterations = 3, num_folds = 3)))
		do.call(expect_same_forest, c(list(mod), script))
		expect_identical(with_cores(2, do.call(mixed, c(script, list(num_trees = 30, max_iterations = 3, num_folds = 3))))$y_oob, mod$y_oob)
	}
})
