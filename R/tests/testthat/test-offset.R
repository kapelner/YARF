offset_fit = function(..., num_trees = 20, seed = 1) quiet(YARF_offset(..., num_trees = num_trees, seed = seed, verbose = FALSE))

#the matrix of the regression: missing values and unknown levels as NA, dummies for all levels, indicators for columns with missing values
linear_matrix = function(X, training = X){
	numeric = !vapply(training, is.factor, TRUE)
	cbind(
		as.matrix(X[numeric]),
		do.call(cbind, lapply(names(X)[!numeric], function(name) sapply(levels(training[[name]]), function(level) as.numeric(ifelse(X[[name]] %in% levels(training[[name]]), X[[name]] == level, NA))))),
		do.call(cbind, lapply(names(X)[vapply(training, anyNA, TRUE)], function(name) as.numeric(is.na(X[[name]]))))
	)
}
#the ridge regression by its normal equations. without: the rows that are left out, but not of the means and variances. The result: predictions for all rows
direct_ridge = function(M, y, penalty, w = rep(1, length(y)), without = integer(), new = M){
	w[is.na(y)] = 0
	y[is.na(y)] = 0
	w = w / sum(w)
	center = apply(M, 2, function(x) sum((w * x)[!is.na(x)]) / sum(w[!is.na(x)]))
	standard = function(M){
		M = sweep(M, 2, center)
		M[is.na(M)] = 0
		M
	}
	Z = standard(M)
	scales = sqrt(colSums(w * Z^2))
	scales[scales < 1e-9] = Inf
	Z = cbind(1, sweep(Z, 2, scales, "/"))
	w[without] = 0
	beta = solve(crossprod(Z, w * Z) + diag(c(0, rep(penalty, ncol(M)))), crossprod(Z, w * y))
	drop(cbind(1, sweep(standard(new), 2, scales, "/")) %*% beta)
}
#the out-of-bag predictions, where the regression is fitted again without each observation or cluster, and its residuals replace those in the leaves
direct_out_of_bag = function(mod, M, y, penalty, w = rep(1, length(y)), clusters = seq_along(y)){
	P = YARF_proximity(mod$forest, type = "gap")
	vapply(seq_along(y), function(i){
		linear = direct_ridge(M, y, penalty, w, which(clusters == clusters[i]))
		known = !is.na(y)
		linear[i] + sum(P[i, known] * (y - linear)[known])
	}, numeric(1))
}
expect_offset = function(X, y, penalty, w = NULL, clusters = NULL, new = X, ...){
	mod = offset_fit(X, y, penalty = penalty, weights = w, clusters = clusters, num_trees = 60, ...)
	M = linear_matrix(X)
	weights = if (is.null(w)) rep(1, length(y)) else w
	groups = if (is.null(clusters)) seq_along(y) else clusters
	fitted = direct_ridge(M, y, penalty, weights)
	expect_equal(predict(mod, X, type = "linear"), fitted)
	expect_equal(predict(mod, new, type = "linear"), direct_ridge(M, y, penalty, weights, new = linear_matrix(new, X)))
	expect_equal(mod$forest$y, y - fitted)
	expect_equal(mod$y_linear_oob, vapply(seq_along(y), function(i) direct_ridge(M, y, penalty, weights, which(groups == groups[i]))[i], numeric(1)))
	expect_equal(mod$y_oob, direct_out_of_bag(mod, M, y, penalty, weights, groups))
	expect_equal(predict(mod, new), predict(mod, new, type = "linear") + predict(mod$forest, new))
	expect_equal(predict(mod, new, type = "forest"), predict(mod$forest, new))
	known = !is.na(y)
	expect_equal(mod$rmse_oob, sqrt(weighted.mean((y - mod$y_oob)[known]^2, weights[known])))
	expect_equal(mod$mae_oob, weighted.mean(abs(y - mod$y_oob)[known], weights[known]))
	expect_equal(mod$pseudo_rsq_oob, 1 - mod$rmse_oob^2 / weighted.mean((y[known] - weighted.mean(y[known], weights[known]))^2, weights[known]))
	invisible(mod)
}
X_all = data.frame(X_miss, constant = 0.1, twice = 2 * X_reg$b, f = factor(c("u", "v", "w"))[1 + X_reg$c %% 3])
some_weights = rep(c(0, 1, 2.5), 50)
some_clusters = c(rep(1 : 20, 5), rep(21, 40), 22 : 31)

test_that("the regression, the residuals and the out-of-bag predictions are those of a direct calculation", {
	for (penalty in c(0.001, 1)) expect_offset(X_reg, y_reg, penalty)
	mod = expect_offset(X_all, y_reg, 0.05)
	expect_identical(names(coef(mod)), c("(Intercept)", "a", "b", "c", "constant", "twice", "f_u", "f_v", "f_w", "a_missing", "c_missing"))
	expect_identical(coef(mod)[["constant"]], 0)
	expect_equal(coef(mod)[["b"]], 2 * coef(mod)[["twice"]])
	expect_offset(X_all, y_reg, 0.05, w = some_weights)
	#clusters that are smaller and larger than the number of columns
	expect_offset(X_all, y_reg, 0.05, clusters = some_clusters)
	expect_offset(X_all, y_reg, 0.05, w = some_weights, clusters = some_clusters)
	y = y_reg
	y[c(3, 50, 120)] = NA
	expect_warning(mod <- offset_fit(X_reg, y, penalty = 0.05, weights = some_weights + 1, clusters = some_clusters, allow_missingness_in_y = TRUE), "no prediction for 150 of the 150 observations.*custom functions")
	expect_true(all(is.na(predict(mod, X_reg))))
	expect_equal(mod$y_linear_oob, vapply(1 : n, function(i) direct_ridge(as.matrix(X_reg), y, 0.05, some_weights + 1, which(some_clusters == some_clusters[i]))[i], 1))
	#as in YARF(), the leaves then need functions that know what to do with them
	known_mean = js("function assignYhatToNode(node) { const y = node.node_ys().filter(v => !isNaN(v)); return y.length === 0 ? 0 : y.reduce((a, b) => a + b, 0) / y.length; }")
	known_cost = js("function nodeCost(node) { const y = node.node_ys().filter(v => !isNaN(v)), m = y.reduce((a, b) => a + b, 0) / y.length; let s = 0; for (const v of y) s += (v - m) * (v - m); return s; }")
	expect_no_warning(mod <- offset_fit(X_reg, y, num_trees = 50, allow_missingness_in_y = TRUE, node_assign_script = known_mean, cost_single_node_calc_script = known_cost))
	expect_false(anyNA(mod$y_oob))
	expect_lt(mod$rmse_oob, 1.5)
	#the coefficients are for the values as they are
	mod = offset_fit(X_reg, y_reg, penalty = 0.1)
	expect_equal(predict(mod, X_reg, type = "linear"), drop(cbind(1, as.matrix(X_reg)) %*% coef(mod)))
	#samples without replacement, extremely randomized trees and trees with a limit are means of means, too
	expect_offset(X_reg, y_reg, 0.05, replace = FALSE)
	expect_offset(X_reg, y_reg, 0.05, split_rule = "extratrees")
	expect_offset(X_reg, y_reg, 0.05, max_leaves = 5)
	expect_offset(X_reg, y_reg, 0.05, poisson_bootstrap = TRUE)
})

test_that("more columns than observations", {
	set.seed(3)
	X = as.data.frame(matrix(round(rnorm(40 * 60), 2), 40))
	y = X[, 1] + X[, 2] + round(rnorm(40), 2)
	expect_offset(X, y, 0.5)
	expect_offset(X, y, 0.5, clusters = rep(1 : 8, 5))
})

test_that("the regression is that of glmnet", {
	skip_if_not_installed("glmnet")
	deviation = sqrt(weighted.mean((y_reg - weighted.mean(y_reg, some_weights))^2, some_weights))
	for (penalty in c(0.01, 0.5)){
		theirs = glmnet::glmnet(as.matrix(X_reg), y_reg, alpha = 0, lambda = penalty * deviation, weights = some_weights, thresh = 1e-20)
		#glmnet divides lambda by the standard deviation of y, also for a ridge regression
		ours = offset_fit(X_reg, y_reg, penalty = penalty, weights = some_weights)
		expect_equal(unname(coef(ours)), as.numeric(as.matrix(stats::coef(theirs))), tolerance = 1e-6)
	}
})

test_that("without a linear part it is a forest", {
	mod = offset_fit(X_reg, y_reg, penalty = Inf)
	plain = fit(X_reg, y_reg)
	expect_identical(unname(coef(mod)[-1]), rep(0, 3))
	expect_equal(predict(mod, X_reg), predict(plain, X_reg))
	expect_equal(mod$y_linear_oob, (sum(y_reg) - y_reg) / (n - 1))
	#the mean without the observation instead of that with it changes nothing, as the forest puts it back
	expect_equal(mod$y_oob, plain$y_oob)
	expect_equal(mod$rmse_oob, plain$rmse_oob)
	expect_equal(mod$pseudo_rsq_oob, plain$pseudo_rsq_oob)
	expect_output(print(mod), "no linear part")
})

test_that("the penalty is that with the lowest error", {
	mod = offset_fit(X_all, y_reg, num_trees = 60, penalty_trees = 30)
	expect_identical(mod$penalty, mod$penalties$penalty[which.min(mod$penalties$error)])
	expect_identical(mod$penalties$penalty, c(Inf, 2^seq(4, -10, -2)))
	#corrected for the choice: one half of the observations chooses and the other half judges
	halves = function(errors, order){
		first = seq_len(nrow(errors)) %in% order[seq_len(nrow(errors) / 2)]
		means = rbind(colMeans(errors[first, ]), colMeans(errors[!first, ]))
		max(0, (means[2, which.min(means[1, ])] + means[1, which.min(means[2, ])]) / 2 - mean(means[, which.min(colMeans(errors))]))
	}
	order = mod$forest$validation_test_indices #from the same seed
	errors = sapply(mod$penalties$penalty, function(penalty) (y_reg - offset_fit(X_all, y_reg, num_trees = 30, penalty = penalty, seed = 2)$y_oob)^2)
	expect_equal(mod$rmse_oob_corrected, sqrt(mod$rmse_oob^2 + halves(errors, order)))
	expect_output(print(mod), "corrected for the choice")
	expect_null(offset_fit(X_reg, y_reg, penalty = 1)$rmse_oob_corrected)
	at = 4
	expect_equal(offset_fit(X_all, y_reg, num_trees = 30, penalty = mod$penalties$penalty[at], seed = 2)$rmse_oob, mod$penalties$error[at])
	expect_identical(offset_fit(X_all, y_reg, num_trees = 60, penalty = mod$penalty)$y_oob, mod$y_oob)
	#for the regression alone
	mod = offset_fit(X_reg, y_reg, penalty = "regression")
	error = function(penalty) offset_fit(X_reg, y_reg, penalty = penalty, num_trees = 1)$rmse_linear_oob
	candidates = c(Inf, 2^(10 : -20))
	expect_identical(mod$penalty, candidates[which.min(vapply(candidates, error, 1))])
	errors = sapply(candidates, function(penalty) (y_reg - offset_fit(X_reg, y_reg, penalty = penalty, num_trees = 1)$y_linear_oob)^2)
	expect_equal(mod$rmse_oob_corrected, sqrt(mod$rmse_oob^2 + halves(errors, order)))
	#a linear truth gets a linear part, one that is not gets about none
	set.seed(2)
	X = data.frame(a = round(runif(200), 3), b = round(runif(200), 3))
	noise = round(rnorm(200, sd = 0.1), 3)
	expect_lt(offset_fit(X, 3 * X$a + 2 * X$b + noise)$penalty, 0.1)
	bent = offset_fit(X, 4 * abs(X$a - 0.5) + noise, num_trees = 100)
	expect_lt(bent$rmse_oob, 1.1 * fit(X, 4 * abs(X$a - 0.5) + noise, num_trees = 100)$rmse_oob)
	expect_lt(max(abs(coef(bent)[-1])), 1)
})

test_that("it extrapolates a line, and a forest does not", {
	set.seed(4)
	X = data.frame(a = round(runif(300), 3), b = round(runif(300), 3))
	y = 5 * X$a + (X$b > 0.5) + round(rnorm(300, sd = 0.1), 3)
	outside = data.frame(a = c(2, 3), b = 0.7)
	expect_equal(predict(offset_fit(X, y, num_trees = 100), outside), c(11, 16), tolerance = 0.05)
	expect_true(all(predict(fit(X, y), outside) < 6.5))
})

test_that("the out-of-bag error does not know the observations", {
	skip_on_cran()
	#pure noise with many columns
	r_squared = vapply(1 : 30, function(seed){
		set.seed(seed)
		X = as.data.frame(matrix(rnorm(40 * 25), 40))
		y = rnorm(40)
		c(offset_fit(X, y, penalty = 0.01, num_trees = 50, seed = seed)$pseudo_rsq_oob, offset_fit(X, y, penalty = "regression", num_trees = 50, seed = seed)$pseudo_rsq_oob,
			offset_fit(X, y, num_trees = 50, penalty_trees = 25, seed = seed)$pseudo_rsq_oob)
	}, numeric(3))
	expect_true(all(rowMeans(r_squared) < 0))
	#clusters that share their noise and their features: without `clusters` the noise is found again
	r_squared = vapply(1 : 10, function(seed){
		set.seed(seed)
		clusters = rep(1 : 20, 5)
		X = as.data.frame(matrix(rnorm(20 * 15), 20))[clusters, ]
		y = rnorm(20)[clusters] + rnorm(100, sd = 0.1)
		c(offset_fit(X, y, penalty = 0.01, num_trees = 50, seed = seed, clusters = clusters)$pseudo_rsq_oob, offset_fit(X, y, penalty = 0.01, num_trees = 50, seed = seed)$pseudo_rsq_oob)
	}, numeric(2))
	expect_lt(mean(r_squared[1, ]), 0)
	expect_gt(mean(r_squared[2, ]), 0.5)
})

test_that("intervals come from the out-of-bag errors of the sum", {
	new = X_all[1 : 30, ]
	for (w in list(NULL, some_weights)){
		mod = offset_fit(X_all, y_reg, penalty = 0.05, num_trees = 60, weights = w)
		weights = if (is.null(w)) rep(1, n) else w
		quantile_at = function(g) min(mod$residuals[vapply(mod$residuals, function(d) sum(weights[mod$residuals <= d]) / sum(weights) >= g - 1e-9, TRUE) & weights > 0])
		found = predict(mod, new, interval = "oob", level = 0.9)
		fit = predict(mod, new)
		expect_equal(found, cbind(fit = fit, lwr = fit + quantile_at(0.05), upr = fit + quantile_at(0.95)))
	}
	expect_warning(predict(mod, new, interval = "oob", level = 0.999), "too narrow")
	expect_warning(predict(offset_fit(X_all, y_reg, penalty = 1, clusters = some_clusters), new, interval = "oob"), "31 clusters")
	expect_warning(predict(offset_fit(X_all, y_reg, penalty = 1, num_trees = 3), new, interval = "oob", level = 0.8), "no out-of-bag prediction")
	expect_error(predict(offset_fit(X_all, y_reg, penalty = 1, calculate_oob_error = FALSE), new, interval = "oob"), "calculate_oob_error")
	expect_error(predict(mod, new, level = 0.9), "no effect")
	expect_error(predict(mod, new, interval = "conformal"), "oob")
	expect_error(predict(mod, new, interval = "oob", type = "linear"), "response")
	expect_error(predict(mod, new, interval = "oob", level = 1), "below 1")
})

test_that("formulas, factors, levels that are new, and columns in another order", {
	homes = data.frame(X_all, y = y_reg)
	by_formula = offset_fit(y ~ a + sqrt(b) + f, homes, penalty = 0.05)
	expect_identical(names(coef(by_formula)), c("(Intercept)", "a", "sqrt(b)", "f_u", "f_v", "f_w", "a_missing"))
	X = data.frame(a = homes$a, s = sqrt(homes$b), f = homes$f)
	by_hand = offset_fit(X, y_reg, penalty = 0.05)
	expect_identical(predict(by_formula, homes), predict(by_hand, X))
	expect_identical(predict(offset_fit(y ~ a + sqrt(b) + f, data = homes, penalty = 0.05), homes), predict(by_hand, X))
	#a level that the training data do not have adds nothing to the linear part, as a missing value where there was none
	new = X[1 : 3, ]
	new$f = factor(c("new", NA, "u"))
	new$s = 0
	new$a = 1
	for (factors in c("dummies", "ordered")){
		mod = offset_fit(X, y_reg, penalty = 0.05, factors = factors)
		expect_warning(linear <- predict(mod, new, type = "linear"), "not found in the original")
		expect_equal(linear[1], linear[2])
		shares = prop.table(table(X$f))
		expect_equal(linear[1], linear[3] - coef(mod)[["f_u"]] + sum(shares * coef(mod)[c("f_u", "f_v", "f_w")]))
	}
	#the linear part is the same, whatever the trees do with factors, and so are the errors by hand
	expect_equal(offset_fit(X, y_reg, penalty = 0.05, factors = "ordered")$y_linear_oob, by_hand$y_linear_oob)
	expect_equal(coef(offset_fit(X, y_reg, penalty = 0.05, factors = "ordered")), coef(by_hand))
	expect_offset(X[1 : 2], y_reg, 0.05, new = data.frame(a = NA_real_, s = c(NA, 1)))
	expect_warning(expect_equal(predict(by_hand, X[3 : 1]), predict(by_hand, X)), "column names")
	#missing values as the mean, or an error
	expect_error(offset_fit(X, y_reg, use_missing_data = FALSE), "missing data")
	imputed = offset_fit(X, y_reg, penalty = 0.05, replace_missing_data_with_x_j_bar = TRUE)
	expect_false("a_missing" %in% names(coef(imputed)))
	#an ordered factor is a number, and characters are factors
	X$f = factor(X$f, ordered = TRUE)
	expect_true("f" %in% names(coef(offset_fit(X, y_reg, penalty = 1))))
	X$f = as.character(X$f)
	expect_equal(coef(offset_fit(X, y_reg, penalty = 0.05)), coef(by_hand))
})

test_that("the same results with several threads, a seed and after saving", {
	mod = offset_fit(X_all, y_reg, clusters = some_clusters, weights = some_weights)
	other = with_cores(3, offset_fit(X_all, y_reg, clusters = some_clusters, weights = some_weights))
	same = setdiff(names(mod), "forest")
	expect_identical(other[same], mod[same])
	expect_identical(predict(other, X_all), predict(mod, X_all))
	set.seed(5)
	a = quiet(YARF_offset(X_all, y_reg, num_trees = 5, penalty_trees = 5))
	set.seed(5)
	expect_identical(quiet(YARF_offset(X_all, y_reg, num_trees = 5, penalty_trees = 5))$y_oob, a$y_oob)
	file = tempfile(fileext = ".rds")
	on.exit(unlink(file))
	saved = offset_fit(X_all, y_reg, penalty = 0.05, serialize = TRUE)
	saveRDS(saved, file)
	expected = predict(saved, X_all, interval = "oob", level = 0.9)
	again = readRDS(file)
	expect_identical(predict(again, X_all, interval = "oob", level = 0.9), expected)
	quiet(YARF_serialize(mod$forest))
	saveRDS(mod, file)
	expect_identical(predict(readRDS(file), X_all), predict(mod, X_all))
})

test_that("settings of the forest", {
	mod = offset_fit(X_reg, y_reg, penalty = 0.05, mtry = 2, nodesize = 20, sample_fraction = 0.5, replace = FALSE)
	expect_identical(mod$forest$mtry, 2)
	expect_identical(lengths(mod$forest$bootstrap_indices), rep(75L, 20))
	#medians: the values in the leaves are taken as they are
	mod = offset_fit(X_reg, y_reg, penalty = 0.05, split_rule = "absolute", num_trees = 60)
	plain = fit(X_reg, mod$forest$y, split_rule = "absolute", num_trees = 60)
	expect_equal(mod$y_oob, mod$y_linear_oob + plain$y_oob)
	#own samples
	samples = rep(list(1 : 100, 51 : 150), 10)
	mod = offset_fit(X_reg, y_reg, bootstrap_indices = samples, penalty_trees = 4)
	expect_identical(mod$forest$bootstrap_indices, samples)
	expect_identical(is.na(mod$y_oob), 1 : n %in% 51 : 100)
	expect_identical(mod$num_oob_obs_missing, 50L)
	everything = rep(list(1 : n), 20)
	expect_error(offset_fit(X_reg, y_reg, bootstrap_indices = everything), "no out-of-bag predictions")
	expect_true(is.na(offset_fit(X_reg, y_reg, bootstrap_indices = everything, penalty = 1)$rmse_oob))
	#until convergence, and with a time limit
	mod = offset_fit(X_reg, y_reg, penalty = 0.05, num_trees = 2000, fit_until_convergence = TRUE, tolerance = 0.02)
	expect_lt(YARF_progress(mod$forest, FALSE)$num_trees_completed, 2000)
	expect_false(anyNA(mod$y_oob))
	mod = offset_fit(X_reg, y_reg, penalty = 0.05, num_trees = 1e5, max_seconds = 0.2)
	expect_lt(YARF_progress(mod$forest, FALSE)$num_trees_completed, 1e5)
	expect_false(anyNA(mod$y_oob))
	expect_output(print(mod), "RMSE of the linear part alone")
	expect_output(print(offset_fit(X_reg, y_reg, penalty = 1, clusters = some_clusters)), "cluster of the observation")
	expect_output(print(offset_fit(X_reg, y_reg, penalty = 1, calculate_oob_error = FALSE)), "no out-of-bag errors")
	expect_output(YARF_offset(X_reg, y_reg, num_trees = 5, penalty_trees = 5), "error:")
	#integers are numbers
	expect_identical(offset_fit(X_reg, X_reg$c, penalty = 1)$y, as.numeric(X_reg$c))
})

test_that("what is not supported is an error", {
	expect_error(offset_fit(X_reg, y_cls), "regressions only")
	expect_error(offset_fit(y ~ a, data.frame(X_reg, y = y_cls)), "regressions only")
	expect_error(offset_fit(X_reg, as.character(y_cls)), "regressions only")
	expect_error(offset_fit(X_reg, y_reg, num_tres = 5), "num_tres")
	expect_error(quiet(YARF_offset(X_reg, y_reg, NULL, 1, 50, 1, FALSE, 5)), "need their names")
	expect_error(offset_fit(X_reg, y_reg, Xy = X_reg), "Xy")
	expect_error(offset_fit(X_reg, y_reg, wait = FALSE), "wait")
	expect_error(offset_fit(X_reg, y_reg, monotone = c(a = 1)), "monotone")
	expect_error(offset_fit(X_reg, y_reg, class_weights = c(a = 1)), "class_weights")
	expect_error(offset_fit(X_reg, y_reg, split_rule = "poisson"), "counts")
	expect_error(offset_fit(X_reg, y_reg, sample_sizes = "balanced"), "strata")
	for (penalty in list(0, -1, NA, "lasso", c(1, 2))) expect_error(offset_fit(X_reg, y_reg, penalty = penalty), "penalty")
	expect_error(offset_fit(replace(X_reg, 1, Inf), y_reg), "infinite")
	expect_error(offset_fit(X_reg, replace(y_reg, 1, NA)), "missing")
	expect_error(offset_fit(X_reg, y_reg, weights = -y_reg^2), "weights")
	mod = offset_fit(X_reg, y_reg, penalty = 1)
	expect_error(predict(mod, X_reg, se = TRUE), "'se'")
	expect_error(predict(mod, X_reg, "response", "none", 0.9, 5), "without a name")
	expect_error(predict(mod, newdata = X_reg), "new_data")
	expect_error(predict(mod, X_reg, type = "shap"), "type")
	#functions for forests would only see a part of the model
	skip = c("YARF_custom_functions", "YARF_build_info", "YARF_import", "YARF_offset", "YARF_boost_once", "YARF_mixed", "YARF_counts", "YARF_rules", "YARF_select", "YARF_tune", "YARF", "js", "calcAUC", "set_YARF_num_cores", "shared_initial_substring", "YARFROC", "YARFCART", "YARFBAG", "model_fit_test", "tree_average_proximity_info", "YARF_merge", "YARF_isolation", "YARF_ordinal", "YARF_causal")
	for (name in setdiff(getNamespaceExports("YARF"), skip)){
		f = get(name, envir = asNamespace("YARF"))
		if (is.function(f)) expect_error(quiet(f(mod)), "no model of YARF()", fixed = TRUE, info = name)
	}
	expect_error(YARF_merge(mod, mod), "YARF")
	expect_error(tree_average_proximity_info(mod))
})

#the forest inside must be the one that YARF() fits to the residuals with the same functions, and its out-of-bag predictions are added to those of the regression
expect_custom_offset = function(scripts, corrected = FALSE, ...){
	mod = offset_fit(X_reg, y_reg, penalty = 0.05, ...) #the residuals do not depend on the functions
	with_scripts = do.call(offset_fit, c(list(X_reg, y_reg, penalty = 0.05), scripts, list(...)))
	expect_identical(with_scripts$forest$y, mod$forest$y)
	alone = do.call(fit, c(list(X_reg, mod$forest$y), scripts, list(...)))
	label = paste(names(scripts), collapse = ", ")
	expect_identical(predict(with_scripts$forest, X_reg), predict(alone, X_reg), label = label)
	expect_equal(predict(with_scripts, X_reg), predict(mod, X_reg, type = "linear") + predict(alone, X_reg), label = label)
	expect_false(identical(predict(with_scripts, X_reg), predict(mod, X_reg)), label = label)
	if (!corrected) expect_equal(with_scripts$y_oob, mod$y_linear_oob + alone$y_oob, label = label)
	#and the penalty can be chosen with them
	expect_gt(do.call(offset_fit, c(list(X_reg, y_reg), scripts, list(...)))$penalty, 0)
	invisible(with_scripts)
}

test_that("all custom functions work for the forest, in JavaScript", {
	usual_choice = "function chooseSplit(node, c) { let best = -1, cost = node.cost(); for (let k = 0; k < c.size(); k++) if (c.get(k).cost < cost) { cost = c.get(k).cost; best = k; } return node.depth > 3 ? -1 : best; }"
	#those that only decide how the trees grow: the leaves are means
	for (scripts in list(
		list(mtry_script = js("function tryVars(node) { return [0, node.rng().rand() < 0.5 ? 1 : 2]; }")),
		list(split_vals_script = js("function tryVals(node, j) { return [0, 0.5, 2]; }")),
		list(make_node_to_leaf_script = js("function makeNodeIntoLeaf(node) { return node.nodeSize() < 30; }")),
		list(cost_single_node_calc_script = js("function nodeCost(node) { const y = node.node_ys(), m = median(y); let s = 0; for (const v of y) s += Math.abs(v - m); return s; }")),
		list(cost_both_children_calc_script = js("function totalChildrenCost(l, r) { return Math.max(l.cost(), r.cost()); }")),
		list(missing_direction_script = js("function missingDirection(node, j, value) { return 0; }"), split_vals_script = js("function tryVals(node, j) { return [0.5]; }")),
		list(split_candidates_script = js("function trySplits(node) { return [{features: [0, 1], values: [node.rng().rand()]}]; }"), split_direction_script = js("function goesRight(x, split) { return x[0] + x[1] > split.values[0]; }")),
		list(choose_split_script = js(usual_choice)),
		list(split_priority_script = js("function splitPriority(node, split) { return -node.depth; }"), max_leaves = 6)
	)) expect_custom_offset(scripts, corrected = TRUE)
	#those that change what is predicted
	expect_custom_offset(list(node_assign_script = js("function assignYhatToNode(node) { return median(node.node_ys()); }")))
	expect_custom_offset(list(leaf_predict_script = js("function predictAtLeaf(leaf, x) { return leaf.y_pred + shift * x[0]; }"), shared_scripts = js("const shift = 0.1;")))
	expect_custom_offset(list(aggregation_script = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }")))
	#one number from several
	expect_custom_offset(list(node_assign_script = js("function assignYhatToNode(node) { return [node.y_mean(), 7]; }"), aggregation_script = js("function aggregateYhatsIntoOneYhat(y_hats, query, yarf) { return y_hats.reduce((a, b) => a + b[0], 0) / y_hats.length; }")))
	expect_error(offset_fit(X_reg, y_reg, node_assign_script = js("function assignYhatToNode(node) { return [node.y_mean(), 7]; }")), "one number")
	#boosting on the residuals of the regression: the trees know the observations through those before them
	boosted = expect_custom_offset(list(prepare_tree_script = js("function prepareTree(tree, yarf) { const y = yarf.data.y; for (let t = 0; t < tree.tree_num; t++) { const f = yarf.fitted(t); for (let i = 0; i < y.length; i++) y[i] -= 0.1 * f[i]; } tree.y = y; }"),
		aggregation_script = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return 0.1 * y_hats.reduce((a, b) => a + b, 0); }")))
	expect_error(predict(boosted, X_reg, interval = "oob"), "prepare_tree_script")
	#what is kept with a node changes no prediction
	kept = offset_fit(X_reg, y_reg, penalty = 0.05, after_node_birth_function_script = js("function nodeAfterNodeBirth(node) { node.set_other_info('n', [node.nodeSize()]); }"))
	expect_identical(predict(kept, X_reg), predict(offset_fit(X_reg, y_reg, penalty = 0.05), X_reg))
	#the end of the forest
	mod = offset_fit(X_reg, y_reg, penalty = 0.05, num_trees = 100, fit_until_convergence = TRUE, convergence_script = js("function hasConverged(costs, yarf) { return costs.length >= 12; }"))
	expect_equal(YARF_progress(mod$forest, FALSE)$num_trees_completed, 12)
	expect_false(is.na(mod$rmse_oob))
	expect_error(offset_fit(X_reg, y_reg, fit_until_convergence = TRUE, tolerance = 1, oob_cost_calculation_script = js("function oobCost(y_hat, y) { return 1; }")), "do not go together")
})

test_that("a custom cost sees the responses and the sum, not the residuals", {
	cost = js("function oobCost(y_hat, y) { return y > 0 ? 3 * Math.abs(y - y_hat) : Math.abs(y - y_hat); }")
	mod = offset_fit(X_reg, y_reg, oob_cost_calculation_script = cost)
	costs = abs(y_reg - mod$y_oob) * ifelse(y_reg > 0, 3, 1)
	expect_equal(mod$y_oob_costs, costs)
	expect_equal(c(mod$y_oob_average_cost, mod$y_oob_median_cost, mod$y_oob_total_cost), c(mean(costs), median(costs), sum(costs)))
	expect_output(print(mod), "your cost")
	expect_gte(mod$y_oob_average_cost_corrected, mod$y_oob_average_cost)
	expect_null(mod$rmse_oob_corrected)
	#it also chooses the penalty
	at = 5
	other = offset_fit(X_reg, y_reg, penalty = mod$penalties$penalty[at], seed = 2)
	expect_equal(mean(abs(y_reg - other$y_oob) * ifelse(y_reg > 0, 3, 1)), mod$penalties$error[at])
})

test_that("custom functions in C++", {
	skip_if_no_compiler()
	expect_custom_offset(list(cost_single_node_calc_script = "double nodeCost(Node& node) { VectorXd y = node.node_ys(); double m = median(y), s = 0; for (double v : y) s += std::abs(v - m); return s; }",
		choose_split_script = first_lowest), corrected = TRUE)
	expect_custom_offset(list(node_assign_script = "double assignYhatToNode(Node& node) { return median(node.node_ys()); }",
		leaf_predict_script = "double predictAtLeaf(const Node& leaf, const VectorXd& x) { return leaf.y_pred + 0.1 * x[0]; }"))
	expect_custom_offset(list(aggregation_script = "double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { return median(y_hats); }"))
	mod = offset_fit(X_reg, y_reg, penalty = 0.05, oob_cost_calculation_script = "double oobCost(double y_hat, double y) { return y; }")
	expect_equal(mod$y_oob_costs, y_reg)
})
