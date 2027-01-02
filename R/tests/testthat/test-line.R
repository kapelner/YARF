#YARF_calibrate() for regressions: a line through the out-of-bag predictions, against lm()

set.seed(8)
n_line = 120
X_line = data.frame(a = round(runif(n_line), 3), b = round(runif(n_line), 3), c = round(runif(n_line), 3), f = factor(sample(c("u", "v", "w"), n_line, TRUE)))
y_line = round(4 * X_line$a + 3 * X_line$b + (X_line$f == "v") + rnorm(n_line, sd = 0.3), 3)
new_line = X_line[1 : 20, ]
new_line$a = rev(new_line$a)
w_line = rep(c(1, 2, 0, 3), 30)
g_line = rep(1 : 30, 4)
calibrate = function(mod, ...) suppressWarnings(YARF_calibrate(mod, ...))

#a model with a line against its forest and lm(). Each observation has the line without it, or without its cluster
expect_line = function(mod, new = new_line){
	plain = YARF_calibrate(mod, "none")
	expect_null(plain$calibration)
	weights = if (is.null(mod$weights)) rep(1, mod$n) else as.numeric(mod$weights)
	clusters = if (is.null(mod$clusters)) seq_len(mod$n) else as.integer(factor(mod$clusters))
	data = data.frame(x = plain$y_oob, y = as.numeric(mod$y), w = weights)
	line_of = function(rows){
		rows = rows & !is.na(data$x) & !is.na(data$y) & data$w > 0
		line = unname(coef(lm(y ~ x, data[rows, ], weights = w)))
		if (line[2] < 0) c(weighted.mean(data$y[rows], data$w[rows]), 0) else line
	}
	line = line_of(TRUE)
	expect_equal(unname(mod$calibration$line), line, tolerance = 1e-8)
	expect_equal(predict(mod, new), line[1] + line[2] * predict(plain, new), tolerance = 1e-10)
	gap = if (is.null(mod$oob_gap)) 0 else mod$oob_gap
	without = vapply(seq_len(mod$n), function(i) sum(line_of(clusters != clusters[i] & abs(seq_len(mod$n) - i) > gap) * c(1, data$x[i])), 0)
	expect_equal(mod$y_oob, without, tolerance = 1e-8)
	expect_equal(mod$residuals, as.numeric(mod$y) - mod$y_oob)
	known = !is.na(mod$residuals)
	expect_equal(mod$rmse_oob, sqrt(weighted.mean(mod$residuals[known]^2, weights[known])))
	expect_equal(mod$calibration$scores$rmse, c(plain$rmse_oob, mod$rmse_oob))
	expect_equal(mod$calibration$scores$mae, c(plain$mae_oob, mod$mae_oob))
	invisible(mod)
}

test_that("the line is that of lm(), and each observation is judged by one without it", {
	plain = fit(X_line, y_line, num_trees = 60)
	mod = expect_line(YARF_calibrate(plain))
	expect_gt(mod$calibration$line[["slope"]], 1)
	expect_lt(mod$rmse_oob, plain$rmse_oob)
	expect_identical(mod$calibration$method, "line")
	expect_null(plain$calibration) #the model that was given stays as it is
	expect_identical(predict(YARF_calibrate(mod, "none"), new_line), predict(plain, new_line))
	expect_identical(YARF_calibrate(mod)$calibration, mod$calibration)
	expect_identical(with_cores(3, YARF_calibrate(plain))$y_oob, mod$y_oob)
	expect_output(print(mod), "corrected by YARF_calibrate")
	expect_output(print(mod), paste("RMSE:", round(mod$rmse_oob, 3)))
	#a part of the observations
	some = YARF_update_with_oob_results(mod, indices = c(7, 3))
	expect_identical(some$y_oob, mod$y_oob[c(7, 3)])
})

test_that("other samples, weights, clusters, missing values, honest and monotone trees", {
	X = X_line
	X$a[1 : 30] = NA
	unknown = y_line
	unknown[1 : 5] = NA
	for (args in list(list(weights = w_line), list(clusters = g_line), list(clusters = g_line, weights = w_line), list(replace = FALSE), list(poisson_bootstrap = TRUE), list(strata = X$f), list(strata = X$f, sample_sizes = c(u = 5, v = 9, w = 10)),
			list(honest = TRUE), list(monotone = c(b = 1)), list(split_rule = "extratrees", num_random_splits = 3), list(factors = "ordered"), list(max_seconds = 100), list(nodesize = 30))){
		expect_line(calibrate(do.call(fit, c(list(X, y_line, num_trees = 40), args))))
	}
	#a leaf or a cost with a missing response needs functions that leave it out
	known_mean = js("function assignYhatToNode(node) { const y = node.node_ys().filter(v => !isNaN(v)); return y.length === 0 ? 0 : y.reduce((a, b) => a + b, 0) / y.length; }")
	known_cost = js("function nodeCost(node) { const y = node.node_ys().filter(v => !isNaN(v)), m = y.reduce((a, b) => a + b, 0) / y.length; let s = 0; for (const v of y) s += (v - m) * (v - m); return s; }")
	expect_line(calibrate(fit(X, unknown, num_trees = 40, allow_missingness_in_y = TRUE, node_assign_script = known_mean, cost_single_node_calc_script = known_cost)))
	#two trees leave some observations without a prediction
	few = expect_line(calibrate(fit(X, y_line, num_trees = 2)))
	expect_gt(few$num_oob_obs_missing, 0)
	expect_identical(sum(is.na(few$y_oob)), few$num_oob_obs_missing)
	#a line that does not fall keeps the order
	rising = calibrate(fit(X_line, y_line, num_trees = 40, monotone = c(b = 1)))
	path = X_line[rep(1, 50), ]
	path$b = seq(0, 1, length.out = 50)
	expect_true(all(diff(predict(rising, path)) >= -1e-12))
	expect_error(YARF_calibrate(quiet(YARFCART(X_line, y_line, verbose = FALSE))), "out-of-bag prediction")
})

test_that("with a gap, the line leaves out all that is near in time", {
	in_blocks = (1 : n_line - 1) %/% 10
	for (args in list(list(oob_gap = 3, sample_fraction = 0.1), list(clusters = in_blocks, oob_gap = 9), list(clusters = in_blocks, oob_gap = 2, weights = w_line), list(oob_gap = 2, clusters = g_line))){
		with_few = function(expr) withCallingHandlers(expr, warning = function(w) if (grepl("have no out-of-bag prediction", conditionMessage(w))) invokeRestart("muffleWarning")) #a gap leaves few of these samples out of bag
		mod = with_few(expect_line(calibrate(do.call(fit, c(list(X_line, y_line, num_trees = 60), args)))))
		expect_gt(mod$oob_gap, 0)
		expect_identical(with_few(round_trip(mod))$y_oob, mod$y_oob)
		expect_identical(with_few(yarf_duplicate(mod))$y_oob, mod$y_oob)
	}
})

test_that("the local errors are those of the corrected predictions", {
	mod = calibrate(fit(X_line, y_line, num_trees = 100, weights = w_line))
	plain = YARF_calibrate(mod, "none")
	#v_i(x): in how many trees i is out of bag and in the leaf of x
	similar = function(new){
		of_data = cpp_forest_node_ids(YARF:::forest_pointer(mod), mod$model_matrix_training_data, TRUE, 1L)
		of_new = cpp_forest_node_ids(YARF:::forest_pointer(mod), pre_process_new_data(new, mod), FALSE, 1L)
		sapply(seq_len(nrow(new)), function(k) rowSums(t(t(of_data) == of_new[k, ]) & of_data >= 0, na.rm = TRUE))
	}
	v = similar(new_line) * w_line
	p = predict(mod, new_line)
	found = suppressWarnings(predict(mod, new_line, type = "local_error"))
	expect_equal(found[, "fit"], p)
	expect_equal(found[, "bias"], -colSums(v * mod$residuals) / colSums(v))
	expect_equal(found[, "mse"], colSums(v * mod$residuals^2) / colSums(v))
	expect_false(isTRUE(all.equal(found[, "mse"], suppressWarnings(predict(plain, new_line, type = "local_error"))[, "mse"])))
	intervals = suppressWarnings(predict(mod, new_line, interval = "local", level = 0.8))
	quantile_of = function(k, probability){
		o = order(mod$residuals)
		mod$residuals[o][which(cumsum(v[o, k]) >= (probability - 1e-12) * sum(v[, k]))[1]]
	}
	expect_equal(intervals[, "lwr"], p + vapply(1 : 20, quantile_of, 0, 0.1))
	expect_equal(intervals[, "upr"], p + vapply(1 : 20, quantile_of, 0, 0.9))
})

test_that("local regressions do not use the line, and say so", {
	mod = calibrate(fit(X_line, y_line, num_trees = 30))
	expect_warning({local = YARF_local_linear(mod, penalty = 1)}, "line of YARF_calibrate")
	expect_no_warning({usual = YARF_local_linear(YARF_calibrate(mod, "none"), penalty = 1)})
	expect_identical(predict(local, new_line), predict(usual, new_line))
})

test_that("noise: no steep line in the wrong direction, and no error that is too small", {
	set.seed(3)
	r_squared = vapply(1 : 20, function(rep){
		X = as.data.frame(matrix(runif(300), 60))
		mod = calibrate(fit(X, rnorm(60), num_trees = 100, nodesize = if (rep > 10) 30 else 5))
		expect_gte(mod$calibration$line[["slope"]], 0)
		mod$pseudo_rsq_oob
	}, 0)
	expect_lt(mean(r_squared), 2 * sd(r_squared) / sqrt(20))
	#large leaves: lm() would believe in a line that falls
	X = as.data.frame(matrix(runif(300), 60))
	mod = NULL
	expect_warning({mod = YARF_calibrate(fit(X, rnorm(60), num_trees = 500, nodesize = 50))}, "slope is 0")
	plain = YARF_calibrate(mod, "none")
	expect_lt(coef(lm(plain$y ~ plain$y_oob))[2], -1)
	expect_equal(unname(mod$calibration$line), c(mean(mod$y), 0))
	expect_equal(predict(mod, X), rep(mean(mod$y), 60))
	expect_equal(mod$y_oob, (sum(mod$y) - mod$y) / 59)
})

test_that("intervals, standard errors, quantiles and explanations", {
	mod = calibrate(fit(X_line, y_line, num_trees = 150))
	plain = YARF_calibrate(mod, "none")
	p = predict(mod, new_line)
	intervals = predict(mod, new_line, interval = "oob", level = 0.8)
	expect_equal(intervals[, "fit"], p)
	errors = quantile(mod$residuals, c(0.1, 0.9), type = 1, names = FALSE)
	expect_equal(intervals[, "lwr"], p + errors[1])
	expect_equal(intervals[, "upr"], p + errors[2])
	expect_error(predict(mod, new_line, interval = "conformal"), "conformal")
	expect_error(predict(mod, new_line, se = TRUE), "standard errors of the line")
	expect_warning({quantiles = predict(mod, new_line, type = "quantiles")}, "line of YARF_calibrate")
	expect_identical(quantiles, predict(plain, new_line, type = "quantiles"))
	#they add up to the corrected prediction
	shap = predict(mod, new_line, type = "shap")
	expect_equal(rowSums(shap) + attr(shap, "baseline"), p)
	expect_equal(shap[, "a"], mod$calibration$line[["slope"]] * predict(plain, new_line, type = "shap")[, "a"])
	expect_warning({local = predict(mod, new_line, type = "mdi_plus")}, "before their correction")
	expect_identical(local, predict(plain, new_line, type = "mdi_plus"))
	expect_warning({some = predict_if(mod, new_line, js("function predictIf(leaf) { return true; }"))}, "not corrected")
	expect_equal(some, predict(plain, new_line))
	expect_warning({importance = YARF_importance(mod)}, "without the line")
	expect_identical(importance$table, YARF_importance(plain)$table)
	expect_warning(quiet(cov_importance_test(mod, "a", num_permutation_samples = 2, plot = FALSE)), "without the line")
})

test_that("plots show the corrected predictions", {
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
	mod = calibrate(fit(X_line, y_line, num_trees = 60))
	picture = plot(mod)
	expect_match(picture$labels$subtitle, paste0("RMSE ", signif(mod$rmse_oob, 3)), fixed = TRUE)
	expect_false(identical(picture$labels$subtitle, plot(YARF_calibrate(mod, "none"))$labels$subtitle))
	areas = function(m) YARF:::engine("plot_boundaries", m, list(covariates = c("a", "b"), num_cells = 5))$cells$value
	line = mod$calibration$line
	expect_equal(areas(mod), line[[1]] + line[[2]] * areas(YARF_calibrate(mod, "none")))
	expect_error(plot_calibration(mod), "plot\\(\\)")
})

test_that("a changed forest gets a new line, and never keeps the old one", {
	plain = fit(X_line, y_line, num_trees = 40)
	mod = calibrate(plain)
	expect_line(YARF_add_trees(mod, 20))
	expect_identical(YARF_add_trees(mod, 20)$calibration, calibrate(fit(X_line, y_line, num_trees = 60))$calibration)
	expect_line(YARF_merge(mod, calibrate(fit(X_line, y_line, num_trees = 30, seed = 2))))
	expect_error(YARF_merge(mod, fit(X_line, y_line, num_trees = 30, seed = 2)), "YARF_calibrate")
	expect_identical(yarf_duplicate(mod)$y_oob, mod$y_oob)
	expect_line(yarf_duplicate(mod, y = y_line^2))
	tuned = quiet(YARF_tune(X_line, y_line, num_trees = 30, seed = 1, nodesize = c(5, 20), mtry = 2))
	expect_line(calibrate(tuned$model))

	shrunk = YARF_shrink(mod, 10)
	expect_line(shrunk)
	expect_error(predict(mod, new_line), "were changed after")
	expect_error(YARF_update_with_oob_results(mod), "were changed after")
	expect_line(calibrate(mod))
	trimmed = calibrate(fit(X_line, y_line, num_trees = 40))
	expect_line(prune_YARF_model(trimmed, prune = "alpha", alpha = 1))
	expect_error(predict(trimmed, new_line), "were changed after")
	cut = calibrate(fit(X_line, y_line, num_trees = 40))
	after = prune_YARF_model(cut, js("function pruneIf(node) { return node.depth >= 2; }"))
	expect_error(predict(cut, new_line), "were changed after")
	expect_line(YARF_update_with_oob_results(after))

	other = fit(X_line, y_line, num_trees = 40)
	corrected = calibrate(other)
	expect_error(YARF_set_aggregation_method(corrected, NULL), "Remove it first")
	YARF_set_aggregation_method(other, js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }"))
	expect_error(predict(corrected, new_line), "were changed after")
})

test_that("models in files and saved ones keep their line", {
	for (mod in list(calibrate(fit(X_line, y_line, num_trees = 40, weights = w_line)), YARF_shrink(calibrate(fit(X_line, y_line, num_trees = 40)), 5))){
		back = round_trip(mod)
		expect_identical(back$calibration$line, mod$calibration$line)
		expect_equal(back$calibration, mod$calibration)
		expect_identical(back$y_oob, mod$y_oob)
		expect_identical(predict(back, new_line), predict(mod, new_line))
	}
	for (mod in list(calibrate(fit(X_line, y_line, num_trees = 40, serialize = TRUE)), YARF_shrink(calibrate(fit(X_line, y_line, num_trees = 40, serialize = TRUE)), 5))){
		file = tempfile(fileext = ".rds")
		saveRDS(mod, file)
		expect_identical(predict(readRDS(file), new_line), predict(mod, new_line))
	}
	#a line of an aggregation of one's own
	middle = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }")
	mod = calibrate(fit(X_line, y_line, num_trees = 30, aggregation_script = middle))
	expect_identical(predict(round_trip(mod, custom_functions = TRUE), new_line), predict(mod, new_line))
})

test_that("warnings: what is not the mean, and what cannot be negative", {
	expect_warning(YARF_calibrate(fit(X_line, y_line, split_rule = "absolute")), "medians")
	set.seed(4)
	expect_warning({mod = YARF_calibrate(fit(X_line, rpois(n_line, 8 * (X_line$a > 0.7)), num_trees = 60, split_rule = "poisson"))}, "No response is negative")
	expect_lt(min(mod$y_oob), 0)
})

test_that("custom functions in JavaScript", {
	cost = js("function oobCost(y_hat, y) { return Math.abs(y_hat - y); }")
	mod = YARF_calibrate(fit(X_line, y_line, num_trees = 30, oob_cost_calculation_script = cost))
	expect_equal(mod$y_oob_costs, abs(mod$y_oob - y_line)) #the cost sees the corrected prediction
	expect_equal(mod$y_oob, YARF_calibrate(fit(X_line, y_line, num_trees = 30))$y_oob)
	split = js("function nodeCost(node) { const y = node.node_ys(), m = median(y); let s = 0; for (const v of y) s += Math.abs(v - m); return s; }")
	expect_no_warning(expect_line(YARF_calibrate(fit(X_line, y_line, num_trees = 30, cost_single_node_calc_script = split))))
	leaf = js("function assignYhatToNode(node) { return median(node.node_ys()); }")
	expect_warning({mod = YARF_calibrate(fit(X_line, y_line, num_trees = 30, node_assign_script = leaf))}, "your node_assign_script")
	expect_line(mod)
	middle = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }")
	expect_warning({mod = YARF_calibrate(fit(X_line, y_line, num_trees = 30, aggregation_script = middle))}, "your aggregation_script")
	expect_line(mod)
	two = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return [1, 2]; }")
	expect_error(YARF_calibrate(suppressMessages(fit(X_line, y_line, aggregation_script = two))), "2 numbers")
})

test_that("custom functions in C++", {
	skip_if_no_compiler()
	args = list(oob_cost_calculation_script = "double oobCost(double y_hat, double y) { return std::abs(y_hat - y); }",
		node_assign_script = "double assignYhatToNode(Node& node) { return 2 * node.y_mean(); }",
		aggregation_script = "double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { return y_hats.mean(); }")
	mod = calibrate(do.call(fit, c(list(X_line, y_line, num_trees = 30), args)))
	usual = calibrate(fit(X_line, y_line, num_trees = 30))
	expect_equal(mod$y_oob_costs, abs(mod$y_oob - y_line))
	expect_equal(mod$y_oob, usual$y_oob) #the line undoes the factor of 2
	expect_equal(mod$calibration$line[["slope"]], usual$calibration$line[["slope"]] / 2)
})

test_that("models that are more than a forest have no line", {
	boosted = quiet(YARF_boost_once(X_line, y_line, num_trees = 50, seed = 1, verbose = FALSE, calculate_oob_error = FALSE))
	offset = quiet(YARF_offset(X_line, y_line, num_trees = 10, seed = 1, verbose = FALSE))
	expect_error(YARF_calibrate(boosted), "no model of YARF")
	expect_error(YARF_calibrate(offset), "no model of YARF")
	expect_error(YARF_calibrate(fit(X_line, y_line), "straight"), "method")
})
