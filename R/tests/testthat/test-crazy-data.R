#bugs that benchmarking/crazy_data has found

test_that("a model with one feature predicts new data with more columns", {
	for (y in list(y_reg, y_cls)){
		mod = fit(X_reg["a"], y)
		expect_warning(predicted <- predict(mod, X_reg), "column names")
		expect_identical(predicted, predict(mod, X_reg["a"]))
	}
	expect_error(suppressWarnings(predict(fit(X_reg["a"], y_reg), X_reg["b"])), "not found in the prediction set")
})

test_that("no node is without observations if all split values are rounded to the next value", {
	set.seed(5)
	n = 300
	noise = data.frame(a = rnorm(n), c = rnorm(n))
	for (x in list(2^53 + 2 * sample(10, n, TRUE), 1 + .Machine$double.eps * sample(0 : 9, n, TRUE))) for (weights in list(NULL, rep(1 : 3, 100))) for (y in list(rnorm(n), factor(rnorm(n) > 0))){
		X = data.frame(x = x, noise)
		mod = fit(X, y, num_trees = 100, weights = weights)
		for (tab in all_trees(mod)) expect_gt(min(tab$size), 0)
		expect_false(anyNA(predict(mod, data.frame(lapply(X, sample)))))
	}
})

test_that("responses must be finite", {
	for (bad in c(Inf, -Inf)) for (rule in list(NULL, "absolute")) expect_error(fit(X_reg, replace(y_reg, 7, bad), split_rule = rule), "must be finite, but that of observation 7")
})

test_that("responses whose squared errors are infinite or 0 are refused, and others can be as large or small", {
	usual = fit(X_reg, y_reg)
	for (k in c(-400, 400)) expect_equal(predict(fit(X_reg, y_reg * 2^k), X_reg) / 2^k, predict(usual, X_reg))
	expect_error(fit(X_reg, y_reg * 1e160), "too large")
	expect_error(fit(X_reg, y_reg * 1e151, weights = rep(1e6, n)), "too large")
	expect_error(fit(X_reg, y_reg * 1e-160), "too close")
	for (rule in c("absolute", "rank")) for (size in c(1e-160, 1e160)) expect_gt(cor(predict(fit(X_reg, y_reg * size, split_rule = rule), X_reg) / size, y_reg), 0.9)
	expect_equal(predict(fit(X_reg, rep(1e200, n)), X_reg) / 1e200, rep(1, n))
	expect_error(fit(X_reg, factor(y_reg > 0)), NA)
})

test_that("a factor with nothing but missing values can be in a model for rules and selections", {
	X = data.frame(X_reg, f = factor(rep(NA, n), levels = c("u", "v")))
	for (y in list(y_reg, factor(y_reg > 0))){
		mod = fit(X, y)
		rules = YARF_rules(mod, num_trees = 50, seed = 1)
		expect_length(predict(rules, X), n)
		selected = YARF_select(mod, max_rounds = 12)
		expect_true("a" %in% selected$selected)
		of_f = selected$table[selected$table$name == "f", ]
		expect_identical(of_f$decision, "rejected")
		expect_equal(of_f$importance, 0)
	}
})

test_that("a column with both infinities and missing values is imputed, not left out", {
	X = data.frame(a = replace(X_reg$a, 1 : 6, c(Inf, -Inf, NA, Inf, NA, -Inf)), b = X_reg$b, c = rep(c(-Inf, Inf, NA), n / 3))
	mod = fit(X, y_reg, replace_missing_data_with_x_j_bar = TRUE)
	expect_named(mod$X, c("a", "b", "c"))
	expect_equal(mod$X$a[1 : 6], c(Inf, -Inf, mean(X_reg$a[-(1 : 6)]), Inf, mean(X_reg$a[-(1 : 6)]), -Inf))
	expect_identical(mod$X$c, rep(c(-Inf, Inf, 0), n / 3))
	expect_false(anyNA(predict(mod, X)))
})

test_that("data without any value are refused", {
	none = data.frame(a = rep(NA_real_, n), b = NA)
	no_levels = data.frame(f = factor(rep(NA, n), levels = c("u", "v")))
	for (y in list(y_reg, y_cls)) for (settings in list(list(), list(factors = "ordered", split_rule = "extratrees", mtry = 1), list(max_leaves = 1))){
		for (X in list(none, no_levels)) expect_error(suppressWarnings(do.call(fit, c(list(X, y, replace_missing_data_with_x_j_bar = TRUE), settings))), "nothing to split by")
	}
	expect_error(fit(no_levels, y_reg), "nothing to split by")
	imputed = function(fun, ...) expect_error(quiet(suppressWarnings(fun(none, ..., replace_missing_data_with_x_j_bar = TRUE))), "nothing to split by")
	imputed(YARF_causal, y_reg, rep(0 : 1, n / 2))
	imputed(YARF_counts, rep(0 : 2, n / 3))
	imputed(YARF_ordinal, factor(rep(1 : 3, n / 3), ordered = TRUE))
	expect_error(quiet(YARF_isolation(no_levels)), "nothing to split by")
	expect_error(fit(data.frame(X_reg, none = NA), y_reg, replace_missing_data_with_x_j_bar = TRUE), NA)
})
