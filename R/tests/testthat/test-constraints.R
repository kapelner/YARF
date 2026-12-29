#Constraints on the trees: monotone features. cpp_tests/test_constraints.cpp checks the splits by their definitions.

#by how much predictions fall, at most, where they should rise in this column (sign 1) or fall (-1), with the other columns as in the data
worst_step = function(mod, X, column, sign, type = "response", values = seq(min(X[[column]], na.rm = TRUE) - 1, max(X[[column]], na.rm = TRUE) + 1, length.out = 25)){
	at = lapply(values, function(value){
		X[[column]] = value
		y_hat = predict(mod, X, type = type)
		if (type == "prob") y_hat[, 2] else as.numeric(y_hat)
	})
	max(0, -sign * unlist(Map(`-`, at[-1], at[-length(at)])))
}
#`a` has missing values and a true effect, which is not monotone in `b`
y_wave = y_reg + 2 * sin(8 * X_reg$b)
y_two = factor(ifelse(y_wave > 1.5, "yes", "no"))

test_that("monotone features work with everything else", {
	signs = c(a = 1L, b = -1L)
	for (y in list(y_wave, y_two)){
		types = if (is.factor(y)) c("response", "prob") else "response"
		for (more in list(list(), list(factors = "ordered"), list(split_rule = "extratrees", num_random_splits = 3L), list(split_rule = if (is.factor(y)) "entropy" else "rank"))){
			usual = is.null(more$split_rule)
			mod = expect_works_together(y, c(list(monotone = signs), more), trims = usual || more$split_rule == "extratrees")
			for (type in types) for (column in names(signs)) expect_lte(worst_step(mod, X_split, column, signs[[column]], type), 1e-12)
		}
		free = fit(X_split, y)
		for (type in types) expect_gt(worst_step(free, X_split, "b", -1, type), 0.05)
		#whatever is done to the trees afterwards
		small = quiet(prune_YARF_model(mod, js("function pruneIf(node) { return node.depth >= 4; }")))
		for (type in types) for (column in names(signs)) expect_lte(worst_step(small, X_split, column, signs[[column]], type), 1e-12)
		added = quiet(YARF_add_trees(fit(X_split, y, monotone = signs), 5))
		expect_lte(worst_step(added, X_split, "b", -1), 1e-12)
		back = round_trip(fit(X_split, y, monotone = signs))
		expect_lte(worst_step(quiet(YARF_add_trees(back, 5)), X_split, "b", -1), 1e-12)
	}
	mod = fit(X_split, y_wave, monotone = signs)
	for (lambda in c(1, 20)) for (column in names(signs)) expect_lte(worst_step(YARF_shrink(mod, lambda), X_split, column, signs[[column]]), 1e-12)
	expect_lte(worst_step(quiet(prune_YARF_model(fit(X_split, y_wave, monotone = signs), prune = "alpha", alpha = 0.5)), X_split, "b", -1), 1e-12)
	expect_lte(worst_step(fit(X_split, y_wave, monotone = signs, weights = rep(c(0, 1, 2.5), 50), no_missing_data_split_rule = "CONDITIONAL_ON_QUANTILE"), X_split, "a", 1), 1e-12)
	expect_lte(worst_step(fit(X_split, y_two, monotone = signs, class_weights = c(yes = 4)), X_split, "a", 1, "prob"), 1e-12)
	#the wrappers and the permutation test
	expect_lte(worst_step(quiet(YARFCART(X_split, y_wave, monotone = signs, calculate_oob_error = FALSE, verbose = FALSE)), X_split, "b", -1), 1e-12)
	expect_lte(worst_step(quiet(YARFBAG(X_split, y_wave, monotone = signs, num_trees = 5, verbose = FALSE)), X_split, "b", -1), 1e-12)
	expect_error(quiet(YARFROC(X_split, y_two, monotone = signs, num_trees = 20, desired_interval = 0.5, plot = FALSE, verbose = FALSE)), NA)
	expect_error(quiet(cov_importance_test(mod, "a", num_permutation_samples = 2, plot = FALSE)), NA)
})

test_that("monotone features are given by names or for all columns, and must have an order", {
	by_name = fit(X_split, y_wave, monotone = c(b = -1, a = 1, c = 0))
	expect_identical(by_name$monotone, c(a = 1L, b = -1L))
	expect_identical(fit(X_split, y_wave, monotone = c(1, -1, 0, 0))$y_oob, by_name$y_oob)
	expect_identical(fit(X_split, y_wave, monotone = c(a = 0))$y_oob, fit(X_split, y_wave)$y_oob)
	expect_error(fit(X_split, y_wave, monotone = c(1, -1)), "4 columns")
	expect_error(fit(X_split, y_wave, monotone = c(zzz = 1)), "zzz")
	expect_error(fit(X_split, y_wave, monotone = c(a = 2)), "'monotone' must have 1")
	for (factors in c("dummies", "ordered")) expect_error(fit(X_split, y_wave, monotone = c(f = 1), factors = factors), "no order")
	expect_error(fit(transform(X_split, f = as.character(f)), y_wave, monotone = c(f = 1)), "no order")
	expect_error(fit(X_split, y_cls, monotone = c(a = 1)), "3 classes")
	expect_error(fit(X_split, replace(y_wave, 1, NA), allow_missingness_in_y = TRUE, monotone = c(a = 1)), "missing")
	aggregation = js("function aggregateYhatsIntoOneYhat(y) { return y[0]; }")
	expect_error(fit(X_split, y_wave, monotone = c(a = 1), aggregation_script = aggregation), "aggregation_script")
	expect_error(fit(X_split, y_wave, monotone = c(a = 1), node_assign_script = js("function assignYhatToNode(node) { return 1; }")), "node_assign_script")
	expect_error(YARF_set_aggregation_method(by_name, aggregation), "monotone")
	expect_null(by_name$forest$scripts$aggregation)
	expect_error(YARF_merge(by_name, fit(X_split, y_wave, monotone = c(a = 1), seed = 2)), "monotone")
	#ordered factors are numbers
	ordered_levels = transform(X_split, f = factor(f, levels = c("w", "u", "v"), ordered = TRUE))
	mod = fit(ordered_levels, y_wave + 2 * (X_split$f == "u"), monotone = c(f = 1))
	at = sapply(levels(ordered_levels$f), function(level) predict(mod, transform(ordered_levels, f = factor(level, levels = levels(f), ordered = TRUE))))
	expect_true(all(at[, 2] - at[, 1] >= -1e-12 & at[, 3] - at[, 2] >= -1e-12))
	#a formula names the columns
	expect_identical(fit(y ~ ., data = data.frame(X_split, y = y_wave), monotone = c(b = -1, a = 1))$y_oob, by_name$y_oob)
})
