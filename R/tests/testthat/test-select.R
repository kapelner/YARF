test_that("features that matter are confirmed, and noise is rejected", {
	set.seed(1)
	X = data.frame(X_reg, f = factor(rep(c("u", "v", "w"), n / 3)), matrix(round(rnorm(n * 6), 2), n))
	for (y in list(y_reg + 2 * (X$f == "v"), factor(y_reg + 2 * (X$f == "v") > 1.5))) for (type in c("permutation", "impurity_oob")){
		mod = fit(X, y, num_trees = 100)
		result = YARF_select(mod, type = type, max_rounds = 40)
		expect_s3_class(result, "YARF_selection")
		expect_true(all(c("a", "f") %in% result$selected))
		expect_lte(sum(startsWith(result$selected, "X")), 1)
		expect_setequal(result$table$name, names(X))
		expect_identical(result$selected, result$table$name[result$table$decision == "confirmed"])
		expect_lte(length(result$highest_shadow), 40)
		expect_true(all(result$table$hits <= result$table$rounds))
		#the decisions follow from the hits
		tab = result$table[result$table$decision == "rejected", ]
		expect_true(all(ncol(X) * pbinom(tab$hits, tab$rounds, 0.5) < 0.01))
	}
	expect_identical(with_cores(3, YARF_select(mod, type = type, max_rounds = 40)), result)
	expect_identical(quiet(YARF_select(mod, type = type, max_rounds = 40, verbose = TRUE)), result)
	expect_output(YARF_select(mod, max_rounds = 2, verbose = TRUE), "round 2: 0 confirmed")
	expect_output(print(result), "confirmed")
	expect_false(identical(YARF_select(mod, type = type, max_rounds = 5, seed = 2)$highest_shadow, YARF_select(mod, type = type, max_rounds = 5)$highest_shadow))
})

test_that("groups, and all settings of the model", {
	groups = YARF_select(fit(X_reg, y_reg, num_trees = 50), covariates = list(both = c("a", "c"), "b"), max_rounds = 15)
	expect_setequal(groups$table$name, c("both", "b"))
	expect_true("both" %in% groups$selected)
	expect_error(YARF_select(fit(X_reg, y_reg), covariates = list(c("a", "b"), "b")), "one group")
	expect_error(YARF_select(fit(X_reg, y_reg), covariates = "zzz"), "zzz")
	X = data.frame(X_miss, f = factor(rep(c("u", "v", "w"), n / 3)))
	set.seed(3)
	for (arguments in list(list(factors = "ordered"), list(monotone = c(a = 1)), list(feature_weights = c(a = 5, c = 0)), list(always_try = "b"), list(feature_penalty = c(b = 0.3)), list(interaction_constraints = list(c("a", "b"), c("c", "f"))),
			list(weights = rep(c(0, 1, 2), n / 3), clusters = rep(1 : 50, 3)), list(split_rule = "absolute"), list(split_rule = "extratrees", replace = FALSE), list(strata = rep(1 : 2, n / 2), sample_sizes = c(30, 20)),
			list(bootstrap_indices = replicate(20, sample(n, n, TRUE), simplify = FALSE)), list(oob_cost_calculation_script = js("function oobCost(y_hat, y) { return Math.abs(y_hat - y); }")), list(mtry = 4), list(max_seconds = 100))){
		mod = do.call(fit, c(list(X, y_reg), arguments))
		result = YARF_select(mod, max_rounds = 12)
		expect_true("a" %in% result$selected, info = names(arguments)[1])
		expect_identical(YARF_select(quiet(round_trip(mod, custom_functions = TRUE)), max_rounds = 12), result, info = names(arguments)[1])
	}
	expect_true("a" %in% YARF_select(YARF_shrink(fit(X, y_reg), 5), max_rounds = 12)$selected)
	expect_true("a" %in% YARF_select(quiet(YARF_merge(fit(X, y_reg), fit(X, y_reg, seed = 2))), max_rounds = 12)$selected)
	expect_error(YARF_select(fit(X, y_reg, mtry_script = js("function tryVars(node) { return [0]; }"))), "custom functions")
})
