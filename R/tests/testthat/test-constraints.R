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
y_wave = round(y_reg + 2 * sin(8 * X_reg$b), 3) #the last digits of sin() differ between systems, and can decide which of two equally good splits is taken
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

#the columns that are split on the way to each split node of the forest, with its own
paths = function(mod){
	column = YARF:::cpp_feature_columns(mod$training_columns)
	unique(unlist(lapply(all_trees(mod), function(tab){
		on_path = vector("list", nrow(tab))
		for (r in which(!tab$is_leaf)){ #parents come first
			on_path[[r]] = sort(unique(c(on_path[[r]], names(mod$X)[column[tab$split_attribute[r]]])))
			for (side in c("left", "right")) on_path[[match(tab[[side]][r], tab$id)]] = on_path[[r]]
		}
		vapply(on_path[!tab$is_leaf], paste, character(1), collapse = "+")
	})))
}

test_that("groups of features work with everything else", {
	groups = list(c("a", "b"), c("b", "c", "f"))
	in_a_group = function(mod) for (path in strsplit(paths(mod), "+", fixed = TRUE)) expect_true(length(path) == 1 || any(sapply(groups, function(group) all(path %in% group))))
	for (y in list(y_wave, y_two)){
		for (more in list(list(), list(factors = "ordered"), list(split_rule = "extratrees"), list(monotone = c(a = 1L)))){
			mod = expect_works_together(y, c(list(interaction_constraints = groups), more))
			in_a_group(mod)
			expect_true(any(lengths(strsplit(paths(mod), "+", fixed = TRUE)) > 1))
		}
	}
	free = fit(X_split, y_wave)
	expect_true("a+b+c" %in% paths(free))
	#a column in no group is alone, but all levels of a factor belong together
	mod = fit(X_split, y_wave + 2 * (X_split$f == "u") + (X_split$f == "v"), interaction_constraints = list(c("a", "b")), nodesize = 1)
	expect_setequal(paths(mod), c("a", "b", "a+b", "c", "f"))
	below_itself = sapply(all_trees(mod), function(tab) any(tab$split_attribute >= 4 & tab$depth > 1, na.rm = TRUE))
	expect_true(any(below_itself))
	#an additive model: with all else equal, a step in one column changes the prediction by the same amount wherever the others are
	additive = fit(X_split, y_wave, interaction_constraints = list(), mtry = "all")
	expect_true(all(paths(additive) %in% names(X_split)))
	step = predict(additive, transform(X_split, a = 1)) - predict(additive, transform(X_split, a = -1))
	expect_lt(diff(range(step)), 1e-10)
	expect_identical(fit(X_split, y_wave, interaction_constraints = list("a", "b"), mtry = "all")$y_oob, additive$y_oob)
	expect_identical(additive$interaction_constraints, list())
	expect_identical(round_trip(additive)$interaction_constraints, list())
	#numbers instead of names, another order, and custom functions
	expect_identical(fit(X_split, y_wave, interaction_constraints = list(c(2, 1), 2 : 4))$y_oob, fit(X_split, y_wave, interaction_constraints = groups)$y_oob)
	in_a_group(fit(X_split, y_wave, interaction_constraints = groups, mtry_script = js("function tryVars(node) { return [0, 1, 2, 3]; }")))
	in_a_group(fit(X_split, y_wave, interaction_constraints = groups, feature_weights = c(c = 0), always_try = "a"))
	for (wrapper in list(YARFCART, YARFBAG)) in_a_group(quiet(wrapper(X_split, y_wave, interaction_constraints = groups, calculate_oob_error = FALSE, verbose = FALSE)))
	expect_error(quiet(cov_importance_test(mod, "a", num_permutation_samples = 2, plot = FALSE)), NA)
	expect_error(fit(X_split, y_wave, interaction_constraints = c("a", "b")), "list")
	expect_error(fit(X_split, y_wave, interaction_constraints = list(c("a", "zzz"))), "zzz")
	expect_error(fit(X_split, y_wave, interaction_constraints = list(c("a", "a"))), "interaction_constraints")
	expect_error(YARF_merge(fit(X_split, y_wave, interaction_constraints = groups), fit(X_split, y_wave, interaction_constraints = groups[1], seed = 2)), "interaction_constraints")
})

test_that("penalties for features that are not used yet work with everything else", {
	X_more = data.frame(X_split, d = X_reg$b[n : 1], e = rep(1 : 5, n / 5), g = X_reg$a[n : 1]) #so that mtry is 2 at least
	for (y in list(y_wave, y_two)){
		for (more in list(list(), list(factors = "ordered"), list(split_rule = "extratrees"), list(monotone = c(a = 1L)), list(interaction_constraints = list(c("a", "b", "c"))))){
			#(with a chooseSplit() a penalty is an error, so this part of the test is without it)
			expect_works_together(y, c(list(feature_penalty = 0.95), more), X = X_more, chooses = FALSE)
		}
	}
	#how many columns are used
	set.seed(3)
	X = as.data.frame(matrix(rnorm(n * 30), n))
	y = X[[1]] + rnorm(n, sd = 0.5)
	for (j in 2 : 10) X[[j]] = X[[1]] + rnorm(n, sd = 0.3)
	num_used = function(...) sum(query_variable_counts(fit(X, y, nodesize = 20, num_trees = 60, ...)) > 0)
	expect_lt(num_used(feature_penalty = 0.95), num_used(feature_penalty = 0.5))
	expect_lt(num_used(feature_penalty = 0.5), num_used())
	expect_identical(with_cores(3, fit(X, y, feature_penalty = 0.5))$y_oob, fit(X, y, feature_penalty = 0.5)$y_oob)
	#columns without a penalty are preferred
	some = query_variable_counts(fit(X, y, nodesize = 20, feature_penalty = stats::setNames(rep(0.9, 9), names(X)[2 : 10]), mtry = "all"))
	expect_gt(sum(unlist(some)[1]), sum(unlist(some)[2 : 10]))
	#the levels of a factor are one column
	mod = fit(X_split, y_wave, feature_penalty = c(f = 0.3))
	expect_identical(mod$feature_penalty, c(a = 0, b = 0, c = 0, f = 0.3))
	expect_identical(round_trip(mod)$feature_penalty, mod$feature_penalty)
	expect_identical(fit(X_split, y_wave, feature_penalty = c(0, 0, 0, 0.3))$y_oob, mod$y_oob)
	expect_identical(fit(X_split, y_wave, feature_penalty = rep(0.2, 4))$feature_penalty, 0.2)
	expect_identical(fit(X_split, y_wave, feature_penalty = 0)$y_oob, fit(X_split, y_wave)$y_oob)
	for (wrapper in list(YARFCART, YARFBAG)) expect_error(quiet(wrapper(X_split, y_wave, feature_penalty = 0.5, calculate_oob_error = FALSE, verbose = FALSE)), NA)
	expect_error(quiet(cov_importance_test(mod, "a", num_permutation_samples = 2, plot = FALSE)), NA)
	expect_warning(fit(X_split, y_wave, feature_penalty = 0.5, mtry = 1), "no effect")
	for (penalty in list(1, -0.1, NA_real_, "a", c(0.1, 0.2), c(zzz = 0.1))) expect_error(fit(X_split, y_wave, feature_penalty = penalty), "feature_penalty")
	expect_error(fit(X_split, y_wave, feature_penalty = 0.1, choose_split_script = js("function chooseSplit(node, c) { return 0; }")), "choose_split_script")
	expect_error(YARF_merge(mod, fit(X_split, y_wave, feature_penalty = 0.3, seed = 2)), "feature_penalty")
})
