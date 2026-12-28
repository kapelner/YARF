#methods that were made apart, used together
shares = function(gap, y) sapply(levels(y), function(level) drop(gap %*% (y == level)))

test_that("SHAP values and RF-GAP explain the class probabilities, whatever the weights and samples", {
	id = rep(1 : 30, 5)
	for (arguments in list(list(), list(class_weights = "balanced"), list(class_weights = c(high = 5), weights = rep(1 : 3, 50)), list(sample_sizes = "balanced", class_weights = c(low = 3)),
			list(clusters = id, min_leaf_size = 4), list(replace = FALSE, max_depth = 4, weights = rep(1 : 3, 50)))){
		mod = do.call(fit, c(list(X_miss, y_cls, num_trees = 60, nodesize = 5), arguments))
		shap = predict(mod, X_miss[1 : 40, ], type = "shap")
		sums = apply(shap, c(1, 3), sum) + rep(attr(shap, "baseline"), each = 40)
		expect_equal(sums, predict(mod, X_miss[1 : 40, ], type = "prob"), ignore_attr = TRUE)
		mod = quiet(YARF_update_with_oob_results(mod, probabilities = TRUE))
		expect_equal(shares(YARF_proximity(mod, type = "gap"), y_cls), mod$prob_oob, ignore_attr = TRUE)
	}
})

test_that("standard errors of the importance work for all kinds of samples, and are those of whole clusters", {
	errors = function(mod, num_subsamples = 30) YARF_importance(mod, num_subsamples = num_subsamples)$table$standard_error
	strata = rep(c("s", "t", "u"), 50)
	for (arguments in list(list(replace = FALSE), list(strata = strata), list(strata = strata, sample_sizes = c(10, 0, 20)), list(clusters = rep(1 : 50, 3)), list(sample_fraction = 1.5), list(max_seconds = 100))){
		mod = do.call(fit, c(list(X_reg, y_reg), arguments))
		expect_true(all(is.finite(errors(mod, 3))))
	}
	expect_true(all(is.finite(errors(fit(X_reg, y_cls, sample_sizes = "balanced"), 3))))
	#copies of the observations tell nothing new, so with clusters of copies the errors are about those of the original data
	copies = rep(seq_len(n), 4)
	alone = errors(fit(X_reg, y_reg, num_trees = 50))[1]
	clustered = errors(fit(X_reg[copies, ], y_reg[copies], num_trees = 50, clusters = copies))[1]
	naive = errors(fit(X_reg[copies, ], y_reg[copies], num_trees = 50))[1]
	expect_gt(clustered, 0.6 * alone)
	expect_lt(naive, 0.75 * clustered)
	expect_error(errors(fit(X_reg, y_reg, clusters = rep(1 : 2, 75))), "too few clusters")
	pruned = fit(X_reg, y_reg)
	prune_YARF_model(pruned, js("function pruneIf(node) { return node.depth >= 3; }"))
	expect_error(errors(pruned), "pruned")
	#trimmed and shrunk forests
	expect_true(all(is.finite(errors(YARF_shrink(prune_YARF_model(fit(X_reg, y_reg), prune = "alpha", alpha = 1), 10), 3))))
})

test_that("limits and weights of features and classes are kept by all that makes new models", {
	settings = list(max_depth = 5, min_leaf_size = 3, feature_weights = c(a = 2), always_try = "c", class_weights = c(high = 3), clusters = rep(1 : 30, 5))
	make = function(...) do.call(fit, utils::modifyList(c(list(X_reg, y_cls), settings), list(...)))
	mod = make()
	more = quiet(YARF_add_trees(mod, 15))
	expect_identical(all_trees(more)[21 : 35], all_trees(make(num_trees = 35))[21 : 35])
	expect_identical(more$y_oob, make(num_trees = 35)$y_oob)
	expect_identical(quiet(yarf_duplicate(mod))$y_oob, mod$y_oob)
	back = round_trip(mod)
	expect_identical(back[names(settings)], mod[names(settings)])
	expect_identical(quiet(YARF_add_trees(back, 15))$y_oob, more$y_oob)
	expect_equal(quiet(YARF_merge(mod, make(seed = 2)))$num_trees, 40)
	others = list(max_depth = 6, min_leaf_size = 2, feature_weights = c(a = 3), always_try = "b", class_weights = c(high = 2))
	for (name in names(others)){
		changed = settings
		changed[[name]] = others[[name]]
		expect_error(YARF_merge(mod, do.call(fit, c(list(X_reg, y_cls, seed = 2), changed))), name)
	}
})
