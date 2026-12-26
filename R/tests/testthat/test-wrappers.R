test_that("splits_on() works while a tree grows", {
	#a new feature costs more: with a high price, each tree uses one feature only
	mod = fit(X_reg, y_reg, mtry = "all", choose_split_script = js("function chooseSplit(node, candidates) {
		let best = -1, cost = node.cost();
		for (let k = 0; k < candidates.size(); k++){
			const c = candidates.get(k);
			const is_new = node.depth > 1 && !node.tree.splits_on(c.feature);
			if (!is_new && c.cost < cost) { best = k; cost = c.cost; }
		}
		return best;
	}"))
	expect_true(all(vapply(all_trees(mod), function(tree) length(unique(na.omit(tree$split_attribute))) <= 1, logical(1))))
	priority = js("function splitPriority(node, split) { return node.tree.splits_on(split.feature) ? 2 : 1; }")
	expect_length(predict(fit(X_reg, y_reg, split_priority_script = priority), X_reg), n)
})

test_that("the out-of-bag R^2 is about the observations with a prediction", {
	set.seed(1)
	y = rnorm(n)
	mod = fit(X_reg, y, num_trees = 1)
	known = !is.na(mod$y_oob)
	expect_lt(sum(known), n)
	expect_equal(mod$pseudo_rsq_oob, 1 - sum((y - mod$y_oob)[known]^2) / sum((y[known] - mean(y[known]))^2))
})

test_that("infinite features are split", {
	for (values in list(c(-Inf, Inf), c(0, Inf), c(-Inf, 0))){
		X = data.frame(x = rep(values, 50))
		#with weights, another search may find the splits
		for (weights in list(NULL, rep(1 : 2, 50))){
			mod = fit(X, rep(c(0, 10), 50), weights = weights)
			expect_equal(predict(mod, data.frame(x = values)), c(0, 10))
		}
	}
})

test_that("JavaScript works deep in other calls of R", {
	mod = fit(X_reg, y_reg)
	never = js("function pruneIf(node) { return false; }")
	prune_YARF_model(mod, never)
	nested = function(depth) if (depth == 0) prune_YARF_model(mod, never) else tryCatch(eval(do.call(nested, list(depth - 1))), error = stop)
	expect_error(nested(60), NA)
})

test_that("bagging and CART take Xy", {
	Xy = cbind(X_reg, y = y_reg)
	for (build in list(YARFBAG, YARFCART)){
		args = list(seed = 1, verbose = FALSE)
		if (identical(build, YARFBAG)) args$num_trees = 5
		together = quiet(do.call(build, c(list(Xy = Xy), args)))
		apart = quiet(do.call(build, c(list(X_reg, y_reg), args)))
		expect_equal(predict(together, X_reg), predict(apart, X_reg))
		expect_error(quiet(do.call(build, args)), "training set")
	}
})

test_that("CART uses mtry", {
	expect_equal(quiet(YARFCART(X_reg, y_reg, verbose = FALSE))$forest$settings$mtry, 3)
	expect_equal(quiet(YARFCART(X_reg, y_reg, mtry = 1, verbose = FALSE))$forest$settings$mtry, 1)
	expect_equal(quiet(YARFCART(X_reg, y_reg, mtry = "all", verbose = FALSE))$forest$settings$mtry, 3)
})

test_that("the classes that all trees predict are a matrix", {
	mod = fit(X_reg, y_cls, num_trees = 7)
	votes = YARF_predict_all_trees(mod, X_reg[1 : 4, ])
	expect_equal(dim(votes), c(4, 7))
	expect_s3_class(votes, "factor")
	expect_equal(levels(votes), levels(y_cls))
	numbers = YARF:::cpp_forest_predict_all_trees(mod$forest$pointer, mod$model_matrix_training_data[1 : 4, ], FALSE, 1L)
	expect_equal(matrix(as.character(votes), 4), matrix(levels(y_cls)[numbers], 4))
	expect_equal(as.character(votes[2, ]), levels(y_cls)[numbers[2, ]])
	expect_equal(dim(YARF_predict_all_trees(mod, X_reg[1, ])), c(1, 7))
})

test_that("an ordered factor as the response is a clear error", {
	expect_error(fit(X_reg, factor(y_cls, ordered = TRUE)), "ordered factor")
	expect_error(fit(X_reg, as.character(y_cls)), "'y' must be")
})

test_that("the test results tell their part of the data", {
	mod = quiet(YARF_update_with_oob_validation_results(fit(X_reg, y_reg), 0.5))
	expect_output(YARF_update_with_oob_test_results(mod), "(50% of the data)", fixed = TRUE)
})

test_that("an error while trees are pruned changes nothing", {
	mod = fit(X_reg, y_reg, num_trees = 1)
	before = list(predict(mod, X_reg), get_tree_num_nodes_leaves_max_depths(mod))
	expect_error(prune_YARF_model(mod, js("let calls = 0; function pruneIf(node) { if (++calls == 5) throw new Error('mine'); return node.depth == 3; }")), "mine")
	expect_identical(list(predict(mod, X_reg), get_tree_num_nodes_leaves_max_depths(mod)), before)
})

test_that("predictions that are no class count as errors", {
	mod = fit(X_reg, y_cls, aggregation_script = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return 1.5; }"))
	expect_equal(mod$misclassification_error, 1)
})

test_that("a factor without any value cannot be imputed, as a number without any", {
	X = cbind(X_reg, empty = factor(rep(NA, n), levels = c("p", "q")), none = NA_real_)
	mod = fit(X, y_reg, replace_missing_data_with_x_j_bar = TRUE)
	expect_equal(names(mod$X), names(X_reg))
	expect_length(predict(mod, X_reg), n)
})
