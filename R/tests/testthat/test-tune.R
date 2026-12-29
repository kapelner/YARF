tune = function(..., num_trees = 40, seed = 1) quiet(YARF_tune(..., num_trees = num_trees, seed = seed, verbose = FALSE))

test_that("the model is the one that YARF() builds with the best values", {
	for (y in list(y_reg, y_cls)){
		tuned = tune(X_miss, y)
		mod = fit(X_miss, y, mtry = tuned$best$mtry, nodesize = tuned$best$nodesize, num_trees = 40)
		expect_identical(predict(tuned$model, X_miss), predict(mod, X_miss))
		expect_equal(tuned$model$y_oob, mod$y_oob)
		expect_equal(tuned$model$mtry, tuned$best$mtry)
		expect_equal(tuned$error, if (is.factor(y)) mod$misclassification_error else mod$rmse_oob)
		expect_gte(tuned$corrected_error, tuned$error)
		expect_equal(tuned$best$num_trees, 40)
		expect_equal(unlist(tuned$results[1, 1 : 2]), unlist(tuned$best[1 : 2]))
		expect_output(print(tuned), "corrected for the choice")
		#what is done with models works
		expect_equal(predict(yarf_duplicate(tuned$model), X_miss), predict(mod, X_miss))
		file = tempfile()
		YARF_export(tuned$model, file)
		expect_identical(predict(quiet(YARF_import(file)), X_miss), predict(mod, X_miss))
	}
})

test_that("any part of the three can be tuned", {
	all = c("mtry", "nodesize", "num_trees")
	for (k in 1 : 7){
		what = all[bitwAnd(k, c(1, 2, 4)) > 0]
		tuned = tune(X_reg, y_reg, tune = what, num_trees = if ("num_trees" %in% what) 1000 else 40, tolerance = if ("num_trees" %in% what) 0.01)
		expect_equal(length(unique(tuned$results$mtry)) > 1, "mtry" %in% what)
		expect_equal(length(unique(tuned$results$nodesize)) > 1, "nodesize" %in% what)
		expect_equal(tuned$best$num_trees != 40, "num_trees" %in% what)
		if ("num_trees" %in% what){
			expect_gte(tuned$best$num_trees, 30)
			expect_lt(tuned$best$num_trees, 1000)
			expect_lte(YARF_progress(tuned$model, FALSE)$gap, 0.01)
		}
		if (!("mtry" %in% what)) expect_equal(tuned$best$mtry, 1)
		if (!("nodesize" %in% what)) expect_equal(tuned$best$nodesize, 5)
	}
	tuned = tune(X_reg, y_reg, tune = "nodesize", mtry = 3)
	expect_true(all(tuned$results$mtry == 3))
	expect_error(tune(X_reg, y_reg, tune = character()), "tune")
	expect_error(tune(X_reg, y_reg, tune = "seed"), "tune")
})

test_that("own values are used, and wrong ones are errors", {
	tuned = tune(X_reg, y_reg, mtry = c(1, "all"), nodesize = c(3, 30))
	expect_setequal(tuned$results$mtry, c(1, 3))
	expect_setequal(tuned$results$nodesize, c(3, 30))
	expect_equal(tune(Xy = cbind(X_reg, y_reg), mtry = 1 : 2, nodesize = 5)$results, tune(X_reg, y_reg, mtry = 1 : 2, nodesize = 5)$results)
	expect_error(tune(X_reg, y_reg, mtry = 4), "mtry")
	expect_error(tune(X_reg, y_reg, mtry = 0), "mtry")
	expect_error(tune(X_reg, y_reg, nodesize = 0), "nodesize")
	expect_error(tune(X_reg, y_reg, tune = "mtry", nodesize = 1 : 2), "'nodesize', but it is not in 'tune'")
	expect_error(tune(X_reg, y_reg, tolerance = 0.1), "no effect")
	expect_error(tune(X_reg, y_reg, wait = FALSE), "itself")
	expect_error(tune(X_reg, y_reg, mtry_script = js("function tryVars(node) { return [0]; }")), "'mtry_script' replaces 'mtry'")
})

four = c("mtry", "nodesize", "sample_fraction", "max_leaves")

test_that("the size of the samples and the leaves can be tuned, and give the model of YARF()", {
	for (y in list(y_reg, y_cls)){
		for (what in list("sample_fraction", "max_leaves", four)){
			tuned = tune(X_miss, y, tune = what, num_trees = 80, num_combinations = 20)
			best = tuned$best
			size = if (is.null(best$sample_fraction)) NULL else round(best$sample_fraction * n)
			mod = fit(X_miss, y, mtry = best$mtry, nodesize = best$nodesize, n_max_per_tree = size, max_leaves = best$max_leaves, num_trees = 80)
			expect_identical(predict(tuned$model, X_miss), predict(mod, X_miss))
			expect_identical(tuned$model$bootstrap_indices, mod$bootstrap_indices)
			expect_equal(tuned$model$y_oob, mod$y_oob)
			expect_identical(tuned$model$max_leaves, mod$max_leaves)
			expect_equal(tuned$error, if (is.factor(y)) mod$misclassification_error else mod$rmse_oob)
			expect_equal(tuned$results[1, what, drop = FALSE], as.data.frame(lapply(best[what], function(value) if (is.null(value)) Inf else value)))
			expect_equal(setdiff(four, names(best)), setdiff(four[3 : 4], what))
			expect_equal(predict(yarf_duplicate(tuned$model), X_miss), predict(mod, X_miss))
			file = tempfile()
			YARF_export(tuned$model, file)
			expect_identical(predict(quiet(YARF_import(file)), X_miss), predict(mod, X_miss))
		}
	}
})

test_that("the default is among the combinations, and stays until the end", {
	tuned = tune(X_reg, y_reg, tune = four, num_combinations = 15)
	expect_equal(nrow(tuned$results), 15)
	default = with(tuned$results, mtry == 1 & nodesize == 5 & sample_fraction == 1 & max_leaves == Inf)
	expect_equal(sum(default), 1)
	expect_equal(tuned$results$round[default], max(tuned$results$round))
	expect_equal(nrow(unique(tuned$results[four])), 15)
	expect_equal(nrow(tune(X_reg, y_reg, num_combinations = 4)$results), 4)
	expect_error(tune(X_reg, y_reg, num_combinations = 0), "num_combinations")
})

test_that("larger samples get more trees, so that each observation is out of bag equally often", {
	tuned = tune(X_reg, y_reg, tune = "sample_fraction", sample_fraction = c(0.5, 1, 2), num_trees = 300)
	few = tune(X_reg, y_reg, tune = "sample_fraction", sample_fraction = c(0.5, 1, 2), num_trees = 70)
	for (results in list(tuned$results, few$results)){
		last = results[results$round == max(results$round), ]
		oob_trees = last$num_trees * exp(-last$sample_fraction)
		expect_lt(diff(range(oob_trees)) / mean(oob_trees), 0.1)
	}
	expect_true(all(few$results$num_trees <= 70))
	expect_error(tune(X_reg, y_reg, tune = "sample_fraction", sample_fraction = c(1, 4)), "too few to judge")
	#large samples are not tried by default if there are few trees
	expect_equal(max(tune(X_reg, y_reg, tune = "sample_fraction", num_trees = 30)$results$sample_fraction), 1)
})

test_that("own values of the new settings are used, and wrong ones are errors", {
	tuned = tune(X_reg, y_reg, tune = c("sample_fraction", "max_leaves"), sample_fraction = c(0.4, 1), max_leaves = c(5, Inf))
	expect_setequal(tuned$results$sample_fraction, c(0.4, 1))
	expect_setequal(tuned$results$max_leaves, c(5, Inf))
	expect_output(print(tuned), "none")
	expect_equal(nrow(tune(X_reg, y_reg, tune = "sample_fraction", sample_fraction = c(1, 1 + 1e-6))$results), 1) #the same samples
	#without tuning it, a limit is that of YARF()
	tuned = tune(X_reg, y_reg, tune = "mtry", max_leaves = 4)
	expect_equal(tuned$model$max_leaves, 4)
	expect_lte(max(get_tree_num_nodes_leaves_max_depths(tuned$model)$num_leaves), 4)
	expect_error(tune(X_reg, y_reg, tune = "sample_fraction", sample_fraction = 0), "sample_fraction")
	expect_error(tune(X_reg, y_reg, tune = "max_leaves", max_leaves = 2.5), "max_leaves")
	expect_error(tune(X_reg, y_reg, max_leaves = c(4, 8)), "'max_leaves', but it is not in 'tune'")
	expect_error(tune(X_reg, y_reg, sample_fraction = c(0.5, 1)), "several values of 'sample_fraction'")
	for (sampling in list(list(replace = FALSE), list(strata = y_cls), list(sample_sizes = "balanced"), list(clusters = rep(1 : 30, 5)))){
		expect_error(do.call(tune, c(list(X_reg, y_cls, tune = "sample_fraction"), sampling)), "out of bag")
	}
	expect_error(tune(X_reg, y_reg, tune = "sample_fraction", n_max_per_tree = 50), "'n_max_per_tree' replaces 'sample_fraction'")
	half = rep(list(seq_len(n / 2)), 40)
	expect_error(tune(X_reg, y_reg, tune = "sample_fraction", bootstrap_indices = half), "'bootstrap_indices' replaces 'sample_fraction'")
	expect_error(tune(X_reg, y_reg, tune = "sample_fraction", other_indices = half), "out of bag")
	#but the leaves can be tuned with samples of your own
	expect_equal(tune(X_reg, y_reg, tune = "max_leaves", bootstrap_indices = half)$model$bootstrap_indices, half)
})

test_that("the result can be plotted", {
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
	for (what in list(c("mtry", "nodesize"), "mtry", "nodesize", "sample_fraction", "max_leaves", c("nodesize", "max_leaves"), four)){
		tuned = tune(X_reg, y_reg, tune = what)
		expect_false(anyNA(tuned$results$first_error))
		expect_s3_class(plot(tuned), "ggplot")
	}
	expect_error(plot(tune(X_reg, y_reg, tune = "num_trees")), "only one combination")
})

test_that("tuning does not depend on the number of cores", {
	for (what in list(c("mtry", "nodesize"), c(four, "num_trees"))){
		few = if ("num_trees" %in% what) 20
		one = tune(X_miss, y_reg, tune = what, num_trees = 200, num_combinations = few)
		more = with_cores(4, tune(X_miss, y_reg, tune = what, num_trees = 200, num_combinations = few))
		expect_identical(one$results, more$results)
		expect_identical(one$corrected_error, more$corrected_error)
		expect_identical(predict(one$model, X_miss), predict(more$model, X_miss))
	}
})

test_that("tuning goes with weights and custom functions", {
	w = rep(1 : 3, length.out = n)
	tuned = tune(X_reg, y_reg, weights = w)
	expect_equal(tuned$error, tuned$model$rmse_oob)
	absolute = js("function oobCost(y_hat, y) { return Math.abs(y_hat - y); }")
	tuned = tune(X_reg, y_reg, oob_cost_calculation_script = absolute, mtry = 1 : 3, nodesize = c(5, 20))
	expect_equal(tuned$error, tuned$model$y_oob_average_cost)
	expect_equal(tuned$error_type, "average cost")
	medians = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }")
	tuned = tune(X_reg, y_reg, aggregation_script = medians, mtry = 1 : 3, nodesize = 5)
	expect_equal(predict(tuned$model, X_reg), apply(YARF_predict_all_trees(tuned$model, X_reg), 1, median))
	#the size of the samples and the leaves too
	what = c("sample_fraction", "max_leaves")
	tuned = tune(X_miss, y_reg, tune = what, weights = w)
	expect_equal(tuned$error, tuned$model$rmse_oob)
	tuned = tune(X_reg, y_reg, tune = what, oob_cost_calculation_script = absolute, num_combinations = 6)
	expect_equal(tuned$error, tuned$model$y_oob_average_cost)
	tuned = tune(X_reg, y_reg, tune = what, aggregation_script = medians, num_combinations = 6)
	expect_equal(predict(tuned$model, X_reg), apply(YARF_predict_all_trees(tuned$model, X_reg), 1, median))
	half = js("function prepareTree(tree, yarf) { tree.bootstrap_indices = tree.bootstrap_indices.slice(0, 20); }")
	expect_error(tune(X_reg, y_reg, tune = what, prepare_tree_script = half, num_combinations = 6), "changes the samples")
	expect_equal(nrow(tune(X_reg, y_reg, tune = "max_leaves", max_leaves = c(3, 6), prepare_tree_script = half)$results), 2)
})

test_that("a tuned forest can get more trees, be copied and be merged like any other", {
	tuned = tune(X_reg, y_reg, tune = c("sample_fraction", "max_leaves"), sample_fraction = 0.4, max_leaves = 6, num_trees = 30)$model
	at_once = fit(X_reg, y_reg, sample_fraction = 0.4, max_leaves = 6, num_trees = 50)
	expect_identical(tuned$y_oob, fit(X_reg, y_reg, sample_fraction = 0.4, max_leaves = 6, num_trees = 30)$y_oob)
	more = quiet(YARF_add_trees(tuned, 20))
	expect_identical(more$y_oob, at_once$y_oob)
	expect_identical(quiet(yarf_duplicate(tuned))$y_oob, tuned$y_oob)
	other = fit(X_reg, y_reg, sample_fraction = 0.4, max_leaves = 6, num_trees = 20, seed = 77)
	expect_equal(quiet(YARF_merge(tuned, other))$num_trees, 50)
	expect_error(quiet(YARF_merge(tuned, fit(X_reg, y_reg, sample_fraction = 0.4, num_trees = 20, seed = 77))), "max_leaves")
	#one size for all combinations, as in YARF()
	expect_identical(tune(X_reg, y_reg, mtry = 2, nodesize = 5, sample_fraction = 0.4, max_leaves = 6, num_trees = 30)$model$y_oob, fit(X_reg, y_reg, mtry = 2, nodesize = 5, sample_fraction = 0.4, max_leaves = 6, num_trees = 30)$y_oob)
})

test_that("the depth of the trees and the size of the leaves can be tuned", {
	for (y in list(y_reg, y_cls)){
		tuned = tune(X_miss, y, tune = c("mtry", "max_depth", "min_leaf_size"), max_depth = c(2, 4, Inf), min_leaf_size = c(1, 8))
		expect_equal(nrow(tuned$results), 3 * nrow(unique(tuned$results["mtry"])) * 2)
		expect_setequal(tuned$results$max_depth, c(2, 4, Inf))
		expect_setequal(tuned$results$min_leaf_size, c(1, 8))
		mod = fit(X_miss, y, mtry = tuned$best$mtry, max_depth = tuned$best$max_depth, min_leaf_size = tuned$best$min_leaf_size, num_trees = 40)
		expect_identical(tuned$model$y_oob, mod$y_oob)
		expect_identical(quiet(yarf_duplicate(tuned$model))$y_oob, mod$y_oob)
		expect_output(print(tuned), "depth.*min_leaf_size = ")
		grDevices::pdf(NULL)
		expect_s3_class(plot(tuned), "ggplot")
		grDevices::dev.off()
	}
	#one value of each is used by the model
	forced = tune(X_reg, y_reg, tune = c("max_depth", "min_leaf_size"), max_depth = 3, min_leaf_size = 6)$model
	expect_identical(forced$y_oob, fit(X_reg, y_reg, max_depth = 3, min_leaf_size = 6, num_trees = 40)$y_oob)
	expect_equal(max(get_tree_num_nodes_leaves_max_depths(forced)$max_depths), 3)
	expect_identical(quiet(YARF_add_trees(forced, 10))$y_oob, fit(X_reg, y_reg, max_depth = 3, min_leaf_size = 6, num_trees = 50)$y_oob)
	#and is not tuned if it is not in tune
	expect_identical(tune(X_reg, y_reg, tune = "mtry", mtry = 2, max_depth = 3, min_leaf_size = 6)$model$y_oob, fit(X_reg, y_reg, mtry = 2, max_depth = 3, min_leaf_size = 6, num_trees = 40)$y_oob)
	#the default is among them, and values are found by default
	results = tune(X_reg, y_reg, tune = c("nodesize", "max_depth", "min_leaf_size"), num_combinations = 10)$results
	expect_equal(nrow(results), 10)
	expect_equal(sum(results$nodesize == 5 & results$max_depth == Inf & results$min_leaf_size == 1), 1)
	expect_error(tune(X_reg, y_reg, max_depth = c(3, 4)), "several values of 'max_depth'")
	expect_error(tune(X_reg, y_reg, min_leaf_size = c(3, 4)), "several values of 'min_leaf_size'")
	expect_error(tune(X_reg, y_reg, tune = "max_depth", max_depth = 2.5), "max_depth")
	expect_error(tune(X_reg, y_reg, tune = "min_leaf_size", min_leaf_size = 0), "min_leaf_size")
	expect_equal(eval(formals(YARF_tune)$tune), c("mtry", "nodesize"))
})

test_that("redraw_constant is tuned", {
	X = expand.grid(a = 0 : 1, b = 0 : 1, c = 0 : 1)[rep(1 : 8, 25), ]
	y = 4 * X$a + 2 * X$b + X$c
	tuned = quiet(YARF_tune(X, y, tune = c("nodesize", "redraw_constant"), mtry = 1, nodesize = c(5, 1), num_trees = 60, seed = 1, verbose = FALSE))
	expect_equal(nrow(tuned$results), 4)
	expect_type(tuned$results$redraw_constant, "logical")
	expect_true(tuned$best$redraw_constant)
	expect_true(tuned$model$redraw_constant)
	expect_equal(tuned$error, 0)
	again = fit(X, y, mtry = 1, nodesize = tuned$best$nodesize, redraw_constant = TRUE, num_trees = 60)
	expect_identical(all_trees(tuned$model), all_trees(again))
	expect_output(print(tuned), "redraw_constant = TRUE")
	pdf(NULL); on.exit(dev.off())
	expect_s3_class(plot(tuned), "ggplot")
	#not tuned: the value that was given
	expect_true(quiet(YARF_tune(X, y, tune = "nodesize", mtry = 1, nodesize = c(5, 1), num_trees = 30, seed = 1, redraw_constant = TRUE, verbose = FALSE))$model$redraw_constant)
	expect_null(quiet(YARF_tune(X, y, tune = "nodesize", nodesize = c(5, 1), num_trees = 30, seed = 1, verbose = FALSE))$best$redraw_constant)
	expect_error(YARF_tune(X, y, tune = "redraw_constant", redraw_constant = TRUE), "both")
	expect_error(YARF_tune(X, y, tune = "redraw_constant", mtry_script = js("function tryVars(node) { return [0]; }")), "redraw_constant")
})

test_that("redrawing and the limits of the trees are tuned together", {
	X = data.frame(a = rep(0 : 1, 75), b = rep(0 : 2, 50), c = X_reg$a)
	tuned = tune(X, y_reg, tune = c("max_depth", "min_leaf_size", "redraw_constant"), max_depth = c(3, Inf), min_leaf_size = c(1, 6))
	expect_equal(nrow(unique(tuned$results[c("max_depth", "min_leaf_size", "redraw_constant")])), 8)
	best = tuned$best
	mod = fit(X, y_reg, max_depth = best$max_depth, min_leaf_size = best$min_leaf_size, redraw_constant = best$redraw_constant, num_trees = 40)
	expect_identical(all_trees(tuned$model), all_trees(mod))
	expect_output(print(tuned), "min_leaf_size = .*redraw_constant = ")
	#each value is that of the right setting
	one = tune(X, y_reg, tune = c("max_depth", "min_leaf_size"), max_depth = 3, min_leaf_size = 6, redraw_constant = TRUE)$model
	expect_identical(all_trees(one), all_trees(fit(X, y_reg, max_depth = 3, min_leaf_size = 6, redraw_constant = TRUE, num_trees = 40)))
})
