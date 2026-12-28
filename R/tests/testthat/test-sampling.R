sizes_in = function(mod, groups) unique(lapply(mod$bootstrap_indices, function(rows) c(table(factor(groups)[rows]))))
oob_rows = function(mod) which(!is.na(YARF_all_oob_results_matrix(mod)), arr.ind = TRUE)
#what must hold for every way to draw samples: the results are those of the same samples given, copies and files give the same model
expect_same_forest = function(...){
	mod = fit(...)
	args = list(...)
	args[c("replace", "sample_fraction", "strata", "sample_sizes", "n_max_per_tree")] = NULL
	given = do.call(fit, c(args, list(bootstrap_indices = mod$bootstrap_indices)))
	expect_identical(given$y_oob, mod$y_oob)
	expect_identical(all_trees(given), all_trees(mod))
	expect_identical(with_cores(3, fit(...))$y_oob, mod$y_oob)
	copy = quiet(yarf_duplicate(mod))
	expect_identical(all_trees(copy), all_trees(mod))
	expect_identical(copy$bootstrap_indices, mod$bootstrap_indices)
	expect_identical(copy$y_oob, mod$y_oob)
	file = tempfile(fileext = ".yarf")
	YARF_export(mod, file)
	again = YARF_import(file)
	expect_identical(again$y_oob, mod$y_oob)
	arguments = c("replace", "sample_fraction", "strata", "sample_sizes", "clusters", "bootstrap_indices")
	expect_identical(lapply(arguments, function(a) again[[a]]), lapply(arguments, function(a) mod[[a]]))
	expect_identical(quiet(suppressWarnings(cov_importance_test(again, num_permutation_samples = 2, plot = FALSE)))$permutation_samples_of_error,
		quiet(suppressWarnings(cov_importance_test(mod, num_permutation_samples = 2, plot = FALSE)))$permutation_samples_of_error)
	quiet(YARF_serialize(mod))
	rds = tempfile()
	saveRDS(mod, rds)
	expect_identical(predict(readRDS(rds), X_reg[1 : 9, ]), predict(mod, X_reg[1 : 9, ]))
	mod
}

test_that("the size of the samples is a share of n, and 1 gives the usual ones", {
	usual = fit(X_reg, y_reg)
	expect_identical(all_trees(fit(X_reg, y_reg, sample_fraction = 1)), all_trees(usual))
	expect_identical(all_trees(fit(X_reg, y_reg, sample_fraction = 0.4)), all_trees(fit(X_reg, y_reg, n_max_per_tree = 60)))
	expect_equal(unique(lengths(fit(X_reg, y_reg, sample_fraction = 2.5)$bootstrap_indices)), 375)
	expect_equal(unique(lengths(fit(X_reg, y_reg, sample_fraction = 1e-9)$bootstrap_indices)), 1)
	expect_same_forest(X_reg, y_reg, sample_fraction = 1.7)
	expect_same_forest(X_miss, y_reg, sample_fraction = 0.3, weights = rep(1 : 3, 50))
})

test_that("without replacement no observation comes twice", {
	mod = expect_same_forest(X_miss, y_cls, replace = FALSE)
	expect_equal(unique(lengths(mod$bootstrap_indices)), round(0.632 * n))
	expect_false(any(vapply(mod$bootstrap_indices, anyDuplicated, 1L) > 0))
	expect_equal(unique(lengths(fit(X_reg, y_reg, replace = FALSE, n_max_per_tree = 7)$bootstrap_indices)), 7)
	#with all observations there is nothing out of bag, as in a CART tree
	all_in = fit(X_reg, y_reg, replace = FALSE, sample_fraction = 1, num_trees = 2, calculate_oob_error = FALSE)
	expect_equal(sort(all_in$bootstrap_indices[[2]]), 1 : n)
	expect_error(fit(X_reg, y_reg, replace = FALSE, sample_fraction = 1.1), "at most 1")
	expect_error(fit(X_reg, y_reg, replace = FALSE, sample_fraction = 1, fit_until_convergence = TRUE), "judged out of bag")
	converged = quiet(YARF_wait(fit(X_reg, y_reg, replace = FALSE, fit_until_convergence = TRUE, tolerance = 0.02, num_trees = 2000)))
	expect_true(converged$num_trees_completed < 2000)
})

test_that("strata get their shares or the numbers asked for", {
	region = rep(c("north", "south", "west"), c(90, 50, 10))
	mod = expect_same_forest(X_reg, y_reg, strata = region)
	expect_equal(sizes_in(mod, region), list(c(north = 90, south = 50, west = 10)))
	mod = expect_same_forest(X_miss, y_reg, strata = region, sample_fraction = 0.5, replace = FALSE)
	expect_equal(sizes_in(mod, region), list(c(north = 45, south = 25, west = 5)))
	mod = expect_same_forest(X_reg, y_reg, strata = region, sample_sizes = c(west = 30, north = 20, south = 0))
	expect_equal(sizes_in(mod, region), list(c(north = 20, south = 0, west = 30)))
	expect_equal(sizes_in(fit(X_reg, y_reg, strata = region, sample_sizes = c(1, 2, 3)), region), list(c(north = 1, south = 2, west = 3)))
	expect_equal(sizes_in(fit(X_reg, y_reg, strata = region, sample_sizes = table(region)), region), list(c(north = 90, south = 50, west = 10)))
})

test_that("balanced samples have as many of each class", {
	smallest = min(table(y_cls))
	same = function(k) list(c(high = k, low = k, mid = k))
	mod = expect_same_forest(X_miss, y_cls, sample_sizes = "balanced", weights = rep(1 : 3, 50))
	expect_equal(sizes_in(mod, y_cls), same(smallest))
	expect_equal(sizes_in(fit(X_reg, y_cls, sample_sizes = "balanced", sample_fraction = 0.5), y_cls), same(round(smallest / 2)))
	expect_equal(sizes_in(fit(X_reg, y_cls, sample_sizes = "balanced", replace = FALSE), y_cls), same(round(0.632 * smallest)))
	#a level without observations
	y = factor(y_cls, levels = c("high", "never", "low", "mid"))
	mod = expect_same_forest(X_reg, y, sample_sizes = c(5, 6, 7))
	expect_equal(sizes_in(mod, y_cls), list(c(high = 5, low = 6, mid = 7)))
	#new responses are balanced too
	copy = quiet(yarf_duplicate(mod, y = rev(y)))
	expect_equal(sizes_in(copy, rev(y_cls)), list(c(high = 5, low = 6, mid = 7)))
})

test_that("balanced samples find a rare class", {
	set.seed(3)
	m = 1500
	X = data.frame(a = rnorm(m), b = rnorm(m), c = rnorm(m), d = rnorm(m))
	y = factor(ifelse(X$a + X$b + rnorm(m) > 3.2, "rare", "usual"))
	found = function(y_hat) mean(y_hat[y == "rare"] == "rare", na.rm = TRUE)
	usual = fit(X, y, num_trees = 500)
	balanced = fit(X, y, num_trees = 500, sample_sizes = "balanced")
	expect_gt(found(balanced$y_oob), found(usual$y_oob) + 0.2)
})

test_that("clusters are in or out of bag together", {
	id = rep(sprintf("patient %d", 1 : 30), each = 5)
	mod = expect_same_forest(X_miss, y_reg, clusters = id)
	for (rows in mod$bootstrap_indices){
		times = matrix(tabulate(rows, n), 5)
		expect_true(all(times == rep(times[1, ], each = 5)))
		expect_equal(sum(times[1, ]), 30)
	}
	oob = matrix(tabulate(oob_rows(mod)[, 1], n), 5)
	expect_true(all(oob == rep(oob[1, ], each = 5)))
	expect_equal(lengths(fit(X_reg, y_reg, clusters = id, sample_fraction = 0.2, replace = FALSE)$bootstrap_indices), rep(30, 20))
	#a cluster of which other_indices use one observation is not out of bag, nor is one of which the given samples have a part
	honest = expect_same_forest(X_reg, y_reg, clusters = id, sample_fraction = 0.5, other_indices = rep(list(1L), 20))
	expect_false(any(oob_rows(honest)[, 1] <= 5))
	given = fit(X_reg, y_reg, clusters = id, bootstrap_indices = rep(list(seq(1, 100, 5)), 20))
	expect_equal(sort(unique(oob_rows(given)[, 1])), 101 : 150)
	expect_warning(quiet(cov_importance_test(mod, "a", 2, plot = FALSE)), "clusters")
})

test_that("the validation and the test part have whole clusters", {
	id = rep(1 : 30, 5)
	mod = fit(X_reg, y_reg, clusters = id)
	for (proportion in c(0.8, 0.5, 0.01, 0.999)){
		printed = capture.output(validation <- YARF_update_with_oob_validation_results(mod, proportion))
		size = validation$n_validation
		rows = mod$validation_test_indices
		expect_identical(sort(rows), seq_len(n))
		expect_length(intersect(id[rows[seq_len(size)]], id[rows[(size + 1) : n]]), 0)
		expect_equal(size, 5 * min(max(round(30 * proportion), 1), 29))
		expect_match(printed, paste0("Validation Results (", round(size / n * 100, 1), "% of the data)"), fixed = TRUE, all = FALSE)
		expect_identical(validation$y_oob, mod$y_oob[rows[seq_len(size)]])
		expect_identical(quiet(YARF_update_with_oob_test_results(validation))$y_oob, mod$y_oob[rows[(size + 1) : n]])
	}
	expect_identical(quiet(YARF_update_with_oob_validation_results(mod, 1))$n_validation, n)
	#the same after saving
	file = tempfile()
	YARF_export(mod, file)
	expect_identical(YARF_import(file)$validation_test_indices, mod$validation_test_indices)
	#in tuning too
	expect_gte(YARF_tune(X_reg, y_reg, num_trees = 20, seed = 1, clusters = id, verbose = FALSE)$corrected_error, 0)
})

test_that("with clusters the out-of-bag error is that for new clusters", {
	#each cluster has its own level, which the features of its rows give away
	set.seed(4)
	make = function(k) {
		level = rnorm(k)
		data.frame(id = rep(seq_len(k), each = 10), u = rep(runif(k), each = 10), v = rep(runif(k), each = 10), y = rep(level, each = 10) + rnorm(10 * k, sd = 0.2))
	}
	data = make(60)
	new = make(300)
	error = function(mod) sqrt(mean((predict(mod, new[, c("u", "v")]) - new$y)^2))
	naive = fit(data[, c("u", "v")], data$y, num_trees = 200)
	clustered = fit(data[, c("u", "v")], data$y, num_trees = 200, clusters = data$id)
	expect_lt(naive$rmse_oob, 0.5 * error(naive))
	expect_equal(clustered$rmse_oob, error(clustered), tolerance = 0.2)
})

test_that("samples work together with a prepare_tree_script, max_leaves and convergence", {
	double_first = js("function prepareTree(tree, yarf) { const rows = Array.from(tree.bootstrap_indices); rows.push(rows[0]); tree.bootstrap_indices = rows; }")
	mod = fit(X_reg, y_reg, replace = FALSE, sample_fraction = 0.1, prepare_tree_script = double_first, max_leaves = 3)
	expect_true(all(vapply(all_trees(mod), function(tab) tab$size[1] == 16 && sum(tab$is_leaf) <= 3, NA)))
	#the hook starts from the sample as it was drawn when the model is fitted again
	expect_identical(quiet(yarf_duplicate(mod))$y_oob, mod$y_oob)
	id = rep(1 : 30, each = 5)
	for (cores in c(1, 3)){
		mod = with_cores(cores, quiet(YARF_wait(fit(X_reg, y_reg, clusters = id, fit_until_convergence = TRUE, tolerance = 0.02, num_trees = 2000))))
		trees = if (cores == 1) mod$num_trees_completed else trees
	}
	expect_equal(mod$num_trees_completed, trees)
})

test_that("what does not fit together is an error", {
	expect_error(fit(X_reg, y_reg, sample_fraction = 0.5, n_max_per_tree = 10), "not both")
	expect_error(fit(X_reg, y_reg, sample_sizes = c(1, 2)), "needs 'strata'")
	expect_error(fit(X_reg, y_cls, sample_sizes = c(1, 2)), "high, low, mid")
	expect_error(fit(X_reg, y_cls, sample_sizes = c(high = 1, low = 2, middle = 3)), "names")
	expect_error(fit(X_reg, y_cls, sample_sizes = c(1, 2, 3), sample_fraction = 0.5), "together")
	expect_error(fit(X_reg, y_cls, sample_sizes = c(1, 2, 3), n_max_per_tree = 5), "not both")
	expect_error(fit(X_reg, y_cls, sample_sizes = c(1, 2, 1000), replace = FALSE), "larger than the strata")
	expect_error(fit(X_reg, y_reg, strata = 1 : 3), "150 observations")
	expect_error(fit(X_reg, y_reg, clusters = c(NA, 2 : n)), "none of them missing")
	expect_error(fit(X_reg, y_reg, clusters = rep(1, n)), "at least two")
	expect_error(fit(X_reg, y_reg, clusters = 1 : n, strata = X_reg$c), "together")
	expect_error(fit(X_reg, y_reg, bootstrap_indices = same_rows(20), replace = FALSE), "'bootstrap_indices' gives them")
	expect_error(fit(X_reg, y_reg, bootstrap_indices = same_rows(20), sample_fraction = 1), "'bootstrap_indices' gives them")
	expect_error(quiet(YARFROC(X_reg, factor(y_reg > 0), clusters = 1 : n)), "draws the samples")
	expect_error(quiet(YARFROC(X_reg, factor(y_reg > 0), n_max_per_tree = 20)), "use_prop_data")
})

test_that("a model from before these arguments still works", {
	mod = fit(X_reg, y_reg, serialize = TRUE)
	bare = unclass(mod)
	bare[c("replace", "sample_fraction", "strata", "sample_sizes", "clusters")] = NULL
	class(bare) = "YARF"
	bare$forest = list2env(as.list(mod$forest))
	bare$forest$pointer = NULL
	expect_identical(predict(bare, X_reg), predict(mod, X_reg))
	expect_identical(all_trees(quiet(yarf_duplicate(bare))), all_trees(mod))
})
