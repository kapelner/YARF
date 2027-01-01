#observations in the order of time: out of bag only with a gap around what a tree has seen
samples_in = function(mod, t) cpp_samples_of_tree(YARF:::forest_pointer(mod), t - 1L)
is_oob_of = function(mod) sapply(1 : mod$num_trees, function(t) samples_in(mod, t)$is_oob)
#by definition: farther than `gap` from all observations in the tree, and with clusters, only if this holds for the whole cluster
far_from = function(used, gap, clusters = 1 : n){
	far = vapply(1 : n, function(i) min(abs(used - i)) > gap, NA)
	!(clusters %in% clusters[!far])
}
in_blocks = function(length) (1 : n - 1) %/% length
#a model whose samples are blocks
with_gap = function(..., length = 10, oob_gap = length - 1) fit(..., clusters = in_blocks(length), oob_gap = oob_gap)

test_that("a gap goes with all ways to draw samples, and changes no tree", {
	id = in_blocks(10)
	for (arguments in list(list(sample_fraction = 0.1), list(n_max_per_tree = 9), list(replace = FALSE, sample_fraction = 0.1), list(poisson_bootstrap = TRUE, sample_fraction = 0.1), list(honest = TRUE, sample_fraction = 0.1),
		list(strata = X_reg$c, sample_fraction = 0.1), list(strata = X_reg$c, sample_sizes = c(2, 3, 4, 5)), list(bootstrap_indices = rep(list(41 : 90), 20)), list(bootstrap_indices = rep(list(41 : 60), 20), other_indices = rep(list(100L), 20)),
		list(clusters = id), list(clusters = id, sample_fraction = 0.4), list(clusters = id, replace = FALSE), list(clusters = id, honest = TRUE))){
		mod = suppressWarnings(do.call(fit, c(list(X_reg, y_reg, oob_gap = 3), arguments)))
		used = lapply(1 : 20, function(t) unlist(samples_in(mod, t)[c("bootstrap_indices", "other_indices")]))
		clusters = if (is.null(arguments$clusters)) 1 : n else id
		expect_identical(is_oob_of(mod), sapply(used, far_from, gap = 3, clusters = clusters))
		expect_true(any(is_oob_of(mod)))
		usual = do.call(fit, c(list(X_reg, y_reg), arguments))
		expect_identical(all_trees(mod), all_trees(usual))
		#the out-of-bag predictions are the means of the trees that are left
		of_trees = YARF_predict_all_trees(mod, X_reg)
		of_trees[!is_oob_of(mod)] = NA
		expect_equal(mod$y_oob, ifelse(rowSums(!is.na(of_trees)) > 0, rowMeans(of_trees, na.rm = TRUE), NA))
	}
	#none by default
	usual = fit(X_reg, y_reg)
	expect_identical(usual$oob_gap, 0L)
	for (none in list(NULL, 0)) expect_identical(fit(X_reg, y_reg, oob_gap = none)$y_oob, usual$y_oob)
	expect_output(print(with_gap(X_reg, y_reg, num_trees = 200)), "among the 9 before")
	expect_false(any(grepl("before and after", capture.output(print(usual)))))
	#too few samples without neighbors
	expect_warning(fit(X_reg, y_reg, oob_gap = 9), "'clusters' made of blocks")
	expect_warning(with_gap(X_reg, y_reg, num_trees = 200), NA)
})

test_that("threads, copies, more trees, merged models and files", {
	id = in_blocks(10)
	for (arguments in list(list(X_miss, y_reg, clusters = id, oob_gap = 9, weights = rep(1 : 3, 50)), list(X_miss, y_cls, oob_gap = 3, sample_fraction = 0.1, class_weights = "balanced"),
		list(X_miss, y_reg, clusters = id, oob_gap = 5, honest = TRUE), list(X_reg, y_reg, bootstrap_indices = lapply(1 : 40, function(t) (t %% 100) + 1 : 40), oob_gap = 5))){
		make = function(...) suppressWarnings(do.call(fit, utils::modifyList(arguments, list(...))))
		mod = make()
		X = arguments[[1]]
		same = function(other){
			expect_identical(predict(other, X), predict(mod, X))
			expect_identical(other$y_oob, mod$y_oob)
			expect_identical(is_oob_of(other), is_oob_of(mod))
			expect_identical(other$oob_gap, mod$oob_gap)
		}
		same(with_cores(3, make()))
		suppressWarnings({
			same(quiet(yarf_duplicate(mod)))
			same(round_trip(mod))
			same(quiet(yarf_duplicate(round_trip(mod))))
			if (is.null(arguments$bootstrap_indices)) same(quiet(YARF_add_trees(round_trip(make(num_trees = 8)), 12)))
			expect_equal(quiet(YARF_merge(mod, make(seed = 2, bootstrap_indices = arguments$bootstrap_indices[21 : 40])))$num_trees, 40)
		})
		saved = tempfile()
		quiet(YARF_serialize(mod))
		saveRDS(mod, saved)
		same(readRDS(saved))
	}
	#a copy whose samples cannot be drawn again keeps the gap
	no_seed = quiet(YARF(X_reg, y_reg, clusters = id, oob_gap = 9, num_trees = 100, verbose = FALSE))
	expect_identical(is_oob_of(quiet(yarf_duplicate(no_seed))), is_oob_of(no_seed))
	expect_error(YARF_merge(with_gap(X_reg, y_reg, num_trees = 100), with_gap(X_reg, y_reg, oob_gap = 2, seed = 2)), "oob_gap")
	#models from before there was a gap
	old = unclass(fit(X_reg, y_reg, serialize = TRUE))
	old["oob_gap"] = NULL
	old$forest = list2env(as.list(old$forest))
	old$forest$pointer = NULL
	class(old) = "YARF"
	expect_identical(quiet(yarf_duplicate(old))$y_oob, old$y_oob)
	bag = quiet(YARFBAG(X_reg, y_reg, clusters = id, oob_gap = 9, times = 1 : n, num_trees = 100, seed = 1, verbose = FALSE))
	expect_identical(bag$y_oob, with_gap(X_reg, y_reg, mtry = "all", num_trees = 100)$y_oob)
})

test_that("the order of time is checked", {
	timed = function(times) with_gap(X_reg, y_reg, length = 5, num_trees = 100, times = times)
	expect_identical(timed(as.Date("2026-01-01") + 1 : n)$y_oob, timed(NULL)$y_oob)
	for (times in list((1 : n) / 3, as.POSIXct("2026-01-01", tz = "UTC") + 1 : n, as.POSIXlt(as.POSIXct("2026-01-01", tz = "UTC") + 1 : n), as.difftime(1 : n, units = "days")))
		expect_error(timed(times), NA)
	expect_error(timed(n : 1), "order(times)", fixed = TRUE)
	expect_error(timed(rep(1 : 75, each = 2)), "several series")
	expect_error(timed(rep(1 : 75, 2)), "not in the order")
	expect_error(timed(1 : 3), "each of the 150")
	expect_error(timed(c(NA, 2 : n)), "none of them missing")
	expect_error(timed(as.character(1 : n)), "numbers, dates or times")
	expect_error(fit(X_reg, y_reg, times = 1 : n), "no effect")
	expect_error(fit(X_reg, y_reg, times = 1 : n, oob_gap = 0), "no effect")
})

test_that("what is not possible with a gap is an error with a reason", {
	expect_error(fit(X_reg, y_reg, oob_gap = -1), "oob_gap")
	expect_error(fit(X_reg, y_reg, oob_gap = 2.5), "oob_gap")
	expect_error(fit(X_reg, y_reg, oob_gap = 149), "none of the 150")
	mod = with_gap(X_reg, y_reg, num_trees = 200)
	expect_error(YARF_importance(mod, num_subsamples = 5), "'oob_gap'")
	expect_error(YARF_rules(mod), "'oob_gap'")
	expect_error(YARF_interactions(mod), "'oob_gap'")
	expect_error(quiet(suppressWarnings(cov_importance_test(mod, "a", method = "negative"))), "'oob_gap'")
	expect_error(YARF_boost_once(X_reg, y_reg, oob_gap = 5, verbose = FALSE), "'oob_gap'")
	expect_error(YARF_boost_once(X_reg, y_reg, second = list(oob_gap = 5), verbose = FALSE), "'oob_gap'")
	expect_error(YARF_mixed(X_reg, y_reg, rep(1 : 15, 10), oob_gap = 5, verbose = FALSE), "'oob_gap'")
	expect_error(YARF_tune(X_reg, y_reg, oob_gap = 5, tune = "sample_fraction", verbose = FALSE), "out of bag")
	#with the clusters alone, as the messages say
	expect_error(YARF_importance(fit(X_reg, y_reg, clusters = in_blocks(10)), num_subsamples = 3), NA)
})

test_that("what is made from a forest and its out-of-bag predictions works", {
	mod = with_gap(X_miss, y_reg, length = 5, num_trees = 300)
	for (interval in c("oob", "conformal")){
		band = predict(mod, X_miss[1 : 5, ], interval = interval, level = 0.9)
		expect_true(all(band[, "lwr"] < band[, "fit"] & band[, "fit"] < band[, "upr"]))
	}
	expect_equal(dim(predict(mod, X_miss[1 : 5, ], type = "quantiles")), c(5, 3))
	#standard errors, also of honest trees, are as without the gap
	for (honest in c(FALSE, TRUE)){
		errors = function(...) suppressWarnings(predict(fit(X_reg, y_reg, clusters = in_blocks(5), num_trees = 300, honest = honest, ...), X_reg[1 : 10, ], se = TRUE))
		expect_identical(errors(oob_gap = 4), errors())
		expect_false(all(is.na(errors()$se.fit)))
	}
	for (type in importance_types()) expect_true("a" %in% head(YARF_importance(mod, type = type, num_subsamples = 0)$table[[1]], 2), info = type)
	expect_warning(quiet(cov_importance_test(mod, "a", 2, plot = FALSE)), "clusters")
	no_clusters = suppressWarnings(fit(X_miss, y_reg, oob_gap = 4, sample_fraction = 0.1, num_trees = 200))
	expect_warning(quiet(cov_importance_test(no_clusters, "a", 2, plot = FALSE)), "order in time")
	expect_warning(quiet(cov_importance_test(no_clusters, "a", method = "exchange")), "order in time")
	calibrated = suppressWarnings(YARF_calibrate(with_gap(X_miss, factor(y_reg > 1), length = 5, num_trees = 200))) #which does not help here
	expect_true(all(is.finite(as.matrix(calibrated$calibration$scores))))
	expect_error(quiet(YARF_shrink(mod, 5)), NA)
	#the validation part is made of pieces of the series, also without clusters
	quiet(validation <- YARF_update_with_oob_validation_results(no_clusters, 0.5))
	rows = no_clusters$validation_test_indices[seq_len(validation$n_validation)]
	expect_equal(as.vector(table((rows - 1) %/% 5)), rep(5, length(rows) / 5))
	tuned = YARF_tune(X_reg, y_reg, clusters = in_blocks(5), oob_gap = 4, times = 1 : n, tune = "mtry", mtry = 1 : 3, num_trees = 200, seed = 1, verbose = FALSE)
	expect_identical(tuned$model$y_oob, with_gap(X_reg, y_reg, length = 5, mtry = tuned$best$mtry, num_trees = 200)$y_oob)
	offset = function(...) suppressWarnings(YARF_offset(X_reg, y_reg, num_trees = 100, seed = 1, verbose = FALSE, penalty = 1, ...))
	gap = offset(clusters = in_blocks(5), oob_gap = 4)
	expect_identical(gap$forest$oob_gap, 4L)
	expect_true(is.finite(gap$rmse_oob))
	#without clusters, the regression leaves out the piece of the series that an observation is in
	expect_identical(offset(oob_gap = 4, sample_fraction = 0.1)$y_linear_oob, offset(clusters = in_blocks(5))$y_linear_oob)
	converged = quiet(YARF_wait(with_gap(X_reg, y_reg, length = 5, fit_until_convergence = TRUE, tolerance = 0.05, num_trees = 3000)))
	expect_lt(converged$num_trees_completed, 3000)
})

test_that("custom functions in JavaScript work", {
	first_rows = js("function prepareTree(tree, yarf) { tree.bootstrap_indices = Array.from(tree.bootstrap_indices).slice(0, 20); }")
	mod = with_gap(X_reg, y_reg, prepare_tree_script = first_rows)
	samples = lapply(1 : 20, function(t) samples_in(mod, t)$bootstrap_indices)
	expect_equal(lengths(samples), rep(20, 20))
	expect_identical(is_oob_of(mod), sapply(samples, far_from, gap = 9, clusters = in_blocks(10)))
	scripts = list(
		cost_single_node_calc_script = js("function nodeCost(node) { const ys = node.node_ys(), m = ys.reduce((sum, y) => sum + y, 0) / ys.length; return ys.reduce((sum, y) => sum + (y - m) * (y - m), 0); }"),
		node_assign_script = js("function assignYhatToNode(node) { const ys = node.node_ys(); return ys.reduce((sum, y) => sum + y, 0) / ys.length; }"),
		aggregation_script = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return y_hats.reduce((sum, y) => sum + y, 0) / y_hats.length; }"),
		oob_cost_calculation_script = js("function oobCost(y_hat, y) { return (y_hat - y) * (y_hat - y); }"))
	usual = with_gap(X_reg, y_reg, num_trees = 200)
	mod = do.call(with_gap, c(list(X_reg, y_reg, num_trees = 200), scripts))
	expect_identical(is_oob_of(mod), is_oob_of(usual))
	expect_equal(predict(mod, X_reg), predict(usual, X_reg), tolerance = 0.02)
	expect_equal(mod$y_oob_average_cost, usual$rmse_oob^2, tolerance = 0.05)
	expect_identical(quiet(yarf_duplicate(mod))$y_oob, mod$y_oob)
})

test_that("custom functions in C++ work", {
	skip_if_no_compiler()
	usual = with_gap(X_reg, y_reg, num_trees = 200)
	mod = with_gap(X_reg, y_reg, num_trees = 200, cost_single_node_calc_script = sse_cost, choose_split_script = first_lowest,
		node_assign_script = "double assignYhatToNode(Node& node) { return node.node_ys().mean(); }",
		aggregation_script = "double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { return y_hats.mean(); }")
	expect_equal(predict(mod, X_reg), predict(usual, X_reg), tolerance = 0.02)
	expect_identical(is_oob_of(mod), is_oob_of(usual))
	expect_equal(mod$rmse_oob, usual$rmse_oob, tolerance = 0.05)
})

test_that("noise that depends on time looks predictable out of bag only without a gap", {
	#The features have nothing to do with y, but both change slowly, so what a tree has seen just before and after an observation tells its response
	ar = function(m) as.vector(stats::filter(rnorm(m, sd = sqrt(1 - 0.95^2)), 0.95, "recursive", init = rnorm(1)))
	of_series = function(k){
		set.seed(k)
		X = as.data.frame(replicate(5, ar(400)))
		y = ar(400)
		R2 = function(...) fit(X, y, num_trees = 300, ...)$pseudo_rsq_oob
		blocks = (1 : 400 - 1) %/% 40
		c(usual = R2(), no_gap = R2(clusters = blocks), gap = R2(clusters = blocks, oob_gap = 39), honest = R2(clusters = blocks, oob_gap = 39, honest = TRUE))
	}
	R2 = rowMeans(vapply(1 : 5, of_series, numeric(4)))
	expect_gt(R2["usual"], 0.4)
	expect_gt(R2["no_gap"], R2["gap"])
	expect_lt(R2["gap"], 0)
	expect_lt(R2["honest"], 0)
})
