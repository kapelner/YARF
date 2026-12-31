#samples of blocks of consecutive observations, and a gap around what a tree has seen
is_oob_of = function(mod) sapply(1 : mod$num_trees, function(t) YARF:::cpp_samples_of_tree(YARF:::forest_pointer(mod), t - 1L)$is_oob)
#by definition: farther than `gap` from all observations in the tree
far_from = function(used, gap) vapply(1 : n, function(i) min(abs(used - i)) > gap, NA)
#the series of the simulations: neighbors have the correlation phi
ar = function(m, phi) as.vector(stats::filter(rnorm(m, sd = sqrt(1 - phi^2)), phi, "recursive", init = rnorm(1)))
blocks_of_samples = function(mod, length) lapply(mod$bootstrap_indices, matrix, nrow = length)

test_that("the samples are blocks, and what is out of bag has a gap", {
	mod = fit(X_reg, y_reg, blocks = 7)
	for (of_tree in blocks_of_samples(mod, 7)){
		expect_equal(ncol(of_tree), 21) #150 / 7 = 21.4
		expect_true(all(apply(of_tree, 2, diff) == 1))
	}
	expect_identical(mod$oob_gap, 6L)
	expect_identical(is_oob_of(mod), sapply(mod$bootstrap_indices, far_from, gap = 6))
	expect_equal(lengths(fit(X_reg, y_reg, blocks = 7, sample_fraction = 0.3)$bootstrap_indices), rep(42, 20))
	expect_equal(lengths(fit(X_reg, y_reg, blocks = 7, n_max_per_tree = 3)$bootstrap_indices), rep(7, 20))
	#the ends are in as many samples as the middle only with circular blocks
	times_of = function(...) tabulate(unlist(fit(X_reg, y_reg, blocks = 30, num_trees = 600, calculate_oob_error = FALSE, ...)$bootstrap_indices), n) / 600
	expect_lt(max(times_of()[c(1, n)]), 0.15)
	expect_equal(times_of(circular_blocks = TRUE), rep(1, n), tolerance = 0.15)
	circular = unlist(blocks_of_samples(fit(X_reg, y_reg, blocks = 30, circular_blocks = TRUE), 30))
	expect_true(all(diff(circular)[seq_along(circular) %% 30 != 0] %in% c(1, 1 - n), na.rm = TRUE))
	#the gap changes no tree, and the out-of-bag predictions are the means of the trees that are left
	no_gap = fit(X_reg, y_reg, blocks = 7, oob_gap = 0)
	expect_identical(all_trees(no_gap), all_trees(mod))
	of_trees = YARF_predict_all_trees(mod, X_reg)
	of_trees[!is_oob_of(mod)] = NA
	expect_equal(mod$y_oob, ifelse(rowSums(!is.na(of_trees)) > 0, rowMeans(of_trees, na.rm = TRUE), NA))
	#blocks of 1 are the usual samples
	expect_identical(fit(X_reg, y_reg, blocks = 1)$y_oob, fit(X_reg, y_reg)$y_oob)
	expect_output(print(mod), "blocks of 7 consecutive")
	expect_output(print(mod), "among the 6 before")
	expect_false(any(grepl("consecutive|before and after", capture.output(print(fit(X_reg, y_reg))))))
})

test_that("a gap goes with all other samples", {
	id = (seq_len(n) - 1) %/% 10
	for (arguments in list(list(sample_fraction = 0.1), list(replace = FALSE, sample_fraction = 0.1), list(poisson_bootstrap = TRUE, sample_fraction = 0.1), list(honest = TRUE, sample_fraction = 0.1), 
		list(strata = X_reg$c, sample_fraction = 0.1), list(bootstrap_indices = rep(list(41 : 90), 20)), list(bootstrap_indices = rep(list(41 : 60), 20), other_indices = rep(list(100L), 20)))){
		mod = do.call(fit, c(list(X_reg, y_reg, oob_gap = 3), arguments))
		expect_identical(is_oob_of(mod), sapply(1 : 20, function(t) far_from(c(mod$bootstrap_indices[[t]], mod$other_indices[[t]]), 3)))
	}
	#a cluster is out of bag only if all of it is far enough
	for (honest in c(FALSE, TRUE)){
		mod = fit(X_reg, y_reg, clusters = id, oob_gap = 4, honest = honest, sample_fraction = 0.4)
		direct = sapply(mod$bootstrap_indices, function(rows) { far = far_from(rows, 4); !(id %in% id[!far]) })
		expect_identical(is_oob_of(mod), direct)
		expect_true(any(direct))
	}
})

test_that("threads, copies, more trees, merged models and files", {
	for (arguments in list(list(X_miss, y_reg, blocks = 10, weights = rep(1 : 3, 50)), list(X_miss, y_cls, blocks = 8, circular_blocks = TRUE, oob_gap = 3, class_weights = "balanced"), 
		list(X_miss, y_reg, clusters = rep(1 : 15, each = 10), oob_gap = 5, honest = TRUE), list(X_reg, y_reg, bootstrap_indices = lapply(1 : 40, function(t) (t %% 100) + 1 : 40), oob_gap = 5))){
		make = function(...) do.call(fit, utils::modifyList(arguments, list(...)))
		mod = make()
		X = arguments[[1]]
		same = function(other){
			expect_identical(predict(other, X), predict(mod, X))
			expect_identical(other$y_oob, mod$y_oob)
			expect_identical(is_oob_of(other), is_oob_of(mod))
			for (name in c("blocks", "circular_blocks", "oob_gap")) expect_identical(other[[name]], mod[[name]])
		}
		same(with_cores(3, make()))
		same(quiet(yarf_duplicate(mod)))
		same(round_trip(mod))
		same(quiet(yarf_duplicate(round_trip(mod))))
		if (is.null(arguments$bootstrap_indices)) same(quiet(YARF_add_trees(round_trip(make(num_trees = 8)), 12)))
		saved = tempfile()
		quiet(YARF_serialize(mod))
		saveRDS(mod, saved)
		same(readRDS(saved))
		expect_equal(quiet(YARF_merge(mod, make(seed = 2, bootstrap_indices = arguments$bootstrap_indices[21 : 40])))$num_trees, 40)
	}
	#a copy whose samples cannot be drawn again keeps the gap
	no_seed = quiet(YARF(X_reg, y_reg, blocks = 10, num_trees = 20, verbose = FALSE))
	expect_identical(is_oob_of(quiet(yarf_duplicate(no_seed))), is_oob_of(no_seed))
	expect_error(YARF_merge(fit(X_reg, y_reg, blocks = 10), fit(X_reg, y_reg, blocks = 5, seed = 2)), "blocks, oob_gap")
	expect_error(YARF_merge(fit(X_reg, y_reg, blocks = 10), fit(X_reg, y_reg, blocks = 10, oob_gap = 2, seed = 2)), "oob_gap")
	expect_error(YARF_merge(fit(X_reg, y_reg, blocks = 10), fit(X_reg, y_reg, blocks = 10, circular_blocks = TRUE, seed = 2)), "circular_blocks")
	#models from before there were blocks
	old = unclass(fit(X_reg, y_reg, serialize = TRUE))
	old[c("blocks", "circular_blocks", "oob_gap")] = NULL
	old$forest = list2env(as.list(old$forest))
	old$forest$pointer = NULL
	class(old) = "YARF"
	expect_identical(quiet(yarf_duplicate(old))$y_oob, old$y_oob)
	bag = quiet(YARFBAG(X_reg, y_reg, blocks = 10, times = 1 : n, num_trees = 20, seed = 1, verbose = FALSE))
	expect_identical(predict(bag, X_reg), predict(fit(X_reg, y_reg, blocks = 10, mtry = "all"), X_reg))
})

test_that("the order of time is checked", {
	expect_identical(fit(X_reg, y_reg, blocks = 5, times = as.Date("2026-01-01") + 1 : n)$y_oob, fit(X_reg, y_reg, blocks = 5)$y_oob)
	for (times in list((1 : n) / 3, as.POSIXct("2026-01-01", tz = "UTC") + 1 : n, as.POSIXlt(as.POSIXct("2026-01-01", tz = "UTC") + 1 : n), as.difftime(1 : n, units = "days")))
		expect_error(fit(X_reg, y_reg, oob_gap = 5, sample_fraction = 0.1, times = times), NA)
	expect_error(fit(X_reg, y_reg, blocks = 5, times = n : 1), "order(times)", fixed = TRUE)
	expect_error(fit(X_reg, y_reg, blocks = 5, times = rep(1 : 75, each = 2)), "several series")
	expect_error(fit(X_reg, y_reg, blocks = 5, times = rep(1 : 75, 2)), "not in the order")
	expect_error(fit(X_reg, y_reg, blocks = 5, times = 1 : 3), "each of the 150")
	expect_error(fit(X_reg, y_reg, blocks = 5, times = c(NA, 2 : n)), "none of them missing")
	expect_error(fit(X_reg, y_reg, blocks = 5, times = as.character(1 : n)), "numbers, dates or times")
	expect_error(fit(X_reg, y_reg, times = 1 : n), "no effect")
})

test_that("what does not fit together is an error with a reason", {
	expect_error(fit(X_reg, y_reg, blocks = 0), "blocks")
	expect_error(fit(X_reg, y_reg, blocks = 2.5), "blocks")
	expect_error(fit(X_reg, y_reg, oob_gap = -1), "oob_gap")
	expect_error(fit(X_reg, y_reg, circular_blocks = TRUE), "no effect")
	expect_error(fit(X_reg, y_reg, blocks = 80), "none of the 150")
	expect_error(fit(X_reg, y_reg, blocks = 80, oob_gap = 10), NA)
	for (arguments in list(list(honest = TRUE), list(replace = FALSE), list(strata = X_reg$c), list(poisson_bootstrap = TRUE), list(clusters = X_reg$c), list(bootstrap_indices = same_rows(20))))
		expect_error(do.call(fit, c(list(X_reg, y_reg, blocks = 5), arguments)), paste0("'blocks' cannot be used together with '", names(arguments)))
	expect_error(fit(X_reg, y_cls, blocks = 5, sample_sizes = "balanced"), "sample_sizes")
	mod = fit(X_reg, y_reg, blocks = 10, num_trees = 200)
	expect_error(predict(mod, X_reg, se = TRUE), "'blocks'")
	expect_error(YARF_importance(mod, num_subsamples = 5), "clusters")
	expect_error(YARF_rules(mod), "clusters")
	expect_error(YARF_interactions(mod), "clusters")
	expect_error(quiet(suppressWarnings(cov_importance_test(mod, "a", method = "negative"))), "clusters")
	expect_error(quiet(YARFROC(X_reg, factor(y_reg > 0), blocks = 5)), "draws the samples")
	expect_error(YARF_boost_once(X_reg, y_reg, blocks = 5, verbose = FALSE), "'blocks'")
	expect_error(YARF_boost_once(X_reg, y_reg, second = list(oob_gap = 5), verbose = FALSE), "'oob_gap'")
	expect_error(YARF_mixed(X_reg, y_reg, rep(1 : 15, 10), blocks = 5, verbose = FALSE), "'blocks'")
	expect_error(YARF_tune(X_reg, y_reg, blocks = 5, tune = "sample_fraction", verbose = FALSE), "out of bag")
	expect_error(YARF_tune(X_reg, y_reg, oob_gap = 5, tune = "sample_fraction", verbose = FALSE), "out of bag")
	#with clusters made of blocks, as the messages say
	blocks = fit(X_reg, y_reg, clusters = (1 : n - 1) %/% 10, num_trees = 200)
	expect_error(suppressWarnings(predict(blocks, X_reg[1 : 3, ], se = TRUE)), NA)
	expect_error(YARF_importance(blocks, num_subsamples = 3), NA)
})

test_that("what is made from out-of-bag predictions works", {
	mod = fit(X_miss, y_reg, blocks = 5, num_trees = 200)
	for (interval in c("oob", "conformal")){
		band = predict(mod, X_miss[1 : 5, ], interval = interval, level = 0.9)
		expect_true(all(band[, "lwr"] < band[, "fit"] & band[, "fit"] < band[, "upr"]))
	}
	expect_equal(dim(predict(mod, X_miss[1 : 5, ], type = "quantiles")), c(5, 3))
	for (type in YARF:::cpp_importance_types()) expect_true("a" %in% head(YARF_importance(mod, type = type, num_subsamples = 0)$table[[1]], 2), info = type)
	expect_warning(quiet(cov_importance_test(mod, "a", 2, plot = FALSE)), "order in time")
	expect_warning(quiet(cov_importance_test(mod, "a", method = "exchange")), "order in time")
	two = factor(y_reg > 1)
	calibrated = suppressWarnings(YARF_calibrate(fit(X_miss, two, blocks = 5, num_trees = 200))) #which does not help here
	expect_true(all(is.finite(as.matrix(calibrated$calibration$scores))))
	expect_error(quiet(YARF_shrink(mod, 5)), NA)
	#the parts are made of pieces of the series
	quiet(validation <- YARF_update_with_oob_validation_results(mod, 0.5))
	rows = mod$validation_test_indices[seq_len(validation$n_validation)]
	expect_equal(as.vector(table((rows - 1) %/% 5)), rep(5, length(rows) / 5))
	tuned = YARF_tune(X_reg, y_reg, blocks = 5, times = 1 : n, tune = "mtry", mtry = 1 : 3, num_trees = 100, seed = 1, verbose = FALSE)
	expect_identical(tuned$model$oob_gap, 4L)
	expect_identical(tuned$model$y_oob, fit(X_reg, y_reg, blocks = 5, mtry = tuned$best$mtry, num_trees = 100)$y_oob)
	offset = suppressWarnings(YARF_offset(X_reg, y_reg, blocks = 5, num_trees = 100, penalty_trees = 50, seed = 1, verbose = FALSE))
	expect_identical(offset$forest$blocks, 5L)
	expect_true(is.finite(offset$rmse_oob))
	#the regression without the piece of the series that an observation is in
	expect_identical(offset$y_linear_oob, suppressWarnings(YARF_offset(X_reg, y_reg, penalty = offset$penalty, clusters = (1 : n - 1) %/% 5, num_trees = 10, seed = 1, verbose = FALSE))$y_linear_oob)
	converged = quiet(YARF_wait(fit(X_reg, y_reg, blocks = 5, fit_until_convergence = TRUE, tolerance = 0.05, num_trees = 2000)))
	expect_lt(converged$num_trees_completed, 2000)
})

test_that("custom functions in JavaScript work", {
	double_first = js("function prepareTree(tree, yarf) { tree.bootstrap_indices = Array.from(tree.bootstrap_indices).slice(0, 20); }")
	mod = fit(X_reg, y_reg, blocks = 10, prepare_tree_script = double_first)
	samples = lapply(1 : 20, function(t) YARF:::cpp_samples_of_tree(YARF:::forest_pointer(mod), t - 1L)$bootstrap_indices)
	expect_equal(lengths(samples), rep(20, 20))
	expect_identical(is_oob_of(mod), sapply(samples, far_from, gap = 9))
	scripts = list(
		cost_single_node_calc_script = js("function nodeCost(node) { const ys = node.node_ys(), m = ys.reduce((sum, y) => sum + y, 0) / ys.length; return ys.reduce((sum, y) => sum + (y - m) * (y - m), 0); }"),
		node_assign_script = js("function assignYhatToNode(node) { const ys = node.node_ys(); return ys.reduce((sum, y) => sum + y, 0) / ys.length; }"),
		aggregation_script = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return y_hats.reduce((sum, y) => sum + y, 0) / y_hats.length; }"),
		oob_cost_calculation_script = js("function oobCost(y_hat, y) { return (y_hat - y) * (y_hat - y); }"))
	usual = fit(X_reg, y_reg, blocks = 10, num_trees = 100)
	mod = do.call(fit, c(list(X_reg, y_reg, blocks = 10, num_trees = 100), scripts))
	expect_equal(predict(mod, X_reg), predict(usual, X_reg), tolerance = 0.02)
	expect_equal(mod$y_oob_average_cost, usual$rmse_oob^2, tolerance = 0.05)
	expect_identical(quiet(yarf_duplicate(mod))$y_oob, mod$y_oob)
})

test_that("custom functions in C++ work", {
	skip_if_no_compiler()
	usual = fit(X_reg, y_reg, blocks = 10, num_trees = 100)
	mod = fit(X_reg, y_reg, blocks = 10, num_trees = 100, cost_single_node_calc_script = sse_cost, choose_split_script = first_lowest,
		node_assign_script = "double assignYhatToNode(Node& node) { return node.node_ys().mean(); }",
		aggregation_script = "double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { return y_hats.mean(); }")
	expect_equal(predict(mod, X_reg), predict(usual, X_reg), tolerance = 0.02)
	expect_identical(is_oob_of(mod), is_oob_of(usual))
	expect_equal(mod$rmse_oob, usual$rmse_oob, tolerance = 0.05)
})

test_that("noise that depends on time looks predictable out of bag only without a gap", {
	#The features have nothing to do with y, but both change slowly, so what a tree has seen just before and after an observation tells its response
	of_series = function(k){
		set.seed(k)
		X = as.data.frame(replicate(5, ar(400, 0.95)))
		y = ar(400, 0.95)
		R2 = function(...) fit(X, y, num_trees = 300, ...)$pseudo_rsq_oob
		c(usual = R2(), no_gap = R2(blocks = 40, oob_gap = 0), gap = R2(blocks = 40))
	}
	R2 = rowMeans(vapply(1 : 5, of_series, numeric(3)))
	expect_gt(R2["usual"], 0.4)
	expect_gt(R2["no_gap"], R2["gap"])
	expect_lt(R2["gap"], 0)
})
