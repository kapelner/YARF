#the variance of each row from the formulas of the papers. trees: rows x trees; N: units x trees, how often each unit is in the sample of a tree
direct_variances = function(trees, N, method = "infjack", replace = TRUE){
	n = nrow(N)
	B = ncol(N)
	deviations = trees - rowMeans(trees)
	size = colMeans(N)
	if (method == "jack"){
		oob = N[rowSums(N == 0) > 0, ] == 0
		without = sapply(seq_len(nrow(oob)), function(i) rowMeans(trees[, oob[i, ], drop = FALSE]))
		m = nrow(oob)
		constant = if (replace) exp(mean(size)) - 1 else mean(size) / (1 - mean(size))
		return(pmax(0, (m - 1) / m * rowSums((without - rowMeans(trees))^2) - constant * m / B^2 * rowSums(deviations^2)))
	}
	M = sweep(N, 2, size)
	if (!replace) M = sweep(M, 2, 1 - size, "/")
	covariances = deviations %*% t(M) / B
	rowSums(covariances^2) - sum(rowMeans(M^2) - rowMeans(M)^2) * rowMeans(deviations^2) / B
}
counts = function(samples, n) sapply(samples, tabulate, nbins = n)
#predict(se = TRUE) against them, with one and with several cores
expect_standard_errors = function(mod, new, N, ..., replace = TRUE, method = "infjack"){
	found = suppressWarnings(predict(mod, new, se = TRUE, se_method = method))
	expect_identical(names(found), c("fit", "se.fit"))
	expect_identical(found$fit, predict(mod, new))
	variances = direct_variances(YARF_predict_all_trees(mod, new), N, method, replace)
	expect_equal(found$se.fit, ifelse(variances < 0, NA, sqrt(abs(variances))))
	expect_identical(suppressWarnings(with_cores(3, predict(mod, new, se = TRUE, se_method = method))), found)
	invisible(found)
}
new = X_reg[1 : 40, ] + 0.01

test_that("standard errors of a regression are those of a direct calculation", {
	for (method in c("infjack", "jack")){
		for (trees in c(50, 400)){
			mod = fit(X_miss, y_reg, num_trees = trees)
			expect_standard_errors(mod, new, counts(mod$bootstrap_indices, n), method = method)
		}
		mod = fit(X_reg, y_reg, num_trees = 200, replace = FALSE)
		expect_standard_errors(mod, new, counts(mod$bootstrap_indices, n), method = method, replace = FALSE)
		mod = fit(X_reg, y_reg, num_trees = 200, sample_fraction = 0.4)
		expect_standard_errors(mod, new, counts(mod$bootstrap_indices, n), method = method)
		mod = fit(X_reg, y_reg, num_trees = 200, poisson_bootstrap = TRUE)
		expect_standard_errors(mod, new, counts(mod$bootstrap_indices, n), method = method)
		#samples of your own
		set.seed(3)
		samples = replicate(200, sample(n, 100, TRUE), simplify = FALSE)
		expect_standard_errors(fit(X_reg, y_reg, num_trees = 200, bootstrap_indices = samples), new, counts(samples, n), method = method)
		samples = replicate(200, sample(n, 60), simplify = FALSE)
		expect_standard_errors(fit(X_reg, y_reg, num_trees = 200, bootstrap_indices = samples), new, counts(samples, n), method = method, replace = FALSE)
		#clusters are drawn as a whole
		clusters = rep(1 : 50, 3)
		mod = fit(X_reg, y_reg, num_trees = 200, clusters = clusters)
		found = expect_standard_errors(mod, new, counts(mod$bootstrap_indices, n)[1 : 50, ], method = method)
	}
})

test_that("probabilities have standard errors with the names of the classes", {
	for (replace in c(TRUE, FALSE)){
		mod = fit(X_miss, y_cls, num_trees = 300, nodesize = 10, replace = replace)
		found = suppressWarnings(predict(mod, new, type = "prob", se = TRUE))
		expect_identical(found$fit, predict(mod, new, type = "prob"))
		expect_identical(dimnames(found$se.fit), dimnames(found$fit))
		N = counts(mod$bootstrap_indices, n)
		ids = YARF:::cpp_forest_node_ids(YARF:::forest_pointer(mod), as.matrix(new), FALSE, 1L)
		for (class in levels(y_cls)){
			shares = sapply(1 : 300, function(t) sapply(ids[, t], function(id) mean(y_cls[node_rows(mod, t, id)] == class)))
			variances = direct_variances(shares, N, replace = replace)
			expect_equal(unname(found$se.fit[, class]), ifelse(variances < 0, NA, sqrt(abs(variances))))
		}
		expect_identical(suppressWarnings(with_cores(4, predict(mod, new, type = "prob", se = TRUE))), found)
	}
	#two classes have the same ones, also calibrated
	mod = fit(X_reg, factor(y_reg > 1), num_trees = 200, nodesize = 10)
	for (calibrate in c(FALSE, TRUE)){
		se = suppressWarnings(predict(mod, new, type = "prob", se = TRUE, se_calibrate = calibrate))$se.fit
		expect_equal(unname(se[, 1]), unname(se[, 2]))
	}
})

test_that("the calibration gives a positive standard error to every row, always the same one", {
	mod = fit(X_reg, y_reg, num_trees = 200)
	new = X_reg + 0.01
	expect_warning(plain <- predict(mod, new, se = TRUE)$se.fit, "^The variances of [0-9]+ of 150 rows .* NA.*200 trees for 150 observations")
	expect_true(anyNA(plain))
	expect_silent(calibrated <- predict(mod, new, se = TRUE, se_calibrate = TRUE)$se.fit)
	expect_true(all(calibrated > 0))
	expect_identical(with_cores(3, predict(mod, new, se = TRUE, se_calibrate = TRUE)$se.fit), calibrated)
	expect_equal(predict(round_trip(mod), new, se = TRUE, se_calibrate = TRUE)$se.fit, calibrated)
	#closer to what many trees say
	many = predict(fit(X_reg, y_reg, num_trees = 10000, seed = 2), new, se = TRUE)$se.fit
	expect_lt(mean((calibrated - many)^2), mean((ifelse(is.na(plain), 0, plain) - many)^2))
	#rows where all trees agree have no noise, so they stay 0 and do not change the others
	mod = fit(X_reg, factor(X_reg$a + 0.3 * (X_reg$b - 0.5) > 0), num_trees = 100, nodesize = 10, mtry = 3)
	agree = apply(predict(mod, new, type = "prob"), 1, max) == 1
	expect_true(any(agree) && sum(!agree) > 20)
	all_rows = suppressWarnings(predict(mod, new, type = "prob", se = TRUE, se_calibrate = TRUE)$se.fit)
	expect_true(all(all_rows[agree, ] == 0) && all(all_rows[!agree, ] > 0))
	expect_equal(suppressWarnings(predict(mod, new[!agree, ], type = "prob", se = TRUE, se_calibrate = TRUE)$se.fit), all_rows[!agree, ])
	#20 rows are too few
	expect_warning(few <- predict(fit(X_reg, y_reg, num_trees = 2000), new[1 : 20, ], se = TRUE, se_calibrate = TRUE), "not calibrated.*more than 20 rows")
	expect_identical(few, predict(fit(X_reg, y_reg, num_trees = 2000), new[1 : 20, ], se = TRUE))
})

test_that("there is one warning about too few trees", {
	mod = fit(X_reg, y_reg, num_trees = 100)
	warnings = testthat::capture_warnings(predict(mod, X_reg, se = TRUE))
	expect_length(warnings, 1)
	expect_match(warnings, "negative.*more trees are needed")
	warnings = testthat::capture_warnings(found <- predict(mod, X_reg, se = TRUE, se_method = "jack"))
	expect_length(warnings, 1)
	expect_true(!anyNA(found$se.fit))
	positive = which(!is.na(suppressWarnings(predict(mod, X_reg, se = TRUE))$se.fit))[1]
	expect_warning(predict(mod, X_reg[positive, ], se = TRUE), "100 trees for 150 observations")
	expect_warning(predict(fit(X_reg, y_reg, num_trees = 40, clusters = rep(1 : 50, 3)), X_reg, se = TRUE), "40 trees for 50 clusters")
})

test_that("added, merged, shrunk and trimmed trees, files, and one row", {
	mod = fit(X_reg, y_reg, num_trees = 150)
	more = quiet(YARF_add_trees(mod, 100))
	expect_identical(suppressWarnings(predict(more, new, se = TRUE)), suppressWarnings(predict(fit(X_reg, y_reg, num_trees = 250), new, se = TRUE)))
	merged = quiet(YARF_merge(mod, fit(X_reg, y_reg, num_trees = 100, seed = 2)))
	N = cbind(counts(mod$bootstrap_indices, n), counts(fit(X_reg, y_reg, num_trees = 100, seed = 2)$bootstrap_indices, n))
	found = expect_standard_errors(merged, new, N)
	expect_identical(suppressWarnings(predict(round_trip(merged), new, se = TRUE)), found)
	one = suppressWarnings(predict(merged, new[3, ], se = TRUE))
	expect_equal(one, list(fit = found$fit[3], se.fit = found$se.fit[3]))
	expect_standard_errors(YARF_shrink(prune_YARF_model(more, prune = "alpha", alpha = 0.5), 10), new, counts(more$bootstrap_indices, n))
	expect_error(predict(prune_YARF_model(mod, js("function pruneIf(node) { return node.nodeSize() < 20; }")), new, se = TRUE), "pruned by a function")
})

test_that("arguments that do not go together are errors", {
	mod = fit(X_reg, y_reg)
	expect_identical(predict(mod, new, se = FALSE), predict(mod, new))
	expect_error(predict(mod, new, se_method = "jack"), "se = TRUE")
	expect_error(predict(mod, new, se_calibrate = TRUE), "se = TRUE")
	expect_error(predict(mod, new, se = TRUE, se_method = "jack", se_calibrate = TRUE), "only for")
	expect_error(predict(mod, new, se = TRUE, se_method = "bootstrap"), "se_method")
	expect_error(predict(mod, new, se = TRUE, type = "shap"), "SHAP")
	expect_error(predict(mod, new, se = TRUE, type = "prob"), "regression")
	expect_error(predict(mod, new, se = NA), "se")
	cls = fit(X_reg, y_cls)
	expect_error(predict(cls, new, se = TRUE), "type = \"prob\"")
	expect_error(predict(cls, new, type = "prob", se = TRUE, se_method = "jack"), "regressions")
	corrected = suppressWarnings(YARF_calibrate(fit(X_reg, y_cls, num_trees = 100)))
	expect_error(predict(corrected, new, type = "prob", se = TRUE), "YARF_calibrate")
	expect_type(suppressWarnings(predict(YARF_calibrate(corrected, method = "none"), new, type = "prob", se = TRUE)), "list")
})

test_that("forests that the theory does not cover are errors", {
	fails = function(message, ...) expect_error(predict(suppressWarnings(fit(X_reg, y_reg, ..., calculate_oob_error = FALSE)), new, se = TRUE), message)
	fails("one tree", num_trees = 1)
	expect_error(predict(quiet(YARFCART(X_reg, y_reg, verbose = FALSE, calculate_oob_error = FALSE)), new, se = TRUE), "one tree")
	fails("all trees have the same observations", num_trees = 5, bootstrap_indices = same_rows())
	fails("without replacement has all observations", num_trees = 5, bootstrap_indices = c(same_rows(4), list(1 : 100)))
	fails("strata", strata = rep(1 : 2, 75))
	fails("feature_penalty", feature_penalty = c(a = 0.5))
	fails("whole clusters", bootstrap_indices = replicate(20, sample(n, n, TRUE), simplify = FALSE), clusters = rep(1 : 50, 3))
	fails("aggregation_script", aggregation_script = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }"))
	fails("prepare_tree_script", prepare_tree_script = js("function prepareTree(tree, yarf) {}"))
	fails("several numbers", node_assign_script = js("function assignYhatToNode(node) { return [node.y_mean(), 1]; }"))
	#one number of your own in each leaf still is a mean of trees
	mod = fit(X_reg, y_reg, num_trees = 200, node_assign_script = js("function assignYhatToNode(node) { return node.y_mean() + 1; }"))
	expect_equal(suppressWarnings(predict(mod, new, se = TRUE)$se.fit), suppressWarnings(predict(fit(X_reg, y_reg, num_trees = 200), new, se = TRUE)$se.fit))
})

test_that("rows that a tree does not predict have none", {
	y = replace(y_cls, 1 : 60, NA)
	mod = fit(X_reg, y, num_trees = 200, allow_missingness_in_y = TRUE, calculate_oob_error = FALSE, nodesize = 1)
	ids = YARF:::cpp_forest_node_ids(YARF:::forest_pointer(mod), as.matrix(X_reg), FALSE, 1L)
	unknown = rowSums(sapply(1 : 200, function(t) sapply(ids[, t], function(id) all(is.na(y[node_rows(mod, t, id)]))))) > 0
	expect_gt(sum(unknown), 0)
	warnings = testthat::capture_warnings(se <- predict(mod, X_reg, type = "prob", se = TRUE)$se.fit)
	expect_match(warnings, paste("no standard errors for", sum(unknown), "of 150"), all = FALSE)
	expect_true(all(is.na(se[unknown, ])))
})

test_that("the engine's function for other predictions is the same", {
	mod = fit(X_reg, y_reg, num_trees = 200)
	for (calibrate in c(FALSE, TRUE)){
		found = YARF:::cpp_standard_errors_of_predictions(YARF_predict_all_trees(mod, new), mod$bootstrap_indices, n, TRUE, 0L, calibrate, 1, 1L)
		se = suppressWarnings(predict(mod, new, se = TRUE, se_calibrate = calibrate))$se.fit
		expect_equal(replace(as.vector(found$values), is.nan(found$values), NA), se)
	}
})
