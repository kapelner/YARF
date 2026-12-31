#The threshold for rare classes, against direct calculations in R

set.seed(7)
n_rare = 500
X_rare = data.frame(a = round(rnorm(n_rare), 2), b = round(runif(n_rare), 2), f = factor(sample(c("u", "v", "w"), n_rare, TRUE)))
signal = X_rare$a + 2 * X_rare$b + (X_rare$f == "v") + round(rnorm(n_rare), 2)
y_rare = factor(ifelse(rank(-signal, ties.method = "first") <= 60, "yes", "no"))
y_more = factor(ifelse(rank(-signal, ties.method = "first") <= 30, "rare", ifelse(rank(signal, ties.method = "first") <= 120, "some", "most")))
w_rare = rep(c(1, 2, 0.5, 3), n_rare / 4)
new_rare = rbind(X_rare[1 : 20, ], data.frame(a = c(-3, 0, 3), b = c(0.1, 0.5, 0.9), f = c("u", "v", "w")))
prob = function(mod, X = new_rare) predict(mod, X, type = "prob")
#the definition: the largest ratio, of (nearly) equal ones the smallest share, then the first
by_shares = function(p, shares) factor(apply(p, 1, function(row){
	if (anyNA(row)) return(NA)
	ratio = row / shares
	best = which(ratio >= max(ratio) * (1 - 1e-10))
	best[which.min(shares[best])]
}), levels = seq_along(shares), labels = colnames(p))
shares_in = function(y, w = rep(1, length(y))) c(tapply(w, y, sum) / sum(w))
expect_threshold = function(mod, shares, X = new_rare){
	expect_identical(predict(mod, X), by_shares(prob(mod, X), shares))
	oob = YARF_update_with_oob_results(mod, mod$oob_cost_calculation_script, probabilities = TRUE)
	expect_identical(mod$y_oob, by_shares(oob$prob_oob, shares))
}

test_that("the rare one of two classes is predicted if its probability is at least its share", {
	plain = fit(X_rare, y_rare, num_trees = 60)
	mod = YARF_threshold(plain)
	expect_threshold(mod, shares_in(y_rare))
	#definition 6 of the paper
	share = mean(y_rare == "yes")
	expect_identical(predict(mod, X_rare) == "yes", prob(mod, X_rare)[, "yes"] >= share)
	expect_identical(prob(mod), prob(plain))
	#the errors and the matrix are those of these classes
	oob_table = table(y_rare, mod$y_oob)
	expect_equal(unname(as.matrix(mod$confusion_matrix[1 : 2, 1 : 2])), unclass(unname(oob_table)), ignore_attr = TRUE)
	expect_equal(mod$misclassification_error, mean(mod$y_oob != y_rare, na.rm = TRUE))
	recall = function(m) mean((m$y_oob == "yes")[y_rare == "yes"], na.rm = TRUE)
	expect_gt(recall(mod), recall(plain))
	expect_gt(mod$misclassification_error, plain$misclassification_error)
	expect_output(print(mod), "compared with its share: no 0.88, yes 0.12", fixed = TRUE)
	#the model that was given stays as it is, and so does one without a threshold
	expect_null(plain$threshold)
	none = YARF_threshold(mod, "none")
	expect_identical(none$y_oob, plain$y_oob)
	expect_identical(predict(none, new_rare), predict(plain, new_rare))
	some = YARF_update_with_oob_results(mod, indices = 11 : 60)
	expect_identical(some$y_oob, mod$y_oob[11 : 60])
})

test_that("ties go to the smallest share and then to the first class", {
	classes = function(p, shares) YARF:::cpp_classes_above_shares(matrix(p, ncol = length(shares), byrow = TRUE), shares)
	expect_identical(classes(c(0.9, 0.1, 0.91, 0.09, NA, NA), c(0.9, 0.1)), c(2, 1, NaN))
	expect_identical(classes(c(0.1, 0.9), c(0.1, 0.9)), 1)
	expect_identical(classes(c(0.5, 0.5), c(0.5, 0.5)), 1)
	#7 / 25 and 0.28 are not always the same number after rounding
	expect_identical(classes(c(1 - 7 / 25, sum(rep(0.07, 4))), c(0.72, 0.28)), 2)
	expect_identical(classes(c(0.5, 0.3, 0.2, 0.4, 0.3, 0.3), c(0.5, 0.3, 0.2)), c(3, 3))
	#a class without observations is never predicted
	expect_identical(classes(c(0.5, 0.1, 0.4), c(0.6, 0, 0.4)), 3)
	expect_error(YARF:::cpp_classes_above_shares(matrix(1 : 3 / 6, 1), c(0.5, 0.5)), "share for each class")
})

test_that("more classes: the largest ratio of probability and share", {
	mod = YARF_threshold(fit(X_rare, y_more, num_trees = 60))
	expect_threshold(mod, shares_in(y_more))
	balanced_error = function(m) mean(tapply(m$y_oob != y_more, y_more, mean, na.rm = TRUE))
	expect_lt(balanced_error(mod), balanced_error(YARF_threshold(mod, "none")))
	with_empty = factor(y_more, levels = c("none", levels(y_more)))
	empty = YARF_threshold(quiet(YARF(X_rare, with_empty, num_trees = 60, seed = 1, verbose = FALSE)))
	expect_identical(as.character(empty$y_oob), as.character(mod$y_oob))
})

test_that("the shares are those that the probabilities refer to", {
	shares = function(...) YARF:::threshold_shares(YARF_threshold(fit(X_rare, y_rare, ...)))
	data = unname(shares_in(y_rare))
	weighted = unname(shares_in(y_rare, w_rare))
	expect_equal(shares(), data)
	expect_equal(shares(weights = w_rare), weighted)
	expect_equal(shares(replace = FALSE), data)
	expect_equal(shares(poisson_bootstrap = TRUE), data)
	expect_equal(shares(class_weights = "balanced", min_leaf_size = 5), data)
	expect_equal(shares(clusters = rep(1 : 100, 5)), data)
	expect_equal(shares(max_seconds = 100), data)
	expect_equal(shares(strata = X_rare$f), data)
	expect_equal(shares(monotone = c(a = 1)), data)
	#samples from the classes
	expect_equal(shares(sample_sizes = "balanced"), c(0.5, 0.5))
	expect_equal(shares(sample_sizes = c(yes = 20, no = 60)), c(0.75, 0.25))
	expect_equal(shares(sample_sizes = "balanced", strata = y_rare, replace = FALSE), c(0.5, 0.5))
	means = tapply(w_rare, y_rare, mean)
	expect_equal(shares(sample_sizes = c(no = 60, yes = 20), weights = w_rare), unname(c(means * c(60, 20) / sum(means * c(60, 20)))))
	drawn = table(y_rare[fit(X_rare, y_rare, strata = y_rare, sample_fraction = 0.02)$bootstrap_indices[[1]]]) #rounded: 9 and 1 instead of 8.8 and 1.2
	expect_equal(shares(strata = y_rare, sample_fraction = 0.02), as.vector(drawn / sum(drawn)))
	#so balanced samples are not corrected twice
	balanced = YARF_threshold(fit(X_rare, y_rare, num_trees = 61, sample_sizes = "balanced"))
	expect_threshold(balanced, c(0.5, 0.5))
})

test_that("weights, clusters, class weights, missing values and other samples agree with the direct calculation", {
	X = X_rare
	X$a[1 : 50] = NA
	for (args in list(list(weights = w_rare), list(clusters = rep(1 : 100, 5)), list(class_weights = "balanced", min_leaf_size = 5), list(replace = FALSE), list(poisson_bootstrap = TRUE), list(strata = X$f))){
		mod = YARF_threshold(do.call(fit, c(list(X, y_more, num_trees = 30), args)))
		expect_threshold(mod, shares_in(y_more, if (is.null(args$weights)) rep(1, n_rare) else w_rare))
		if (!is.null(args$weights)) expect_equal(mod$misclassification_error, weighted.mean(mod$y_oob != y_more, w_rare, na.rm = TRUE))
	}
	#a row in all samples has no prediction
	few = YARF_threshold(fit(X, y_rare, num_trees = 2))
	expect_gt(few$num_oob_obs_missing, 0)
	expect_identical(sum(is.na(few$y_oob)), few$num_oob_obs_missing)
	expect_false(anyNA(predict(few, X)))
	unknown = y_rare
	unknown[1 : 5] = NA
	mod = YARF_threshold(fit(X, unknown, num_trees = 30, allow_missingness_in_y = TRUE))
	expect_equal(YARF:::threshold_shares(mod), as.vector(table(unknown) / 495))
	expect_threshold(mod, shares_in(unknown[-(1 : 5)]))
})

test_that("corrected probabilities are compared with the shares in the data", {
	calibrate = function(mod, ...) suppressWarnings(YARF_calibrate(mod, ...))
	strata = X_rare$f
	for (args in list(list(), list(sample_sizes = "balanced"), list(sample_sizes = c(50, 50, 200), strata = strata))) for (method in c("logistic", "isotonic")){
		mod = YARF_threshold(calibrate(do.call(fit, c(list(X_rare, y_rare, num_trees = 60), args)), method))
		expect_threshold(mod, shares_in(y_rare))
	}
	balanced = fit(X_rare, y_rare, num_trees = 60, sample_sizes = "balanced")
	#in either order
	first = calibrate(YARF_threshold(balanced))
	expect_identical(first$y_oob, YARF_threshold(calibrate(balanced))$y_oob)
	expect_identical(predict(first, new_rare), predict(YARF_threshold(calibrate(balanced)), new_rare))
	expect_identical(YARF:::threshold_shares(YARF_calibrate(first, "none")), c(0.5, 0.5))
	mod = YARF_threshold(calibrate(fit(X_rare, y_rare, num_trees = 60, sample_sizes = c(50, 50, 200), strata = strata)))
	expect_error(YARF_calibrate(mod, "none"), "strata that are not the classes")
})

test_that("shares of one's own", {
	plain = fit(X_rare, y_rare, num_trees = 60)
	mod = YARF_threshold(plain, c(yes = 0.3))
	expect_identical(mod$threshold, c(no = 0.7, yes = 0.3))
	expect_identical(mod$y_oob == "yes", YARF_update_with_oob_results(mod, probabilities = TRUE)$prob_oob[, "yes"] >= 0.3)
	expect_identical(YARF_threshold(plain, c(yes = 0.3, no = 0.7))$y_oob, mod$y_oob)
	expect_identical(YARF_threshold(plain, c(yes = 0.12))$y_oob, YARF_threshold(plain)$y_oob)
	expect_output(print(mod), "the shares that were given: no 0.7, yes 0.3")
	three = fit(X_rare, y_more)
	expect_threshold(YARF_threshold(three, c(rare = 0.2, most = 0.5, some = 0.3)), c(0.5, 0.2, 0.3))
	expect_error(YARF_threshold(three, c(rare = 0.2)), "number for each")
	expect_error(YARF_threshold(three, c(rare = 0.2, most = 0.5, some = 0.5)), "add up to 1")
	expect_error(YARF_threshold(plain, 0.2), "names of the classes")
	expect_error(YARF_threshold(plain, c(maybe = 0.2)), "names of the classes")
	expect_error(YARF_threshold(plain, c(yes = 0)), "between 0 and 1")
	expect_error(YARF_threshold(plain, c(yes = 1.2)), "threshold")
	expect_error(YARF_threshold(plain, "balanced"), "threshold")
})

test_that("models for which the shares or the classes are not known are errors", {
	expect_error(YARF_threshold(fit(X_reg, y_reg)), "regression")
	samples = lapply(1 : 20, function(t) c(which(y_rare == "yes"), 1 : 60))
	given = fit(X_rare, y_rare, bootstrap_indices = samples)
	expect_error(YARF_threshold(given), "samples of the trees were given")
	expect_identical(YARF_threshold(given, c(yes = 0.5))$threshold, c(no = 0.5, yes = 0.5))
	expect_error(YARF_threshold(fit(X_rare, y_rare, strata = X_rare$f, sample_sizes = c(10, 50, 50))), "strata that are not the classes")
	#a tree with all rows has the shares of the data
	tree = quiet(YARFCART(X_rare, y_rare, nodesize = 50, seed = 1))
	mod = suppressWarnings(YARF_threshold(tree))
	expect_identical(predict(mod, new_rare), by_shares(prob(tree), shares_in(y_rare)))
})

test_that("custom functions that predict the classes are errors, and costs are those of the threshold", {
	skip_if_no_compiler()
	first = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return y_hats[0]; }")
	mod = fit(X_rare, y_rare, aggregation_script = first)
	expect_error(YARF_threshold(mod), "aggregation_script")
	expect_error(YARF_threshold(mod, c(yes = 0.2)), "aggregation_script")
	#also if it comes later
	plain = fit(X_rare, y_rare)
	mod = YARF_threshold(plain)
	expect_error(YARF_set_aggregation_method(mod, first), "threshold")
	YARF_set_aggregation_method(plain, first) #both have the same trees and functions
	expect_error(predict(mod, new_rare), "aggregation_script")
	expect_error(YARF_threshold(fit(X_rare, y_rare, node_assign_script = js("function assignYhatToNode(node) { return 1; }"))), "node_assign_script")
	#missing a rare one costs 5
	cost = js("function oobCost(y_hat, y) { return y_hat == y ? 0 : y == 2 ? 5 : 1; }")
	mod = YARF_threshold(fit(X_rare, y_rare, num_trees = 60, oob_cost_calculation_script = cost))
	classes = YARF_update_with_oob_results(mod)$y_oob
	expect_equal(mod$y_oob_costs, ifelse(is.na(classes) | classes == y_rare, 0, ifelse(y_rare == "yes", 5, 1)))
})

test_that("only some of the trees", {
	skip_if_no_compiler()
	large = js("function predictIf(leaf) { return leaf.nodeSize() >= 5; }")
	mod = YARF_threshold(fit(X_rare, y_rare, num_trees = 60))
	p = predict_if(mod, new_rare, large, type = "prob")
	expect_identical(predict_if(mod, new_rare, large), by_shares(p, shares_in(y_rare)))
	calibrated = suppressWarnings(YARF_calibrate(mod))
	expect_warning({classes = predict_if(calibrated, new_rare, large)}, "not corrected")
	expect_identical(classes, predict_if(mod, new_rare, large))
	pruned = YARF_update_with_oob_results(prune_YARF_model(mod, js("function pruneIf(node) { return node.nodeSize() < 20; }")))
	expect_threshold(pruned, shares_in(y_rare))
	expect_false(identical(pruned$y_oob, mod$y_oob))
})

test_that("the threshold stays with a model that is copied, extended, merged, pruned, saved or read", {
	same = function(a, b){
		expect_identical(a$threshold, b$threshold)
		expect_identical(a$y_oob, b$y_oob)
		expect_identical(predict(a, new_rare), predict(b, new_rare))
	}
	for (args in list(list(), list(sample_sizes = "balanced"), list(weights = w_rare))) for (threshold in list("prevalence", c(yes = 0.21))){
		make = function(...) do.call(fit, c(list(X_rare, y_rare), args, list(...)))
		mod = YARF_threshold(make(num_trees = 40), threshold)
		same(round_trip(mod), mod)
		same(yarf_duplicate(mod), mod)
		same(YARF_add_trees(YARF_threshold(make(num_trees = 25), threshold), 15), mod)
		other = make(num_trees = 20, seed = 2)
		expect_error(YARF_merge(mod, other), "threshold of YARF_threshold()", fixed = TRUE)
		merged = YARF_merge(mod, YARF_threshold(other, threshold))
		same(merged, YARF_threshold(YARF_merge(YARF_threshold(mod, "none"), other), threshold))
		file = tempfile()
		quiet(YARF_serialize(mod))
		saveRDS(mod, file)
		same(readRDS(file), mod)
	}
	#without a seed, a copy gets the samples as numbers, and other trees. Its shares are the same
	without_seed = function(...) YARF_threshold(quiet(YARF(X_rare, y_rare, num_trees = 30, verbose = FALSE, ...)))
	copy = yarf_duplicate(without_seed())
	expect_equal(copy$threshold, shares_in(y_rare))
	expect_threshold(copy, shares_in(y_rare))
	expect_error(yarf_duplicate(without_seed(sample_sizes = "balanced")), "samples of the trees were given")
	calibrated = suppressWarnings(YARF_calibrate(YARF_threshold(fit(X_rare, y_rare, num_trees = 40))))
	same(round_trip(calibrated), calibrated)
	expect_null(round_trip(fit(X_rare, y_rare))$threshold)
})

test_that("the pictures show the classes by the threshold", {
	mod = suppressWarnings(YARF_calibrate(YARF_threshold(fit(X_rare, y_rare, num_trees = 40))))
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
	drawn = YARF:::cpp_confusion_picture(YARF:::forest_pointer(mod), mod$y_levels, NULL, YARF:::threshold_shares(mod), YARF:::threshold_calibration(mod), 1L)
	expect_equal(drawn$cells$count, as.vector(t(as.matrix(mod$confusion_matrix)[1 : 2, 1 : 2])))
	expect_silent(plot(mod))
	cells = plot_boundaries(mod, c("a", "b"), num_cells = 15, num_points = 0)$data
	tables = YARF:::cpp_boundaries(YARF:::forest_pointer(mod), YARF:::columns_with_values(mod, mod$X), 1L, 2L, 15L, numeric(), integer(), mod$y_levels, YARF:::calibration_of(mod), YARF:::threshold_shares(mod), 0L, 1L)
	at = data.frame(a = tables$cells$x, b = tables$cells$y, f = names(which.max(table(X_rare$f))))
	expect_identical(tables$cells$class, as.integer(predict(mod, at)))
	p = prob(mod, at)[cbind(seq_len(nrow(at)), tables$cells$class)]
	share = shares_in(y_rare)[tables$cells$class]
	expect_equal(tables$cells$shade, unname(pmax(0, (p - share) / (1 - share))))
})

test_that("what judges the votes says so", {
	mod = YARF_threshold(fit(X_rare, y_rare))
	expect_warning(YARF_importance(mod), "votes of the trees")
	expect_silent(YARF_importance(mod, type = "impurity_oob"))
	expect_warning(quiet(YARF_select(mod, max_rounds = 5)), "votes of the trees")
	expect_warning(quiet(cov_importance_test(mod, "a", method = "exchange")), "votes of the trees")
})

test_that("the number of threads does not matter", {
	classes = function() {mod = YARF_threshold(fit(X_rare, y_more, num_trees = 60)); list(mod$y_oob, mod$confusion_matrix, predict(mod, X_rare))}
	expect_identical(with_cores(3, classes()), classes())
})

test_that("sets of classes are not replaced by the classes above the threshold", {
	plain = fit(X_rare, y_rare, num_trees = 60)
	mod = YARF_threshold(plain)
	expect_warning(sets <- predict(mod, new_rare, interval = "conformal", level = 0.9), "threshold")
	expect_identical(sets, predict(plain, new_rare, interval = "conformal", level = 0.9))
	expect_error(predict(mod, new_rare, interval = "oob"), "regressions only")
	expect_error(predict(mod, new_rare, type = "quantiles"), "Only a regression")
})
