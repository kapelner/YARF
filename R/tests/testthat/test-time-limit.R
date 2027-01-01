test_that("max_seconds stops adding trees, and their number gives the same forest again", {
	mod = fit(X_miss, y_reg, num_trees = 1e5, max_seconds = 0.2, weights = rep(1 : 3, 50))
	k = mod$num_trees_completed
	expect_true(k >= 1 && k < 1e5)
	again = fit(X_miss, y_reg, num_trees = k, weights = rep(1 : 3, 50))
	expect_identical(mod$y_oob, again$y_oob)
	expect_identical(predict(mod, X_miss), predict(again, X_miss))
	expect_output(print(mod), paste("was over after", k, "of at most 100000 trees"), fixed = TRUE)
	expect_output(print(mod), paste("num_trees =", k), fixed = TRUE)
	progress = YARF_progress(mod, console_message = FALSE)
	expect_equal(progress$num_trees_completed, k)
	expect_false(progress$done)
	expect_null(progress$time_remaining_estimate)
	expect_lt(progress$time_elapsed_in_min, 1)
	#copies and permuted models have as many trees
	copy = quiet(yarf_duplicate(mod))
	expect_equal(copy$num_trees, k)
	expect_identical(copy$y_oob, mod$y_oob)
	small = fit(X_reg, y_reg, num_trees = 1e5, max_seconds = 1e-6)
	reference = fit(X_reg, y_reg, num_trees = small$num_trees_completed)
	test = function(m) quiet(cov_importance_test(m, "a", 3, plot = FALSE))$permutation_samples_of_error
	expect_identical(test(small), test(reference))
	#files
	file = tempfile(fileext = ".yarf")
	YARF_export(small, file)
	loaded = YARF_import(file)
	expect_equal(loaded$max_seconds, 1e-6)
	expect_output(print(loaded), "was over after")
	expect_identical(loaded$y_oob, small$y_oob)
})

test_that("the number of trees is known without out-of-bag results, and in the background", {
	expect_true(fit(X_reg, y_reg, num_trees = 1e5, max_seconds = 0.01, calculate_oob_error = FALSE)$num_trees_completed < 1e5)
	mod = quiet(YARF_wait(fit(X_reg, y_reg, num_trees = 1e5, max_seconds = 0.05, wait = FALSE), calculate_oob_error = FALSE))
	expect_true(mod$num_trees_completed < 1e5)
	expect_equal(fit(X_reg, y_reg, max_seconds = 1000)$num_trees_completed, 20)
	converged = quiet(YARF_wait(fit(X_reg, y_reg, num_trees = 5000, max_seconds = 1000, fit_until_convergence = TRUE, tolerance = 0.02)))
	expect_output(print(converged), "converged")
	expect_output(YARF(X_reg, y_reg, num_trees = 1e5, max_seconds = 0.01), "was over after")
	bag = quiet(YARFBAG(X_reg, y_reg, num_trees = 1e5, max_seconds = 0.01, verbose = FALSE))
	expect_true(bag$num_trees_completed < 1e5)
})

test_that("comparisons need equally many trees", {
	expect_error(YARF_tune(X_reg, y_reg, max_seconds = 1), "equally many trees")
	expect_error(YARFROC(X_reg, factor(y_reg > 0), max_seconds = 1), "equally many trees")
	expect_error(fit(X_reg, y_reg, max_seconds = 0), "max_seconds")
})
