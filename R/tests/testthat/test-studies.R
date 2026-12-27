#the first covariate and the factor matter
X_study = data.frame(a = X_reg$a, b = X_reg$b, f = factor(rep(c("u", "v", "w"), n / 3)))
y_study = 3 * X_study$a + 4 * (X_study$f == "v") + X_reg$b / 100
test_covariates = function(mod, ...) quiet(cov_importance_test(mod, ..., num_permutation_samples = 19, plot = FALSE))

test_that("covariates are found by name and by number, and unknown ones are errors", {
	mod = fit(X_study, y_study, num_trees = 30)
	set.seed(1); by_name = test_covariates(mod, "a")
	set.seed(1); by_number = test_covariates(mod, 1)
	expect_equal(by_name$pval, 1 / 20) #the lowest p-value there is with 19 permutations
	expect_identical(by_name, by_number)
	expect_equal(by_name$observed_error_estimate, mod$pseudo_rsq_oob)
	expect_length(by_name$permutation_samples_of_error, 19)
	expect_error(test_covariates(mod, "zzz"), "zzz")
	expect_error(test_covariates(mod, 9), "9")
	expect_error(test_covariates(mod, c("a", "f_u")), "f_u")
	#a factor is permuted as a whole: its last column in the matrix is number 5
	expect_lt(test_covariates(mod, "f")$pval, 0.1)
	expect_identical(YARF:::feature_columns(mod, c("f", "b")), c(2L, 3L, 4L, 5L))
	expect_output(cov_importance_test(mod, 3, num_permutation_samples = 2, plot = FALSE), "covariate(s): f", fixed = TRUE)
})

test_that("a lower custom cost is better, and refits use all custom functions", {
	skip_if_no_compiler()
	mod = fit(X_study, y_study, num_trees = 30, oob_cost_calculation_script = "double oobCost(double y_hat, double y){ return std::abs(y_hat - y); }")
	result = test_covariates(mod, "a")
	expect_lt(result$pval, 0.1)
	expect_equal(result$observed_error_estimate, mod$y_oob_average_cost)
	
	#predictions that are all 0 have the same error, whatever is permuted
	mod = YARF_set_aggregation_method(fit(X_study, y_study), "double aggregateYhatsIntoOneYhat(const VectorXd& y_hats, const Forest& yarf) { return 0; }")
	result = test_covariates(mod, "a")
	expect_equal(result$permutation_samples_of_error, rep(result$observed_error_estimate, 19), ignore_attr = TRUE)
})

test_that("a duplicate has all settings of the model", {
	mod = fit(X_study, y_study, num_trees = 40, tolerance = 0.5, fit_until_convergence = TRUE, no_missing_data_split_rule = "CONDITIONAL_ON_QUANTILE")
	copy = quiet(yarf_duplicate(mod))
	for (name in c("fit_until_convergence", "tolerance", "no_missing_data_split_rule")) expect_identical(copy[[name]], mod[[name]], info = name)
	status = YARF:::cpp_forest_status(copy$forest$pointer)
	expect_false(status$building)
	expect_false(is.null(copy$y_oob))
	skip_if_no_compiler()
	mod = YARF_set_aggregation_method(fit(X_study, y_study), "double aggregateYhatsIntoOneYhat(const VectorXd& y_hats, const Forest& yarf) { return 7; }")
	copy = quiet(yarf_duplicate(mod))
	expect_identical(copy$aggregation_script, mod$aggregation_script)
	expect_identical(predict(copy, X_study), rep(7, n))
	expect_true(all(copy$y_oob == 7, na.rm = TRUE))
})

test_that("ROC curves are reproducible, ordered and use the arguments of YARF", {
	set.seed(2) #a curve over all false positive rates
	y = factor(ifelse(X_reg$a + rnorm(n, sd = 0.7) > 0, "pos", "neg"), levels = c("pos", "neg"))
	roc = function(...) quiet(YARFROC(X_reg, y, num_trees = 20, desired_interval = 0.3, plot = FALSE, ...))
	set.seed(1); a = roc()
	set.seed(1); b = roc()
	expect_identical(a, b)
	expect_identical(names(a), c("fpr", "tpr", "p_pos"))
	expect_false(is.unsorted(a$fpr))
	expect_identical(roc(seed = 5), roc(seed = 5))
	expect_identical(names(roc(x_axis = "PPV", y_axis = "NPV")), c("ppv", "npv", "p_pos"))
	area = calcAUC(a, plot = FALSE)
	expect_true(area > 0.5 && area < 1)
	expect_silent(YARFROC(X_reg, y, num_trees = 5, desired_interval = 0.5, plot = FALSE, verbose = FALSE))
	expect_error(roc(x_axis = "tpr", y_axis = "fnr"), "Trivial")
	expect_error(roc(no_such_argument = 1), "no_such_argument")
	expect_identical(roc(seed = 5, use_prop_data = 1), roc(seed = 5))
	expect_false(identical(roc(seed = 5, use_prop_data = 0.3), roc(seed = 5)))
	expect_error(roc(use_prop_data = 0), "use_prop_data")
})

test_that("the area is that under the curve of any two rates", {
	curve = data.frame(x = c(0.1, 0.3, 0.6, 0.9), y = c(0.2, 0.5, 0.7, 0.8), p_pos = c(0.1, 0.3, 0.6, 0.9))
	trapezoids = sum(diff(curve$x) * (head(curve$y, -1) + tail(curve$y, -1)) / 2)
	for (axes in list(c("fpr", "tpr"), c("tpr", "fpr"), c("fdr", "fnr"), c("ppv", "npv"), c("fomr", "tnr"))){
		roc = stats::setNames(curve, c(axes, "p_pos"))
		expect_equal(calcAUC(roc, plot = FALSE), trapezoids, tolerance = 1e-4)
		undefined = rbind(roc, stats::setNames(data.frame(NaN, 0.5, 0.95), names(roc))) #a rate of no predictions
		expect_equal(calcAUC(undefined, plot = FALSE), trapezoids, tolerance = 1e-4)
	}
})

test_that("the area is plotted for any two rates, also with undefined ones", {
	x = seq(0.05, 0.95, length.out = 12)
	roc = data.frame(fdr = c(x, NaN), fnr = c(1 - x^2, 0.5), p_pos = seq(0.02, 0.98, length.out = 13))
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
	expect_no_warning(area <- suppressMessages(calcAUC(roc)))
	expect_equal(area, calcAUC(roc, plot = FALSE))
})

test_that("a covariate that cannot matter is not significant", {
	X = cbind(X_study, const = 1)
	for (y in list(y_study, y_cls)){
		result = test_covariates(fit(X, y), "const")
		expect_equal(result$permutation_samples_of_error, rep(result$observed_error_estimate, 19))
		expect_equal(result$pval, 1)
	}
})

test_that("missing responses", {
	y = factor(ifelse(X_reg$a > 0, "pos", "neg"), levels = c("pos", "neg"))
	y[1 : 10] = NA
	roc = quiet(YARFROC(X_reg, y, num_trees = 20, desired_interval = 0.5, plot = FALSE, allow_missingness_in_y = TRUE))
	expect_gt(nrow(roc), 2)
	skip_if_no_compiler()
	y = y_reg
	y[1 : 10] = NA
	known = lapply(1 : 20, function(t) sample(11 : n, n, TRUE)) #trees need responses, so the missing ones are only out of bag
	mod = fit(X_reg, y, allow_missingness_in_y = TRUE, bootstrap_indices = known, oob_cost_calculation_script = "double oobCost(double y_hat, double y){ return std::abs(y_hat - y); }")
	expect_false(anyNA(mod$y_oob[1 : 10]))
	expect_true(is.na(mod$y_oob_total_cost) && is.na(mod$y_oob_average_cost) && is.na(mod$y_oob_median_cost))
	expect_true(is.na(test_covariates(mod, "a")$pval))
})

test_that("ROC curves join their points from left to right, without the undefined ones", {
	picture = YARF:::curve_picture(data.frame(fdr = c(0.5, 0.1, 0.9, NaN), fnr = c(0.4, 0.8, 0.2, 0.5), p_pos = 1 : 4 / 5), shade = TRUE)
	drawn = ggplot2::ggplot_build(picture)$data
	expect_length(drawn, 3) #the area, the line and the points
	expect_equal(drawn[[2]]$x, c(0.1, 0.5, 0.9))
	expect_equal(drawn[[2]]$y, c(0.8, 0.4, 0.2))
	expect_equal(nrow(drawn[[3]]), 3)
	one = YARF:::curve_picture(data.frame(fdr = c(0.5, NaN), fnr = c(0.4, 0.5)))
	expect_no_message(expect_no_warning(built <- ggplot2::ggplot_build(one)$data))
	expect_length(built, 1)
})

test_that("the permutation test returns its histogram, which has all models and the original one", {
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
	for (y in list(y_reg, y_cls)){
		mod = fit(X_reg, y)
		without = quiet(cov_importance_test(mod, "a", num_permutation_samples = 12, plot = FALSE))
		test = quiet(cov_importance_test(mod, "a", num_permutation_samples = 12))
		expect_identical(test[names(without)], without)
		expect_s3_class(test$plot, "ggplot")
		drawn = ggplot2::ggplot_build(test$plot)$data
		expect_equal(sum(drawn[[1]]$ymax), 12) #the heights of the bars
		expect_equal(drawn[[2]]$xintercept, test$observed_error_estimate)
	}
	#equal and missing errors
	picture = function(permuted, observed) YARF:::permutation_picture(YARF:::cpp_permutation_histogram(permuted, observed, 1, "a", FALSE, TRUE))
	expect_equal(sum(ggplot2::ggplot_build(picture(rep(0.2, 5), 0.2))$data[[1]]$ymax), 5)
	expect_no_error(ggplot2::ggplot_build(picture(c(NaN, NaN), NaN)))
})
