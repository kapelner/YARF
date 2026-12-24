#the first covariate and the factor matter
X_study = data.frame(a = X_reg$a, b = X_reg$b, f = factor(rep(c("u", "v", "w"), n / 3)))
y_study = 3 * X_study$a + 4 * (X_study$f == "v") + X_reg$b / 100
test_covariates = function(mod, ...) quiet(cov_importance_test(mod, ..., num_permutation_samples = 19, plot = FALSE))

test_that("covariates are found by name and by number, and unknown ones are errors", {
	mod = fit(X_study, y_study, num_trees = 30)
	set.seed(1); by_name = test_covariates(mod, "a")
	set.seed(1); by_number = test_covariates(mod, 1)
	expect_lt(by_name$pval, 0.1)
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
