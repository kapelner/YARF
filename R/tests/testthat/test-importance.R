X_imp = data.frame(a = X_miss$a, b = X_reg$b, f = factor(rep(c("u", "v", "w"), n / 3)), const = 1)
y_imp = 3 * X_reg$a + 4 * (X_imp$f == "v") + X_reg$b / 100

test_that("the importance is a table with one row for each variable, whatever the type", {
	mod = fit(X_imp, y_imp, num_trees = 50)
	result = YARF_importance(mod)
	expect_s3_class(result, "YARF_importance")
	expect_identical(names(result), c("table", "type", "loss", "unit"))
	expect_identical(names(result$table), c("name", "importance", "standard_error", "features"))
	expect_setequal(result$table$name, names(X_imp))
	expect_setequal(result$table$name[1 : 2], c("a", "f"))
	expect_false(is.unsorted(-result$table$importance))
	expect_identical(result$table$importance[result$table$name == "const"], 0)
	expect_true(all(is.na(result$table$standard_error)))
	expect_equal(result$loss, mod$rmse_oob^2)
	expect_identical(result$unit, "mean squared error")
	expect_identical(YARF_importance(mod), result)
	expect_identical(with_cores(4, YARF_importance(mod)), result)
	expect_false(identical(YARF_importance(mod, seed = 3)$table$importance, result$table$importance))
	expect_output(print(result), "mean squared error.*importance.*a ")
	expect_error(YARF_importance(mod, type = "votes"), "permutation")
	expect_error(YARF_importance(mod, covariates = "zzz"), "zzz")
	expect_error(YARF_importance(mod, subsample_size = 10), "num_subsamples")
	expect_error(YARF_importance(mod, num_subsamples = 1), "two")
})

test_that("groups of variables, by name and by number, with standard errors", {
	mod = fit(X_imp, y_imp, num_trees = 50)
	result = YARF_importance(mod, covariates = list(both = c("a", "f"), 2, last = c(3, 4)))
	expect_setequal(result$table$name, c("both", "b", "last"))
	row = match("last", result$table$name)
	expect_identical(result$table$features[[row]], c("f", "const"))
	all = YARF_importance(mod)$table
	expect_identical(result$table$importance[row], all$importance[all$name == "f"]) #the constant adds nothing
	expect_identical(YARF_importance(mod, covariates = c("b", "f"))$table$importance, all$importance[match(c("f", "b"), all$name)])
	expect_gt(result$table$importance[1], max(all$importance))
	se = YARF_importance(mod, num_subsamples = 10, subsample_size = 50)
	expect_identical(se$table$importance, all$importance)
	expect_true(all(se$table$standard_error[1 : 2] > 0))
	expect_output(print(se), "standard_error")
	given = fit(X_imp, y_imp, bootstrap_indices = same_rows(20))
	expect_error(YARF_importance(given, num_subsamples = 10), "bootstrap_indices")
	expect_error(YARF_importance(given), "out of bag")
})

test_that("the importance is that of predictions for permuted data", {
	#slowly: every observation gets a new value of `a`, and is predicted by the trees for which it is out of bag
	w = rep(c(0.5, 2, 1), n / 3)
	for (y in list(y_imp, y_cls)){
		mod = fit(X_imp, y, weights = w, num_trees = 30)
		samples = mod$bootstrap_indices
		loss = function(data){
			votes = YARF:::cpp_forest_predict_all_trees(YARF:::forest_pointer(mod), YARF:::pre_process_new_data(data, mod), FALSE, 1L)
			losses = sapply(1 : n, function(i){
				of_row = votes[i, !vapply(samples, function(s) i %in% s, NA)]
				if (is.factor(y)){
					counts = table(factor(of_row, 1 : 3))
					modes = which(counts == max(counts))
					1 - (as.integer(y)[i] %in% modes) / length(modes)
				} else (mean(of_row) - y[i])^2
			})
			sum(w * losses) / sum(w)
		}
		usual = loss(X_imp)
		by_hand = replicate(40, loss(transform(X_imp, a = sample(a)))) - usual
		result = YARF_importance(mod, covariates = "a", num_permutations = 200)
		expect_equal(result$loss, usual)
		expect_lt(abs(result$table$importance - mean(by_hand)), 4 * sd(by_hand) / sqrt(40))
	}
	expect_identical(result$unit, "misclassification rate")
})

test_that("custom costs, aggregations and several numbers", {
	cost = js("function oobCost(y_hat, y) { return Math.abs((y_hat.length ? y_hat[0] : y_hat) - y); }")
	mod = fit(X_imp, y_imp, oob_cost_calculation_script = cost)
	result = YARF_importance(mod)
	expect_equal(result$loss, mod$y_oob_average_cost)
	expect_identical(result$unit, "average custom cost")
	two = suppressMessages(fit(X_imp, y_imp, node_assign_script = js("function assignYhatToNode(node) { return [node.y_mean(), 1]; }")))
	expect_error(YARF_importance(two), "oob_cost_calculation_script")
	zero = YARF_set_aggregation_method(fit(X_imp, y_imp), js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return 0; }"))
	expect_identical(YARF_importance(zero)$table$importance, rep(0, 4))
	expect_equal(YARF_importance(quiet(round_trip(mod, custom_functions = TRUE))), result)
	skip_if_no_compiler()
	same = fit(X_imp, y_imp, oob_cost_calculation_script = "double oobCost(double y_hat, double y) { return std::abs(y_hat - y); }")
	expect_identical(YARF_importance(same), result)
})
