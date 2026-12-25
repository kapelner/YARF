direction = function(result) sprintf("int missingDirection(Node& node, int j, double split_value) { return %s; }", result)
sides = function(mod) unlist(lapply(all_trees(mod), function(tab) tab$send_missing_data_right[!tab$is_leaf & !tab$split_on_missing]))

test_that("a script decides where missing values go", {
	skip_if_no_compiler()
	for (X in list(X_reg, X_miss)){
		for (y in list(y_reg, y_cls)){
			right = fit(X, y, missing_direction_script = direction(1))
			expect_true(length(sides(right)) > 50 && all(sides(right)))
			left = fit(X, y, missing_direction_script = direction(-1))
			expect_true(length(sides(left)) > 50 && !any(sides(left)))
		}
	}
	#the observations are where the rule says
	M = right$model_matrix_training_data
	for (mod in list(left, right)) for_nodes(mod, leaves = FALSE, trees = 1 : 3, function(node, idx, t){
		if (node$split_on_missing) return()
		x = M[idx, node$split_attribute]
		goes_left = if (node$send_missing_data_right) !is.na(x) & x <= node$split_value else is.na(x) | x <= node$split_value
		expect_setequal(node_rows(mod, t, node$left), idx[goes_left])
	})
	#the split on missingness is still there
	X = data.frame(x = rep(c(1, NA), n / 2))
	mod = fit(X, ifelse(is.na(X$x), 5, 0), missing_direction_script = direction(-1), bootstrap_indices = same_rows(20))
	expect_identical(predict(mod, X), ifelse(is.na(X$x), 5, 0))
	expect_identical(quiet(yarf_duplicate(mod))$missing_direction_script, mod$missing_direction_script)
})

test_that("0 is the usual behavior", {
	skip_if_no_compiler()
	for (X in list(X_reg, X_miss)){
		usual = fit(X, y_reg, cost_single_node_calc_script = sse_cost, choose_split_script = first_lowest)
		zero = fit(X, y_reg, cost_single_node_calc_script = sse_cost, choose_split_script = first_lowest, missing_direction_script = direction(0))
		expect_identical(all_trees(zero), all_trees(usual))
		#with the default costs and choice, up to splits with the same cost
		default = fit(X, y_reg)
		zero = fit(X, y_reg, missing_direction_script = direction(0))
		expect_equal(all_trees(zero), all_trees(default))
		default = fit(X, y_cls)
		zero = fit(X, y_cls, missing_direction_script = direction(0))
		expect_equal(all_trees(zero), all_trees(default))
	}
	expect_error(fit(X_miss, y_reg, missing_direction_script = direction(7)), "missing_direction_script")
	expect_error(fit(X_reg, y_reg, missing_direction_script = direction(7)), "missing_direction_script")
})

test_that("CONDITIONAL_ON_QUANTILE sends missing values left as often as observations go left", {
	X = data.frame(x = 1 : 100)
	y = as.numeric(X$x > 75)
	share_left = function(...){
		mod = fit(X, y, num_trees = 2000, nodesize = 99, bootstrap_indices = rep(list(1 : 100), 2000), calculate_oob_error = FALSE, ...)
		mean(sapply(all_trees(mod), function(tab) !tab$send_missing_data_right[1]))
	}
	expect_equal(share_left(no_missing_data_split_rule = "CONDITIONAL_ON_QUANTILE"), 0.75, tolerance = 0.03 / 0.75)
	expect_equal(share_left(no_missing_data_split_rule = "RANDOM"), 0.5, tolerance = 0.04 / 0.5)
	#a split with missing values in the node is chosen for them, whatever the rule
	mod = fit(X_miss, y_reg, bootstrap_indices = same_rows(20))
	quantile = fit(X_miss, y_reg, bootstrap_indices = same_rows(20), no_missing_data_split_rule = "CONDITIONAL_ON_QUANTILE")
	at_root = function(mod) do.call(rbind, lapply(all_trees(mod), function(tab) tab[1, c("split_attribute", "split_value", "split_on_missing")]))
	expect_identical(at_root(quantile), at_root(mod))
	#also with custom functions, for models that are fitted again and after a file
	skip_if_no_compiler()
	expect_equal(share_left(no_missing_data_split_rule = "CONDITIONAL_ON_QUANTILE", cost_single_node_calc_script = sse_cost), 0.75, tolerance = 0.05)
	expect_equal(share_left(no_missing_data_split_rule = "CONDITIONAL_ON_QUANTILE", missing_direction_script = direction(0)), 0.75, tolerance = 0.05)
	expect_equal(share_left(no_missing_data_split_rule = "CONDITIONAL_ON_QUANTILE", missing_direction_script = direction(1)), 0)
	file = tempfile()
	YARF_export(quantile, file)
	back = YARF_import(file)
	expect_identical(back$no_missing_data_split_rule, "CONDITIONAL_ON_QUANTILE")
	expect_identical(all_trees(quiet(yarf_duplicate(back))), all_trees(quantile))
})
