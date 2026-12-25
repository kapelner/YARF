#no compiler is needed for any of these, except where it says so
mean_plus = js("function assignYhatToNode(node) { return node.y_mean() + 1; }")

test_that("js() marks code, reads files, and changes nothing twice", {
	expect_type(mean_plus, "character")
	expect_identical(js(mean_plus), mean_plus)
	file = tempfile(fileext = ".js")
	writeLines("function assignYhatToNode(node) { return node.y_mean() + 1; }", file)
	expect_identical(js(file), mean_plus)
	expect_error(js("no_such_file.js"), "no_such_file")
	expect_error(js(1))
})

test_that("custom functions in JavaScript are used, on several cores and in copies and files of the model", {
	usual = fit(X_reg, y_reg)
	mod = fit(X_reg, y_reg, node_assign_script = mean_plus)
	expect_equal(predict(mod, X_reg), predict(usual, X_reg) + 1)
	expect_equal(mod$y_oob, usual$y_oob + 1)
	expect_identical(with_cores(4, all_trees(fit(X_reg, y_reg, node_assign_script = mean_plus))), all_trees(mod))
	expect_equal(predict(quiet(yarf_duplicate(mod)), X_reg), predict(mod, X_reg))
	file = tempfile()
	quiet(YARF_export(mod, file))
	expect_error(YARF_import(file), "custom_functions = TRUE")
	expect_equal(predict(quiet(YARF_import(file, custom_functions = TRUE)), X_reg), predict(mod, X_reg))
})

test_that("shared JavaScript, and an aggregation that is set later", {
	mod = fit(X_reg, y_reg, node_assign_script = js("const assignYhatToNode = (node) => node.y_mean() + extra;"), shared_scripts = js("const extra = 2;"))
	expect_equal(predict(mod, X_reg), predict(fit(X_reg, y_reg), X_reg) + 2)
	mod = YARF_set_aggregation_method(mod, js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return Math.max(...y_hats); }"))
	expect_equal(predict(mod, X_reg), apply(YARF_predict_all_trees(mod, X_reg), 1, max))
})

test_that("errors of JavaScript say where they are", {
	expect_error(fit(X_reg, y_reg, node_assign_script = js("function other() {}")), "assignYhatToNode")
	expect_error(fit(X_reg, y_reg, node_assign_script = js("function assignYhatToNode(node) {\n return node.nothing(); }")), "node_assign_script:2")
	expect_error(fit(X_reg, y_reg, node_assign_script = "function assignYhatToNode(node){ return 1; }"), "js(", fixed = TRUE)
})

test_that("JavaScript and C++ can be in one model", {
	skip_if_no_compiler()
	cost = "double nodeCost(Node& node) { VectorXd y = node.node_ys(); double m = median(y), s = 0; for (double v : y) s += std::abs(v - m); return s; }" #a loop: sum() rounds in another order
	cost_js = js("function nodeCost(node) { const y = node.node_ys(), m = median(y); let s = 0; for (const v of y) s += Math.abs(v - m); return s; }")
	both = fit(X_miss, y_reg, node_assign_script = mean_plus, cost_single_node_calc_script = cost, num_trees = 5)
	only = fit(X_miss, y_reg, node_assign_script = mean_plus, cost_single_node_calc_script = cost_js, num_trees = 5)
	expect_equal(predict(both, X_miss), predict(only, X_miss))
})

test_that("many threads can run JavaScript and end", {
	#on Windows, R once crashed when they ended
	for (i in 1 : 10){
		mod = with_cores(4, fit(X_reg, y_reg, num_trees = 8, node_assign_script = mean_plus))
		y_hat = with_cores(4, predict(mod, X_reg))
	}
	expect_equal(y_hat, predict(mod, X_reg))
})
