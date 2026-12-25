round_trip = function(mod, ...){
	file = tempfile(fileext = ".yarf")
	expect_silent(YARF_export(mod, file))
	YARF_import(file, ...)
}
X_types = data.frame(num = X_miss$a, int = as.integer(X_reg$c), log = X_reg$b > 0.5, fac = factor(rep(c("u", "\u00e9", "w y"), n / 3)),
	ord = factor(rep(c("lo", "hi"), n / 2), levels = c("lo", "hi"), ordered = TRUE), chr = rep(c("p", "q", NA), n / 3), stringsAsFactors = FALSE)

test_that("an imported model is the exported one", {
	models = list(
		regression = fit(X_types, y_reg),
		classes = fit(X_miss, y_cls, mtry = 2),
		others = fit(X_reg, y_reg, other_indices = rep(list(1 : 10), 20), Xother = data.frame(w = y_reg, f = factor(X_reg$c)), seed = NULL)
	)
	for (name in names(models)){
		mod = models[[name]]
		back = round_trip(mod)
		same = setdiff(names(mod), c("forest", "t0", "serialize"))
		for (part in same) expect_identical(back[[part]], mod[[part]], info = paste(name, part))
		expect_identical(predict(back, mod$X), predict(mod, mod$X), info = name)
		columns = setdiff(names(tree_table(mod)), c("id", "parent", "left", "right"))
		for (t in 1 : 20) expect_identical(tree_table(back, t)[columns], tree_table(mod, t)[columns])
		expect_identical(YARF_all_oob_results_matrix(back), YARF_all_oob_results_matrix(mod))
	}
	#an imported model can be saved in R as well
	back = round_trip(models$classes)
	quiet(YARF_serialize(back))
	file = tempfile(); saveRDS(back, file)
	expect_identical(predict(readRDS(file), X_miss), predict(models$classes, X_miss))
})

test_that("a model file can be read in another session", {
	skip_on_cran()
	mod = fit(X_types, y_reg)
	file = tempfile(); result = tempfile(); script = tempfile(fileext = ".R")
	in_code = function(path) gsub("\\", "/", path, fixed = TRUE) #\ of Windows is an escape in a string
	YARF_export(mod, file)
	writeLines(sprintf("suppressMessages(library(YARF)); mod = YARF_import(\"%s\"); saveRDS(predict(mod, mod$X), \"%s\")", in_code(file), in_code(result)), script)
	expect_identical(system2(file.path(R.home("bin"), "Rscript"), script), 0L)
	expect_identical(readRDS(result), predict(mod, X_types))
})

test_that("code in a model file is compiled only if asked for", {
	skip_if_no_compiler()
	mod = fit(X_reg, y_reg, oob_cost_calculation_script = "double oobCost(double y_hat, double y) { return std::abs(y_hat - y) + offset(); }",
		shared_scripts = "double offset() { return 1; }")
	mod = YARF_set_aggregation_method(mod, "double aggregateYhatsIntoOneYhat(const VectorXd& y_hats, const Forest& yarf) { return median(y_hats); }")
	expect_error(round_trip(mod), "oob_cost_calculation_script.*aggregation_script.*custom_functions = TRUE")
	back = round_trip(mod, custom_functions = TRUE)
	expect_identical(predict(back, X_reg), predict(mod, X_reg))
	expect_identical(back$y_oob_costs, quiet(YARF_update_with_oob_results(mod, mod$oob_cost_calculation_script))$y_oob_costs)
	expect_identical(back$aggregation_script, mod$aggregation_script)
})

test_that("what is not a model file is an error", {
	file = tempfile()
	writeLines("something else", file)
	expect_error(YARF_import(file), "not a YARF model file")
	expect_error(YARF_import(tempfile()), "no file")
	building = fit(X_reg, y_reg, num_trees = 100000, bootstrap_indices = rep(list(1 : n), 100000), wait = FALSE)
	expect_error(YARF_export(building, file), "being built")
	expect_identical(readLines(file), "something else")
	quiet(YARF_stop(building))
})
