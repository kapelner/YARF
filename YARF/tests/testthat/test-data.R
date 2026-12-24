test_that("new data may have other types for the same categories", {
	X = data.frame(a = rnorm(n), f = factor(sample(c("1", "2", "3"), n, TRUE)), s = sample(c("p", "q"), n, TRUE), stringsAsFactors = FALSE)
	mod = fit(X, X$a + (X$f == "2"), bootstrap_indices = rep(list(1 : n), 20))
	new = X[1 : 9, ]
	expected = predict(mod, new)
	new$f = as.numeric(as.character(new$f))
	new$s = factor(new$s, levels = c("q", "p"))
	expect_identical(predict(mod, new), expected)
	#a column with nothing but NA, which is logical
	new$f = NA
	as_factor = X[1 : 9, ]
	as_factor$f[] = NA
	expect_identical(predict(mod, new), predict(mod, as_factor))
	new$f = "9"
	expect_warning(predict(mod, new), "f_9")
	expect_error(YARF_predict_all_trees(mod, X[, 1 : 2]), "\"s\"")
	new = X[1 : 9, ]
	new$a = "text"
	expect_error(predict(mod, new), "\"a\" is categorical in the new data")
})
