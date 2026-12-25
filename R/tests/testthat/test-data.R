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

test_that("saved models with characters predict the same where letters are sorted otherwise", {
	skip_on_cran()
	old = Sys.getlocale("LC_COLLATE")
	on.exit(Sys.setlocale("LC_COLLATE", old))
	skip_if(suppressWarnings(Sys.setlocale("LC_COLLATE", "en_US.UTF-8")) == "" || !identical(sort(c("a", "B")), c("a", "B")), "no locale that sorts a before B")
	X = data.frame(s = rep(c("a", "B", "c"), n / 3), x = X_reg$b, stringsAsFactors = FALSE)
	mod = fit(X, unname(c(a = 10, B = 20, c = 30)[X$s]) + X$x, serialize = TRUE)
	rds = tempfile(); file = tempfile()
	saveRDS(mod, rds)
	Sys.setlocale("LC_COLLATE", "C")
	expect_identical(sort(c("a", "B")), c("B", "a"))
	expect_identical(predict(readRDS(rds), X), predict(mod, X))
	expect_equal(predict(mod, X), unname(c(a = 10, B = 20, c = 30)[X$s]) + X$x, tolerance = 0.2)
	YARF_export(mod, file) #here the letters are sorted otherwise already
	back = YARF_import(file)
	expect_identical(predict(back, X), predict(mod, X))
	expect_identical(back$rmse_oob, mod$rmse_oob)
})

test_that("a level that means missing is a missing value in new data too", {
	f = factor(rep(c("u", "v", NA), n / 3))
	y = ifelse(is.na(f), 30, ifelse(f == "u", 10, 20))
	mod = fit(data.frame(f = f), y)
	expected = predict(mod, data.frame(f = f))
	expect_equal(expected, y, tolerance = 0.2)
	expect_silent(from_level <- predict(fit(data.frame(f = addNA(f)), y), data.frame(f = addNA(f))))
	expect_identical(from_level, expected)
})
