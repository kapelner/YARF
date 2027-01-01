data = data.frame(X_miss, f = factor(c("u", "v", "w"))[1 + X_reg$c %% 3], s = rep(c("p", "q"), 75), y = y_reg)
data$`odd name` = rev(data$b)
features = function(...) data[c(...)]
same_trees = function(a, b) expect_identical(all_trees(a), all_trees(b))

test_that("a formula gives the same forest as its columns", {
	all = setdiff(names(data), "y")
	mod = fit(y ~ ., data = data)
	expected = fit(features(all), data$y)
	same_trees(mod, expected)
	expect_identical(mod$y_oob, expected$y_oob)
	expect_identical(mod$X, expected$X)
	same_trees(fit(y ~ ., data), expected)
	same_trees(fit(y ~ . - f - s - `odd name`, data = data), fit(features("a", "b", "c"), data$y))
	same_trees(fit(y ~ `odd name` + a - 1, data = data), fit(features("odd name", "a"), data$y))
	data$class = y_cls
	same_trees(fit(class ~ a + s, data = data), fit(features("a", "s"), y_cls))
	same_trees(quiet(YARFBAG(y ~ a + b, data = data, num_trees = 3, seed = 1, verbose = FALSE)), quiet(YARFBAG(features("a", "b"), data$y, num_trees = 3, seed = 1, verbose = FALSE)))
	expected = quiet(YARFCART(features("a", "b"), data$y, seed = 1, verbose = FALSE))
	same_trees(quiet(YARFCART(y ~ a + b, data = data, seed = 1, verbose = FALSE)), expected)
	same_trees(quiet(YARFCART(y ~ a + b, data, seed = 1, verbose = FALSE)), expected)
	expect_equal(nrow(mod$X), n) #rows with missing values stay
	same_trees(fit(y ~ a + b, data = data, weights = rep(1 : 3, 50), clusters = data$s), fit(features("a", "b"), data$y, weights = rep(1 : 3, 50), clusters = data$s))
})

test_that("both sides can transform columns, and new data are transformed in the same way", {
	positive = data
	positive$y = exp(data$y)
	by_hand = data.frame(`log(b + 1)` = log(data$b + 1), `I(a * c)` = data$a * data$c, f = data$f, check.names = FALSE)
	mod = fit(log(y) ~ log(b + 1) + I(a * c) + f, data = positive)
	expected = fit(by_hand, log(positive$y))
	same_trees(mod, expected)
	new = 20 : 60
	expect_identical(predict(mod, positive[new, ]), predict(expected, by_hand[new, ]))
	expect_no_warning(predict(mod, positive[new, ])) #none about the columns that the formula does not use
	#without the response, in another order, and one row, whose factor has one level
	expect_identical(predict(mod, positive[7, c("f", "c", "b", "a")]), predict(expected, by_hand[7, ]))
	expect_identical(YARF_predict_all_trees(mod, positive[new, ]), YARF_predict_all_trees(expected, by_hand[new, ]))
	expect_identical(prediction_nodes(mod, positive[3, ])[[1]][[1]]$id, prediction_nodes(expected, by_hand[3, ])[[1]][[1]]$id)
	expect_identical(compute_raw_proximity_info(mod, positive[1 : 3, ], positive[4 : 5, ], verbose = FALSE)[[1]][[2]][[4]]$same_node, compute_raw_proximity_info(expected, by_hand[1 : 3, ], by_hand[4 : 5, ], verbose = FALSE)[[1]][[2]][[4]]$same_node)
	#the features themselves, as in the model, are new data too
	expect_identical(predict(mod, mod$X), predict(expected, by_hand))
	expect_error(predict(mod, positive["a"]), "do not have: b, c, f")
	#log(y) ~ . must not have y among the features
	expect_false("y" %in% names(fit(log(y) ~ ., data = positive)$X))
	#a factor that the formula makes
	made = fit(y ~ factor(c) + b, data = data)
	expect_equal(names(made$X), c("factor(c)", "b"))
	expect_identical(predict(made, data[5, ]), predict(made, data)[5])
	k = 2
	expect_equal(fit(y ~ I(b * k), data = data)$X[[1]], 2 * data$b)
})

test_that("poly() and scale() remember the training data", {
	mod = fit(y ~ poly(b, 2) + scale(c), data = data.frame(b = X_reg$b, c = X_reg$c, y = y_reg))
	expect_equal(names(mod$X), c("poly(b, 2).1", "poly(b, 2).2", "scale(c)"))
	new = X_reg[1 : 3, ]
	expect_equal(predict(mod, new), predict(mod, X_reg)[1 : 3])
	expect_equal(unname(as.matrix(YARF:::features_from_formula(new, mod))), unname(as.matrix(mod$X[1 : 3, ])))
})

test_that("copies, files, tuning and tests of variables work with formulas", {
	mod = fit(y ~ log(b + 1) + a + f + poly(c, 2), data = data.frame(X_reg, f = data$f, y = y_reg), num_trees = 5)
	new = data.frame(X_reg, f = data$f)[1 : 20, ]
	copy = quiet(yarf_duplicate(mod))
	same_trees(copy, mod)
	expect_identical(predict(copy, new), predict(mod, new))
	quiet(cov_importance_test(mod, "log(b + 1)", 2, plot = FALSE))
	file = tempfile(fileext = ".yarf")
	YARF_export(mod, file)
	expect_error(YARF_import(file), "log(b + 1), poly(c, 2)", fixed = TRUE)
	again = YARF_import(file, custom_functions = TRUE)
	expect_identical(predict(again, new), predict(mod, new))
	expect_equal(deparse(again$formula), deparse(mod$formula))
	expect_match(utils::URLdecode(YARF:::formula_to_options(mod)$formula_calls[4]), "0x1.", fixed = TRUE) #exact
	expect_identical(YARF:::formula_to_options(again), YARF:::formula_to_options(mod))
	#without transformations there is no code in the file
	plain = data.frame(1 : 3, a = 3 : 1)[rep(1 : 3, 50), ]
	names(plain)[1] = "100%, \u00e9 `x`"
	plain$y = y_reg
	mod = fit(y ~ ., data = plain, num_trees = 3)
	YARF_export(mod, file)
	expect_identical(predict(YARF_import(file), plain), predict(mod, plain))
	quiet(YARF_serialize(mod))
	saveRDS(mod, file)
	expect_identical(predict(readRDS(file), plain), predict(mod, plain))
	tuned = quiet(YARF_tune(y ~ a + b, data = data, num_trees = 50, mtry = 1 : 2, tune = "mtry", seed = 1, verbose = FALSE))
	expect_identical(tuned$results, quiet(YARF_tune(features("a", "b"), data$y, num_trees = 50, mtry = 1 : 2, tune = "mtry", seed = 1, verbose = FALSE))$results)
	expect_identical(predict(tuned$model, data[1 : 3, ]), predict(tuned$model, features("a", "b")[1 : 3, ]))
})

test_that("a file cannot run code through its formula", {
	mod = fit(y ~ I(a + 1), data = data, num_trees = 1)
	mod$formula_predictors$calls = list(quote(stop("this was run")))
	file = tempfile()
	YARF_export(mod, file)
	expect_error(YARF_import(file), "would run this code")
	expect_error(quiet(YARF_import(file, custom_functions = TRUE)), NA) #reading does not run it either
})

test_that("formulas that a forest cannot use are errors", {
	expect_error(fit(y ~ a * b, data = data), "interaction a:b")
	expect_error(fit(y ~ (a + b)^2, data = data), "interaction")
	expect_error(fit(y ~ a + offset(b), data = data), "offset")
	expect_error(fit(~ a, data = data), "response")
	expect_error(fit(y ~ 1, data = data), "no features")
	expect_error(fit(y ~ a + nothing, data = data), "not in 'data': nothing")
	expect_error(fit(y ~ a), "needs 'data'")
	expect_error(fit(y ~ a, y_reg, data = data), "cannot be given")
	expect_error(fit(X_reg, y_reg, data = data), "is for a formula")
	expect_error(fit(cbind(a, b) ~ c, data = data), "one column")
	expect_error(fit(y ~ I(1 : 3), data = data))
	expect_error(fit(s ~ a, data = data), "numeric for a regression or a factor")
	missing = data
	missing$y[3] = NA
	expect_error(fit(y ~ a, data = missing), "missing data in your response")
})
