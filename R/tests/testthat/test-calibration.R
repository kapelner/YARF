set.seed(5)
n_two = 400
X_two = data.frame(a = rnorm(n_two), b = rnorm(n_two), f = factor(sample(c("u", "v", "w"), n_two, TRUE)))
p_two = plogis(1.5 * X_two$a - X_two$b + (X_two$f == "v"))
y_two = factor(ifelse(runif(n_two) < p_two, "yes", "no"))
y_three = factor(ifelse(p_two < 0.3, "low", ifelse(runif(n_two) < 0.5, "mid", "high")))
prob = function(mod, X = X_two) predict(mod, X, type = "prob")
log_score = function(p, y) mean(-log(pmax(p[cbind(seq_along(y), as.integer(y))], 2^-52)))

test_that("the curves are fitted to the out-of-bag probabilities and used for predictions", {
	plain = fit(X_two, y_two, num_trees = 60)
	raw = YARF_update_with_oob_results(plain, probabilities = TRUE)$prob_oob[, "yes"]
	logistic = suppressWarnings(YARF_calibrate(plain))
	goals = ifelse(y_two == "yes", (sum(y_two == "yes") + 1) / (sum(y_two == "yes") + 2), 1 / (sum(y_two == "no") + 2))
	reference = suppressWarnings(glm(goals ~ raw, family = binomial, control = list(epsilon = 1e-14)))
	expect_equal(logistic$calibration$curves[[1]], unname(coef(reference)), tolerance = 1e-6)
	p = prob(plain)[, "yes"]
	expect_equal(prob(logistic)[, "yes"], unname(plogis(coef(reference)[1] + coef(reference)[2] * p)), tolerance = 1e-6)
	expect_equal(rowSums(prob(logistic)), rep(1, n_two))
	expect_warning({isotonic = YARF_calibrate(plain, "isotonic")}, "did not make")
	#isoreg() orders ties by y, so they get their mean first
	reference = isoreg(sort(unique(raw)), tapply(y_two == "yes", raw, mean))
	if (!anyDuplicated(raw)) expect_equal(approx(sort(raw), reference$yf, p, rule = 2)$y, prob(isotonic)[, "yes"])
	#the model that was given, and the classes, stay as they are
	expect_null(plain$calibration)
	expect_identical(predict(logistic, X_two), predict(plain, X_two))
	expect_identical(prob(YARF_calibrate(logistic, "none")), prob(plain))
	expect_error(YARF_calibrate(fit(X_reg, y_reg), "logistic"), "classification")
	expect_error(YARF_calibrate(plain, "line"), "regression")
	expect_error(YARF_calibrate(plain, "platt"), "method")
})

test_that("the out-of-bag scores come from curves that did not see the observations", {
	weights = rep(c(1, 2), n_two / 2)
	clusters = rep(1 : (n_two / 4), each = 4)
	mod = suppressWarnings(YARF_calibrate(fit(X_two, y_three, num_trees = 60, weights = weights, clusters = clusters, class_weights = "balanced"), "isotonic"))
	plain = YARF_update_with_oob_results(YARF_calibrate(mod, "none"), probabilities = TRUE)
	expect_equal(mod$calibration$scores$log_score, c(plain$log_score_oob, mod$log_score_oob))
	expect_equal(mod$calibration$scores$brier_score, c(plain$brier_score_oob, mod$brier_score_oob))
	hits = outer(as.integer(y_three), 1 : 3, "==")
	expect_equal(mod$brier_score_oob, weighted.mean(rowSums((mod$prob_oob - hits)^2), weights))
	#those of the curves for new data are too good
	seen = local({ #the curves that new data get
		p = sapply(1 : 3, function(k) stats::approx(mod$calibration$curves[[k]][seq_len(length(mod$calibration$curves[[k]]) / 2)], tail(mod$calibration$curves[[k]], length(mod$calibration$curves[[k]]) / 2), plain$prob_oob[, k], rule = 2, ties = "ordered")$y)
		p / rowSums(p)
	})
	expect_lt(weighted.mean(rowSums((seen - hits)^2), weights), mod$brier_score_oob)
	some = YARF_update_with_oob_results(mod, indices = 1 : 50, probabilities = TRUE)
	expect_equal(some$prob_oob, mod$prob_oob[1 : 50, ])
	expect_output(print(mod), "did not see")
	expect_identical(suppressWarnings(with_cores(3, YARF_calibrate(fit(X_two, y_two, num_trees = 60)))$calibration), suppressWarnings(YARF_calibrate(fit(X_two, y_two, num_trees = 60))$calibration))
})

test_that("a corrected model can be saved, copied, extended, merged and pruned", {
	for (method in c("logistic", "isotonic")){
		calibrate = function(mod) suppressWarnings(YARF_calibrate(mod, method))
		mod = calibrate(fit(X_two, y_three, num_trees = 40))
		back = round_trip(mod)
		expect_identical(prob(back), prob(mod))
		expect_equal(back$calibration, mod$calibration)
		expect_identical(back$prob_oob, mod$prob_oob)
		file = tempfile()
		YARF_serialize(mod)
		saveRDS(mod, file)
		expect_identical(prob(readRDS(file)), prob(mod))
		expect_identical(prob(quiet(yarf_duplicate(mod))), prob(mod))
		longer = quiet(YARF_add_trees(mod, 20))
		expect_equal(prob(longer), prob(calibrate(fit(X_two, y_three, num_trees = 60))))
		merged = quiet(YARF_merge(mod, calibrate(fit(X_two, y_three, num_trees = 40, seed = 2))))
		expect_false(identical(merged$calibration$curves, mod$calibration$curves))
		expect_identical(prob(calibrate(merged)), prob(merged))
	}
	expect_error(YARF_merge(mod, fit(X_two, y_three, num_trees = 40, seed = 2)), "YARF_calibrate")
	pruned = prune_YARF_model(mod, js("function pruneIf(node) { return node.depth > 3; }"))
	expect_error(prob(mod), "pruned")
	expect_equal(rowSums(prob(pruned)), rep(1, n_two))
	expect_error(suppressWarnings(YARF_calibrate(mod)), NA)
})

test_that("what does not correct says so, and the plots use the correction", {
	mod = suppressWarnings(YARF_calibrate(fit(X_two, y_two, num_trees = 60)))
	expect_warning(predict(mod, X_two[1 : 3, ], type = "shap"), "before their correction")
	expect_warning(predict_if(mod, X_two[1 : 3, ], js("function predictIf(node) { return true; }"), type = "prob"), "not corrected")
	cells = drawn_by(plot_boundaries(mod, c("a", "b"), num_cells = 5))$data
	new_data = data.frame(a = cells$x, b = cells$y, f = factor(names(which.max(table(X_two$f))), levels(X_two$f)))
	expect_equal(cells$shade, pmax(0, 2 * prob(mod, new_data)[cbind(1 : 25, cells$class)] - 1))
	points = drawn_by(plot_calibration(mod, num_points = 8))$data
	expect_equal(nrow(points), 16)
	raw = YARF_calibrate(mod, "none")$prob_oob[, "yes"]
	expect_equal(points$x[1], mean(sort(raw)[1 : 50]), tolerance = 0.01)
	expect_equal(sum(points$y[points$when == "corrected"] * points$count[points$when == "corrected"]), sum(y_two == "yes"))
	expect_equal(nlevels(drawn_by(plot_calibration(fit(X_two, y_three)))$data$panel), 3)
})

test_that("a corrected model that was pruned can be saved", {
	mod = suppressWarnings(YARF_calibrate(fit(X_two, y_two, num_trees = 40, serialize = TRUE)))
	pruned = prune_YARF_model(mod, js("function pruneIf(node) { return node.depth > 3; }"))
	file = tempfile(fileext = ".rds")
	saveRDS(pruned, file)
	expect_identical(prob(readRDS(file)), prob(pruned))
	expect_identical(prob(round_trip(pruned, custom_functions = TRUE)), prob(pruned))
})
