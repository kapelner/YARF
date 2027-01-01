# predict(interval = "oob") against rfinterval: the coverage and width of intervals of level 90% for new observations. The data are those of ../oob_intervals with 500 observations.
LEVEL = 0.9
judge = function(time, d, lwr, upr) fitted_by(time, judge_intervals(d$y_test, lwr, upr, LEVEL))
of_yarf = function(d, rep){
	time = timed(predict(YARF(d$X, d$y, seed = rep, verbose = FALSE), d$X_test, interval = "oob", level = LEVEL))
	judge(time, d, time$result[, "lwr"], time$result[, "upr"])
}
of_rfinterval = function(d, rep, ...){
	# it takes no list of ranger that is empty, and grows the forest from the seed of R
	time = timed(rfinterval(y ~ ., train_data = cbind(d$X, y = d$y), test_data = cbind(d$X_test, y = d$y_test), method = "oob", alpha = 1 - LEVEL, ...)$oob_interval)
	stopifnot(nrow(time$result) == length(d$y_test))
	judge(time, d, time$result[, 1], time$result[, 2])
}
comparison = list(
	title = "`predict(interval = \"oob\")` and rfinterval", reps = 30, limit = 600, level = LEVEL,
	data = c(
		lapply(stats::setNames(nm = c("Friedman", "Friedman, noisy", "Friedman, 20% missing", "linear, 50 features", "automobile", "triazine", "red wine")), from_data_sets),
		list(
			"same noise" = with_noise(function(X) rnorm(nrow(X), sd = 3)),
			"two sizes of noise" = with_noise(function(X) rnorm(nrow(X), sd = ifelse(X[, 6] < 0.5, 1, 5))),
			"skewed noise" = with_noise(function(X) 3 * (stats::rexp(nrow(X)) - 1)),
			"heavy tails" = with_noise(function(X) 2 * stats::rt(nrow(X), 3))
		)
	),
	# what is compared there is how the forests of YARF and ranger treat missing values, not the intervals
	aside = "Friedman, 20% missing",
	methods = list(
		"YARF" = list(package = "YARF", fit = of_yarf),
		"rfinterval" = list(package = "rfinterval", fit = function(d, rep) of_rfinterval(d, rep, params_ranger = list(num.threads = 1, seed = rep))),
		# quantiles of the errors with their signs, and a third of the features in each split
		"rfinterval, settings of YARF" = list(package = "rfinterval", fit = function(d, rep) of_rfinterval(d, rep, symmetry = FALSE, params_ranger = list(num.threads = 1, seed = rep, mtry = usual_mtry(d$X, d$y))))
	),
	pairs = list(c("YARF", "rfinterval"), c("YARF", "rfinterval, settings of YARF")),
	measures = list(
		coverage = list(label = "coverage, %", better = "level", scale = "points"),
		width = list(label = "width", better = "neither", scale = "percent"),
		interval_score = list(label = "interval score", better = "lower", scale = "percent")
	)
)
