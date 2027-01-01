# What the comparisons share: how a fit is timed, and data. To be sourced, with `benchmarking` set to the folder above this one.
source(file.path(benchmarking, "data_sets.R"))

# The result of an expression, its processor time and the time that passed, in seconds. All have one thread, so both are the same on a computer with nothing else to do; the processor time does not count the waiting for others
timed = function(expr){
	gc()
	utils::capture.output(time <- system.time(result <- suppressMessages(suppressWarnings(expr))))
	list(result = result, seconds = time[["user.self"]] + time[["sys.self"]], elapsed = time[["elapsed"]])
}
# what a method returns. measures: named numbers, NA where one does not apply. details: a data frame for the parts of the report that need more, or NULL
fitted_by = function(time, measures, details = NULL) list(measures = measures, seconds = time$seconds, elapsed = time$elapsed, details = details)

rmse = function(y, y_hat) sqrt(mean((y - y_hat)^2))
normal_features = function(n, p) as.data.frame(matrix(stats::rnorm(n * p), n))
uniform_features = function(n, p) as.data.frame(matrix(stats::runif(n * p), n))
friedman_mean = function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
# a data set of ../data_sets.R
from_data_sets = function(name) function() draw(name)
names_of = function(X, at) names(X)[at]
# the default mtry of YARF, randomForest and RRF
usual_mtry = function(X, y) if (is.factor(y)) max(1, floor(sqrt(ncol(X)))) else max(1, floor(ncol(X) / 3))

# the coverage of intervals, their width, and the interval score: the width plus 2 / alpha times the distance of the responses outside (lower is better)
judge_intervals = function(y, lwr, upr, level) c(coverage = mean(lwr <= y & y <= upr), width = mean(upr - lwr), interval_score = mean(upr - lwr + 2 / (1 - level) * (pmax(lwr - y, 0) + pmax(y - upr, 0))))
# responses with a mean and noise, with 500 observations for training and 5000 for the test, as in ../conformal and ../oob_intervals
with_noise = function(noise, n = 500, n_test = 5000, mean_of = friedman_mean) function(){
	X = uniform_features(n + n_test, 10)
	y = mean_of(X) + noise(X)
	train = seq_len(n)
	list(X = X[train, ], y = y[train], X_test = X[-train, ], y_test = y[-train])
}
