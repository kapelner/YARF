# Intervals, biases and squared errors from the out-of-bag errors of similar observations, predict(interval = "local") and predict(type = "local_error"), against the other ways that YARF has:
#   1. Are the intervals of level 0.9 better than those of the other three methods?
#   2. Are predictions better if the bias is taken out?
#   3. Does the mean squared error of a row say more than that of the whole forest?
#
#   Rscript compare.R --reps 20 --cores 3 --out intervals.csv --predictions predictions.csv [--data "Friedman;automobile"] [--shard 1/4]
#
# Each fit has one thread and a process of its own, in which nothing else was fitted before, so that its memory can be measured. --cores of them run at the same time. Linux or macOS; the memory is NA on
# macOS. All intervals are from the same forest, and the data, seeds and columns are those of ../oob_intervals. summarize.R makes the report. The design was fixed before any result was seen.
suppressPackageStartupMessages(library(YARF))

args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
reps = as.integer(arg("reps", 20))
cores = as.integer(arg("cores", 3))
out = arg("out", "intervals.csv")
out_predictions = arg("predictions", "predictions.csv")
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
benchmarking = file.path(here, "..")
source(file.path(benchmarking, "data_sets.R"))

LEVEL = 0.9
# The ways to make the intervals. Each gives a matrix with the columns fit, lwr and upr
methods = list(
	local = function(mod, X) predict(mod, X, interval = "local", level = LEVEL),
	oob = function(mod, X) predict(mod, X, interval = "oob", level = LEVEL),
	quantiles = function(mod, X){
		ends = predict(mod, X, type = "quantiles", quantiles = c(1 - LEVEL, 1 + LEVEL) / 2)
		cbind(fit = NA, lwr = ends[, 1], upr = ends[, 2])
	},
	conformal = function(mod, X) predict(mod, X, interval = "conformal", level = LEVEL),
	# the common baseline of the benchmarks of intervals: without predict(interval = ), and with the default quantiles of R
	baseline = function(mod, X){
		fit = predict(mod, X)
		ends = stats::quantile(mod$residuals, c(1 - LEVEL, 1 + LEVEL) / 2, names = FALSE, na.rm = TRUE)
		cbind(fit = fit, lwr = fit + ends[1], upr = fit + ends[2])
	}
)

# Simulations with known mean and noise: functions that draw n observations, with the region of each. 10 features. The first five are those of ../oob_intervals, where the noise depends on x_6 at most and the
# mean, that of the Friedman function, does not. So the splits, which look for the mean, need not tell where the noise is large
friedman_mean = function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
halves = function(j) function(X) ifelse(X[, j] < 0.5, "low", "high")
simulation = function(noise, region = halves(6), mean_of = friedman_mean) function(n){
	X = as.data.frame(matrix(runif(n * 10), n))
	list(X = X, y = mean_of(X) + noise(X), region = region(X), mean = mean_of(X))
}
known = list(
	"same noise" = simulation(function(X) rnorm(nrow(X), sd = 3)), # should not help
	"two sizes of noise" = simulation(function(X) rnorm(nrow(X), sd = ifelse(X[, 6] < 0.5, 1, 5))),
	"growing noise" = simulation(function(X) rnorm(nrow(X), sd = 6 * X[, 6])),
	"skewed noise" = simulation(function(X) 3 * (stats::rexp(nrow(X)) - 1)),
	"heavy tails" = simulation(function(X) 2 * stats::rt(nrow(X), 3)),
	"noise with the mean" = simulation(function(X) rnorm(nrow(X), sd = ifelse(X[, 4] < 0.5, 1, 5)), halves(4)), # x_4 also moves the mean
	"step" = simulation(function(X) rnorm(nrow(X)), halves(1), function(X) 10 * (X[, 1] > 0.5)), # of the paper, where its correction of the bias helps most
	"pure noise" = simulation(function(X) rnorm(nrow(X)), halves(1), function(X) rep(0, nrow(X))) # should not help either
)

# --- what is fitted ---
# design: "common" for the data sets that the benchmarks of all intervals have, "known" for the simulations with known noise, "grid" for these with other sizes of the data and of the nodes
regressions = c("Friedman", "Friedman, noisy", "Friedman, 20% missing", "linear, 50 features", "automobile", "triazine", "red wine")
grid = expand.grid(data = c("same noise", "two sizes of noise", "noise with the mean"), n = c(100, 500, 2000), nodesize = c(5, 20), stringsAsFactors = FALSE)
configurations = rbind(
	data.frame(design = "common", data = regressions, n = NA, nodesize = NA),
	data.frame(design = "known", data = names(known), n = 500, nodesize = NA),
	data.frame(design = "grid", grid)
)

# from the system, in MB: VmRSS is the memory in use and VmHWM its peak
status_mb = function(field){
	if (!file.exists("/proc/self/status")) return(NA_real_)
	line = grep(paste0("^", field, ":"), readLines("/proc/self/status"), value = TRUE)
	as.numeric(gsub("[^0-9]", "", line)) / 1024
}
# the result of f(), its seconds and the peak of the memory on top of `before`
measured = function(f, before){
	gc()
	if (file.exists("/proc/self/clear_refs")) try(cat("5", file = "/proc/self/clear_refs"), silent = TRUE) # the peak starts anew from here
	utils::capture.output(seconds <- system.time(result <- f())[["elapsed"]])
	list(result = result, seconds = seconds, mb = status_mb("VmHWM") - before)
}

fit_once = function(configuration, rep){
	name = configuration$data
	if (configuration$design == "common"){
		set.seed(1e6 + 1000 * rep + number_of_data(name)) # the same data as in ../settings
		data = draw(name)
	} else {
		# the same test data for all sizes of the nodes
		set.seed(1e6 + 1000 * rep + 600 + 10 * match(name, names(known)) + match(configuration$n, c(100, 500, 2000)))
		train = known[[name]](configuration$n)
		test = known[[name]](5000)
		data = list(X = train$X, y = train$y, X_test = test$X, y_test = test$y, region = test$region, mean = test$mean)
	}
	before = status_mb("VmRSS")
	arguments = list(X = data$X, y = data$y, seed = rep, verbose = FALSE)
	if (!is.na(configuration$nodesize)) arguments$nodesize = configuration$nodesize
	fit = measured(function() do.call(YARF, arguments), before)
	y = data$y_test
	share = function(x, of = TRUE) if (any(of, na.rm = TRUE)) mean(x[of], na.rm = TRUE) else NA_real_
	columns = data.frame(design = configuration$design, n = length(data$y), nodesize = configuration$nodesize)
	in_grid = configuration$design == "grid" # to save time, only what the report compares there
	intervals = do.call(rbind, lapply(if (in_grid) c("local", "oob", "quantiles") else names(methods), function(method){
		# with 100 observations, few errors are similar: the warnings are expected
		made = measured(function() suppressWarnings(methods[[method]](fit$result, data$X_test)), before)
		lwr = made$result[, "lwr"]
		upr = made$result[, "upr"]
		inside = lwr <= y & y <= upr
		data.frame(data = name, repetition = rep, method = method, level = LEVEL, coverage = mean(inside), width = mean(upr - lwr),
			interval_score = mean(upr - lwr + 2 / (1 - LEVEL) * (pmax(lwr - y, 0) + pmax(y - upr, 0))), seconds = fit$seconds + made$seconds, memory_mb = max(fit$mb, made$mb),
			columns, coverage_low = share(inside, data$region == "low"), coverage_high = share(inside, data$region == "high"), interval_seconds = made$seconds,
			version = as.character(utils::packageVersion("YARF")))
	}))
	# the prediction, without its bias, and by the second forest of YARF_boost_once(), with which the paper compares its correction
	sizes = suppressWarnings(predict(fit$result, data$X_test, type = "local_error"))
	predicted = list(forest = sizes[, "fit"], corrected = sizes[, "fit"] - sizes[, "bias"])
	if (!in_grid){
		utils::capture.output(boosted <- do.call(YARF_boost_once, c(arguments, calculate_oob_error = FALSE)))
		predicted$boosted_once = predict(boosted, data$X_test)
	}
	# The Gaussian score log(s) + e^2 / s of an estimate s of the mean of e^2, which is lowest on average for the true one. Single large errors count less than in a squared difference
	score = function(s) mean(log(s) + (y - predicted$forest)^2 / s)
	predictions = data.frame(data = name, repetition = rep, method = names(predicted), mse = vapply(predicted, function(f) mean((y - f)^2), 1),
		mse_to_mean = vapply(predicted, function(f) if (is.null(data$mean)) NA_real_ else mean((data$mean - f)^2), 1), columns,
		size_score_local = score(sizes[, "mse"]), size_score_same = score(mean(fit$result$residuals^2, na.rm = TRUE)), size_ratio = mean(sizes[, "mse"]) / mean((y - predicted$forest)^2))
	list(intervals = intervals, predictions = predictions)
}

chosen = arg("data", NA)
if (!is.na(chosen)){
	chosen = strsplit(chosen, ";", fixed = TRUE)[[1]]
	stopifnot(chosen %in% configurations$data)
	configurations = configurations[configurations$data %in% chosen, ]
}
invisible(utils::capture.output(set_YARF_num_cores(1)))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) #of the repetitions
jobs = expand.grid(configuration = seq_len(nrow(configurations)), rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)))
# f(i) for each i, each in a new process. mclapply() makes none for one core. This process must never do any matrix algebra, not even in draw(): some libraries for it start threads,
# and in a copy of a process that has them they hang.
apart = function(is, f, cores){
	if (cores > 1) parallel::mclapply(is, f, mc.cores = cores, mc.preschedule = FALSE) else lapply(is, function(i) parallel::mccollect(parallel::mcparallel(f(i)))[[1]])
}
results = apart(seq_len(nrow(jobs)), function(i) fit_once(configurations[jobs$configuration[i], ], jobs$rep[i]), cores)
failed = !vapply(results, is.list, logical(1))
if (any(failed)){
	first = which(failed)[1]
	stop(sum(failed), " of ", length(failed), " fits failed, first ", configurations$data[jobs$configuration[first]], ": ", results[[first]])
}
utils::write.csv(do.call(rbind, lapply(results, `[[`, "intervals")), out, row.names = FALSE)
utils::write.csv(do.call(rbind, lapply(results, `[[`, "predictions")), out_predictions, row.names = FALSE)
