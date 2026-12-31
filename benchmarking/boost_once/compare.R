# Is a one-step boosted forest, YARF_boost_once(), better than a forest? Errors on test data, bias and variance where the truth is known, and is the error that it reports the true one?
#
#   Rscript compare.R --reps 20 --cores 2 --out fits.csv [--data "Friedman;only noise"] [--shard 1/4]
#
# It writes the errors to fits.csv and the predictions for the fixed points of the simulations to fits-points.csv. Each repetition of a data set has one thread and a process of its own, --cores of them at the
# same time. Linux or macOS. summarize.R makes the report.
suppressPackageStartupMessages(library(YARF))

args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
reps = as.integer(arg("reps", 20))
cores = as.integer(arg("cores", 2))
out = arg("out", "fits.csv")
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
benchmarking = file.path(here, "..")
source(file.path(benchmarking, "data_sets.R"))

# All of this was fixed before any result was seen
TREES = 500
FOLDS = 5
LEVEL = 0.9
POINTS = 300 # test points that are the same in all repetitions, for the bias and the variance at each of them
regressions = c("Friedman", "Friedman, noisy", "Friedman, 20% missing", "linear, 50 features", "automobile", "triazine", "red wine")
# Simulations with a known mean: 10 uniform features
friedman_mean = function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
known = list(
	# much bias: a slope in five features, few observations and hardly any noise
	"line, little noise" = list(n = 200, sd = 0.2, mean = function(X) 2 * rowSums(X[, 1 : 5])),
	"curves, some noise" = list(n = 500, sd = 1, mean = friedman_mean),
	# here the second forest should not help: trees are right for steps, or there is more noise than signal, or no signal
	"steps" = list(n = 500, sd = 1, mean = function(X) 5 * (X[, 1] > 0.5) + 3 * (X[, 2] > 0.5)),
	"curves, much noise" = list(n = 500, sd = 10, mean = friedman_mean),
	"only noise" = list(n = 200, sd = 1, mean = function(X) rep(0, nrow(X)))
)
features = function(n) as.data.frame(matrix(runif(n * 10), n))
data_of = function(name, rep){
	if (name %in% regressions){
		set.seed(1e6 + 1000 * rep + number_of_data(name)) # the same data as in ../settings
		return(draw(name))
	}
	s = known[[name]]
	set.seed(match(name, names(known)))
	X_test = features(POINTS)
	set.seed(1e6 + 1000 * rep + 700 + match(name, names(known)))
	X = features(s$n)
	list(X = X, y = s$mean(X) + rnorm(s$n, sd = s$sd), X_test = X_test, y_test = s$mean(X_test), sd = s$sd)
}

seconds_of = function(f){
	gc()
	seconds = system.time(result <- f())[["elapsed"]]
	list(result = result, seconds = seconds)
}
fit_once = function(name, rep){
	data = data_of(name, rep)
	noise = if (is.null(data$sd)) 0 else data$sd^2 # the test responses of the simulations have none
	y = data$y_test
	forest = function(num_trees, ...) YARF(data$X, data$y, num_trees = num_trees, seed = rep, verbose = FALSE, ...)
	boosted = function(...) YARF_boost_once(data$X, data$y, num_trees = TREES, seed = rep, verbose = FALSE, ...)
	rmse = function(error) sqrt(mean(error^2, na.rm = TRUE) + noise)
	row = function(method, y_hat, seconds, reported = NA, reported_first = NA, sum_of_oob = NA, coverage = NA) list(
		errors = data.frame(data = name, repetition = rep, method = method, n = length(data$y), rmse = rmse(y - y_hat), seconds = seconds, reported = reported, reported_first = reported_first, sum_of_oob = sum_of_oob,
			coverage = coverage, version = as.character(utils::packageVersion("YARF"))),
		points = if (name %in% names(known)) data.frame(data = name, repetition = rep, method = method, point = seq_along(y), truth = y, y_hat = y_hat))
	boosting = function(method, ...){
		both = seconds_of(function() boosted(..., calculate_oob_error = FALSE))
		with_errors = seconds_of(function() boosted(..., oob_folds = FOLDS))
		mod = with_errors$result
		p = predict(mod, data$X_test, interval = "oob", level = LEVEL)
		new_y = if (is.null(data$sd)) y else y + rnorm(length(y), sd = data$sd)
		of_first = mod$forests$first
		list(row(method, p[, "fit"], both$seconds, mod$rmse_oob, mod$rmse_oob_first, sqrt(mean((data$y - of_first$y_oob - mod$forests$second$y_oob)^2, na.rm = TRUE)), mean(p[, "lwr"] <= new_y & new_y <= p[, "upr"])),
			seconds = with_errors$seconds, first = predict(of_first, data$X_test), first_oob = of_first$rmse_oob)
	}
	small = list(replace = FALSE, sample_fraction = 0.2) # as in the paper
	usual = boosting("boosted")
	usual[[1]]$errors$seconds_with_errors = usual$seconds
	subsampled = do.call(boosting, c(list("boosted, samples of 20%"), small))
	subsampled[[1]]$errors$seconds_with_errors = subsampled$seconds
	twice = seconds_of(function() forest(2 * TREES))
	# as much time as with the errors: FOLDS more fits of both. Only in the simulations, as this takes half of the time of the benchmark
	many = if (name %in% names(known)) seconds_of(function() forest(2 * TREES * (1 + FOLDS)))
	all = list(usual[[1]], subsampled[[1]],
		row("forest", usual$first, NA, usual$first_oob), row("forest, samples of 20%", subsampled$first, NA, subsampled$first_oob),
		row("forest, 2 x trees", predict(twice$result, data$X_test), twice$seconds, twice$result$rmse_oob),
		if (!is.null(many)) row("forest, 12 x trees", predict(many$result, data$X_test), many$seconds, many$result$rmse_oob))
	all = Filter(Negate(is.null), all)
	list(errors = do.call(rbind, lapply(all, function(one) {if (is.null(one$errors$seconds_with_errors)) one$errors$seconds_with_errors = NA; one$errors})), points = do.call(rbind, lapply(all, `[[`, "points")))
}

chosen = arg("data", NA)
chosen = if (is.na(chosen)) c(regressions, names(known)) else strsplit(chosen, ";", fixed = TRUE)[[1]]
stopifnot(chosen %in% c(regressions, names(known)))
invisible(utils::capture.output(set_YARF_num_cores(1)))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) #of the repetitions
jobs = expand.grid(name = chosen, rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), stringsAsFactors = FALSE)
# f(i) for each i, each in a new process. mclapply() makes none for one core. This process must never do any matrix algebra: some libraries for it start threads, and in a copy of a process that has them they hang
apart = function(is, f, cores){
	if (cores > 1) parallel::mclapply(is, f, mc.cores = cores, mc.preschedule = FALSE) else lapply(is, function(i) parallel::mccollect(parallel::mcparallel(f(i)))[[1]])
}
results = apart(seq_len(nrow(jobs)), function(i) fit_once(jobs$name[i], jobs$rep[i]), cores)
failed = !vapply(results, is.list, logical(1))
if (any(failed)){
	first = which(failed)[1]
	stop(sum(failed), " of ", length(failed), " jobs failed, first ", jobs$name[first], ": ", results[[first]])
}
utils::write.csv(do.call(rbind, lapply(results, `[[`, "errors")), out, row.names = FALSE)
points = do.call(rbind, lapply(results, `[[`, "points"))
if (!is.null(points)) utils::write.csv(points, sub("\\.csv$", "-points.csv", out), row.names = FALSE)
