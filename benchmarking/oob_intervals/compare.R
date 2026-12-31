# Fits the default forest and makes prediction intervals of level 0.9 for test data from its out-of-bag errors, in three ways: how often is the response in them, and how wide are they?
#
#   Rscript compare.R --reps 50 --cores 3 --out intervals.csv [--data "Friedman;automobile"] [--shard 1/4]
#
# Each fit has one thread and a process of its own, in which nothing else was fitted before, so that its memory can be measured. --cores of them run at the same time. Linux or macOS; the memory is NA on
# macOS. The three ways use the same forest. summarize.R makes the report.
suppressPackageStartupMessages(library(YARF))

args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
reps = as.integer(arg("reps", 50))
cores = as.integer(arg("cores", 3))
out = arg("out", "intervals.csv")
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
benchmarking = file.path(here, "..")
source(file.path(benchmarking, "data_sets.R"))

LEVEL = 0.9
# The ways to make the intervals. Each gives a matrix with the columns fit, lwr and upr. They were fixed before any result was seen
methods = list(
	# the quantiles of the signed errors: equation 2 of Zhang et al. (2020)
	oob = function(mod, X) predict(mod, X, interval = "oob", level = LEVEL),
	# plus and minus the quantile of the absolute errors: what Zhang et al. prefer if the errors are symmetric, and what the theorems of Wang et al. (2023) are for
	oob_symmetric = function(mod, X){
		fit = predict(mod, X)
		half = stats::quantile(abs(mod$residuals), LEVEL, type = 1, names = FALSE, na.rm = TRUE)
		cbind(fit = fit, lwr = fit - half, upr = fit + half)
	},
	# the common baseline of the benchmarks of intervals: without predict(), and with the default quantiles of R, which lie between two errors
	baseline = function(mod, X){
		fit = predict(mod, X)
		ends = stats::quantile(mod$residuals, c(1 - LEVEL, 1 + LEVEL) / 2, names = FALSE, na.rm = TRUE)
		cbind(fit = fit, lwr = fit + ends[1], upr = fit + ends[2])
	}
)

# Simulations with known noise: functions that draw n observations, with the region of each. 10 features, of which the first five give the mean of the Friedman function
friedman_mean = function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
simulation = function(noise, region = function(X) NA_character_) function(n){
	X = as.data.frame(matrix(runif(n * 10), n))
	list(X = X, y = friedman_mean(X) + noise(X), region = region(X))
}
# where x_6, on which the mean does not depend, is small and where it is large
halves = function(X) ifelse(X[, 6] < 0.5, "low", "high")
known = list(
	"same noise" = simulation(function(X) rnorm(nrow(X), sd = 3), halves),
	"two sizes of noise" = simulation(function(X) rnorm(nrow(X), sd = ifelse(X[, 6] < 0.5, 1, 5)), halves),
	"growing noise" = simulation(function(X) rnorm(nrow(X), sd = 6 * X[, 6]), halves),
	"skewed noise" = simulation(function(X) 3 * (stats::rexp(nrow(X)) - 1), halves),
	"heavy tails" = simulation(function(X) 2 * stats::rt(nrow(X), 3), halves)
)

# --- what is fitted ---
# design: "common" for the data sets that the benchmarks of all intervals have, "known" for the simulations with known noise, "grid" for these with other sizes of the data and of the nodes
regressions = c("Friedman", "Friedman, noisy", "Friedman, 20% missing", "linear, 50 features", "automobile", "triazine", "red wine")
grid = expand.grid(data = c("same noise", "two sizes of noise"), n = c(100, 500, 2000), nodesize = c(1, 5, 20), stringsAsFactors = FALSE)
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
		data = list(X = train$X, y = train$y, X_test = test$X, y_test = test$y, region = test$region)
	}
	before = status_mb("VmRSS")
	arguments = list(X = data$X, y = data$y, seed = rep, verbose = FALSE)
	if (!is.na(configuration$nodesize)) arguments$nodesize = configuration$nodesize
	fit = measured(function() do.call(YARF, arguments), before)
	y = data$y_test
	share = function(x, of = TRUE) if (any(of, na.rm = TRUE)) mean(x[of], na.rm = TRUE) else NA_real_
	do.call(rbind, lapply(names(methods), function(method){
		made = measured(function() methods[[method]](fit$result, data$X_test), before)
		lwr = made$result[, "lwr"]
		upr = made$result[, "upr"]
		inside = lwr <= y & y <= upr
		data.frame(data = name, repetition = rep, method = method, level = LEVEL, coverage = mean(inside), width = mean(upr - lwr),
			interval_score = mean(upr - lwr + 2 / (1 - LEVEL) * (pmax(lwr - y, 0) + pmax(y - upr, 0))), seconds = fit$seconds + made$seconds, memory_mb = max(fit$mb, made$mb),
			design = configuration$design, n = length(data$y), nodesize = configuration$nodesize, below = mean(y < lwr), above = mean(y > upr),
			coverage_low = share(inside, data$region == "low"), coverage_high = share(inside, data$region == "high"), interval_seconds = made$seconds,
			version = as.character(utils::packageVersion("YARF")))
	}))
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
failed = !vapply(results, is.data.frame, logical(1))
if (any(failed)){
	first = which(failed)[1]
	stop(sum(failed), " of ", length(failed), " fits failed, first ", configurations$data[jobs$configuration[first]], ": ", results[[first]])
}
utils::write.csv(do.call(rbind, results), out, row.names = FALSE)
