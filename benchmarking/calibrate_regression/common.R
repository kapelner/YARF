# Shared by compare.R, trees.R and honesty.R. To be sourced with `here` set to this folder.
suppressPackageStartupMessages(library(YARF))
benchmarking = file.path(here, "..")
source(file.path(benchmarking, "data_sets.R"))

# --- the data. A simulation has a known mean and a known variance of the noise, so its RMSE for new responses is calculated without their noise ---
friedman_mean = function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
normal = function(sd) list(draw = function(n, mean) mean + rnorm(n, sd = sd), variance = function(mean) sd^2)
known = list(
	"Friedman, 50 rows" = list(n = 50, mean = friedman_mean, noise = normal(1)),
	"Friedman, 100 rows" = list(n = 100, mean = friedman_mean, noise = normal(1)),
	"Friedman, 200 rows" = list(n = 200, mean = friedman_mean, noise = normal(1)),
	"line, little noise" = list(n = 200, mean = function(X) 2 * rowSums(X[, 1 : 5]), noise = normal(0.2)),
	"waves" = list(n = 500, mean = function(X) 5 * sin(6 * X[, 1]) * X[, 2] + 3 * cos(6 * X[, 3]), noise = normal(0.5)),
	"steps" = list(n = 500, mean = function(X) 5 * (X[, 1] > 0.5) + 3 * (X[, 2] > 0.5), noise = normal(1)),
	"steps, 100 rows" = list(n = 100, mean = function(X) 5 * (X[, 1] > 0.5) + 3 * (X[, 2] > 0.5), noise = normal(1)),
	# the standard deviation of the mean is about 5
	"much noise" = list(n = 500, mean = friedman_mean, noise = normal(15)),
	"much noise, 100 rows" = list(n = 100, mean = friedman_mean, noise = normal(10)),
	"only noise, 50 rows" = list(n = 50, mean = function(X) rep(0, nrow(X)), noise = normal(1)),
	"only noise, 100 rows" = list(n = 100, mean = function(X) rep(0, nrow(X)), noise = normal(1)),
	"only noise, 200 rows" = list(n = 200, mean = function(X) rep(0, nrow(X)), noise = normal(1)),
	"only noise, 1000 rows" = list(n = 1000, mean = function(X) rep(0, nrow(X)), noise = normal(1)),
	# t with 3 degrees of freedom, which has the variance 3 and no finite fourth moment
	"heavy tails" = list(n = 200, mean = friedman_mean, noise = list(draw = function(n, mean) mean + 3 * rt(n, 3), variance = function(mean) 27)),
	# a response that is never negative: log-normal, with the standard deviation 1 of its logarithm
	"skewed, positive" = list(n = 500, mean = function(X) exp(2 * X[, 1] + X[, 2]), noise = list(draw = function(n, mean) mean * exp(rnorm(n) - 0.5), variance = function(mean) mean^2 * (exp(1) - 1)))
)
regressions = c("Friedman", "Friedman, noisy", "Friedman, 20% missing", "linear, 50 features", "automobile", "triazine", "red wine")
all_data = c(regressions, names(known))
features = function(n) as.data.frame(matrix(runif(n * 10), n))
data_of = function(name, rep){
	if (name %in% regressions){
		set.seed(1e6 + 1000 * rep + number_of_data(name)) # the same data as in ../settings
		return(draw(name))
	}
	s = known[[name]]
	set.seed(1e6 + 1000 * rep + 800 + match(name, names(known)))
	X = features(s$n)
	y = s$noise$draw(s$n, s$mean(X))
	X_test = features(5000)
	mean = s$mean(X_test)
	list(X = X, y = y, X_test = X_test, y_test = mean, variance = mean(s$noise$variance(mean)))
}
rmse = function(data, y_hat) sqrt(mean((data$y_test - y_hat)^2) + if (is.null(data$variance)) 0 else data$variance)

# --- lines through the out-of-bag predictions, calculated in R. lowest: the smallest slope that is allowed. without = TRUE: for each observation the line that was fitted without it, or without its cluster ---
lines_of = function(y, y_oob, lowest = 0, clusters = NULL, without = FALSE){
	known = !is.na(y) & !is.na(y_oob)
	group = if (is.null(clusters)) seq_along(y) else match(clusters, unique(clusters))
	sums = function(x) {x[!known] = 0; if (without) sum(x) - unname(rowsum(x, group)[, 1])[group] else sum(x)}
	center = mean(y_oob[known])
	x = y_oob - center
	n = sums(rep(1, length(y)))
	mx = sums(x) / n
	my = sums(y) / n
	slope = pmax((sums(x * y) - n * mx * my) / (sums(x * x) - n * mx * mx), lowest)
	list(slope = slope, intercept = my - slope * (mx + center))
}
on_lines = function(lines, y_hat) lines$intercept + lines$slope * y_hat

# --- one process for each job, one thread in each. mclapply() makes none for one core. This process must never do any matrix algebra: some libraries for it start threads, and in a copy of a process that has them they hang ---
apart = function(is, f, cores){
	results = if (cores > 1) parallel::mclapply(is, f, mc.cores = cores, mc.preschedule = FALSE) else lapply(is, function(i) parallel::mccollect(parallel::mcparallel(f(i)))[[1]])
	failed = !vapply(results, is.data.frame, logical(1))
	if (any(failed)) stop(sum(failed), " of ", length(failed), " jobs failed, first ", which(failed)[1], ": ", results[[which(failed)[1]]])
	do.call(rbind, results)
}
args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
reps = as.integer(arg("reps", 20))
cores = as.integer(arg("cores", 2))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) # of the repetitions
repetitions = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps))
invisible(utils::capture.output(set_YARF_num_cores(1)))
