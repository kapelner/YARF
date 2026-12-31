# How good are the quantiles of predict(type = "quantiles")? Prediction intervals and quantiles of forests with several leaf sizes, of other packages and of a simple baseline, for the same training
# and test data.
#
#   Rscript compare.R --reps 20 --cores 3 --out fits.csv [--data "Friedman;red wine"] [--methods oob_residuals,quantiles] [--shard 1/4]
#
# Every fit has one thread and a process of its own, in which nothing else was fitted before, so that its memory can be measured. --cores of them run at the same time. Linux or macOS; the memory is NA on
# macOS. Methods whose package is not installed are left out. summarize.R makes the report.
#
# The data sets, the methods and all numbers here were fixed before any result was seen, except for `added_later` below, which explain one of the results.
suppressPackageStartupMessages(library(YARF))

args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
reps = as.integer(arg("reps", 20))
cores = as.integer(arg("cores", 3))
out = arg("out", "fits.csv")
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
benchmarking = file.path(here, "..")
source(file.path(benchmarking, "data_sets.R"))

LEVEL = 0.9 #of the interval, from the quantiles for 0.05 and 0.95
ALPHAS = c(0.05, 0.1, 0.25, 0.5, 0.75, 0.9, 0.95)
NUM_TREES = 500

# --- the data: the regressions of ../data_sets.R, and two simulations whose noise depends on a feature ---
# 5 features, of which the first moves the mean and the second the noise, whose scale is between 0.5 and 3.5
simulated$"noise differs" = function(n){
	X = as.data.frame(matrix(runif(n * 5), n))
	list(X = X, y = 10 * X[, 1] + scale_of(X) * rnorm(n))
}
simulated$"noise differs, skewed" = function(n){
	X = as.data.frame(matrix(runif(n * 5), n))
	list(X = X, y = 10 * X[, 1] + scale_of(X) * rexp(n))
}
scale_of = function(X) 0.5 + 3 * X[, 2]
regressions = c("Friedman", "Friedman, noisy", "Friedman, 20% missing", "linear, 50 features", "automobile", "triazine", "red wine")
two_kinds_of_noise = c("noise differs", "noise differs, skewed")
friedman_mean = function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
# the true quantiles, a column for each alpha, where they are known
truth = list(
	"Friedman" = function(X) outer(friedman_mean(X), qnorm(ALPHAS), "+"),
	"Friedman, noisy" = function(X) outer(friedman_mean(X), 5 * qnorm(ALPHAS), "+"),
	"linear, 50 features" = function(X) outer(rowSums(X[, 1 : 10]), 2 * qnorm(ALPHAS), "+"),
	"noise differs" = function(X) 10 * X[, 1] + outer(scale_of(X), qnorm(ALPHAS)),
	"noise differs, skewed" = function(X) 10 * X[, 1] + outer(scale_of(X), qexp(ALPHAS))
)
# the data of benchmarking/settings for this repetition
data_of = function(name, rep){
	set.seed(1e6 + 1000 * rep + if (name %in% two_kinds_of_noise) 600 + match(name, two_kinds_of_noise) else number_of_data(name))
	draw(name)
}

# --- the methods: functions of the data and a seed that return the quantiles for the test data, a column for each alpha ---
yarf = function(d, seed, ...) YARF(d$X, d$y, num_trees = NUM_TREES, seed = seed, verbose = FALSE, ...)
quantiles_with = function(...) function(d, seed) predict(yarf(d, seed, calculate_oob_error = FALSE, ...), d$X_test, type = "quantiles", quantiles = ALPHAS)
# Equation (4) of Meinshausen (2006) to the letter: the leaves have all training observations, once each, and not the sample of the tree. From the same trees as quantiles_10
all_observations = function(d, seed){
	mod = yarf(d, seed, calculate_oob_error = FALSE, nodesize = 10)
	n = length(d$y)
	m = nrow(d$X_test)
	leaves_of = function(X) YARF:::cpp_forest_node_ids(YARF:::forest_pointer(mod), YARF:::prepare_new_data(mod, X), FALSE, 1L)
	of_train = leaves_of(d$X)
	of_test = leaves_of(d$X_test)
	w = numeric(m * n)
	for (t in seq_len(NUM_TREES)){
		in_leaf = split(seq_len(n), of_train[, t])
		size = lengths(in_leaf)
		leaf = match(of_test[, t], names(in_leaf)) #a leaf has observations of the sample, so it is there
		first = cumsum(c(0, size))[leaf]
		cells = rep(seq_len(m), size[leaf]) + m * (unlist(in_leaf, use.names = FALSE)[sequence(size[leaf], first + 1)] - 1)
		w[cells] = w[cells] + rep(1 / size[leaf], size[leaf])
	}
	w = matrix(w, m)[, order(d$y)] / NUM_TREES
	y = sort(d$y)
	cumulated = t(apply(w, 1, cumsum))
	sapply(ALPHAS, function(alpha) y[pmin(rowSums(cumulated < alpha - 1e-9) + 1, n)])
}
methods = list(
	# the default forest, with the quantiles of its out-of-bag errors around each prediction, for all rows the same. The common method of the benchmarks of intervals
	oob_residuals = function(d, seed){
		mod = yarf(d, seed)
		outer(predict(mod, d$X_test), stats::quantile(d$y - mod$y_oob, ALPHAS, na.rm = TRUE, names = FALSE), "+")
	},
	quantiles = quantiles_with(), #the default forest, with nodesize = 5
	quantiles_1 = quantiles_with(nodesize = 1),
	quantiles_10 = quantiles_with(nodesize = 10),
	quantiles_20 = quantiles_with(nodesize = 20),
	quantiles_50 = quantiles_with(nodesize = 50),
	all_observations_10 = all_observations,
	ranger_10 = function(d, seed, mtry = NULL){
		rf = ranger::ranger(y = d$y, x = d$X, num.trees = NUM_TREES, mtry = mtry, min.node.size = 10, quantreg = TRUE, seed = seed, num.threads = 1)
		predict(rf, d$X_test, type = "quantiles", quantiles = ALPHAS, seed = seed, num.threads = 1)$predictions
	},
	quantregForest_10 = function(d, seed){
		set.seed(seed)
		predict(quantregForest::quantregForest(d$X, d$y, ntree = NUM_TREES, nodesize = 10), d$X_test, what = ALPHAS)
	}
)
# ranger was far better where the noise differs. By default it tries sqrt(p) features at a split, 2 of 5, and YARF and quantregForest p / 3, so 1 of 5. Is it that? Both packages with the default of the other one
added_later = c("quantiles_10_sqrt", "ranger_10_third")
methods$quantiles_10_sqrt = function(d, seed) quantiles_with(nodesize = 10, mtry = floor(sqrt(ncol(d$X))))(d, seed)
methods$ranger_10_third = function(d, seed) methods$ranger_10(d, seed, mtry = max(1, floor(ncol(d$X) / 3)))
needs = c(ranger_10 = "ranger", ranger_10_third = "ranger", quantregForest_10 = "quantregForest")
# randomForest, on which quantregForest is built, has no missing values. ranger has, but takes 15 times as long with them, which would be a sixth of the time of all fits
applies = function(method, name) !(method == "quantregForest_10" && name %in% c("Friedman, 20% missing", "automobile")) && !(startsWith(method, "ranger") && name == "Friedman, 20% missing")

# from the system, in MB: VmRSS is the memory in use and VmHWM its peak
status_mb = function(field){
	if (!file.exists("/proc/self/status")) return(NA_real_)
	line = grep(paste0("^", field, ":"), readLines("/proc/self/status"), value = TRUE)
	as.numeric(gsub("[^0-9]", "", line)) / 1024
}
# the result of f(), its seconds and the peak of the memory that it took on top of what was in use
measured = function(f){
	gc()
	if (file.exists("/proc/self/clear_refs")) try(cat("5", file = "/proc/self/clear_refs"), silent = TRUE)
	before = status_mb("VmRSS")
	utils::capture.output(seconds <- system.time(result <- f())[["elapsed"]])
	list(result = result, seconds = seconds, mb = status_mb("VmHWM") - before)
}

fit_once = function(name, rep, method){
	d = data_of(name, rep)
	fit = measured(function() methods[[method]](d, rep))
	q = matrix(as.numeric(as.matrix(fit$result)), length(d$y_test))
	stopifnot(dim(q) == c(length(d$y_test), length(ALPHAS)), !anyNA(q))
	y = d$y_test
	lwr = q[, 1]
	upr = q[, length(ALPHAS)]
	inside = y >= lwr & y <= upr
	pinball = sapply(seq_along(ALPHAS), function(k) mean(ifelse(y >= q[, k], ALPHAS[k], ALPHAS[k] - 1) * (y - q[, k])))
	row = data.frame(data = name, repetition = rep, method = method, level = LEVEL, coverage = mean(inside), width = mean(upr - lwr),
		interval_score = mean(upr - lwr + 2 / (1 - LEVEL) * (pmax(lwr - y, 0) + pmax(y - upr, 0))), seconds = fit$seconds, memory_mb = fit$mb,
		as.list(stats::setNames(pinball, paste0("pinball_", ALPHAS))), check.names = FALSE)
	#the distance from the true quantiles, and the coverage in the thirds of the test data with the least and the most noise
	distances = if (name %in% names(truth)) colMeans(abs(q - truth[[name]](d$X_test))) else rep(NA, length(ALPHAS))
	row[paste0("distance_", ALPHAS)] = as.list(distances)
	thirds = if (name %in% two_kinds_of_noise) cut(d$X_test[, 2], c(0, 1 / 3, 2 / 3, 1), labels = FALSE) else rep(NA, length(y))
	row$coverage_low_noise = mean(inside[thirds %in% 1])
	row$coverage_high_noise = mean(inside[thirds %in% 3])
	row$version = as.character(utils::packageVersion("YARF"))
	row
}

chosen = arg("data", NA)
chosen = if (is.na(chosen)) c(regressions, two_kinds_of_noise) else strsplit(chosen, ";", fixed = TRUE)[[1]]
wanted = strsplit(arg("methods", paste(names(methods), collapse = ",")), ",", fixed = TRUE)[[1]]
stopifnot(chosen %in% c(regressions, two_kinds_of_noise), wanted %in% names(methods))
there = vapply(wanted, function(method) is.na(needs[method]) || requireNamespace(needs[[method]], quietly = TRUE), logical(1))
if (!all(there)) message("Not installed, so left out: ", paste(needs[wanted[!there]], collapse = ", "))
invisible(utils::capture.output(set_YARF_num_cores(1)))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) #of the repetitions
jobs = expand.grid(method = wanted[there], name = chosen, rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), stringsAsFactors = FALSE)
jobs = jobs[mapply(applies, jobs$method, jobs$name), ]
# Each in a new process. mclapply() makes none for one core. This process must never do any matrix algebra: some libraries for it start threads, and in a copy of a process that has them they hang.
one = function(i) suppressWarnings(fit_once(jobs$name[i], jobs$rep[i], jobs$method[i]))
results = if (cores > 1) parallel::mclapply(seq_len(nrow(jobs)), one, mc.cores = cores, mc.preschedule = FALSE) else lapply(seq_len(nrow(jobs)), function(i) parallel::mccollect(parallel::mcparallel(one(i)))[[1]])
failed = !vapply(results, is.data.frame, logical(1))
if (any(failed)){
	first = which(failed)[1]
	stop(sum(failed), " of ", length(failed), " fits failed, first ", jobs$name[first], ", ", jobs$method[first], ": ", results[[first]])
}
utils::write.csv(do.call(rbind, results), out, row.names = FALSE)
