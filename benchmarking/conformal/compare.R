# Conformal intervals and sets of classes, predict(interval = "conformal"), on data that the forest has not seen: how often the new responses are in them, and how wide or large they are.
#
#   Rscript compare.R --reps 30 --cores 3 --out results [--data "Friedman;sonar"] [--shard 1/4]
#
# Writes intervals.csv (regressions) and sets.csv (classifications) to the folder --out. Every fit has one thread, and each data set and repetition a process of its own. --cores of them run at the same time.
# Linux or macOS; the memory is NA on macOS. summarize.R makes the report.
suppressPackageStartupMessages(library(YARF))
stopifnot("this YARF has no intervals" = "interval" %in% names(formals(getS3method("predict", "YARF"))))

args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
reps = as.integer(arg("reps", 30))
cores = as.integer(arg("cores", 3))
out = arg("out", "results")
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
benchmarking = file.path(here, "..")
source(file.path(benchmarking, "data_sets.R"))

LEVEL = 0.9
ALPHA = 1 - LEVEL

# --- data for which intervals are hard, with known truth. region: where there is little and much noise. forest: arguments of YARF() for these data ---
friedman_mean = function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
uniform = function(n, p = 10) as.data.frame(matrix(runif(n * p), n))
split_data = function(data, n) list(X = data$X[1 : n, ], y = data$y[1 : n], X_test = data$X[-(1 : n), ], y_test = data$y[-(1 : n)], region = data$region[-(1 : n)], forest = data$forest)
special = list(
	"small n (30)" = function() split_data(friedman(5030, 1), 30),
	# noise from a t distribution with 2 degrees of freedom, whose variance is infinite
	"heavy tails" = function() {X = uniform(5500); split_data(list(X = X, y = friedman_mean(X) + 3 * stats::rt(5500, 2)), 500)},
	# the noise has a standard deviation between 0.5 and 5
	"heteroscedastic" = function(){
		X = uniform(5500)
		split_data(list(X = X, y = 10 * X[, 1] + 5 * X[, 3] + rnorm(5500, sd = 0.5 + 4.5 * X[, 2]), region = ifelse(X[, 2] < 0.25, "low", ifelse(X[, 2] > 0.75, "high", NA))), 500)
	},
	"unstable forest" = function() split_data(c(friedman(5500, 1), list(forest = list(nodesize = 1, num_trees = 20))), 500),
	# 50 clusters of 1 to 19 observations, which share an effect. The test data are of new clusters, one observation from each
	"clusters" = function(){
		cluster = rep(1 : 50, times = rep(c(1, 19, 5, 15, 10), 10))
		n = length(cluster)
		all = c(cluster, 50 + 1 : 5000)
		X = uniform(length(all))
		split_data(list(X = X, y = friedman_mean(X) + rnorm(5050, sd = 4)[all] + rnorm(length(all)), forest = list(clusters = cluster)), n)
	}
)
data_called = function(name) if (name %in% names(special)) special[[name]]() else draw(name)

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

# --- intervals ---
intervals_of = function(name, rep, data){
	yarf = function(...) do.call(YARF, utils::modifyList(c(list(X = data$X, y = data$y, seed = rep, verbose = FALSE), data$forest), list(...)))
	fit = measured(yarf)
	mod = fit$result
	methods = list(
		# quantiles of the out-of-bag errors around the prediction
		"out-of-bag errors" = function(){
			y_hat = predict(mod, data$X_test)
			errors = stats::quantile(data$y - mod$y_oob, c(ALPHA / 2, 1 - ALPHA / 2), na.rm = TRUE)
			cbind(lwr = y_hat + errors[[1]], upr = y_hat + errors[[2]])
		},
		"conformal" = function() predict(mod, data$X_test, interval = "conformal", level = LEVEL)
	)
	# the number of trees is drawn, as the proof needs it. On average it is as in the first forest
	if (is.null(data$forest$clusters)){
		n = length(data$y)
		out = (1 - 1 / (n + 1))^n
		num_trees = max(1, stats::rbinom(1, round(mod$num_trees / out), out))
		drawn = yarf(num_trees = num_trees)
		methods[["conformal, random number of trees"]] = function() predict(drawn, data$X_test, interval = "conformal", level = LEVEL)
	}
	y = data$y_test
	do.call(rbind, lapply(names(methods), function(method){
		found = suppressWarnings(measured(methods[[method]]))
		lwr = found$result[, "lwr"]
		upr = found$result[, "upr"]
		covered = y >= lwr & y <= upr
		data.frame(data = name, repetition = rep, method = method, level = LEVEL, coverage = mean(covered), width = mean(upr - lwr), interval_score = mean(upr - lwr + 2 / ALPHA * (pmax(lwr - y, 0) + pmax(y - upr, 0))),
			seconds = found$seconds, memory_mb = found$mb, fit_seconds = fit$seconds, n = length(data$y), coverage_low_noise = if (is.null(data$region)) NA else mean(covered[which(data$region == "low")]),
			coverage_high_noise = if (is.null(data$region)) NA else mean(covered[which(data$region == "high")]))
	}))
}

# --- sets of classes ---
is_own = function(y, classes) outer(as.character(y), classes, "==")
# the total probability of the classes that are more probable, and the probability of the class itself
before = function(p) t(apply(p, 1, function(row) vapply(row, function(own) sum(row[row > own + 1e-10]), 0)))
# the classes in the order of their probabilities until they add up to the level
until_level = function(p) before(p) < LEVEL - 1e-10
# The usual way to compare scores: one limit from the out-of-bag scores of the training data, for the probabilities of all trees. Nothing is proved for it, but it takes little time, and shows how the scores differ.
with_score = function(score, oob, y, p){
	own = score(oob)[is_own(y, colnames(p))]
	score(p) <= sort(c(own, Inf))[ceiling(round(LEVEL * (length(own) + 1), 8))] + 1e-10
}
sets_of = function(name, rep, data){
	y = data$y_test
	do.call(rbind, lapply(c(1, 10), function(nodesize){
		fit = measured(function() YARF(data$X, data$y, seed = rep, nodesize = nodesize, verbose = FALSE))
		mod = fit$result
		utils::capture.output(oob <- YARF_update_with_oob_results(mod, probabilities = TRUE)$prob_oob)
		stopifnot(is.matrix(oob))
		p = predict(mod, data$X_test, type = "prob")
		methods = list(
			"until the level" = function() until_level(predict(mod, data$X_test, type = "prob")),
			"conformal" = function() predict(mod, data$X_test, interval = "conformal", level = LEVEL),
			"score: more probable classes" = function() with_score(before, oob, data$y, p),
			"score: and the class itself" = function() with_score(function(p) before(p) + p, oob, data$y, p),
			"score: 1 - probability" = function() with_score(function(p) 1 - p, oob, data$y, p)
		)
		own = is_own(y, colnames(p))
		do.call(rbind, lapply(names(methods), function(method){
			found = measured(methods[[method]])
			covered = rowSums(found$result & own) > 0
			size = rowSums(found$result)
			by_class = tapply(covered, y, mean)
			data.frame(data = name, repetition = rep, method = method, level = LEVEL, coverage = mean(covered), size = mean(size), empty = mean(size == 0), single = mean(size == 1), all = mean(size == ncol(p)),
				coverage_rarest = by_class[[names(which.min(table(data$y)))]], coverage_commonest = by_class[[names(which.max(table(data$y)))]], accuracy = mean(predict(mod, data$X_test) == y), nodesize = nodesize,
				seconds = found$seconds, memory_mb = found$mb, fit_seconds = fit$seconds, n = length(data$y), classes = ncol(p))
		}))
	}))
}

all_names = c(data_set_names, names(special))
chosen = arg("data", NA)
chosen = if (is.na(chosen)) all_names else strsplit(chosen, ";", fixed = TRUE)[[1]]
stopifnot(chosen %in% all_names)
invisible(utils::capture.output(set_YARF_num_cores(1)))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) # of the repetitions
jobs = expand.grid(name = chosen, rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), stringsAsFactors = FALSE)
run = function(i){
	name = jobs$name[i]
	rep = jobs$rep[i]
	set.seed(1e6 + 1000 * rep + if (name %in% names(special)) 600 + match(name, names(special)) else number_of_data(name)) # as in ../settings
	data = data_called(name)
	if (is.numeric(data$y)) intervals_of(name, rep, data) else sets_of(name, rep, data)
}
# each in a new process, as in ../settings/compare.R: mclapply() makes none for one core
results = if (cores > 1) parallel::mclapply(seq_len(nrow(jobs)), run, mc.cores = cores, mc.preschedule = FALSE) else
	lapply(seq_len(nrow(jobs)), function(i) parallel::mccollect(parallel::mcparallel(run(i)))[[1]])
failed = !vapply(results, is.data.frame, logical(1))
if (any(failed)){
	first = which(failed)[1]
	stop(sum(failed), " of ", length(failed), " runs failed, first ", jobs$name[first], ": ", results[[first]])
}
dir.create(out, showWarnings = FALSE, recursive = TRUE)
of_sets = vapply(results, function(r) "size" %in% names(r), logical(1))
if (any(!of_sets)) utils::write.csv(do.call(rbind, results[!of_sets]), file.path(out, "intervals.csv"), row.names = FALSE)
if (any(of_sets)) utils::write.csv(do.call(rbind, results[of_sets]), file.path(out, "sets.csv"), row.names = FALSE)
