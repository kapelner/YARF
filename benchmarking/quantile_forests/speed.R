# Time and memory of predict(type = "quantiles") for more and more observations, next to the fit and the usual predictions of the same forest, and to ranger and quantregForest if they are installed.
#
#   Rscript speed.R --out speed.csv [--n 1000,10000,50000] [--cores 3] [--reps 3]
#
# quantregForest is left out for more than 10000 observations, as its fit, with one thread, takes too long. 10 features, 500 trees with nodesize = 10, and 10000 rows to predict. Each measurement has a process of its own, one after the other, with --cores threads (quantregForest has one). Linux; the memory is NA elsewhere.
suppressPackageStartupMessages(library(YARF))
args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
sizes = as.integer(strsplit(arg("n", "1000,10000,50000"), ",", fixed = TRUE)[[1]])
cores = as.integer(arg("cores", 3))
reps = as.integer(arg("reps", 3))
invisible(utils::capture.output(set_YARF_num_cores(cores)))
status_mb = function(field){
	if (!file.exists("/proc/self/status")) return(NA_real_)
	as.numeric(gsub("[^0-9]", "", grep(paste0("^", field, ":"), readLines("/proc/self/status"), value = TRUE))) / 1024
}
rows = list() #what the process has measured
# the seconds of f() and the peak of the memory on top of what was in use before
measure = function(what, f){
	gc()
	if (file.exists("/proc/self/clear_refs")) try(cat("5", file = "/proc/self/clear_refs"), silent = TRUE)
	before = status_mb("VmRSS")
	seconds = system.time(result <- f())[["elapsed"]]
	rows[[length(rows) + 1]] <<- data.frame(what = what, seconds = seconds, memory_mb = status_mb("VmHWM") - before)
	result
}
draw = function(n){
	X = as.data.frame(matrix(runif(n * 10), n))
	list(X = X, y = 10 * X[, 1] + (0.5 + 3 * X[, 2]) * rnorm(n))
}
three = c(0.05, 0.5, 0.95)
many = seq(0.01, 0.99, by = 0.01)
packages = list(
	YARF = function(d, new, r){
		mod = measure("fit", function() YARF(d$X, d$y, num_trees = 500, nodesize = 10, seed = r, verbose = FALSE, calculate_oob_error = FALSE))
		measure("predictions", function() predict(mod, new))
		measure("3 quantiles", function() predict(mod, new, type = "quantiles", quantiles = three))
		measure("99 quantiles", function() predict(mod, new, type = "quantiles", quantiles = many))
	},
	ranger = function(d, new, r){
		mod = measure("fit", function() ranger::ranger(y = d$y, x = d$X, num.trees = 500, min.node.size = 10, quantreg = TRUE, seed = r, num.threads = cores))
		measure("predictions", function() predict(mod, new, num.threads = cores))
		measure("3 quantiles", function() predict(mod, new, type = "quantiles", quantiles = three, num.threads = cores))
		measure("99 quantiles", function() predict(mod, new, type = "quantiles", quantiles = many, num.threads = cores))
	},
	quantregForest = function(d, new, r){
		mod = measure("fit", function() quantregForest::quantregForest(d$X, d$y, ntree = 500, nodesize = 10))
		measure("3 quantiles", function() predict(mod, new, what = three))
		measure("99 quantiles", function() predict(mod, new, what = many))
	}
)
jobs = expand.grid(package = Filter(function(package) requireNamespace(package, quietly = TRUE), names(packages)), n = sizes, repetition = seq_len(reps), stringsAsFactors = FALSE)
jobs = jobs[jobs$package != "quantregForest" | jobs$n <= 10000, ]
results = lapply(seq_len(nrow(jobs)), function(i) parallel::mccollect(parallel::mcparallel({
	set.seed(jobs$repetition[i])
	d = draw(jobs$n[i])
	new = draw(10000)$X
	packages[[jobs$package[i]]](d, new, jobs$repetition[i])
	cbind(jobs[i, ], do.call(rbind, rows), row.names = NULL)
}))[[1]])
stopifnot(vapply(results, is.data.frame, logical(1)))
results = do.call(rbind, results)
utils::write.csv(results, arg("out", "speed.csv"), row.names = FALSE)
table = stats::aggregate(cbind(seconds, memory_mb) ~ what + package + n, results, stats::median, na.action = stats::na.pass)
print(table, digits = 3)
