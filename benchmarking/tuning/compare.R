# Fits three forests to the same training data and measures their errors on test data, their time and their memory:
#   default  YARF(X, y)
#   two      YARF_tune(X, y), which tunes mtry and nodesize
#   three    YARF_tune(X, y, tune = c("mtry", "nodesize", "num_trees"))
# and with --forests "default,two,three,fraction,leaves,five,depth,leaf_size" also, or only, these:
#   fraction three, and sample_fraction
#   leaves   three, and max_leaves
#   five     three, sample_fraction and max_leaves
#   depth    three, and max_depth
#   leaf_size  three, and min_leaf_size
#
#   Rscript compare.R --reps 20 --cores 4 --out fits.csv [--data "Friedman;sonar"] [--shard 1/4] [--forests default,five]
#
# Every fit has one thread and a process of its own, in which nothing else was fitted before, so that its memory can be measured. --cores of them run at the
# same time. Linux or macOS; the memory is NA on macOS. summarize.R makes the report.
suppressPackageStartupMessages(library(YARF))

args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
all_three = c("mtry", "nodesize", "num_trees")
settings_of = list(two = c("mtry", "nodesize"), three = all_three, fraction = c(all_three, "sample_fraction"), leaves = c(all_three, "max_leaves"), five = c(all_three, "sample_fraction", "max_leaves"),
	depth = c(all_three, "max_depth"), leaf_size = c(all_three, "min_leaf_size"))
forests = strsplit(arg("forests", "default,two,three"), ",", fixed = TRUE)[[1]]
stopifnot(forests %in% c("default", names(settings_of)))
reps = as.integer(arg("reps", 20))
cores = as.integer(arg("cores", 4))
out = arg("out", "fits.csv")
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
benchmarking = file.path(here, "..")
source(file.path(benchmarking, "data_sets.R"))

# from the system, in MB: VmRSS is the memory in use and VmHWM its peak
status_mb = function(field){
	if (!file.exists("/proc/self/status")) return(NA_real_)
	line = grep(paste0("^", field, ":"), readLines("/proc/self/status"), value = TRUE)
	as.numeric(gsub("[^0-9]", "", line)) / 1024
}
# the result of f(), its seconds and the peak of the memory that it took on top of what was in use
measured = function(f){
	gc()
	if (file.exists("/proc/self/clear_refs")) try(cat("5", file = "/proc/self/clear_refs"), silent = TRUE) # the peak starts anew from here
	before = status_mb("VmRSS")
	seconds = system.time(result <- f())[["elapsed"]]
	list(result = result, seconds = seconds, mb = status_mb("VmHWM") - before)
}

fit_once = function(name, rep, forest){
	set.seed(1e6 + 1000 * rep + number_of_data(name)) # the same data for all forests
	data = draw(name)
	regression = is.numeric(data$y)
	fit = measured(function() if (forest == "default") YARF(data$X, data$y, seed = rep, verbose = FALSE) else
		YARF_tune(data$X, data$y, tune = settings_of[[forest]], seed = rep, verbose = FALSE))
	mod = if (forest == "default") fit$result else fit$result$model
	# RMSE, or the misclassification rate
	error_of = function(y_hat, y) if (regression) sqrt(mean((y_hat - y)^2)) else mean(y_hat != y)
	oob = if (regression) mod$rmse_oob else mod$misclassification_error
	settings = mod$forest$settings
	data.frame(data = name, source = if (name %in% names(real)) "real" else "simulated", task = if (regression) "regression" else "classification",
		n = length(data$y), p = ncol(data$X), rep = rep, forest = forest, error = error_of(predict(mod, data$X_test), data$y_test), oob = oob,
		corrected = if (forest == "default") oob else fit$result$corrected_error, mtry = settings$mtry, nodesize = settings$nodesize,
		sample_fraction = settings$sample_size / mod$n, max_leaves = if (is.null(mod$max_leaves)) Inf else mod$max_leaves,
		max_depth = if (is.null(mod$max_depth)) Inf else mod$max_depth, min_leaf_size = if (is.null(mod$min_leaf_size)) 1 else mod$min_leaf_size, trees = mod$num_trees_completed,
		seconds = fit$seconds, mb = fit$mb)
}

chosen = arg("data", NA)
chosen = if (is.na(chosen)) data_set_names else strsplit(chosen, ";", fixed = TRUE)[[1]]
stopifnot(chosen %in% data_set_names)
invisible(utils::capture.output(set_YARF_num_cores(1)))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) #of the repetitions
jobs = expand.grid(forest = forests, name = chosen, rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), stringsAsFactors = FALSE)
#mc.preschedule = FALSE: a new process for each
results = parallel::mclapply(seq_len(nrow(jobs)), function(i) fit_once(jobs$name[i], jobs$rep[i], jobs$forest[i]), mc.cores = cores, mc.preschedule = FALSE)
failed = !vapply(results, is.data.frame, logical(1))
if (any(failed)){
	stop(sum(failed), " of ", length(failed), " fits failed, first ", jobs$name[which(failed)[1]], ", ", jobs$forest[which(failed)[1]], ": ", results[[which(failed)[1]]])
}
utils::write.csv(do.call(rbind, results), out, row.names = FALSE)
