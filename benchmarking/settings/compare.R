# Fits the default forest, YARF(X, y), and forests with one other setting each (settings.R) to the same training data, and measures their errors on test data, their time
# and their memory.
#
#   Rscript compare.R --reps 40 --cores 4 --out fits.csv [--data "Friedman;sonar"] [--shard 1/4] [--settings max_depth,shrinkage]
#
# Every fit has one thread and a process of its own, in which nothing else was fitted before, so that its memory can be measured. --cores of them run at the
# same time. Linux or macOS; the memory is NA on macOS. Settings that the installed YARF does not have are left out. summarize.R makes the report.
suppressPackageStartupMessages(library(YARF))

args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
reps = as.integer(arg("reps", 40))
cores = as.integer(arg("cores", 4))
out = arg("out", "fits.csv")
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
benchmarking = file.path(here, "..")
source(file.path(benchmarking, "data_sets.R"))
source(file.path(here, "settings.R"))

wanted = strsplit(arg("settings", paste(names(settings), collapse = ",")), ",", fixed = TRUE)[[1]]
stopifnot(wanted %in% names(settings))
wanted = union(wanted, setdiff(vapply(settings[wanted], `[[`, "", "against"), "default"))
there = vapply(settings[wanted], is_there, logical(1))
if (!all(there)) message("This YARF does not have: ", paste(wanted[!there], collapse = ", "))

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
	utils::capture.output(seconds <- system.time(result <- f())[["elapsed"]])
	list(result = result, seconds = seconds, mb = status_mb("VmHWM") - before)
}

data_called = function(name) if (name %in% names(special_data)) special_data[[name]]() else draw(name)
fit_once = function(name, rep, forest){
	set.seed(1e6 + 1000 * rep + if (name %in% names(special_data)) 500 + match(name, names(special_data)) else number_of_data(name)) # the same data for all forests
	data = data_called(name)
	regression = is.numeric(data$y)
	if (forest != "default" && !settings[[forest]]$applies(data$X, data$y)) return("does not apply")
	yarf = function(..., with = "YARF") getExportedValue("YARF", with)(X = data$X, y = data$y, ..., seed = rep, verbose = FALSE)
	fit = measured(function() if (forest == "default") yarf() else settings[[forest]]$fit(yarf))
	mod = fit$result
	y = data$y_test
	y_hat = predict(mod, data$X_test)
	balanced = brier = log_score = NA
	if (!regression){
		balanced = mean(tapply(y_hat != y, droplevels(y), mean)) # the mean of the error rates of the classes
		probabilities = tryCatch(predict(mod, data$X_test, type = "prob"), error = function(e) NULL) # not in all versions
		if (is.matrix(probabilities)){
			is_class = outer(as.character(y), colnames(probabilities), "==")
			brier = mean(rowSums((probabilities - is_class)^2))
			log_score = mean(-log(pmax(rowSums(probabilities * is_class), 0.001))) # one probability of 0 for the true class would make it infinite
		}
	}
	data.frame(data = name, source = if (name %in% names(special_data)) "special" else if (name %in% names(real)) "real" else "simulated", task = if (regression) "regression" else "classification",
		n = length(data$y), p = ncol(data$X), rep = rep, forest = forest, error = if (regression) sqrt(mean((y_hat - y)^2)) else mean(y_hat != y), balanced = balanced, brier = brier, log_score = log_score,
		seconds = fit$seconds, mb = fit$mb, version = as.character(utils::packageVersion("YARF")))
}

chosen = arg("data", NA)
chosen = if (is.na(chosen)) c(data_set_names, names(special_data)) else strsplit(chosen, ";", fixed = TRUE)[[1]]
stopifnot(chosen %in% c(data_set_names, names(special_data)))
invisible(utils::capture.output(set_YARF_num_cores(1)))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) #of the repetitions
jobs = expand.grid(forest = c("default", wanted[there]), name = chosen, rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), stringsAsFactors = FALSE)
# f(i) for each i, each in a new process. mclapply() makes none for one core. This process must never do any matrix algebra, not even in draw(): some libraries for it start threads,
# and in a copy of a process that has them they hang.
apart = function(is, f, cores){
	if (cores > 1) parallel::mclapply(is, f, mc.cores = cores, mc.preschedule = FALSE) else lapply(is, function(i) parallel::mccollect(parallel::mcparallel(f(i)))[[1]])
}
is_classification = stats::setNames(unlist(apart(chosen, function(name) is.factor(data_called(name)$y), cores)), chosen)
task = ifelse(is_classification[jobs$name], "classification", "regression")
jobs = jobs[mapply(function(forest, task, name) forest == "default" || (if (name %in% names(special_data)) name %in% settings[[forest]]$aimed_at else task %in% settings[[forest]]$tasks),
	jobs$forest, task, jobs$name), ]
results = apart(seq_len(nrow(jobs)), function(i) suppressWarnings(fit_once(jobs$name[i], jobs$rep[i], jobs$forest[i])), cores)
failed = !vapply(results, function(r) is.data.frame(r) || identical(r, "does not apply"), logical(1))
if (any(failed)){
	first = which(failed)[1]
	stop(sum(failed), " of ", length(failed), " fits failed, first ", jobs$name[first], ", ", jobs$forest[first], ": ", results[[first]])
}
utils::write.csv(do.call(rbind, Filter(is.data.frame, results)), out, row.names = FALSE)
