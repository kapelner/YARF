# Fits forests to the same training data and compares their errors on test data:
#   default    YARF(X, y)
#   converged  YARF(X, y, fit_until_convergence = TRUE)
#   tight      the same with half of the default tolerance
#
#   Rscript compare.R --reps 40 --cores 4 --out fits.csv [--data "Friedman;sonar"] [--shard 1/4]
#
# All get the same seed, so their first trees are the same and only the number of trees differs. Every fit uses one thread;
# repetitions run at the same time on --cores processes. summarize.R makes the report.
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

compare_once = function(name, rep){
	set.seed(1e6 + 1000 * rep + number_of_data(name))
	data = draw(name)
	regression = is.numeric(data$y)
	# 1 - R^2 with the variance of the training responses, which is the unit of the tolerance, or the misclassification rate
	error = function(mod){
		y_hat = predict(mod, data$X_test)
		if (regression) mean((y_hat - data$y_test)^2) / mean((data$y - mean(data$y))^2) else mean(y_hat != data$y_test)
	}
	build = function(...){
		seconds = system.time({
			utils::capture.output(mod <- suppressWarnings(YARF(data$X, data$y, seed = rep, verbose = FALSE, ...)))
			YARF:::cpp_forest_wait(YARF:::forest_pointer(mod))
		})[["elapsed"]]
		status = YARF:::cpp_forest_status(YARF:::forest_pointer(mod))
		list(error = error(mod), trees = status$num_trees_completed, seconds = seconds, converged = status$converged, tolerance = mod$tolerance)
	}
	converged = build(fit_until_convergence = TRUE)
	fits = list(default = build(), converged = converged, tight = build(fit_until_convergence = TRUE, tolerance = converged$tolerance / 2))
	do.call(rbind, lapply(names(fits), function(forest) data.frame(
		data = name, source = if (name %in% names(real)) "real" else "simulated", task = if (regression) "regression" else "classification",
		n = length(data$y), p = ncol(data$X), rep = rep, forest = forest, fits[[forest]]
	)))
}

chosen = arg("data", NA)
chosen = if (is.na(chosen)) data_set_names else strsplit(chosen, ";", fixed = TRUE)[[1]]
stopifnot(chosen %in% data_set_names)
invisible(utils::capture.output(set_YARF_num_cores(1)))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) #of the repetitions
jobs = expand.grid(name = chosen, rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), stringsAsFactors = FALSE)
results = parallel::mclapply(seq_len(nrow(jobs)), function(i) compare_once(jobs$name[i], jobs$rep[i]), mc.cores = cores, mc.preschedule = FALSE)
failed = vapply(results, inherits, logical(1), "try-error")
if (any(failed)){
	stop(sum(failed), " of ", length(failed), " comparisons failed, first ", jobs$name[which(failed)[1]], ": ", results[[which(failed)[1]]])
}
utils::write.csv(do.call(rbind, results), out, row.names = FALSE)
