#!/usr/bin/env Rscript
# One timing pass of one installed copy of YARF, for scripts/speed/run_ab.sh.
#
# Usage: Rscript scripts/speed/run_bench.R --lib LIBRARY --label base|head --round N [--reps 2] --out timings.csv
# Appends a row for every timing: label, round, rep, workload, op, seconds. The data are simulated, with fixed seeds.
args <- commandArgs(trailingOnly = TRUE)
opts <- list(reps = "2")
for (i in seq(1, length(args), by = 2)) opts[[sub("^--", "", args[i])]] <- args[i + 1]
.libPaths(c(opts$lib, .libPaths()))
suppressPackageStartupMessages(library(YARF, lib.loc = opts$lib))
invisible(capture.output(set_YARF_num_cores(1)))

set.seed(1)
simulate <- function(n, p, missing = 0, levels = 0) {
	X <- matrix(runif(n * p), n)
	if (levels > 0) X <- floor(X * levels)
	y <- 3 * X[, 1] / max(1, levels) + X[, 2]^2 / max(1, levels^2) + rnorm(n, sd = 0.5)
	X[runif(n * p) < missing] <- NA
	list(X = as.data.frame(X), y = y)
}
large <- simulate(10000, 10)
workloads <- list(
	regression = c(large, num_trees = 30),
	ties = c(simulate(500, 13, levels = 20), num_trees = 300),
	missing = c(simulate(5000, 10, missing = 0.1), num_trees = 30),
	wide = c(simulate(300, 1000), num_trees = 60),
	classification = list(X = large$X, y = factor(cut(large$y, 3, labels = FALSE)), num_trees = 40),
	# as users call it: YARF draws the samples itself, and may build up to 10,000 trees but stops at far fewer
	convergence = c(simulate(300, 10), num_trees = NA)
)
# Real data have rounded values and so many ties, which simulated ones have not: a change of the sorting can be faster on these and slower on real data.
# triazine: most features have up to 16 values; wine: some hundred; german: from 2 values to some hundred, two classes
real <- new.env()
utils::data("benchmark_datasets", package = "YARF", envir = real, lib.loc = opts$lib)
last_is_y <- function(data) list(X = data[-ncol(data)], y = as.numeric(data[[ncol(data)]]))
workloads$triazine <- c(last_is_y(real$triazine), num_trees = 300)
workloads$wine <- c(last_is_y(real$wine.white), num_trees = 40)
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])
load(file.path(dirname(normalizePath(script)), "..", "..", "benchmarking", "Data", "german_credit.RData"), real)
workloads$german <- list(X = as.data.frame(real$german_credit$X), y = factor(real$german_credit$y), num_trees = 200)
# without the pauses of YARF_wait(). Base and head can have different names for it: cpp_forest_wait() is from before the C++ interface
wait_for <- function(fit) {
	yarf <- asNamespace("YARF")
	if (exists("cpp_forest_wait", yarf, inherits = FALSE)) yarf$cpp_forest_wait(yarf$forest_pointer(fit)) else yarf$engine("wait", fit)
}
timings <- NULL
for (rep in seq_len(as.integer(opts$reps))) {
	for (name in names(workloads)) {
		w <- workloads[[name]]
		converge <- is.na(w$num_trees)
		bootstrap <- if (!converge) lapply(seq_len(w$num_trees), function(t) (seq_len(nrow(w$X)) * (2 * t + 1)) %% nrow(w$X) + 1)
		fit <- NULL
		seconds <- c(
			fit = system.time({
				invisible(capture.output(fit <- if (converge) {
					YARF(w$X, w$y, fit_until_convergence = TRUE, seed = 1, verbose = FALSE)
				} else {
					YARF(w$X, w$y, num_trees = w$num_trees, bootstrap_indices = bootstrap, seed = 1, calculate_oob_error = FALSE, verbose = FALSE)
				}))
				if (converge) wait_for(fit)
			})[["elapsed"]],
			predict = system.time(for (k in 1:3) predict(fit, w$X))[["elapsed"]]
		)
		timings <- rbind(timings, data.frame(label = opts$label, round = opts$round, rep = rep, workload = name, op = names(seconds), seconds = seconds))
	}
}
write.table(timings, opts$out, sep = ",", row.names = FALSE, col.names = !file.exists(opts$out), append = file.exists(opts$out))
