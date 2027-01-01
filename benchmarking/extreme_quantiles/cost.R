# Seconds of type = "extreme" and "quantiles" with one thread, for 1 and for 1000 new rows: Rscript cost.R
suppressPackageStartupMessages(library(YARF))
invisible(utils::capture.output(set_YARF_num_cores(1)))
seconds = function(f) round(stats::median(replicate(3, system.time(f())[["elapsed"]])), 2)
cat("| observations | nodesize | fit | quantiles, 1000 rows | extreme, 1 row | extreme, 1000 rows |\n|---|---|---|---|---|---|\n")
for (n in c(1000, 5000, 20000)){
	set.seed(n)
	features = function(n) as.data.frame(matrix(stats::runif(n * 10, -1, 1), n))
	X = features(n)
	y = 5 * X[, 1] + (1.5 + X[, 1]) * stats::rt(n, 4)
	new = features(1000)
	for (nodesize in c(5, 40)){
		fit = system.time(forest <- YARF(X, y, num_trees = 500, nodesize = nodesize, seed = 1, verbose = FALSE))[["elapsed"]]
		of = function(type, rows) seconds(function() predict(forest, new[seq_len(rows), ], type = type, quantiles = 0.99))
		cat("|", paste(c(n, nodesize, round(fit, 1), of("quantiles", 1000), of("extreme", 1), of("extreme", 1000)), collapse = " | "), "|\n")
	}
}
