# What a prediction of YARF_local_linear() costs, by the number of observations and of features in the regressions
#
#   Rscript cost.R [--cores 1]
suppressPackageStartupMessages(library(YARF))
args = commandArgs(trailingOnly = TRUE)
invisible(utils::capture.output(set_YARF_num_cores(if (length(args) == 2) as.integer(args[2]) else 1L)))
cat("Milliseconds for each new observation, with 500 trees, and seconds for the out-of-bag errors of all nine penalties\n\n| n | features | forest | local | out of bag |\n|---|---|---|---|---|\n")
for (n in c(500, 5000, 20000)) for (p in c(5, 20, 50)){
	set.seed(1)
	X = as.data.frame(matrix(runif(n * p), n))
	forest = YARF(X, 5 * sin(6 * X$V1) + X$V2 + rnorm(n), num_trees = 500, seed = 1, verbose = FALSE, calculate_oob_error = FALSE)
	seconds = function(expr) sum(system.time(expr)[c("user.self", "sys.self")]) #of the processor
	fitted = seconds(model <- YARF_local_linear(forest, penalty = "oob"))
	model = YARF_local_linear(forest, penalty = 0.01) #with slopes in any case
	new = as.data.frame(matrix(runif(1000 * p), 1000))
	cat(sprintf("| %d | %d | %.2f | %.2f | %.1f |\n", n, p, seconds(predict(forest, new)), seconds(predict(model, new)), fitted))
}
