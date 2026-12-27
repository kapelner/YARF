# Compares what YARF has in common with ranger and randomForest: statistically, as the random numbers differ. Prints tables, and stops if a difference is larger than
# chance and the choices described in the help explain.
#
# Usage: Rscript benchmarking/reference_packages.R [probabilities ...] [--reps 20]
# Needs the packages YARF, ranger and randomForest. A part is run if it is named, or if none is.
args = commandArgs(trailingOnly = TRUE)
at = match("--reps", args)
reps = if (is.na(at)) 20 else as.integer(args[at + 1])
parts = if (is.na(at)) args else args[-c(at, at + 1)]
suppressPackageStartupMessages(library(YARF))
invisible(capture.output(set_YARF_num_cores(4)))
wanted = function(part) length(parts) == 0 || part %in% parts
yarf = function(...) YARF(..., verbose = FALSE)
#mean and standard error of the columns of a matrix with a row for each repetition
table_of = function(results){
	print(round(rbind(mean = colMeans(results), "standard error" = apply(results, 2, sd) / sqrt(nrow(results))), 4))
	invisible(colMeans(results))
}
#do two paired columns differ by more than this share of the first?
about_equal = function(results, a, b, share){
	difference = mean(results[, b] - results[, a])
	stopifnot(abs(difference) <= share * abs(mean(results[, a])))
}

if (wanted("probabilities")){
	cat("Class probabilities: distance from the true ones, Brier and log score for new data\n")
	for (nodesize in c(1, 10, 30)){
		results = t(sapply(1 : reps, function(r){
			set.seed(r)
			n = 2000
			X = as.data.frame(matrix(runif(n * 8), n))
			truth = plogis(5 * X$V1 - 3 * X$V2 + 2 * X$V3 * X$V4 - 1)
			y = factor(ifelse(runif(n) < truth, "yes", "no"))
			train = 1 : 1000
			p = list(
				YARF = predict(yarf(X[train, ], y[train], num_trees = 500, nodesize = nodesize, seed = r), X[-train, ], type = "prob")[, "yes"],
				ranger = predict(ranger::ranger(y = y[train], x = X[train, ], probability = TRUE, num.trees = 500, min.node.size = nodesize, seed = r, num.threads = 4), X[-train, ])$predictions[, "yes"]
			)
			hit = y[-train] == "yes"
			unlist(lapply(p, function(p) c(rmse = sqrt(mean((p - truth[-train])^2)), brier = 2 * mean((p - hit)^2), log = -mean(log(pmax(ifelse(hit, p, 1 - p), 2^-52))))))
		}))
		cat("\nnodesize", nodesize, "\n")
		table_of(results)
		about_equal(results, "ranger.rmse", "YARF.rmse", 0.03)
		about_equal(results, "ranger.brier", "YARF.brier", 0.01)
	}
}
