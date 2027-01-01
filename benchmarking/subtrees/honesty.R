# Why the usual out-of-bag error is not honest for averaged prunings: two errors of YARF_aggregate_subtrees() with eta = 1000, in % of the RMSE for new data
#   usual     each observation is predicted by the trees that did not have it, but with weights that it has helped to choose
#   reported  rmse_oob: the same trees, with the weights that do not know the observation
#
#   Rscript honesty.R [repetitions, 20]
suppressPackageStartupMessages(library(YARF))
# private functions of the version that has YARF_aggregate_subtrees(), see README.md. Newer versions do not have them
node_ids = utils::getFromNamespace("cpp_forest_node_ids", "YARF")
tree_nodes = utils::getFromNamespace("cpp_tree_nodes", "YARF")
reps = as.integer(c(commandArgs(trailingOnly = TRUE), 20)[1])
invisible(utils::capture.output(set_YARF_num_cores(1)))
friedman = function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
cases = list("only noise" = list(mean = function(X) rep(0, nrow(X)), sd = 1), "curves, much noise" = list(mean = friedman, sd = 10), "curves, some noise" = list(mean = friedman, sd = 1))
one = function(case, n, rep){
	set.seed(5e6 + rep)
	X = as.data.frame(matrix(runif(n * 10), n))
	y = case$mean(X) + rnorm(n, sd = case$sd)
	X_test = as.data.frame(matrix(runif(20000), 2000))
	y_test = case$mean(X_test) + rnorm(2000, sd = case$sd)
	mod = YARF(X, y, num_trees = 100, seed = rep, verbose = FALSE)
	averaged = YARF_aggregate_subtrees(mod, 1000)
	pointer = YARF:::forest_pointer(mod)
	leaves = node_ids(pointer, mod$model_matrix_training_data, TRUE, 1L) # -1: not out of bag
	sums = counts = rep(0, n)
	before = 0
	for (t in 1 : 100){
		ids = tree_nodes(pointer, t - 1L)$id # in the order of `values`
		out = which(leaves[, t] >= 0)
		sums[out] = sums[out] + averaged$values[before + match(leaves[out, t], ids)]
		counts[out] = counts[out] + 1
		before = before + length(ids)
	}
	truth = sqrt(mean((y_test - predict(averaged, X_test))^2))
	100 * (c(usual = sqrt(mean((y - sums / counts)^2, na.rm = TRUE)), reported = averaged$rmse_oob) / truth - 1)
}
for (name in names(cases)) for (n in c(100, 500)){
	errors = vapply(seq_len(reps), function(rep) one(cases[[name]], n, rep), numeric(2))
	cat(sprintf("| %s | %d | %s |\n", name, n, paste(sprintf("%+.1f (%.1f)", rowMeans(errors), apply(errors, 1, stats::sd) / sqrt(reps)), collapse = " | ")))
}
