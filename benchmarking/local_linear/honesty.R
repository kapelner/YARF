# Is the out-of-bag error of YARF_local_linear() that for new data if there are few observations and many features, where the choice of the penalty and of the features could make it too low?
#
#   Rscript honesty.R --reps 100 --cores 2 [--out honesty.csv]
suppressPackageStartupMessages(library(YARF))
args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
reps = as.integer(arg("reps", 100))
invisible(utils::capture.output(set_YARF_num_cores(1)))
truths = list(
	noise = function(X) 0 * X[, 1],
	line = function(X) 2 * rowSums(X[, 1 : 5]),
	bent = function(X) 5 * sin(6 * X[, 1])
)
cases = data.frame(truth = c("noise", "line", "noise", "line", "bent"), n = c(60, 60, 100, 40, 100), p = c(100, 100, 5, 5, 20))
one = function(rep, truth, n, p){
	set.seed(rep)
	X = as.data.frame(matrix(runif((n + 2000) * p), n + 2000))
	y = truths[[truth]](X) + rnorm(n + 2000)
	train = seq_len(n)
	forest = YARF(X[train, ], y[train], num_trees = 200, seed = rep, verbose = FALSE)
	do.call(rbind, lapply(c(FALSE, TRUE), function(stepwise) do.call(rbind, lapply(list(0.01, "oob"), function(penalty){
		mod = YARF_local_linear(forest, stepwise = stepwise, penalty = penalty)
		corrected = mod$rmse_oob_corrected
		data.frame(truth, n, p, stepwise, penalty = as.character(penalty), mse = mean((y[-train] - predict(mod, X[-train, ]))^2), oob = mod$rmse_oob^2, corrected = if (is.null(corrected)) NA else corrected^2, r_squared = mod$pseudo_rsq_oob)
	}))))
}
results = do.call(rbind, lapply(seq_len(nrow(cases)), function(i) do.call(rbind, parallel::mclapply(seq_len(reps), one, cases$truth[i], cases$n[i], cases$p[i], mc.cores = as.integer(arg("cores", 2))))))
if (!is.na(arg("out", NA))) utils::write.csv(results, arg("out", NA), row.names = FALSE)
cat(reps, "repetitions. The means of both errors are compared, with the standard error of the difference.\n\n")
cat("| truth | n | features | stepwise | penalty | out-of-bag MSE, % above that for new data | corrected | out-of-bag R^2 |\n|---|---|---|---|---|---|---|---|\n")
key = with(results, paste(match(truth, names(truths)), n, p, stepwise, penalty))
for (d in split(results, factor(key, unique(key)))){
	above = function(x) if (anyNA(x)) "" else sprintf("%+.1f (%.1f)", 100 * (mean(x) / mean(d$mse) - 1), 100 * stats::sd(x - d$mse) / sqrt(nrow(d)) / mean(d$mse))
	cat(sprintf("| %s | %d | %d | %s | %s | %s | %s | %.2f |\n", d$truth[1], d$n[1], d$p[1], if (d$stepwise[1]) "yes" else "no", d$penalty[1], above(d$oob), above(d$corrected), mean(d$r_squared)))
}
