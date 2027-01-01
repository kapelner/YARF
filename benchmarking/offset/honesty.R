# Are the out-of-bag errors of YARF_offset() those for new data, also with few observations and many features, and if the penalty was chosen by them?
#
#   Rscript honesty.R --reps 200 --cores 2
#
# Prints a table: by how many % the out-of-bag mean squared error is above that for 1000 new observations, with its standard error, for a penalty that is given and for one that is chosen, without and with the
# correction for the choice; and the out-of-bag R^2. Forests of 200 trees.
suppressPackageStartupMessages(library(YARF))
args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else as.integer(args[at + 1])
}
reps = arg("reps", 200)
cores = arg("cores", 2)
invisible(utils::capture.output(set_YARF_num_cores(1)))

truths = list(line = function(X) 2 * rowSums(X[1 : 5]), noise = function(X) 0 * X[, 1], bent = function(X) 4 * abs(X[, 1] - 0.5) + 2 * X[, 2])
settings = data.frame(truth = c("line", "noise", "line", "bent"), n = c(60, 60, 40, 100), p = c(100, 100, 5, 20))

once = function(setting, rep){
	set.seed(5000 + rep)
	draw = function(n){
		X = as.data.frame(matrix(runif(n * setting$p), n))
		list(X = X, y = truths[[setting$truth]](X) + rnorm(n, sd = 0.5))
	}
	train = draw(setting$n)
	new = draw(1000)
	unlist(lapply(list(given = 0.01, regression = "regression", sum = "sum"), function(penalty){
		mod = YARF_offset(train$X, train$y, penalty = penalty, num_trees = 200, seed = rep, verbose = FALSE)
		c(new = mean((new$y - predict(mod, new$X))^2), oob = mod$rmse_oob^2, corrected = if (is.null(mod$rmse_oob_corrected)) NA else mod$rmse_oob_corrected^2, r_squared = mod$pseudo_rsq_oob)
	}))
}
cat("| truth | n | features | penalty | out-of-bag MSE, % above that for new data | corrected | out-of-bag R^2 |\n|---|---|---|---|---|---|---|\n")
for (s in seq_len(nrow(settings))){
	results = simplify2array(parallel::mclapply(seq_len(reps), function(rep) once(settings[s, ], rep), mc.cores = cores))
	stopifnot(is.numeric(results))
	for (penalty in c("given", "regression", "sum")){
		of = function(what) results[paste0(penalty, ".", what), ]
		above = function(what){
			d = 100 * (of(what) - of("new")) / mean(of("new"))
			if (anyNA(d)) "" else sprintf("%+.1f (%.1f)", mean(d), stats::sd(d) / sqrt(reps))
		}
		cat("|", paste(settings$truth[s], settings$n[s], settings$p[s], if (penalty == "given") "0.01" else penalty, above("oob"), above("corrected"), sprintf("%.2f", mean(of("r_squared"))), sep = " | "), "|\n")
	}
}
