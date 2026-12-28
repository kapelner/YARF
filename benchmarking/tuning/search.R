# Which combinations of mtry, nodesize, sample_fraction and max_leaves should YARF_tune() try? All of them are about 1,000. Compares, on the simulated data of simulations.R, the errors on
# 20,000 new observations and the time of
#   default   YARF(X, y)
#   two       only mtry and nodesize
#   stages    mtry and nodesize first, then sample_fraction and max_leaves with the best of them
#   30, 60, 120, 240   so many random combinations of all four
#   all       all combinations
#
#   Rscript search.R --reps 20 --cores 8 --out search.csv
suppressPackageStartupMessages(library(YARF))
args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
source(file.path(here, "simulations.R"))
invisible(utils::capture.output(set_YARF_num_cores(1)))
four = c("mtry", "nodesize", "sample_fraction", "max_leaves")
ways = strsplit(arg("ways", "default,two,stages,30,60,120,240,all"), ",")[[1]]

one = function(name, rep, way){
	set.seed(1000 * rep + match(name, names(others)))
	train = others[[name]](300)
	test = others[[name]](20000)
	tuned = function(...) YARF_tune(train$X, train$y, seed = rep, verbose = FALSE, ...)
	seconds = sum(system.time(fit <- switch(way, #of the processor, as other programs may run
		default = list(model = YARF(train$X, train$y, seed = rep, verbose = FALSE)),
		two = tuned(),
		stages = {
			first = tuned()$best
			tuned(tune = four[3 : 4], mtry = first$mtry, nodesize = first$nodesize)
		},
		tuned(tune = four, num_combinations = if (way == "all") 1e6 else as.integer(way))))[1 : 2])
	y_hat = predict(fit$model, test$X)
	data.frame(data = name, regression = is.numeric(train$y), rep = rep, way = way, error = if (is.numeric(train$y)) sqrt(mean((y_hat - test$y)^2)) else mean(y_hat != test$y), seconds = seconds)
}
jobs = expand.grid(way = ways, name = names(others), rep = seq_len(as.integer(arg("reps", 20))), stringsAsFactors = FALSE)
results = parallel::mclapply(seq_len(nrow(jobs)), function(i) one(jobs$name[i], jobs$rep[i], jobs$way[i]), mc.cores = as.integer(arg("cores", 8)), mc.preschedule = FALSE)
failed = !vapply(results, is.data.frame, logical(1))
if (any(failed)) stop(results[[which(failed)[1]]])
results = do.call(rbind, results)
utils::write.csv(results, arg("out", "search.csv"), row.names = FALSE)

#the change of the error against the default (% of the RMSE, or percentage points), with its standard error
usual = results[results$way == "default", ]
at = match(paste(results$data, results$rep), paste(usual$data, usual$rep))
results$change = ifelse(results$regression, 100 * log(results$error / usual$error[at]), 100 * (results$error - usual$error[at]))
results$times = results$seconds / usual$seconds[at]
for (regression in c(TRUE, FALSE)) for (way in setdiff(ways, "default")){
	rows = results[results$way == way & results$regression == regression, ]
	by_rep = tapply(rows$change, rows$rep, mean)
	cat(sprintf("%-15s %-7s change %+.2f (se %.2f)  time x %.1f   %s\n", if (regression) "regression" else "classification", way, mean(by_rep), sd(by_rep) / sqrt(length(by_rep)), exp(mean(log(rows$times))),
		paste(names(m <- tapply(rows$change, rows$data, mean)), sprintf("%+.1f", m), collapse = ", ")))
}
