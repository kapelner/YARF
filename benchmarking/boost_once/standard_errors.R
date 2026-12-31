# Why predict() of a one-step boosted forest has no standard errors: the variance estimate of Ghosal and Hooker (2020), equation 3.8, against the true variance over new training data.
#
#   Rscript standard_errors.R --reps 40 --cores 2 --out variances.csv
#
# For 20 fixed points, the variance of the prediction over the repetitions, each with new training data, is the true one. Three estimates of it, each from one fit, with N the times that an observation is in the
# sample of a tree and T the prediction of the tree, a covariance and a variance over the B trees of a stage:
#   paper      sum_i (cov(N_i, T) of the first forest + the same of the second)^2 + (var(T) of the first + of the second) / B
#   corrected  the first part minus what the noise of B trees adds to it on average (Wager, Hastie and Efron, 2014), as in predict(se = TRUE)
#   scaled     corrected, and for samples without replacement of size k times (n / (n - k))^2, as in predict(se = TRUE)
# and the same for the first forest alone, for which they are known to work.
suppressPackageStartupMessages(library(YARF))
args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
reps = as.integer(arg("reps", 40))
cores = as.integer(arg("cores", 2))
out = arg("out", "variances.csv")
TREES = 2000
sums_of_squares = function(m) rowSums(m^2)

signals = list("line" = function(X) 2 * rowSums(X[, 1 : 5]), "only noise" = function(X) rep(0, nrow(X)))
configurations = expand.grid(signal = names(signals), n = c(100, 400), samples = c("bootstrap", "20%", "50%"), stringsAsFactors = FALSE)
features = function(n) as.data.frame(matrix(runif(n * 10), n))

estimate = function(signal, n, samples, rep){
	set.seed(1)
	points = features(20)
	set.seed(1000 * rep + n)
	X = features(n)
	y = signals[[signal]](X) + rnorm(n)
	share = if (samples == "bootstrap") 0 else as.numeric(sub("%", "", samples)) / 100
	how = if (share > 0) list(replace = FALSE, sample_fraction = share)
	mod = do.call(YARF_boost_once, c(list(X, y, num_trees = TREES, seed = rep, calculate_oob_error = FALSE, verbose = FALSE), how))
	parts = lapply(mod$forests, function(forest){
		N = vapply(forest$bootstrap_indices, tabulate, integer(n), nbins = n)
		N = N - rowMeans(N)
		T = YARF_predict_all_trees(forest, points)
		T = T - rowMeans(T)
		v = rowMeans(T^2)
		list(covariances = tcrossprod(T, N) / TREES, v = v, noise = v * sum(rowMeans(N^2)) / TREES)
	})
	estimates = function(of){
		covariances = Reduce(`+`, lapply(of, `[[`, "covariances"))
		of_trees = Reduce(`+`, lapply(of, `[[`, "v")) / TREES
		corrected = sums_of_squares(covariances) - Reduce(`+`, lapply(of, `[[`, "noise"))
		cbind(paper = sums_of_squares(covariances) + of_trees, corrected = corrected, scaled = corrected / (1 - share)^2)
	}
	of_first = predict(mod$forests$first, points)
	rbind(
		data.frame(signal, n, samples, repetition = rep, model = "boosted", point = 1 : 20, y_hat = predict(mod, points), estimates(parts)),
		data.frame(signal, n, samples, repetition = rep, model = "first forest", point = 1 : 20, y_hat = of_first, estimates(parts[1]))
	)
}
invisible(utils::capture.output(set_YARF_num_cores(1)))
jobs = merge(configurations, data.frame(rep = seq_len(reps)))
#each in a new process, which alone does matrix algebra: see compare.R
apart = function(is, f, cores){
	if (cores > 1) parallel::mclapply(is, f, mc.cores = cores, mc.preschedule = FALSE) else lapply(is, function(i) parallel::mccollect(parallel::mcparallel(f(i)))[[1]])
}
results = apart(seq_len(nrow(jobs)), function(i) suppressWarnings(estimate(jobs$signal[i], jobs$n[i], jobs$samples[i], jobs$rep[i])), cores)
failed = !vapply(results, is.data.frame, logical(1))
if (any(failed)) stop(sum(failed), " jobs failed, first: ", results[[which(failed)[1]]])
all = do.call(rbind, results)
utils::write.csv(all, out, row.names = FALSE)

ratios = do.call(rbind, lapply(split(all, list(all$samples, all$n, all$signal, all$model), drop = TRUE), function(d){
	true = mean(tapply(d$y_hat, d$point, stats::var))
	data.frame(d[1, c("model", "signal", "n", "samples")], paper = mean(d$paper) / true, corrected = mean(d$corrected) / true, scaled = mean(d$scaled) / true)
}))
ratios[5 : 7] = round(ratios[5 : 7], 2)
cat("The mean estimate, divided by the true variance:\n\n")
cat("| model | signal | n | samples | paper | corrected | scaled |\n|---|---|---|---|---|---|---|\n")
cat(paste0("| ", apply(ratios, 1, function(row) paste(trimws(row), collapse = " | ")), " |"), sep = "\n")
