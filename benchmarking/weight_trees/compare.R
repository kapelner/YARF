# Do weights for the trees, YARF_weight_trees(), make a forest better? Errors on test data, against equal weights, more trees and a simple line, and are the errors that it reports the true ones?
#
#   Rscript compare.R --reps 20 --cores 2 --out fits.csv [--data "Friedman;only noise"] [--shard 1/4]
#
# Each repetition of a data set has one thread and a process of its own, --cores of them at the same time. Linux or macOS. It needs glmnet for the method of the paper with two halves of the data.
# summarize.R makes the report.
suppressPackageStartupMessages(library(YARF))

args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
reps = as.integer(arg("reps", 20))
cores = as.integer(arg("cores", 2))
out = arg("out", "fits.csv")
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
benchmarking = file.path(here, "..")
source(file.path(benchmarking, "data_sets.R"))
stopifnot(requireNamespace("glmnet", quietly = TRUE))

# All of this was fixed before any result was seen
TREES = 500
MANY = 3000 # as many as are fitted for the weights with their errors: 1 + 5 forests
FEW = 100
LEVEL = 0.9
THETAS = c(0, 0.25, 0.5, 0.75, 1)
regressions = c("Friedman", "Friedman, noisy", "Friedman, 20% missing", "linear, 50 features", "automobile", "triazine", "red wine")
classifications = c("Friedman, 2 classes", "Friedman, 4 classes", "german credit", "haberman", "ionosphere")
# Simulations with a known mean: 10 uniform features. The same as in ../boost_once
friedman_mean = function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
known = list(
	"line, little noise" = list(n = 200, sd = 0.2, mean = function(X) 2 * rowSums(X[, 1 : 5])),
	"curves, some noise" = list(n = 500, sd = 1, mean = friedman_mean),
	# here weights should not help: trees are right for steps, or there is more noise than signal, or no signal
	"steps" = list(n = 500, sd = 1, mean = function(X) 5 * (X[, 1] > 0.5) + 3 * (X[, 2] > 0.5)),
	"curves, much noise" = list(n = 500, sd = 10, mean = friedman_mean),
	"only noise" = list(n = 200, sd = 1, mean = function(X) rep(0, nrow(X)))
)
features = function(n) as.data.frame(matrix(runif(n * 10), n))
data_of = function(name, rep){
	if (!(name %in% names(known))){
		set.seed(1e6 + 1000 * rep + number_of_data(name)) # the same data as in ../settings
		return(draw(name))
	}
	s = known[[name]]
	set.seed(1e6 + 1000 * rep + 800 + match(name, names(known)))
	X = features(s$n)
	y = s$mean(X) + rnorm(s$n, sd = s$sd)
	X_test = features(5000)
	list(X = X, y = y, X_test = X_test, y_test = s$mean(X_test) + rnorm(5000, sd = s$sd))
}

seconds_of = function(f){
	gc()
	seconds = system.time(result <- f())[["elapsed"]]
	list(result = result, seconds = seconds)
}

# Algorithm 2 of Shang et al. (2025): the forest from one half of the data, theta and the lasso from the other one
two_halves = function(X, y, X_test, seed){
	set.seed(seed)
	first = sample(length(y), floor(length(y) / 2))
	mod = YARF(X[first, , drop = FALSE], y[first], num_trees = TREES, seed = seed, verbose = FALSE)
	trees = YARF_predict_all_trees(mod, X[-first, , drop = FALSE])
	z = y[-first]
	folds = sample(rep_len(1 : 5, length(z)))
	m = rowMeans(trees)
	lassos = lapply(THETAS[-1], function(theta) glmnet::cv.glmnet(trees, z - (1 - theta) * m, foldid = folds, standardize = FALSE))
	errors = c(mod$rmse_oob^2, vapply(lassos, function(lasso) min(lasso$cvm), 0)) # with theta = 0 the out-of-bag error, as they do
	best = which.min(errors)
	of_test = YARF_predict_all_trees(mod, X_test)
	if (best == 1) return(rowMeans(of_test))
	(1 - THETAS[best]) * rowMeans(of_test) + as.vector(stats::predict(lassos[[best - 1]], of_test, s = "lambda.min"))
}

fit_once = function(name, rep){
	data = data_of(name, rep)
	classes = is.factor(data$y)
	y = data$y_test
	row = function(method, y_hat, seconds, ..., probabilities = NULL){
		extra = utils::modifyList(list(reported = NA, reported_equal = NA, chosen_by = NA, coverage = NA, theta = NA, trees_used = NA, seconds_with_errors = NA), list(...))
		data.frame(data = name, repetition = rep, method = method, n = length(data$y), p = ncol(data$X), error = if (classes) mean(y_hat != y) else sqrt(mean((y - y_hat)^2)),
			brier = if (is.null(probabilities)) NA else mean(rowSums((probabilities - outer(as.integer(y), seq_len(nlevels(y)), "=="))^2)), seconds = seconds, extra, version = as.character(utils::packageVersion("YARF")))
	}
	forest = function(num_trees) seconds_of(function() YARF(data$X, data$y, num_trees = num_trees, seed = rep, verbose = FALSE))
	plain = function(method, fitted) row(method, predict(fitted$result, data$X_test), fitted$seconds, reported = if (classes) fitted$result$misclassification_error else fitted$result$rmse_oob, 
		probabilities = if (classes) predict(fitted$result, data$X_test, type = "prob"))
	usual = forest(TREES)
	weighted = function(name, method, on = usual, with_errors = TRUE){
		quick = seconds_of(function() YARF_weight_trees(on$result, method, calculate_oob_error = FALSE))
		mod = quick$result
		found = list(theta = if (is.null(mod$theta)) NA else mod$theta, trees_used = sum(mod$tree_weights != 0), chosen_by = if (is.null(mod$choices)) NA else min(mod$choices$error))
		if (with_errors){
			slow = seconds_of(function() YARF_weight_trees(on$result, method))
			mod = slow$result
			found = c(found, list(seconds_with_errors = on$seconds + slow$seconds, reported = if (classes) mod$misclassification_error else mod$rmse_oob, reported_equal = if (classes) mod$misclassification_error_equal else mod$rmse_oob_equal))
			if (!classes){
				p = predict(mod, data$X_test, interval = "oob", level = LEVEL)
				found$coverage = mean(p[, "lwr"] <= y & y <= p[, "upr"])
			}
		}
		do.call(row, c(list(name, predict(mod, data$X_test), on$seconds + quick$seconds, probabilities = if (classes) predict(mod, data$X_test, type = "prob")), found))
	}
	few = forest(FEW)
	all = list(plain("forest", usual), plain("forest, 100 trees", few), plain("forest, 3000 trees", forest(MANY)), weighted("oob_error", "oob_error"))
	if (!classes){
		# a line through the out-of-bag predictions: two numbers for the whole forest instead of one for each tree
		line = seconds_of(function() stats::lm(y ~ y_hat, data.frame(y = data$y, y_hat = usual$result$y_oob)))
		halves = seconds_of(function() two_halves(data$X, data$y, data$X_test, rep))
		boosted = seconds_of(function() YARF_boost_once(data$X, data$y, num_trees = TREES, seed = rep, verbose = FALSE, calculate_oob_error = FALSE))
		all = c(all, list(
			weighted("adaptive_lasso", "adaptive_lasso"), weighted("lasso", "lasso", with_errors = FALSE), weighted("mallows", "mallows", with_errors = FALSE), weighted("adaptive_lasso, 100 trees", "adaptive_lasso", few, FALSE),
			row("line", stats::predict(line$result, data.frame(y_hat = predict(usual$result, data$X_test))), usual$seconds + line$seconds),
			row("two halves", halves$result, halves$seconds), row("boosted once", predict(boosted$result, data$X_test), boosted$seconds)))
	}
	do.call(rbind, all)
}

chosen = arg("data", NA)
all_names = c(regressions, names(known), classifications)
chosen = if (is.na(chosen)) all_names else strsplit(chosen, ";", fixed = TRUE)[[1]]
stopifnot(chosen %in% all_names)
invisible(utils::capture.output(set_YARF_num_cores(1)))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) #of the repetitions
jobs = expand.grid(name = chosen, rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), stringsAsFactors = FALSE)
# f(i) for each i, each in a new process. mclapply() makes none for one core. This process must never do any matrix algebra: some libraries for it start threads, and in a copy of a process that has them they hang
apart = function(is, f, cores){
	if (cores > 1) parallel::mclapply(is, f, mc.cores = cores, mc.preschedule = FALSE) else lapply(is, function(i) parallel::mccollect(parallel::mcparallel(f(i)))[[1]])
}
results = apart(seq_len(nrow(jobs)), function(i) fit_once(jobs$name[i], jobs$rep[i]), cores)
failed = !vapply(results, is.data.frame, logical(1))
if (any(failed)){
	first = which(failed)[1]
	stop(sum(failed), " of ", length(failed), " jobs failed, first ", jobs$name[first], ": ", results[[first]])
}
utils::write.csv(do.call(rbind, results), out, row.names = FALSE)
