# Does the average over all prunings of each tree, YARF_aggregate_subtrees(), make a forest better? Errors on test data, against simpler ways to less noisy trees and a line through the predictions, and are the errors that it reports the true ones?
#
#   Rscript compare.R --reps 20 --cores 2 --out fits.csv [--data "Friedman;only noise"] [--shard 1/4]
#
# Each repetition of a data set has one thread and a process of its own, --cores of them at the same time. Linux or macOS. summarize.R makes the report.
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

# All of this was fixed before any result was seen
TREES = 500
LEVEL = 0.9
NODESIZES = c(1, 5, 10, 20, 40, 80)
regressions = c("Friedman", "Friedman, noisy", "Friedman, 20% missing", "linear, 50 features", "automobile", "triazine", "red wine")
classifications = c("Friedman, 2 classes", "Friedman, 4 classes", "german credit", "haberman", "ionosphere", "transfusion")
# Simulations with a known truth: 10 uniform features. The regressions are the same as in ../boost_once and ../weight_trees
friedman_mean = function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
known = list(
	# here the average should not help: deep trees are right for smooth signals with little noise
	"line, little noise" = list(n = 200, sd = 0.2, mean = function(X) 2 * rowSums(X[, 1 : 5])),
	"curves, some noise" = list(n = 500, sd = 1, mean = friedman_mean),
	# here it should: small trees are right for steps, and deep ones follow the noise
	"steps" = list(n = 500, sd = 1, mean = function(X) 5 * (X[, 1] > 0.5) + 3 * (X[, 2] > 0.5)),
	"curves, much noise" = list(n = 500, sd = 10, mean = friedman_mean),
	"only noise" = list(n = 200, sd = 1, mean = function(X) rep(0, nrow(X)))
)
known_classes = list( # the probability of the second class
	"classes: a line, no noise" = list(n = 500, p = function(X) as.numeric(rowSums(X[, 1 : 3]) > 1.5)), # it should not help
	"classes: steps" = list(n = 500, p = function(X) ifelse(X[, 1] > 0.5, 0.8, 0.2)), # it should help
	"classes: only noise" = list(n = 500, p = function(X) rep(0.5, nrow(X)))
)
features = function(n) as.data.frame(matrix(runif(n * 10), n))
data_of = function(name, rep){
	if (!(name %in% c(names(known), names(known_classes)))){
		set.seed(1e6 + 1000 * rep + number_of_data(name)) # the same data as in ../settings
		return(draw(name))
	}
	set.seed(1e6 + 1000 * rep + 800 + match(name, c(names(known), names(known_classes))))
	if (name %in% names(known)){
		s = known[[name]]
		X = features(s$n)
		y = s$mean(X) + rnorm(s$n, sd = s$sd)
		X_test = features(5000)
		truth = s$mean(X_test)
		return(list(X = X, y = y, X_test = X_test, y_test = truth + rnorm(5000, sd = s$sd), truth = truth))
	}
	s = known_classes[[name]]
	X = features(s$n)
	X_test = features(5000)
	draw_classes = function(X) factor(ifelse(runif(nrow(X)) < s$p(X), "yes", "no"), levels = c("no", "yes"))
	list(X = X, y = draw_classes(X), X_test = X_test, y_test = draw_classes(X_test), truth = cbind(1 - s$p(X_test), s$p(X_test)))
}

seconds_of = function(f){
	gc()
	seconds = system.time(result <- f())[["elapsed"]]
	list(result = result, seconds = seconds)
}

fit_once = function(name, rep){
	data = data_of(name, rep)
	classes = is.factor(data$y)
	y = data$y_test
	# prediction: numbers, or for classes probabilities. y_hat: the classes, if they are not the most likely ones
	row = function(method, prediction, seconds, ..., y_hat = NULL){
		extra = utils::modifyList(list(reported = NA, coverage = NA, chosen = NA), list(...))
		scores = if (classes){
			at = cbind(seq_along(y), as.integer(y))
			if (is.null(y_hat)) y_hat = levels(y)[max.col(prediction, "first")]
			data.frame(error = mean(y_hat != y), brier = mean(rowSums((prediction - outer(as.integer(y), seq_len(nlevels(y)), "=="))^2)), log_score = mean(-log(pmax(prediction[at], 2^-52))), of_truth = if (is.null(data$truth)) NA else sqrt(mean((prediction[, 2] - data$truth[, 2])^2)))
		} else data.frame(error = sqrt(mean((y - prediction)^2)), brier = NA, log_score = NA, of_truth = if (is.null(data$truth)) NA else sqrt(mean((data$truth - prediction)^2)))
		data.frame(data = name, repetition = rep, method = method, n = length(data$y), p = ncol(data$X), scores, seconds = seconds, extra, version = as.character(utils::packageVersion("YARF")))
	}
	forest = function(...) YARF(data$X, data$y, num_trees = TREES, seed = rep, verbose = FALSE, ...)
	usual = seconds_of(forest)
	mod = usual$result
	averaged = function(method, ...){
		found = seconds_of(function() YARF_aggregate_subtrees(mod, ...))
		one = found$result
		coverage = if (classes) NA else {
			p = predict(one, data$X_test, interval = "oob", level = LEVEL)
			mean(p[, "lwr"] <= y & y <= p[, "upr"])
		}
		list(model = one, row = row(method, predict(one, data$X_test, type = if (classes) "prob" else "response"), usual$seconds + found$seconds, reported = if (classes) one$log_score_oob else one$rmse_oob, coverage = coverage, chosen = one$eta))
	}
	chosen = averaged("average")
	paper = averaged("average, eta = 1", eta = 1)
	# the nodesize with the lowest error out of bag, of forests with as many trees each
	tuned = seconds_of(function(){
		models = lapply(NODESIZES, function(nodesize) forest(nodesize = nodesize))
		errors = vapply(models, function(model) if (classes) YARF_update_with_oob_results(model, probabilities = TRUE)$log_score_oob else model$rmse_oob, 0)
		list(model = models[[which.min(errors)]], nodesize = NODESIZES[which.min(errors)])
	})
	if (classes){
		probabilities = function(model) predict(model, data$X_test, type = "prob")
		# the counterpart of the line: a logistic regression on the probabilities out of bag, two numbers for each class
		calibrated = seconds_of(function() suppressWarnings(YARF_calibrate(mod)))
		return(rbind(
			row("forest", probabilities(mod), usual$seconds, reported = YARF_update_with_oob_results(mod, probabilities = TRUE)$log_score_oob, y_hat = predict(mod, data$X_test)),
			chosen$row, paper$row,
			row("nodesize tuned", probabilities(tuned$result$model), tuned$seconds, chosen = tuned$result$nodesize, y_hat = predict(tuned$result$model, data$X_test)),
			row("calibrated", probabilities(calibrated$result), usual$seconds + calibrated$seconds)))
	}
	line_through = function(y_oob, prediction) stats::predict(stats::lm(y ~ y_hat, data.frame(y = data$y, y_hat = y_oob)), data.frame(y_hat = prediction))
	line = seconds_of(function() line_through(mod$y_oob, predict(mod, data$X_test)))
	of_forest = row("forest", predict(mod, data$X_test), usual$seconds, reported = mod$rmse_oob)
	both = row("average and line", line_through(chosen$model$y_oob, predict(chosen$model, data$X_test)), chosen$row$seconds)
	# these two change the trees, so each has a copy
	trimmed = {
		copy = forest()
		found = seconds_of(function() prune_YARF_model(copy, prune = "alpha"))
		row("trimmed", predict(found$result, data$X_test), usual$seconds + found$seconds, chosen = found$result$pruning$alpha)
	}
	shrunk = {
		found = seconds_of(function() YARF_shrink(mod))
		row("shrunk", predict(found$result, data$X_test), usual$seconds + found$seconds, chosen = found$result$shrinkage$lambda)
	}
	rbind(of_forest, chosen$row, paper$row, row("nodesize tuned", predict(tuned$result$model, data$X_test), tuned$seconds, chosen = tuned$result$nodesize), shrunk, trimmed, row("line", line$result, usual$seconds + line$seconds), both)
}

chosen = arg("data", NA)
all_names = c(regressions, names(known), classifications, names(known_classes))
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
