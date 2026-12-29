# Are the standard errors of predict(se = TRUE) right? Draws training data again and again, and predicts the same 100 new observations each time. The spread of the predictions over these training sets is
# what the standard errors of each single forest should say.
#
#   Rscript predictions.R --reps 200 --cores 4 --out fits [--data "regression, n = 200"] [--shard 1/4]
#
# Writes fits-predictions.csv, with a row for each observation, repetition, number of trees and kind of standard error. Every fit uses one thread; repetitions run at the same time on --cores processes.
# summarize_predictions.R makes the report.
suppressPackageStartupMessages(library(YARF))
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
source(file.path(here, "common.R"))

features = function(n) as.data.frame(matrix(runif(n * 5), n))
friedman = function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
chance = function(X) stats::plogis((friedman(X) - 14) / 1.5)
regression = function(n, ...) list(n = n, truth = friedman, draw = function(X) friedman(X) + rnorm(nrow(X)), arguments = list(...))
probabilities = function(n, ...) list(n = n, truth = chance, draw = function(X) factor(runif(nrow(X)) < chance(X)), arguments = list(nodesize = 10, ...))
settings = list(
	"regression, n = 200" = regression(200),
	"regression, n = 1000" = regression(1000),
	"regression, n = 200, half without replacement" = regression(200, replace = FALSE, sample_fraction = 0.5),
	"regression, n = 1000, a tenth without replacement" = regression(1000, replace = FALSE, sample_fraction = 0.1),
	"probabilities, n = 200" = probabilities(200),
	"probabilities, n = 1000" = probabilities(1000)
)
TREES_PER_OBSERVATION = c(1, 5)
set.seed(1)
new = features(100)

fit_once = function(name, rep){
	set.seed(1e6 + 1000 * rep + match(name, names(settings)))
	setting = settings[[name]]
	X = features(setting$n)
	y = setting$draw(X)
	classification = is.factor(y)
	rows = lapply(TREES_PER_OBSERVATION, function(times){
		mod = do.call(YARF, c(list(X = X, y = y, num_trees = times * setting$n, seed = rep, calculate_oob_error = FALSE, verbose = FALSE), setting$arguments))
		kinds = list(infjack = list(), calibrated = list(se_calibrate = TRUE))
		if (!classification) kinds$jack = list(se_method = "jack")
		do.call(rbind, lapply(names(kinds), function(kind){
			found = suppressWarnings(do.call(predict, c(list(mod, new, type = if (classification) "prob" else "response", se = TRUE), kinds[[kind]])))
			last = function(values) if (classification) values[, 2] else values
			data.frame(setting = name, trees = times, rep = rep, row = seq_len(nrow(new)), kind = kind, truth = setting$truth(new), prediction = last(found$fit), standard_error = last(found$se.fit))
		}))
	})
	list(predictions = do.call(rbind, rows))
}

run_study(fit_once, names(settings), 200)
