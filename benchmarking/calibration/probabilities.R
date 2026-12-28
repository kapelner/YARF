# Do the class probabilities of YARF come true? Fits forests to simulated data, whose true probabilities are known, and to real data, and compares what they say with
# what happens. ranger does the same for comparison, with the same numbers of trees and features and the same nodesize.
#
#   Rscript probabilities.R --reps 40 --cores 4 --out fits [--data "smooth;sonar"] [--shard 1/4]
#
# Writes fits-scores.csv, with a row for each forest, and fits-bins.csv, with the counts for the reliability curves. Every fit uses one thread; repetitions run at the same
# time on --cores processes. summarize_probabilities.R makes the report.
suppressPackageStartupMessages(library(YARF))
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
source(file.path(here, "common.R"))
benchmarking = file.path(here, "..")
source(file.path(benchmarking, "data_sets.R"))

N_TRAIN = 1000
N_TEST = 4000
NUM_TREES = 500
uniform = function(n, p) as.data.frame(matrix(runif(n * p), n))
two = function(X, chance) list(X = X, truth = cbind(no = 1 - chance, yes = chance))
#each gives the features and the true probabilities of the classes
known = list(
	"smooth" = function(n){
		X = uniform(n, 8)
		two(X, plogis(5 * X$V1 - 3 * X$V2 + 2 * X$V3 * X$V4 - 1))
	},
	"steps" = function(n){
		X = uniform(n, 8)
		two(X, ifelse(X$V1 > 0.5, 0.9, ifelse(X$V2 > 0.5, 0.5, 0.1)))
	},
	"rare class" = function(n){
		X = uniform(n, 8)
		two(X, plogis(6 * X$V1 + 4 * X$V2 - 9))
	},
	"only noise" = function(n) two(uniform(n, 8), rep(0.3, n)),
	"missing values" = function(n){ #more often missing where the class is likely
		X = uniform(n, 8)
		chance = plogis(5 * X$V1 - 3 * X$V2)
		X$V1[runif(n) < ifelse(X$V1 > 0.7, 0.5, 0.1)] = NA
		two(X, chance)
	},
	"3 classes" = function(n){
		X = uniform(n, 8)
		odds = exp(cbind(a = 4 * X$V1, b = 4 * X$V2, c = 2 + 2 * X$V3 * X$V4))
		list(X = X, truth = odds / rowSums(odds))
	}
)
#Given the features, the truth of a home with a missing value is an average over what the value may be. So only the scores can be judged there, not the distance from the truth.
no_truth = "missing values"
draw_classes = function(truth) factor(colnames(truth)[1 + rowSums(runif(nrow(truth)) > t(apply(truth, 1, cumsum)))], levels = colnames(truth))
real_classes = names(real)[vapply(real, function(data) is.factor(data$y), logical(1))]

draw_data = function(name){
	if (name %in% names(known)){
		all = known[[name]](N_TRAIN + N_TEST)
		y = draw_classes(all$truth)
		train = seq_len(N_TRAIN)
		return(list(X = all$X[train, ], y = y[train], X_test = all$X[-train, ], y_test = y[-train], truth = if (!(name %in% no_truth)) all$truth[-train, ]))
	}
	data = draw(name)
	#a column for each level of a factor, as YARF has it, so that mtry means the same for both packages
	matrix_of = function(X) as.data.frame(stats::model.matrix(~ . - 1, stats::model.frame(~ ., X, na.action = stats::na.pass)))
	both = matrix_of(rbind(data$X, data$X_test))
	names(both) = make.names(names(both), unique = TRUE)
	train = seq_along(data$y)
	list(X = both[train, , drop = FALSE], y = data$y, X_test = both[-train, , drop = FALSE], y_test = data$y_test)
}

BINS = 10
judge = function(p, y, truth = NULL){
	happened = outer(as.integer(y), seq_len(ncol(p)), `==`) + 0
	of_class = p[cbind(seq_along(y), as.integer(y))]
	bin = pmin(floor(p * BINS), BINS - 1)
	sums = function(values) as.vector(tapply(values, factor(bin, 0 : (BINS - 1)), sum, default = 0))
	bins = data.frame(bin = 0 : (BINS - 1), count = sums(p * 0 + 1), said = sums(p), happened = sums(happened))
	list(scores = data.frame(brier = mean(rowSums((p - happened)^2)), log = -mean(log(pmax(of_class, 2^-52))), impossible = sum(of_class == 0),
		#the mean distance between what is said and what happens, over the bins
		calibration_error = sum(abs(bins$said - bins$happened)) / sum(bins$count), mean_said = mean(p[, ncol(p)]), mean_happened = mean(happened[, ncol(p)]),
		distance_from_truth = if (is.null(truth)) NA else sqrt(mean((p - truth)^2))), bins = bins)
}

fit_once = function(name, rep){
	set.seed(1e6 + 1000 * rep + match(name, c(names(known), real_classes)))
	data = draw_data(name)
	mtry = max(1, floor(sqrt(ncol(data$X))))
	results = list()
	for (nodesize in c(1, 30)){
		mod = YARF(data$X, data$y, num_trees = NUM_TREES, mtry = mtry, nodesize = nodesize, seed = rep, calculate_oob_error = FALSE, verbose = FALSE)
		mod = YARF_update_with_oob_results(mod, probabilities = TRUE)
		theirs = ranger::ranger(x = data$X, y = data$y, probability = TRUE, num.trees = NUM_TREES, mtry = mtry, min.node.size = nodesize, seed = rep, num.threads = 1)
		judged = list(
			"YARF" = judge(predict(mod, data$X_test, type = "prob"), data$y_test, data$truth),
			"YARF, out of bag" = judge(mod$prob_oob, data$y),
			"ranger" = judge(stats::predict(theirs, data$X_test, num.threads = 1)$predictions[, levels(data$y)], data$y_test, data$truth)
		)
		#the scores that the package itself tells must be those of its probabilities
		own = judged[["YARF, out of bag"]]$scores
		stopifnot(isTRUE(all.equal(c(mod$brier_score_oob, mod$log_score_oob), c(own$brier, own$log), tolerance = 1e-9)), mod$num_zero_prob_oob == own$impossible)
		for (forest in names(judged)){
			about = data.frame(data = name, source = if (name %in% names(known)) "simulated" else "real", n = length(data$y), p = ncol(data$X), classes = nlevels(data$y), rep = rep,
				nodesize = nodesize, forest = forest)
			results[[length(results) + 1]] = list(scores = cbind(about, judged[[forest]]$scores), bins = cbind(about[c("data", "source", "rep", "nodesize", "forest")], judged[[forest]]$bins))
		}
	}
	list(scores = do.call(rbind, lapply(results, `[[`, "scores")), bins = do.call(rbind, lapply(results, `[[`, "bins")))
}

run_study(fit_once, c(names(known), real_classes), 40)
