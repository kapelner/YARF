# What do honest trees cost, and what do they buy? Fits ordinary and honest forests to the same data.
#
#   Rscript compare.R --design accuracy --reps 20 --cores 3 --out accuracy.csv [--data "Friedman;sonar"] [--methods "honest;grf"] [--shard 1/4]
#   Rscript compare.R --design truth --reps 50 --cores 3 --out truth.csv [--data "smooth;outliers"] [--shard 1/4]
#
# accuracy: the error for test data of all data sets of ../data_sets.R. truth: simulations whose true mean (or probability) is known at fixed points, with growing n: how far is the forest from it, and how often is it within
# 1.96 standard errors? With the package grf, if it is installed. Each fit has one thread and a process of its own; --cores of them run at the same time. Linux or macOS. summarize.R makes the report.
suppressPackageStartupMessages(library(YARF))

args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
design = match.arg(arg("design", "accuracy"), c("accuracy", "truth"))
reps = as.integer(arg("reps", if (design == "accuracy") 20 else 50))
cores = as.integer(arg("cores", 3))
out = arg("out", paste0(design, ".csv"))
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
benchmarking = file.path(here, "..")
source(file.path(benchmarking, "data_sets.R"))
has_grf = requireNamespace("grf", quietly = TRUE)

# --- the forests. All of this was fixed before any result was seen ---
many_features = function(p) min(ceiling(sqrt(p) + 20), p) # the default mtry of grf
yarf = function(...) function(X, y, num_trees, seed, p) YARF(X, y, num_trees = num_trees, seed = seed, verbose = FALSE, calculate_oob_error = FALSE, ...)
yarf_with_grf_mtry = function(...) function(X, y, num_trees, seed, p) YARF(X, y, num_trees = num_trees, seed = seed, verbose = FALSE, calculate_oob_error = FALSE, mtry = many_features(p), ...)
grf_forest = function(...) function(X, y, num_trees, seed, p){
	forest = if (is.factor(y)) grf::probability_forest else grf::regression_forest
	forest(X, y, num.trees = num_trees, num.threads = 1, seed = seed, ...)
}
forests = if (design == "accuracy") list(
	default = yarf(),                                                                    # bootstrap samples
	half = yarf(replace = FALSE, sample_fraction = 0.5),                                 # as many observations for each tree as `honest`
	honest = yarf(honest = TRUE),                                                        # half of the data, of which one half chooses the splits
	honest_80 = yarf(honest = TRUE, sample_fraction = 0.8),
	honest_mtry = yarf_with_grf_mtry(honest = TRUE, nodesize = 6),                       # with the other defaults of grf, whose min.node.size = 5 is the largest node that is not split. It gets the same columns, too
	grf = grf_forest(),
	grf_keep = grf_forest(honesty.prune.leaves = FALSE)                                  # a tree whose leaf is empty does not count, instead of removing empty leaves
) else list(
	default = yarf(),
	half = yarf(replace = FALSE, sample_fraction = 0.5),
	honest = yarf(honest = TRUE),
	half_mtry = yarf_with_grf_mtry(replace = FALSE, sample_fraction = 0.5),              # all features are tried here, as there are at most 10. Otherwise forests with few features have a large bias, honest or not
	honest_mtry = yarf_with_grf_mtry(honest = TRUE, nodesize = 6),                       # the same as min.node.size = 5
	grf = grf_forest()
)
if (!has_grf) forests = forests[!grepl("^grf", names(forests))]
methods = strsplit(arg("methods", paste(names(forests), collapse = ";")), ";", fixed = TRUE)[[1]]
stopifnot(methods %in% names(forests))

# --- simulations with a known mean ---
uniform = function(n, p) as.data.frame(matrix(runif(n * p), n))
steps = function(x) 1 + stats::plogis(20 * (x - 1 / 3)) # equation 28 of Wager and Athey (2018)
simulations = list(
	smooth = list(p = 5, mean = function(X) steps(X[, 1]) * steps(X[, 2]), y = function(mu) mu + rnorm(length(mu))),
	Friedman = list(p = 10, mean = function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5], y = function(mu) mu + rnorm(length(mu), sd = 2)),
	# nothing depends on the features, but 5% of the responses are outliers: as in appendix B of Wager and Athey, with the mean 0.1
	outliers = list(p = 10, mean = function(X) rep(0.1, nrow(X)), y = function(mu) 2 * (runif(length(mu)) < 0.05) + rnorm(length(mu), sd = 0.1)),
	classes = list(p = 5, mean = function(X) stats::plogis(4 * (X[, 1] + X[, 2] - 1)), y = function(mu) factor(ifelse(runif(length(mu)) < mu, "yes", "no"), levels = c("no", "yes")))
)
sizes = c(150, 600, 2400)
NUM_POINTS = 40
# the corners of the first two features, where trees are least symmetric, and then points anywhere
points_of = function(name){
	set.seed(700 + match(name, names(simulations)))
	X = uniform(NUM_POINTS, simulations[[name]]$p)
	X[1 : 4, ] = 0
	X[2 : 4, 1 : 2] = rbind(c(0, 1), c(1, 0), c(1, 1))
	X
}

as_numbers = function(train, test){ # the same 0/1 columns for training and test data, as grf needs numbers
	if (all(vapply(train, is.numeric, NA))) return(list(train = as.matrix(train), test = as.matrix(test)))
	both = rbind(train, test)
	both[] = lapply(both, function(x) if (is.character(x)) factor(x) else x)
	options(na.action = "na.pass")
	M = stats::model.matrix(~ . - 1, both)
	list(train = M[seq_len(nrow(train)), , drop = FALSE], test = M[-seq_len(nrow(train)), , drop = FALSE])
}
timed = function(f){
	gc()
	utils::capture.output(seconds <- system.time(result <- suppressWarnings(f()))[["elapsed"]])
	list(result = result, seconds = seconds)
}

fit_accuracy = function(name, method, rep){
	set.seed(1e6 + 1000 * rep + number_of_data(name)) # the same data as in ../settings
	data = draw(name)
	classes = is.factor(data$y)
	is_grf = grepl("^grf", method)
	if (as_grf <- is_grf || method == "honest_mtry"){
		numbers = as_numbers(data$X, data$X_test)
		if (!is_grf) numbers = lapply(numbers, function(X) stats::setNames(as.data.frame(X), make.names(colnames(X), unique = TRUE)))
		data$X = numbers$train
		data$X_test = numbers$test
	}
	p = if (as_grf) ncol(data$X) else ncol(YARF(data$X, data$y, num_trees = 1, seed = 1, calculate_oob_error = FALSE, verbose = FALSE)$model_matrix_training_data) # with a column for each level of a factor
	fit = timed(function() forests[[method]](data$X, data$y, 500, rep, p))
	y = data$y_test
	P = timed(function() if (!classes) predict(fit$result, data$X_test) else predict(fit$result, data$X_test, type = "prob"))
	result = data.frame(data = name, repetition = rep, method = method, kind = if (classes) "classification" else "regression", n = length(data$y), seconds = fit$seconds, predict_seconds = P$seconds)
	if (classes){
		P = if (is_grf) P$result$predictions else P$result
		Y = outer(as.integer(y), seq_along(levels(y)), `==`)
		result$error = mean(rowSums((P - Y)^2)) # the Brier score
		result$misclassified = mean(max.col(P, ties.method = "first") != as.integer(y))
	} else {
		fit = if (is_grf) P$result$predictions else P$result
		result$error = sqrt(mean((fit - y)^2))
		result$misclassified = NA
	}
	result
}

fit_truth = function(name, method, rep, n){
	simulation = simulations[[name]]
	new = points_of(name)
	set.seed(2e6 + 1000 * rep + 10 * match(name, names(simulations)) + match(n, sizes))
	X = uniform(n, simulation$p)
	y = simulation$y(simulation$mean(X))
	num_trees = max(1000, 2 * n) # twice as many as observations: the standard errors need many
	is_grf = grepl("^grf", method)
	if (is_grf){
		X = as.matrix(X)
		new = as.matrix(new)
	}
	fit = timed(function() forests[[method]](X, y, num_trees, rep, simulation$p))
	made = timed(function() if (is_grf) predict(fit$result, new, estimate.variance = TRUE) else predict(fit$result, new, type = if (is.factor(y)) "prob" else "response", se = TRUE))
	if (is_grf){
		values = as.matrix(made$result$predictions)
		errors = sqrt(as.matrix(made$result$variance.estimates))
	} else {
		values = as.matrix(made$result$fit)
		errors = as.matrix(made$result$se.fit)
	}
	data.frame(data = name, repetition = rep, method = method, n = n, point = seq_len(NUM_POINTS), truth = simulation$mean(points_of(name)), fit = values[, ncol(values)], se = errors[, ncol(errors)],
		num_trees = num_trees, seconds = fit$seconds, predict_seconds = made$seconds)
}

names_of_data = if (design == "accuracy") data_set_names else names(simulations)
chosen = strsplit(arg("data", paste(names_of_data, collapse = ";")), ";", fixed = TRUE)[[1]]
stopifnot(chosen %in% names_of_data)
invisible(utils::capture.output(set_YARF_num_cores(1)))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) #of the repetitions
jobs = expand.grid(method = methods, data = chosen, n = if (design == "truth") sizes else NA, rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), stringsAsFactors = FALSE)
# f(i) for each i, each in a new process. mclapply() makes none for one core. This process must never do any matrix algebra, not even in draw(): some libraries for it start threads,
# and in a copy of a process that has them they hang.
apart = function(is, f, cores){
	if (cores > 1) parallel::mclapply(is, f, mc.cores = cores, mc.preschedule = FALSE) else lapply(is, function(i) parallel::mccollect(parallel::mcparallel(f(i)))[[1]])
}
results = apart(seq_len(nrow(jobs)), function(i) with(jobs[i, ], if (design == "accuracy") fit_accuracy(data, method, rep) else fit_truth(data, method, rep, n)), cores)
failed = !vapply(results, is.data.frame, logical(1))
if (any(failed)){
	first = which(failed)[1]
	stop(sum(failed), " of ", length(failed), " fits failed, first ", paste(jobs[first, ], collapse = " "), ": ", results[[first]])
}
results = do.call(rbind, results)
results$version = as.character(utils::packageVersion("YARF"))
utils::write.csv(results, out, row.names = FALSE)
