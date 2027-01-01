# Does a local linear regression with the weights of the forest, YARF_local_linear(), predict better than the forest, at the edges of the data and elsewhere? And are its out-of-bag errors those for new data?
#
#   Rscript compare.R --reps 20 --cores 3 --out local.csv [--data "no slopes;automobile"] [--shard 1/4]
#
# Each repetition of a data set has one thread and a process of its own. --cores of them run at the same time. Linux or macOS. summarize.R makes the report.
suppressPackageStartupMessages(library(YARF))

args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
reps = as.integer(arg("reps", 20))
cores = as.integer(arg("cores", 2))
out = arg("out", "local.csv")
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
benchmarking = file.path(here, "..")
source(file.path(benchmarking, "data_sets.R"))

LEVEL = 0.9
NUM_TREES = 500
NUM_TESTS = 1000 #observations, or all that there are
EDGE = 0.1

# --- the data. All of it was fixed before any result was seen ---
# Simulations: f is the truth, for p uniform features. `active` are those that matter. New observations are of three kinds: drawn like the training data (`all`); those of them that have an active feature within 0.1 of
# its smallest or largest value (`edge`, a part of `all`); and with the first active feature between 1 and 1.2, where there are no training data (`outside`)
simulation = function(f, active, p = 10, n = 500, sd = 0.5) list(f = f, active = active, p = p, n = n, sd = sd)
simulations = list(
	"softplus (eq. 1)" = simulation(function(X) log(1 + exp(6 * X$V1)), 1, 20, 500, sqrt(20)), #the noise of the paper is N(0, 20)
	"cubic and lines (eq. 8)" = simulation(function(X) 20 * (X$V1 - 0.5)^3 + 10 * rowSums(X[2 : 3]) + 5 * rowSums(X[4 : 5]) + 2 * rowSums(X[6 : 20]), 1 : 20, 20, 600, 1),
	"two S-curves (eq. 26)" = simulation(function(X) 10 / (1 + exp(-10 * (X$V1 - 0.5))) + 5 / (1 + exp(-10 * (X$V2 - 0.5))), 1 : 2, 5, 500, 5),
	"waves" = simulation(function(X) 5 * sin(6 * X$V1) * X$V2 + 3 * cos(6 * X$V3), 1 : 3), #smooth, without a line for all of the data
	"waves, 50 features" = simulation(function(X) 5 * sin(6 * X$V1) * X$V2 + 3 * cos(6 * X$V3), 1 : 3, 50),
	# here the method should not help
	"no slopes" = simulation(function(X) 3 * ((X$V1 > 0.5) == (X$V2 > 0.5)) + 2 * (X$V3 > 0.3), 1 : 3),
	"noise" = simulation(function(X) 0 * X$V1, 1)
)
regressions = c("Friedman", "Friedman, noisy", "Friedman, 20% missing", "linear, 50 features", "automobile", "triazine", "red wine")

draw_local = function(name, rep){
	if (name %in% regressions){
		set.seed(1e6 + 1000 * rep + number_of_data(name)) # the same data as in ../settings
		data = draw(name)
		rows = seq_len(min(NUM_TESTS, length(data$y_test)))
		return(list(X = data$X, y = data$y, tests = list(all = list(X = data$X_test[rows, , drop = FALSE], y = data$y_test[rows], truth = NA))))
	}
	s = simulations[[name]]
	set.seed(1e6 + 1000 * rep + 800 + match(name, names(simulations)))
	sample_of = function(X){
		truth = s$f(X)
		list(X = X, y = truth + rnorm(nrow(X), sd = s$sd), truth = truth)
	}
	uniform = function(n) as.data.frame(matrix(runif(n * s$p), n))
	train = sample_of(uniform(s$n))
	all = sample_of(uniform(NUM_TESTS))
	at_edge = rowSums(all$X[s$active] < EDGE | all$X[s$active] > 1 - EDGE) > 0
	outside = uniform(NUM_TESTS)
	outside[[s$active[1]]] = runif(NUM_TESTS, 1, 1.2)
	list(X = train$X, y = train$y, tests = list(all = all, edge = list(X = all$X[at_edge, ], y = all$y[at_edge], truth = all$truth[at_edge]), outside = sample_of(outside)))
}

# numbers without missing values for grf, which has no local regressions with missing values: dummies, and means
as_numbers = function(X, training) do.call(cbind, lapply(names(training), function(name) if (is.numeric(training[[name]])){
	ifelse(is.na(X[[name]]), mean(training[[name]], na.rm = TRUE), X[[name]])
} else {
	sapply(levels(factor(training[[name]])), function(level) as.numeric(!is.na(X[[name]]) & X[[name]] == level))
}))

fit_once = function(name, rep){
	data = draw_local(name, rep)
	quiet = function(expr){
		utils::capture.output(result <- suppressMessages(expr))
		result
	}
	# seconds of the processor, not of the clock, as other fits run at the same time
	seconds_of = function(f) sum(system.time(quiet(f()))[c("user.self", "sys.self")])
	timed = function(f){
		seconds = seconds_of(function() model <<- f())
		list(model = model, seconds = seconds)
	}
	model = NULL
	rows = function(method, fit, predictions, rmse_oob = NA, rmse_oob_corrected = NA, penalty = NA, num_features = NA, num_trees = NUM_TREES){
		everything = data$tests$all$X
		seconds_predict = seconds_of(function() predictions(everything))
		do.call(rbind, lapply(names(data$tests), function(where){
			test = data$tests[[where]]
			predicted = predictions(test$X)
			intervals = is.matrix(predicted)
			at = if (intervals) predicted[, "fit"] else predicted
			data.frame(data = name, where = where, repetition = rep, method = method, rmse = sqrt(mean((test$y - at)^2)), rmse_truth = sqrt(mean((test$truth - at)^2)), rmse_oob = rmse_oob, rmse_oob_corrected = rmse_oob_corrected,
				coverage = if (intervals) mean(predicted[, "lwr"] <= test$y & test$y <= predicted[, "upr"]) else NA, width = if (intervals) mean(predicted[, "upr"] - predicted[, "lwr"]) else NA,
				penalty = penalty, num_features = num_features, num_trees = num_trees, seconds = fit$seconds, seconds_predict = 1000 * seconds_predict / nrow(everything), n = length(data$y), sd_train = stats::sd(data$y),
				version = as.character(utils::packageVersion("YARF")))
		}))
	}
	of_forest = function(method, fit) rows(method, fit, function(X) suppressWarnings(predict(fit$model, X, interval = "oob", level = LEVEL)), fit$model$rmse_oob, num_trees = fit$model$num_trees)
	of_local = function(method, forest, ...){
		fit = timed(function() YARF_local_linear(forest$model, ...))
		fit$seconds = fit$seconds + forest$seconds
		list(fit = fit, rows = rows(method, fit, function(X) suppressWarnings(predict(fit$model, X, interval = "oob", level = LEVEL)), fit$model$rmse_oob, fit$model$rmse_oob_corrected, fit$model$penalty, length(fit$model$features)))
	}
	new_forest = function(num_trees = NUM_TREES, ...) timed(function() YARF(data$X, data$y, num_trees = num_trees, seed = rep, verbose = FALSE, ...))
	forest = new_forest()
	local = of_local("local", forest)
	honest = new_forest(honest = TRUE)
	offset = timed(function() YARF_offset(data$X, data$y, num_trees = NUM_TREES, seed = rep, verbose = FALSE))
	result = rbind(
		of_forest("forest", forest),
		local$rows,
		of_local("local_stepwise", forest, stepwise = TRUE)$rows,
		# as many trees as take the time of `local`
		of_forest("forest_same_time", new_forest(max(1, min(5000, round(NUM_TREES * local$fit$seconds / forest$seconds))))),
		rows("offset", offset, function(X) suppressWarnings(predict(offset$model, X, interval = "oob", level = LEVEL)), offset$model$rmse_oob, offset$model$rmse_oob_corrected, offset$model$penalty),
		of_forest("honest", honest),
		of_local("honest_local", honest)$rows
	)
	if (requireNamespace("grf", quietly = TRUE)){
		# the authors' program: honest trees, all features in the regressions and the penalty chosen out of bag, as by default there. With and without the splits by residuals
		M = as_numbers(data$X, data$X)
		of_grf = function(method, fit) rows(method, fit, function(X) predict(fit$model, as_numbers(X, data$X), num.threads = 1)$predictions)
		result = rbind(result,
			of_grf("grf", timed(function() grf::regression_forest(M, data$y, num.trees = NUM_TREES, num.threads = 1, seed = rep))),
			of_grf("grf_local", timed(function() grf::ll_regression_forest(M, data$y, num.trees = NUM_TREES, num.threads = 1, seed = rep))),
			of_grf("grf_local_splits", timed(function() grf::ll_regression_forest(M, data$y, enable.ll.split = TRUE, num.trees = NUM_TREES, num.threads = 1, seed = rep))))
	}
	result
}

names_of_data = c(names(simulations), regressions)
chosen = arg("data", NA)
if (!is.na(chosen)){
	chosen = strsplit(chosen, ";", fixed = TRUE)[[1]]
	stopifnot(chosen %in% names_of_data)
	names_of_data = chosen
}
invisible(utils::capture.output(set_YARF_num_cores(1)))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) #of the repetitions
jobs = expand.grid(data = names_of_data, rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), stringsAsFactors = FALSE)
# f(i) for each i, each in a new process. mclapply() makes none for one core. This process must never do any matrix algebra, not even in draw(): some libraries for it start threads,
# and in a copy of a process that has them they hang.
apart = function(is, f, cores){
	if (cores > 1) parallel::mclapply(is, f, mc.cores = cores, mc.preschedule = FALSE) else lapply(is, function(i) parallel::mccollect(parallel::mcparallel(f(i)))[[1]])
}
results = apart(seq_len(nrow(jobs)), function(i) fit_once(jobs$data[i], jobs$rep[i]), cores)
failed = !vapply(results, is.data.frame, logical(1))
if (any(failed)){
	first = which(failed)[1]
	stop(sum(failed), " of ", length(failed), " fits failed, first ", jobs$data[first], ": ", results[[first]])
}
utils::write.csv(do.call(rbind, results), out, row.names = FALSE)
