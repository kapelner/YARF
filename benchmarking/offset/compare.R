# Does a ridge regression before the forest, YARF_offset(), predict better than the forest or the regression alone, also outside of the training data? And are its out-of-bag errors those for new data?
#
#   Rscript compare.R --reps 20 --cores 2 --out offset.csv [--data "L;automobile"] [--shard 1/4]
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
out = arg("out", "offset.csv")
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
benchmarking = file.path(here, "..")
source(file.path(benchmarking, "data_sets.R"))

LEVEL = 0.9
NUM_TREES = 500
NUM_TESTS = 1000 #observations, or all that there are
PENALTY_TREES = 50 #for each of the 9 penalties, as by default

# --- the data. All of it was fixed before any result was seen ---
# Simulations: f is the truth and `inside` and `outside` draw n rows of features: from the distribution of the training data, and from another one
uniform = function(n, p = 10) as.data.frame(matrix(runif(n * p), n))
change = function(X, column, values){
	X[[column]] = values
	X
}
simulation = function(f, inside = uniform, outside = function(n) change(uniform(n), "V1", runif(n, 1, 2)), n = 500, sd = 0.5) list(f = f, inside = inside, outside = outside, n = n, sd = sd)
# section 3 of Zhang, Nettleton and Zhu (2017): the feature x_3 is beta(4, 8) in the training data and beta(5, 1) outside of them. Their n is 1000
paper = function(f) simulation(f, function(n) change(uniform(n), "V3", stats::rbeta(n, 4, 8)), function(n) change(uniform(n), "V3", stats::rbeta(n, 5, 1)))
bent = function(X) sin(pi * X$V1) + 4 / (1 + exp(-20 * X$V2 + 10)) + 2 * X$V3 + 2 * X$V4
simulations = list(
	"L: linear" = paper(function(X) X$V1 + X$V2 + 2 * X$V3 + 2 * X$V4),
	"P: partly linear" = paper(bent),
	"N: partly linear, x3 x4" = paper(function(X) bent(X) + 3 * X$V3 * X$V4),
	# a line up to 1, where the training data end, that is flat from there on: what looks like a line inside is none outside
	"line that ends" = simulation(function(X) 5 * pmin(X$V1, 1) + 2 * X$V2),
	# no linear part at all: here the method should not help
	"no line" = simulation(function(X) 8 * abs(X$V1 - 0.5) + 3 * ((X$V2 > 0.5) == (X$V3 > 0.5))),
	# more features than observations
	"few rows, linear" = simulation(function(X) 2 * rowSums(X[1 : 5]), function(n) uniform(n, 100), function(n) change(uniform(n, 100), "V1", runif(n, 1, 2)), n = 60),
	"few rows, noise" = simulation(function(X) 0 * X$V1, function(n) uniform(n, 100), function(n) change(uniform(n, 100), "V1", runif(n, 1, 2)), n = 60)
)
regressions = c("Friedman", "Friedman, noisy", "Friedman, 20% missing", "linear, 50 features", "automobile", "triazine", "red wine")

draw_offset = function(name, rep){
	if (name %in% regressions){
		set.seed(1e6 + 1000 * rep + number_of_data(name)) # the same data as in ../settings
		data = draw(name)
		rows = seq_len(min(NUM_TESTS, length(data$y_test)))
		return(list(X = data$X, y = data$y, tests = list(inside = list(X = data$X_test[rows, , drop = FALSE], y = data$y_test[rows]))))
	}
	s = simulations[[name]]
	set.seed(1e6 + 1000 * rep + 700 + match(name, names(simulations)))
	sample_of = function(draw_X, n){
		X = draw_X(n)
		list(X = X, y = s$f(X) + rnorm(n, sd = s$sd))
	}
	train = sample_of(s$inside, s$n)
	c(train, list(tests = list(inside = sample_of(s$inside, NUM_TESTS), outside = sample_of(s$outside, NUM_TESTS))))
}

# numbers without missing values for glmnet: dummies, and means
as_numbers = function(X, training){
	columns = lapply(names(training), function(name) if (is.numeric(training[[name]])){
		ifelse(is.na(X[[name]]), mean(training[[name]], na.rm = TRUE), X[[name]])
	} else {
		sapply(levels(factor(training[[name]])), function(level) as.numeric(!is.na(X[[name]]) & X[[name]] == level))
	})
	do.call(cbind, columns)
}

fit_once = function(name, rep){
	data = draw_offset(name, rep)
	quiet = function(expr){
		utils::capture.output(result <- suppressMessages(expr))
		result
	}
	# seconds of the processor, not of the clock, as other fits run at the same time
	timed = function(f){
		seconds = sum(system.time(model <- quiet(f()))[c("user.self", "sys.self")])
		list(model = model, seconds = seconds)
	}
	forest = function(num_trees) timed(function() YARF(data$X, data$y, num_trees = num_trees, seed = rep, verbose = FALSE))
	offset = function(penalty) timed(function() YARF_offset(data$X, data$y, penalty = penalty, num_trees = NUM_TREES, penalty_trees = PENALTY_TREES, seed = rep, verbose = FALSE))
	fits = list(forest = forest(NUM_TREES), offset = offset("sum"), offset_regression = offset("regression"))
	# as many trees as all forests of `offset` together, and as many as take its time
	num_trees = NUM_TREES + 9 * PENALTY_TREES
	fits$forest_same_trees = forest(num_trees)
	fits$forest_same_time = forest(max(1, min(5000, round(num_trees * fits$offset$seconds / fits$forest_same_trees$seconds))))
	rows = function(method, seconds, predictions, rmse_oob = NA, penalty = NA, num_trees = NA, rmse_oob_corrected = NA) do.call(rbind, lapply(names(data$tests), function(where){
		y = data$tests[[where]]$y
		predicted = predictions(data$tests[[where]]$X)
		intervals = is.matrix(predicted)
		fit = if (intervals) predicted[, "fit"] else predicted
		inside = if (intervals) predicted[, "lwr"] <= y & y <= predicted[, "upr"] else NA
		data.frame(data = name, where = where, repetition = rep, method = method, rmse = sqrt(mean((y - fit)^2)), sd_y = stats::sd(y), rmse_oob = rmse_oob, rmse_oob_corrected = rmse_oob_corrected, coverage = mean(inside),
			width = if (intervals) mean(predicted[, "upr"] - predicted[, "lwr"]) else NA, penalty = penalty, num_trees = num_trees, seconds = seconds, n = length(data$y), sd_train = stats::sd(data$y), version = as.character(utils::packageVersion("YARF")))
	}))
	of_model = function(method) rows(method, fits[[method]]$seconds, function(X) suppressWarnings(predict(fits[[method]]$model, X, interval = "oob", level = LEVEL)), fits[[method]]$model$rmse_oob,
		if (grepl("offset", method)) fits[[method]]$model$penalty else NA, if (grepl("offset", method)) NUM_TREES else fits[[method]]$model$num_trees,
		if (grepl("offset", method)) fits[[method]]$model$rmse_oob_corrected else NA)
	linear = fits$offset_regression$model
	result = rbind(do.call(rbind, lapply(names(fits), of_model)), rows("ridge", NA, function(X) predict(linear, X, type = "linear"), linear$rmse_linear_oob, linear$penalty))
	if (requireNamespace("glmnet", quietly = TRUE)){
		# with the lasso as in the paper, by hand. Its penalty is chosen for the regression alone, by cross-validation
		M = as_numbers(data$X, data$X)
		lasso = timed(function() glmnet::cv.glmnet(M, data$y))
		linear_part = function(X) as.vector(stats::predict(lasso$model, as_numbers(X, data$X), s = "lambda.min"))
		residual_forest = timed(function() YARF(data$X, data$y - linear_part(data$X), num_trees = NUM_TREES, seed = rep, verbose = FALSE, calculate_oob_error = FALSE))
		result = rbind(result, rows("lasso", lasso$seconds, linear_part), rows("lasso_offset", lasso$seconds + residual_forest$seconds, function(X) linear_part(X) + predict(residual_forest$model, X)))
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
