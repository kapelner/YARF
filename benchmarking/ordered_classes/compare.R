# Ordered classes with YARF_ordinal(): what is the best way from the predicted score to a class, does the order help, and are the out-of-bag errors those for new data?
#
#   Rscript compare.R --reps 20 --cores 2 --out ordinal.csv [--data "red wine;noise"] [--shard 1/4]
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
out = arg("out", "ordinal.csv")
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
benchmarking = file.path(here, "..")
source(file.path(benchmarking, "data_sets.R"))

NUM_TREES = 500
NUM_TESTS = 2000 #for the simulations

# --- the data. All of it was fixed before any result was seen ---
# Simulations: a hidden number, the function of Friedman with 10 features and normal noise, which is cut into classes. shares: of the classes, from the lowest to the highest
hidden = function(n) friedman(n, 2)
set.seed(1)
hidden_quantiles = sort(hidden(200000)$y)
of_shares = function(shares, n = 500, labels = NULL, draw_hidden = hidden, quantiles = hidden_quantiles) function(size = n){
	if (is.function(shares)) shares = shares()
	cuts = quantiles[round(cumsum(shares)[-length(shares)] / sum(shares) * length(quantiles))]
	sample_of = function(n){
		data = draw_hidden(n)
		class = 1 + findInterval(data$y, cuts)
		list(X = data$X, y = if (is.null(labels)) class else labels[class])
	}
	train = sample_of(size)
	test = sample_of(NUM_TESTS)
	list(X = train$X, y = train$y, X_test = test$X, y_test = test$y, num_classes = length(shares))
}
# As in Hornung (2017), section 3.2.1, "independent n200" with 6 classes of random width: 65 normal features, of which 15 have an effect. Their coefficients are not in the paper, so these are made up: 5 each with 1, 0.75 and 0.5
many = function(n){
	X = as.data.frame(matrix(rnorm(n * 65), n))
	#without matrix algebra, whose threads can hang in a forked process
	list(X = X, y = rowSums(X[, 1 : 5]) + 0.75 * rowSums(X[, 6 : 10]) + 0.5 * rowSums(X[, 11 : 15]) + rnorm(n))
}
many_quantiles = stats::qnorm(seq(0.00001, 0.99999, length.out = 100000), sd = sqrt(5 * (1 + 0.75^2 + 0.5^2) + 1))
simulations = list(
	"equal classes" = of_shares(rep(1, 5)),
	"large middle" = of_shares(c(5, 10, 70, 10, 5)), #where the paper finds the most to gain
	"many low" = of_shares(c(60, 20, 10, 6, 4)),
	"nine classes" = of_shares(rep(1, 9)),
	"two classes" = of_shares(c(85, 15)),
	"large middle, n = 100" = of_shares(c(5, 10, 70, 10, 5), 100),
	"65 features, random widths" = of_shares(function() diff(c(0, sort(runif(5)), 1)) + 0.005, 200, draw_hidden = many, quantiles = many_quantiles),
	# the order of the classes means nothing: here the method should not help
	"wrong order" = of_shares(rep(1, 5), labels = c(3, 1, 5, 2, 4)),
	"noise" = function(){
		sample_of = function(n) list(X = as.data.frame(matrix(runif(n * 10), n)), y = sample(5, n, TRUE, c(10, 20, 40, 20, 10)))
		train = sample_of(200)
		test = sample_of(NUM_TESTS)
		list(X = train$X, y = train$y, X_test = test$X, y_test = test$y, num_classes = 5)
	}
)
# Real data: a fifth is for the test
part = function(X, y){
	test = sample(length(y), round(length(y) / 5))
	list(X = X[-test, , drop = FALSE], y = as.integer(y)[-test], X_test = X[test, , drop = FALSE], y_test = as.integer(y)[test], num_classes = nlevels(y))
}
real_data = list(
	"red wine" = function() part(real[["red wine"]]$X, factor(real[["red wine"]]$y)), #the quality, from 3 to 8
	# the log prices in five classes of equal size, so not ordered classes by themselves
	"automobile, 5 classes" = function() part(real$automobile$X, cut(real$automobile$y, stats::quantile(real$automobile$y, 0 : 5 / 5), include.lowest = TRUE)),
	# how reliable cars were in 1990, from much worse to much better than the average. 76 cars
	"car reliability" = function(){
		cars = rpart::car90
		cars = cars[!is.na(cars$Reliability), ]
		part(cars[setdiff(names(cars), c("Reliability", "Model2", "Rim", "Tires"))], cars$Reliability)
	}
)
data_sets = c(simulations, real_data)

fit_once = function(name, rep){
	set.seed(1e6 + 1000 * rep + 800 + match(name, names(data_sets)))
	data = data_sets[[name]]()
	K = data$num_classes
	y = factor(data$y, levels = seq_len(K), ordered = TRUE)
	y_test = factor(data$y_test, levels = seq_len(K), ordered = TRUE)
	quiet = function(expr){
		utils::capture.output(result <- suppressWarnings(suppressMessages(expr)))
		result
	}
	timed = function(expr){ #seconds of the processor, not of the clock, as other fits run at the same time
		seconds = sum(system.time(result <- quiet(expr))[c("user.self", "sys.self")])
		list(model = result, seconds = seconds)
	}
	measured = function(classes, probabilities = NULL){
		i = as.integer(y_test)
		j = as.integer(classes)
		joint = table(factor(i, seq_len(K)), factor(j, seq_len(K))) / length(i)
		chance = outer(rowSums(joint), colSums(joint))
		distance = abs(row(joint) - col(joint))
		there = which(rowSums(joint) > 0 & rowSums(joint) < 1)
		youden = vapply(there, function(k) joint[k, k] / sum(joint[k, ]) + sum(joint[-k, -k]) / sum(joint[-k, ]) - 1, 0)
		c(kappa_quadratic = 1 - sum(distance^2 * joint) / sum(distance^2 * chance), kappa_linear = 1 - sum(distance * joint) / sum(distance * chance), mae = mean(abs(i - j)), accuracy = mean(i == j), youden = mean(youden),
			rps = if (is.null(probabilities)) NA else mean(rowSums((t(apply(probabilities, 1, cumsum)) - outer(i, seq_len(K), "<="))^2)))
	}
	none = stats::setNames(rep(NA_real_, 6), names(measured(y_test)))
	row_of = function(method, seconds, test, oob = none, uncorrected = none) data.frame(data = name, repetition = rep, method = method, t(test), oob = t(oob), uncorrected = t(uncorrected), seconds = seconds, n = length(y), num_classes = K, version = as.character(utils::packageVersion("YARF")))
	ordinal = function(method, ...){
		fit = timed(YARF_ordinal(data$X, y, ..., num_trees = NUM_TREES, seed = rep, verbose = FALSE))
		model = fit$model
		row_of(method, fit$seconds, measured(predict(model, data$X_test), predict(model, data$X_test, type = "prob")), if (is.null(model$measures_oob)) none else model$measures_oob, if (is.null(model$measures_oob_uncorrected)) none else model$measures_oob_uncorrected)
	}
	# without the order
	present = factor(as.character(y), levels = levels(droplevels(y)))
	plain = timed(YARF(data$X, present, num_trees = NUM_TREES, seed = rep, verbose = FALSE))
	probabilities = matrix(0, length(y_test), K)
	probabilities[, as.integer(levels(present))] = quiet(predict(plain$model, data$X_test, type = "prob"))
	# the scores 1, 2, ..., whose prediction is moved by the line that fits the classes best out of bag, and rounded
	ranks = timed(YARF(data$X, as.numeric(y), num_trees = NUM_TREES, seed = rep, verbose = FALSE))
	line = stats::coef(stats::lm(as.numeric(y) ~ ranks$model$y_oob))
	rounded = function(x) pmin(K, pmax(1, round(x)))
	rbind(
		row_of("classification", plain$seconds, measured(predict(plain$model, data$X_test), probabilities)),
		ordinal("ranks, middle", classes = "middle"),
		row_of("ranks, line", ranks$seconds, measured(rounded(line[1] + line[2] * predict(ranks$model, data$X_test)))),
		ordinal("ranks, median", classes = "median"),
		ordinal("ranks, cuts for kappa", classes = "cuts", measure = "kappa_quadratic"),
		ordinal("ranks, cuts for MAE", classes = "cuts", measure = "mae"),
		ordinal("ranks, cuts for Youden", classes = "cuts", measure = "youden")
	)
}

names_of_data = names(data_sets)
chosen = arg("data", NA)
if (!is.na(chosen)){
	chosen = strsplit(chosen, ";", fixed = TRUE)[[1]]
	stopifnot(chosen %in% names_of_data)
	names_of_data = chosen
}
invisible(utils::capture.output(set_YARF_num_cores(1)))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) #of the repetitions
jobs = expand.grid(data = names_of_data, rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), stringsAsFactors = FALSE)
# f(i) for each i, each in a new process. mclapply() makes none for one core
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
