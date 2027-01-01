# Do samples of blocks of consecutive times make forests for time series better, and is their out-of-bag error that for the future? Fits forests to simulated and real series and predicts what comes next.
#
#   Rscript compare.R --reps 20 --cores 3 --out time_series.csv [--data "noise;sunspots"] [--shard 1/4]
#
# A repetition is a new series of a simulation, or another point in time up to which a real series is known. Each fit has one thread and a process of its own; --cores of them run at the same time. Linux or macOS.
# summarize.R makes the report. The real series come with R (package datasets).
suppressPackageStartupMessages(library(YARF))

args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
reps = as.integer(arg("reps", 20))
cores = as.integer(arg("cores", 3))
out = arg("out", "time_series.csv")

# --- the series. All of this was fixed before any result was seen ---
# An autoregressive series with the variance 1, whose neighbors have the correlation phi
ar = function(n, phi) as.vector(stats::filter(rnorm(n, sd = sqrt(1 - phi^2)), phi, "recursive", init = rnorm(1)))
ar_features = function(n, p, phi) as.data.frame(vapply(seq_len(p), function(j) ar(n, phi), numeric(n)))
# X and y in the order of time: `n` observations to learn from, then `future` ones. `stationary`: does an error for other times make sense? Then FAR more observations are made, far away from the training data
FAR = 3000
simulated = list(
	# nothing depends on time, so blocks cannot help
	independent = list(n = 600, future = 200, block = 24, stationary = TRUE, make = function(n){
		X = as.data.frame(matrix(runif(n * 10), n))
		list(X = X, y = 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5] + rnorm(n, sd = 2))
	}),
	# neighbors have similar features and similar errors
	"dependent errors" = list(n = 600, future = 200, block = 24, stationary = TRUE, make = function(n){
		X = ar_features(n, 5, 0.9)
		list(X = X, y = X[, 1] + X[, 2]^2 + 2 * (X[, 3] > 0) + 1.5 * ar(n, 0.9))
	}),
	# hourly data with a day and a week, what was a day and a week before, and a temperature, as the electric load of the paper
	seasonal = list(n = 960, future = 240, block = 24, stationary = TRUE, make = function(n){
		time = seq_len(n + 168) - 1
		hour = time %% 24
		weekend = (time %/% 24) %% 7 >= 5
		temperature = ar(n + 168, 0.98)
		y = 10 * sin(2 * pi * (hour - 6) / 24) * ifelse(weekend, 0.4, 1) + 3 * pmax(temperature, 0)^2 + 3 * ar(n + 168, 0.9)
		at = 168 + seq_len(n)
		list(X = data.frame(hour = hour[at], day = (time[at] %/% 24) %% 7, temperature = temperature[at], day_before = y[at - 24], week_before = y[at - 168]), y = y[at])
	}),
	# trees cannot continue a trend, whatever their samples
	trend = list(n = 360, future = 60, block = 12, stationary = FALSE, make = function(n){
		time = seq_len(n)
		list(X = data.frame(time = time, month = time %% 12), y = time / 50 + 2 * sin(2 * pi * time / 12) + ar(n, 0.7))
	}),
	# no feature says anything about another time, so no honest error is below the standard deviation of y, which is 1
	noise = list(n = 600, future = 200, block = 24, stationary = TRUE, make = function(n) list(X = ar_features(n, 5, 0.95), y = ar(n, 0.95)))
)
lagged = function(x, lags) stats::setNames(as.data.frame(lapply(lags, function(k) c(rep(NA, k), utils::head(x, -k)))), paste0("lag_", lags))
known = function(X, y){
	all = stats::complete.cases(X)
	list(X = X[all, , drop = FALSE], y = y[all])
}
month = function(x) as.vector(stats::cycle(x))
real = list(
	# features are known at least 12 months ahead
	temperature = list(n = 144, future = 24, block = 12, make = function() known(data.frame(month = month(datasets::nottem), lagged(as.vector(datasets::nottem), c(12, 24))), as.vector(datasets::nottem))),
	sunspots = list(n = 1200, future = 120, block = 12, make = function() known(lagged(as.vector(datasets::sunspots), c(12, 24, 36, 60, 120, 132)), as.vector(datasets::sunspots))),
	"carbon dioxide" = list(n = 240, future = 24, block = 12, make = function() known(data.frame(time = seq_along(datasets::co2), month = month(datasets::co2), lagged(as.vector(datasets::co2), 12)), as.vector(datasets::co2))),
	"road casualties" = list(n = 108, future = 12, block = 12, make = function(){
		D = as.data.frame(datasets::Seatbelts)
		y = D$drivers
		known(data.frame(month = month(datasets::Seatbelts), D[c("kms", "PetrolPrice", "law")], lagged(y, 12)), y)
	}),
	# the features are known the day or year before
	"stock returns" = list(n = 1000, future = 100, block = 10, make = function(){
		R = 100 * diff(log(datasets::EuStockMarkets))
		known(do.call(data.frame, lapply(1 : 4, function(j) lagged(R[, j], 1 : 2))), R[, "DAX"])
	}),
	"tree rings" = list(n = 1000, future = 100, block = 10, make = function() known(lagged(as.vector(datasets::treering), 1 : 5), as.vector(datasets::treering)))
)
series = c(simulated, real)

draw = function(name, rep){
	one = series[[name]]
	size = one$n + one$future
	far = NULL
	if (name %in% names(simulated)){
		set.seed(3e6 + 1000 * rep + match(name, names(series)))
		all = one$make(size)
		if (one$stationary) far = one$make(FAR) # another series of the same kind
	} else {
		all = one$make()
		start = round(seq(0, length(all$y) - size, length.out = 20))[(rep - 1) %% 20 + 1] # 20 windows, which overlap
		all = list(X = all$X[start + seq_len(size), , drop = FALSE], y = all$y[start + seq_len(size)])
	}
	train = seq_len(one$n)
	list(X = all$X[train, , drop = FALSE], y = all$y[train], X_future = all$X[-train, , drop = FALSE], y_future = all$y[-train], far = far, block = one$block)
}

# --- the forests: a list of arguments, and the gaps for which there are out-of-bag errors ---
pieces = function(n, length) (seq_len(n) - 1) %/% length
methods = list(
	plain = function(n, l) list(),
	small = function(n, l) list(sample_fraction = 0.3),              # trees that are less alike and see less, as with blocks, but without them
	moving = function(n, l) list(blocks = l),
	circular = function(n, l) list(blocks = l, circular_blocks = TRUE),
	clusters = function(n, l) list(clusters = pieces(n, l)),         # blocks that do not overlap: possible without `blocks`
	moving_3 = function(n, l) list(blocks = 3 * l),
	moving_2000 = function(n, l) list(blocks = l, num_trees = 2000), # with the gap, an observation is out of bag for only 5% of the trees
	last_quarter = NULL                                              # the usual forest without the last quarter of the training data, whose error for it is another estimate of that for the future
)
rmse = function(fit, y) sqrt(mean((fit - y)^2, na.rm = TRUE))

fit_one = function(name, method, rep){
	data = draw(name, rep)
	n = length(data$y)
	fit = function(X, y, ...) suppressWarnings(YARF(X, y, seed = rep, verbose = FALSE, ...))
	result = data.frame(data = name, repetition = rep, method = method, n = n, block = data$block, future = NA, far = NA, oob = NA, oob_gap = NA, oob_missing = NA, estimate = NA, sd_future = stats::sd(data$y_future), seconds = NA)
	if (method == "last_quarter"){
		first = seq_len(round(0.75 * n))
		result$estimate = rmse(predict(fit(data$X[first, , drop = FALSE], data$y[first]), data$X[-first, , drop = FALSE]), data$y[-first])
		return(result)
	}
	arguments = methods[[method]](n, data$block)
	length = if (is.null(arguments$blocks)) data$block else arguments$blocks
	invisible(utils::capture.output(result$seconds <- system.time(mod <- do.call(fit, c(list(data$X, data$y, oob_gap = 0), arguments)))[["elapsed"]]))
	result$future = rmse(predict(mod, data$X_future), data$y_future)
	if (!is.null(data$far)) result$far = rmse(predict(mod, data$far$X), data$far$y)
	result$oob = mod$rmse_oob
	if (method %in% c("moving", "circular", "clusters", "moving_3", "moving_2000")){ # of single observations, hardly any would be out of bag
		mod = do.call(fit, c(list(data$X, data$y, oob_gap = length - 1), arguments))
		result$oob_gap = mod$rmse_oob
		result$oob_missing = mean(is.na(mod$y_oob))
	}
	result
}

chosen = strsplit(arg("data", paste(names(series), collapse = ";")), ";", fixed = TRUE)[[1]]
stopifnot(chosen %in% names(series))
invisible(utils::capture.output(set_YARF_num_cores(1)))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) #of the repetitions
jobs = expand.grid(method = names(methods), data = chosen, rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), stringsAsFactors = FALSE)
# f(i) for each i, each in a new process. mclapply() makes none for one core
apart = function(is, f, cores){
	if (cores > 1) parallel::mclapply(is, f, mc.cores = cores, mc.preschedule = FALSE) else lapply(is, function(i) parallel::mccollect(parallel::mcparallel(f(i)))[[1]])
}
results = apart(seq_len(nrow(jobs)), function(i) with(jobs[i, ], fit_one(data, method, rep)), cores)
failed = !vapply(results, is.data.frame, logical(1))
if (any(failed)){
	first = which(failed)[1]
	stop(sum(failed), " of ", length(failed), " fits failed, first ", paste(jobs[first, ], collapse = " "), ": ", results[[first]])
}
results = do.call(rbind, results)
results$version = as.character(utils::packageVersion("YARF"))
utils::write.csv(results, out, row.names = FALSE)
