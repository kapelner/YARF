# How far are the extreme quantiles of predict(type = "extreme") from the true ones? Next to those of type = "quantiles", and to simple baselines.
#
#   Rscript compare.R --reps 21:40 --cores 2 --out fits.csv [--data "same noise, t4;red wine"] [--shard 1/4]
#
# Every data set and repetition has a process of its own with one thread; --cores of them run at the same time. summarize.R makes the report. The package grf is left out if it is not installed.
#
# The data, methods, settings and comparisons were fixed before any result was seen, for repetitions 1 to 20. These led to another default of the penalty, 1 instead of 0.01, and to the honest forests, so all was then done
# again with new data, the repetitions 21 to 40. See README.md. `later` was added after those results, to explain one of them; --part planned or --part later runs one part only.
suppressPackageStartupMessages(library(YARF))

args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
reps = as.integer(strsplit(arg("reps", "21:40"), ":", fixed = TRUE)[[1]]) #20 is 1 to 20
reps = if (length(reps) == 1) seq_len(reps) else reps[1] : reps[2]
part = match.arg(arg("part", "all"), c("all", "planned", "later"))
cores = as.integer(arg("cores", 2))
out = arg("out", "fits.csv")
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
benchmarking = file.path(here, "..")
source(file.path(benchmarking, "data_sets.R"))

ALPHAS = c(0.99, 0.995, 0.999)
FROM = 0.8
NUM_TREES = 500
NUM_TEST = 500

# --- simulations: 10 features, uniform between -1 and 1; the response; and its true quantiles for the rows of X ---
q_pareto = function(p, shape) ((1 - p)^-shape - 1) / shape
simulation = function(y, quantile, n = 2000) list(y = y, quantile = quantile, n = n)
#mean(X) + scale(X) e, where e has the quantile function q
location_scale = function(mean, scale, q, n = 2000) simulation(function(X) mean(X) + scale(X) * q(stats::runif(nrow(X))), function(X, p) mean(X) + scale(X) * q(p), n)
zero = function(X) rep(0, nrow(X))
one = function(X) rep(1, nrow(X))
slope = function(X) 5 * X[, 1]
growing = function(X) 1.5 + X[, 1]
factors = function(X) exp(X[, 1] + X[, 2] / 2)
t4 = function(p) stats::qt(p, 4)
degrees = function(X) 3 * (2 + tanh(-2 * X[, 1]))
scale_1 = function(X) (2 + tanh(2 * X[, 1])) * (1 + X[, 2] / 2)
simulations = list(
	"scale step, t4 (example 1)" = location_scale(zero, function(X) 1 + (X[, 1] > 0), t4), #the example of the paper: the mean is the same everywhere
	"scale and shape (model 1)" = simulation(function(X) scale_1(X) * stats::rt(nrow(X), degrees(X)), function(X, p) scale_1(X) * stats::qt(p, degrees(X))), #experiment 3 of the paper, which has n = 5000
	"mean and scale, t4" = location_scale(slope, growing, t4),
	"mean and scale, t4, n = 500" = location_scale(slope, growing, t4, 500),
	"mean and scale, normal" = location_scale(slope, growing, stats::qnorm),
	"factor, exponential" = location_scale(zero, factors, stats::qexp),
	"factor, Pareto 1/2" = location_scale(zero, factors, function(p) q_pareto(p, 0.5)), #a tail so heavy that there is no variance
	"factor, uniform" = location_scale(zero, factors, stats::qunif), #the tail ends
	"counts" = simulation(function(X) stats::rpois(nrow(X), 3 * factors(X)), function(X, p) stats::qpois(p, 3 * factors(X))), #many are equal, which a Pareto distribution never has
	#where the method should not help: one tail for all errors, and no features that matter
	"same noise, t4" = location_scale(function(X) 5 * X[, 1] + 5 * X[, 2] * X[, 3], one, t4),
	"Friedman" = simulation(NULL, function(X, p) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5] + stats::qnorm(p), 500),
	"only noise, t4" = location_scale(zero, one, t4)
)
others = c("automobile", "red wine") #the truth is not known, and there are 161 and 1279 observations
data_of = function(name, rep){
	set.seed(2e6 + 1000 * rep + match(name, c(names(simulations), others)))
	if (name %in% c("Friedman", others)){
		d = draw(name)
		rows = seq_len(min(NUM_TEST, length(d$y_test)))
		return(list(X = d$X, y = d$y, X_test = d$X_test[rows, , drop = FALSE], y_test = d$y_test[rows]))
	}
	features = function(n) as.data.frame(matrix(stats::runif(n * 10, -1, 1), n))
	of = simulations[[name]]
	X = features(of$n)
	X_test = features(NUM_TEST)
	list(X = X, y = as.numeric(of$y(X)), X_test = X_test, y_test = of$y(X_test))
}

#the scale and shape of a generalized Pareto distribution by fit_pareto_tail() of the engine (yarf_extremes.cpp), which R cannot call, in R
fit_pareto_tail = function(z, w, penalty, center){
	total = sum(w)
	w = w / total
	mean_z = sum(w * z)
	z = z / mean_z
	best_scale = function(shape){ #the best for this shape, by Newton's method from the left
		if (shape == 0) return(1)
		largest = z == max(z)
		s = if (shape < 0) max(1, max(z) * ((1 + shape) * w[largest] - shape)) else 0
		for (step in 1 : 200){
			share = w * z / (s + shape * z)
			following = s + (sum(share) - 1 / (1 + shape)) / sum(share / (s + shape * z))
			if (!(following > s * (1 + 1e-14))) break
			s = following
		}
		s
	}
	loss = function(shape){
		s = best_scale(shape)
		total * (log(s) + (1 + shape) * sum(w * (if (shape == 0) z / s else log1p(shape * z / s) / shape))) + penalty * (shape - center)^2
	}
	shape = center
	if (is.finite(penalty)){
		grid = c(-0.9, -0.7, -0.5, -0.3, -0.1, 0.1, 0.3, 0.5, 0.7, 1, 1.5, 2, 3)
		best = which.min(vapply(grid, loss, 1))
		shape = stats::optimize(loss, grid[c(max(best - 1, 1), min(best + 1, length(grid)))], tol = 1e-6)$minimum
		ends = c(-0.9, 3)
		if (any(abs(shape - ends) < 1e-5)) shape = ends[abs(shape - ends) < 1e-5]
	}
	c(best_scale(shape) * mean_z, shape)
}
#such a distribution for the values above their quantile for FROM: the quantiles for ALPHAS
excesses_of_tail = function(scale, shape) scale * (((1 - ALPHAS) / (1 - FROM))^-shape - 1) / shape
quantiles_of_tail = function(z, w = rep(1, length(z)), penalty = 0, center = 0){
	tail = fit_pareto_tail(z[z > 0 & w > 0], w[z > 0 & w > 0], penalty, center)
	list(excess = excesses_of_tail(tail[1], tail[2]), shape = tail[2])
}

fit_all = function(name, rep){
	d = data_of(name, rep)
	found = list()
	seconds = c()
	keep = function(method, f){
		seconds[method] <<- system.time(q <- f())[["elapsed"]]
		found[[method]] <<- q
	}
	forest_of = function(nodesize, ...) YARF(d$X, d$y, num_trees = NUM_TREES, nodesize = nodesize, seed = rep, verbose = FALSE, ...)
	quantiles = function(forest) function() predict(forest, d$X_test, type = "quantiles", quantiles = c(FROM, ALPHAS))
	extreme = function(forest, penalty) function() predict(forest, d$X_test, type = "extreme", quantiles = c(FROM, ALPHAS), extreme_from = FROM, extreme_penalty = penalty)
	truth = if (!(name %in% others)) vapply(c(FROM, ALPHAS), function(p) simulations[[name]]$quantile(d$X_test, p), numeric(nrow(d$X_test)))
	if (part != "planned"){
		#is it the number of features that are tried at a split, a third of them by default, that makes the forests of grf better? It tries up to sqrt(p) + 20
		keep("later_40", extreme(forest_of(40, mtry = ncol(d$X)), 1))
		keep("later_honest_40", extreme(forest_of(40, honest = TRUE, mtry = ncol(d$X)), 1))
	}
	if (part == "later") return(measured(found, seconds, truth, d, name, rep))
	small = forest_of(5) #the default
	large = forest_of(40) #the paper: the leaves should be large for the fit of the tail
	keep("quantiles", quantiles(small))
	keep("quantiles_40", quantiles(large))
	keep("extreme", extreme(small, 1)) #the default
	keep("extreme_0.01", extreme(small, 0.01)) #the penalty of the paper
	keep("extreme_Inf", extreme(small, Inf)) #one shape for all rows
	keep("extreme_40", extreme(large, 1))
	keep("extreme_40_0", extreme(large, 0))
	keep("extreme_40_0.01", extreme(large, 0.01))
	keep("extreme_40_Inf", extreme(large, Inf))
	honest = forest_of(40, honest = TRUE)
	keep("honest_quantiles_40", quantiles(honest))
	keep("honest_40", extreme(honest, 1))
	keep("honest_40_0.01", extreme(honest, 0.01))
	#the baseline: one tail for the out-of-bag errors, the same for every row
	keep("errors", function(){
		errors = d$y - small$y_oob
		from = stats::quantile(errors, FROM, na.rm = TRUE, names = FALSE)
		tail = quantiles_of_tail(errors[!is.na(errors)] - from)
		outer(predict(small, d$X_test), from + c(0, tail$excess), "+")
	})
	#the "unconditional" model of the paper: the quantiles for 0.8 of the forest, with one tail above them
	keep("one_tail", function(){
		of_all = YARF:::engine("predict", small, list(new_data = d$X_test[1, , drop = FALSE], type = "extreme", quantiles = FROM, extreme_from = FROM, extreme_penalty = Inf))$of_all
		outer(found$quantiles[, 1], c(0, excesses_of_tail(of_all[["scale"]], of_all[["shape"]])), "+")
	})
	#the method of the paper itself: the honest forest of grf, whose splits look for differences of quantiles, with the same fit of the tail
	if (requireNamespace("grf", quietly = TRUE)){
		keep("erf_grf", function(){
			X = data.matrix(d$X)
			X_test = data.matrix(d$X_test)
			forest = grf::quantile_forest(X, d$y, num.trees = NUM_TREES, quantiles = c(0.1, 0.5, 0.9), min.node.size = 40, num.threads = 1, seed = rep)
			z = d$y - predict(forest, quantiles = FROM)$predictions[, 1]
			from = predict(forest, X_test, quantiles = FROM)$predictions[, 1]
			w = as.matrix(grf::get_forest_weights(forest, X_test, num.threads = 1)) / (1 - FROM)
			center = quantiles_of_tail(z)$shape
			cbind(from, from + t(apply(w, 1, function(w) quantiles_of_tail(z, w, 0.01, center)$excess)))
		})
	}
	measured(found, seconds, truth, d, name, rep)
}

#a row for each method
measured = function(found, seconds, truth, d, name, rep){
	do.call(rbind, lapply(names(found), function(method){
		q = matrix(as.numeric(found[[method]]), nrow(d$X_test))
		stopifnot(ncol(q) == length(ALPHAS) + 1)
		known = stats::complete.cases(q) #rows without a response above its threshold have no extreme quantile
		row = data.frame(data = name, repetition = rep, method = method, unknown = mean(!known), seconds = seconds[[method]])
		for (k in seq_len(ncol(q))){
			p = c(FROM, ALPHAS)[k]
			row[[paste0("rmse_", p)]] = if (is.null(truth)) NA else sqrt(mean((q[known, k] - truth[known, k])^2))
			row[[paste0("bias_", p)]] = if (is.null(truth)) NA else mean(q[known, k] - truth[known, k])
			y = d$y_test[known]
			row[[paste0("above_", p)]] = mean(y > q[known, k])
			row[[paste0("loss_", p)]] = mean(ifelse(y >= q[known, k], p, p - 1) * (y - q[known, k]))
		}
		row$version = as.character(utils::packageVersion("YARF"))
		row
	}))
}

chosen = arg("data", NA)
chosen = if (is.na(chosen)) c(names(simulations), others) else strsplit(chosen, ";", fixed = TRUE)[[1]]
stopifnot(chosen %in% c(names(simulations), others))
invisible(utils::capture.output(set_YARF_num_cores(1)))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) #of the repetitions
jobs = expand.grid(name = chosen, rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], reps), stringsAsFactors = FALSE)
# Each in a new process: threads that are started in this one can hang in a copy of it
one_job = function(i) suppressWarnings(fit_all(jobs$name[i], jobs$rep[i]))
results = if (cores > 1) parallel::mclapply(seq_len(nrow(jobs)), one_job, mc.cores = cores, mc.preschedule = FALSE) else lapply(seq_len(nrow(jobs)), function(i) parallel::mccollect(parallel::mcparallel(one_job(i)))[[1]])
failed = !vapply(results, is.data.frame, NA)
if (any(failed)){
	first = which(failed)[1]
	stop(sum(failed), " of ", length(failed), " failed, first ", jobs$name[first], ", repetition ", jobs$rep[first], ": ", results[[first]])
}
utils::write.csv(do.call(rbind, results), out, row.names = FALSE)
