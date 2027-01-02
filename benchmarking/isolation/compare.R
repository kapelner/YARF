# Does YARF_isolation() find outliers better than simple distances do?
#
#   Rscript compare.R --reps 20 --cores 2 --out scores.csv [--data "scattered;ring"] [--shard 1/4]
#
# No method sees which observations are outliers. Each repetition of a data set has one thread and a process of its own, --cores of them at the same time. Linux or macOS. summarize.R makes the report.
suppressPackageStartupMessages(library(YARF))

args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
reps = as.integer(arg("reps", 20))
cores = as.integer(arg("cores", 2))
out = arg("out", "scores.csv")
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
benchmarking = file.path(here, "..")
source(file.path(benchmarking, "data_sets.R"))

# --- All of this was fixed before any result was seen ---
N = 1000
OUTLIERS = 50
K = 10 # of the nearest neighbors
normals = function(n, p, sd = 1) matrix(rnorm(n * p, sd = sd), n)
uniforms = function(n, p, half) matrix(runif(n * p, -half, half), n)
with_outliers = function(usual, unusual) list(X = as.data.frame(rbind(usual, unusual)), outlier = rep(0 : 1, c(nrow(usual), nrow(unusual))))
clump = function(n, p, at) sweep(normals(n, p, 0.2), 2, at, `+`)
simulations = list(
	# what isolation forests are for: outliers anywhere in a box around a normal distribution
	"scattered" = function() with_outliers(normals(N - OUTLIERS, 5), uniforms(OUTLIERS, 5, 4)),
	# the same with features that say nothing
	"scattered, 45 useless features" = function() with_outliers(cbind(normals(N - OUTLIERS, 5), normals(N - OUTLIERS, 45)), cbind(uniforms(OUTLIERS, 5, 4), normals(OUTLIERS, 45))),
	# the usual ones are in two groups, so the overall mean and covariance say little
	"two groups" = function() with_outliers(normals(N - OUTLIERS, 3) + 5 * sample(c(-1, 1), N - OUTLIERS, TRUE), uniforms(OUTLIERS, 3, 8)),
	# features on very different scales, with long tails: nothing but the order matters to the outliers
	"long tails" = function() with_outliers(exp(normals(N - OUTLIERS, 5, 1)), exp(normals(OUTLIERS, 5, 2) + 1)),
	# outliers that are many and close together, as in the paper (Mulcross): two groups of 50, so the 10th neighbor of an outlier is near
	"outliers in clumps" = function() with_outliers(normals(N - 100, 4), rbind(clump(50, 4, c(3, 3, 0, 0)), clump(50, 4, c(-3, 0, 3, 0)))),
	# rare levels of factors, and values that are missing at random
	"factors, 10% missing" = function(){
		data = with_outliers(normals(N - OUTLIERS, 4), uniforms(OUTLIERS, 4, 4))
		draw_level = function(rare) ifelse(rare & runif(N) < 0.5, sample(c("x", "y", "z"), N, TRUE), sample(c("a", "b", "c"), N, TRUE))
		data$X[matrix(runif(4 * N) < 0.1, N)] = NA
		data$X$f = factor(draw_level(data$outlier == 1))
		data$X$g = factor(draw_level(data$outlier == 1))
		data
	},
	# here it should NOT help: each feature alone is as usual, but not two together
	"broken correlation" = function(){
		usual = normals(N - OUTLIERS, 4)
		usual[, 2] = 0.98 * usual[, 1] + sqrt(1 - 0.98^2) * usual[, 2]
		usual[, 4] = 0.98 * usual[, 3] + sqrt(1 - 0.98^2) * usual[, 4]
		with_outliers(usual, normals(OUTLIERS, 4))
	},
	# nor here: the outliers are in the middle of a ring
	"ring" = function(){
		angle = runif(N - OUTLIERS, 0, 2 * pi)
		with_outliers(cbind(cos(angle), sin(angle)) * 4 + normals(N - OUTLIERS, 2, 0.3), normals(OUTLIERS, 2, 0.5))
	},
	# and there is nothing to find here
	"no outliers" = function() with_outliers(normals(N - OUTLIERS, 5), normals(OUTLIERS, 5))
)
# Real data with two classes: all of the usual class, and so many of the other one, drawn anew each time, that they are 5%. As always with such data, nobody knows whether the other class is unusual in its features.
usual_class = c("breast cancer" = 1, "ionosphere" = 1, "parkinsons" = 1, "sonar" = -1, "musk" = -1, "liver" = 1, "german credit" = 1, "australian credit" = -1, "transfusion" = -1, "haberman" = 1, "voting" = -1)
data_names = c(names(simulations), names(usual_class))
data_of = function(name, rep){
	set.seed(1e6 + 1000 * rep + match(name, data_names))
	if (name %in% names(simulations)){
		return(simulations[[name]]())
	}
	usual = which(real[[name]]$y == usual_class[[name]])
	others = setdiff(seq_along(real[[name]]$y), usual)
	rows = c(usual, sample(others, min(length(others), max(5, round(length(usual) / 19)))))
	list(X = real[[name]]$X[rows, , drop = FALSE], outlier = as.integer(!(rows %in% usual)))
}

# The simple methods, on all features scaled to the variance 1. Factors are 0/1 columns, and missing values are the mean of the column
scaled = function(X){
	columns = lapply(X, function(x) if (is.numeric(x)) x else {x = factor(x); vapply(levels(x), function(l) as.numeric(x == l), numeric(length(x)))})
	M = do.call(cbind, columns)
	M = apply(M, 2, function(x) replace(x, is.na(x), mean(x, na.rm = TRUE)))
	M = M[, apply(M, 2, stats::sd) > 0, drop = FALSE]
	unname(scale(M))
}
nearest = function(M) apply(as.matrix(stats::dist(M)), 1, function(d) sort(d, partial = K + 1)[K + 1]) # the first is the observation itself
mahalanobis_distance = function(M){ # in the directions in which the data vary
	e = eigen(stats::cov(M), symmetric = TRUE)
	keep = e$values > 1e-8 * e$values[1]
	rowSums(sweep(M %*% e$vectors[, keep, drop = FALSE], 2, sqrt(e$values[keep]), `/`)^2)
}
largest = function(M) apply(abs(M), 1, max)

# Which share of pairs of an outlier and a usual observation is in the right order?
auc = function(score, outlier){
	r = rank(score)
	n1 = sum(outlier)
	(sum(r[outlier == 1]) - n1 * (n1 + 1) / 2) / (n1 * (length(outlier) - n1))
}
# The mean precision at each outlier, going down the scores. Equal scores come together
average_precision = function(score, outlier){
	at = sort(unique(score), decreasing = TRUE)
	found = vapply(at, function(s) sum(outlier[score >= s]), 0)
	flagged = vapply(at, function(s) sum(score >= s), 0)
	sum(diff(c(0, found)) * found / flagged) / sum(outlier)
}

score_once = function(name, rep){
	data = data_of(name, rep)
	X = data$X
	row = function(method, f){
		seconds = system.time(score <- f())[["elapsed"]]
		stopifnot(!anyNA(score))
		data.frame(data = name, repetition = rep, method = method, n = nrow(X), outliers = sum(data$outlier), auc = auc(score, data$outlier), average_precision = average_precision(score, data$outlier), seconds = seconds,
			version = as.character(utils::packageVersion("YARF")))
	}
	forest = function(...) YARF_isolation(X, seed = rep, verbose = FALSE, ...)
	rbind(
		row("isolation", function() forest()$score_oob),
		row("isolation, as in the paper", function() stats::predict(suppressWarnings(forest(num_trees = 100, sample_size = min(256, nrow(X)))), X)),
		row("10th neighbor", function() nearest(scaled(X))),
		row("Mahalanobis", function() mahalanobis_distance(scaled(X))),
		row("largest feature", function() largest(scaled(X)))
	)
}

chosen = arg("data", NA)
chosen = if (is.na(chosen)) data_names else strsplit(chosen, ";", fixed = TRUE)[[1]]
stopifnot(chosen %in% data_names)
invisible(utils::capture.output(set_YARF_num_cores(1)))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) #of the repetitions
jobs = expand.grid(name = chosen, rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), stringsAsFactors = FALSE)
# f(i) for each i, each in a new process. mclapply() makes none for one core. This process must never do any matrix algebra: some libraries for it start threads, and in a copy of a process that has them they hang
apart = function(is, f, cores){
	if (cores > 1) parallel::mclapply(is, f, mc.cores = cores, mc.preschedule = FALSE) else lapply(is, function(i) parallel::mccollect(parallel::mcparallel(f(i)))[[1]])
}
results = apart(seq_len(nrow(jobs)), function(i) score_once(jobs$name[i], jobs$rep[i]), cores)
failed = !vapply(results, is.data.frame, logical(1))
if (any(failed)){
	first = which(failed)[1]
	stop(sum(failed), " of ", length(failed), " jobs failed, first ", jobs$name[first], ": ", results[[first]])
}
utils::write.csv(do.call(rbind, results), out, row.names = FALSE)
