# YARF_mixed() against forests that ignore the clusters, or know them in another way: errors for new observations of known and of new clusters, estimated variances, iterations and time.
#
#   Rscript compare.R --reps 20 --cores 2 --out fits.csv [--trees 100] [--data "paper, large effects;red wine"] [--shard 1/4]
#
# Each fit has one thread and a process of its own. --cores of them run at the same time. summarize.R makes the report.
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

# --- simulations ---
# The mean of Hajjem et al., equation 3.3: 3 of 9 independent normal features matter. Its variance is about 12.5
hajjem = function(X) 2 * X[, 1] + X[, 2]^2 + 4 * (X[, 3] > 0) + 2 * log(abs(X[, 1])) * X[, 3]
# sizes: of the clusters. m: the factor of the mean. The variances are those of the intercepts, of the slopes of the first feature, and of the errors.
# of_cluster: two of the features that matter have one value for each cluster
simulation = function(sizes, m = 0.8, intercept = 0, slope = 0, error = 1, of_cluster = FALSE) list(variances = c(intercept = intercept, slope = slope, error = error), slopes = slope > 0, draw = function(){
	make = function(sizes, b){
		cluster = rep(seq_along(sizes), sizes)
		X = as.data.frame(matrix(rnorm(length(cluster) * 9), ncol = 9))
		if (of_cluster){
			X[, 2] = b$x2[cluster]
			X[, 3] = b$x3[cluster]
		}
		list(X = X, y = m * hajjem(X) + b$intercept[cluster] + b$slope[cluster] * X[, 1] + rnorm(nrow(X), sd = sqrt(error)), cluster = cluster)
	}
	effects = function(G) list(intercept = rnorm(G, sd = sqrt(intercept)), slope = rnorm(G, sd = sqrt(slope)), x2 = rnorm(G), x3 = rnorm(G))
	b = effects(length(sizes))
	list(train = make(sizes, b), known = make(rep(ceiling(2000 / length(sizes)), length(sizes)), b), new = make(rep(5, 400), effects(400)))
})
few = c(20, 40, 60, 80, 100, 20, 40, 60, 80, 100)       # 10 clusters, n = 600
paper = rep(c(1, 3, 5, 7, 9), each = 20)                # 100 clusters, n = 500, as in the paper
simulations = list(
	"paper, no effect" = simulation(paper),
	"paper, small effects" = simulation(paper, intercept = 0.9),    # 10% of the variance of f(x) and the effects together
	"paper, large effects" = simulation(paper, intercept = 8),      # 50%
	"paper, much noise" = simulation(paper, intercept = 0.9, error = 6),
	"equal sizes" = simulation(rep(5, 100), intercept = 8),
	"few large clusters" = simulation(few, intercept = 8),
	"few large, no effect" = simulation(few),
	"random slopes" = simulation(paper, intercept = 2, slope = 4),
	"features of clusters" = simulation(paper, intercept = 2, of_cluster = TRUE),
	"features of clusters, no effect" = simulation(paper, of_cluster = TRUE)
)
# --- the regressions of ../data_sets.R have no clusters. Random ones show what the method costs if there is nothing to find ---
without_clusters = c("Friedman", "red wine")
make_data = function(name, rep){
	if (name %in% names(simulations)){
		set.seed(2e6 + 1000 * rep + match(name, names(simulations)))
		return(simulations[[name]]$draw())
	}
	set.seed(1e6 + 1000 * rep + number_of_data(name)) # the same data as in ../settings
	data = draw(name)
	n = length(data$y)
	n_test = length(data$y_test)
	list(train = list(X = data$X, y = data$y, cluster = sample(rep_len(seq_len(n %/% 5), n))), known = list(X = data$X_test, y = data$y_test, cluster = sample(n %/% 5, n_test, TRUE)),
		new = list(X = data$X_test, y = data$y_test, cluster = rep(NA, n_test)))
}

# --- the methods, fixed before any result was seen. Each gives a function that predicts, and what else it knows ---
TREES = as.integer(arg("trees", 100)) # of each forest. The simulations of the paper have 300, which take three times as long
of_forest = function(mod, seconds) list(predict = function(part) predict(mod, part$X), seconds = seconds, oob = mod$rmse_oob, trees = mod$num_trees)
timed = function(expr){
	utils::capture.output(seconds <- system.time(result <- suppressWarnings(expr))[["elapsed"]])
	list(result = result, seconds = seconds)
}
as_mixed = function(d, rep, slopes, errors = FALSE, ...){
	# the time without the folds for the errors, which others do not have, and with them. The model is the same
	short = timed(YARF_mixed(d$X, d$y, d$cluster, random = if (slopes) "V1", num_trees = TREES, seed = rep, verbose = FALSE, num_folds = 0, ...))
	fit = if (errors) timed(YARF_mixed(d$X, d$y, d$cluster, random = if (slopes) "V1", num_trees = TREES, seed = rep, verbose = FALSE, ...)) else short
	mod = fit$result
	list(predict = function(part) predict(mod, part$X, part$cluster), seconds = short$seconds, seconds_with_errors = if (errors) fit$seconds, oob_known = if (errors) mod$rmse_oob[["known_cluster"]], oob_new = if (errors) mod$rmse_oob[["new_cluster"]],
		intercept = mod$covariance[1, 1], slope = if (slopes) mod$covariance[2, 2] else NA, error = mod$residual_variance, iterations = mod$num_iterations, converged = mod$converged, trees = TREES * mod$num_iterations)
}
fit_all = function(name, d, rep){
	slopes = name %in% names(simulations) && simulations[[name]]$slopes
	forest = function(X = d$X, trees = TREES, ...) timed(YARF(X, d$y, num_trees = trees, seed = rep, verbose = FALSE, ...))
	fits = list(mixed = as_mixed(d, rep, slopes, errors = TRUE), "mixed, whole clusters" = as_mixed(d, rep, slopes, sample_clusters = TRUE))
	if (slopes) fits[["mixed, intercepts only"]] = as_mixed(d, rep, FALSE)
	plain = forest()
	fits$forest = of_forest(plain$result, plain$seconds)
	big = forest(trees = fits$mixed$trees)                  # as many trees as all iterations together
	fits[["forest, as many trees"]] = of_forest(big$result, big$seconds)
	trees = min(20000, max(TREES, round(TREES * fits$mixed$seconds / plain$seconds)))
	long = forest(trees = trees)                            # about the same time
	fits[["forest, as much time"]] = of_forest(long$result, long$seconds)
	whole = forest(clusters = d$cluster)
	fits[["forest with clusters"]] = of_forest(whole$result, whole$seconds)
	levels = sort(unique(d$cluster))
	with_factor = function(part) cbind(part$X, cluster_of = factor(match(part$cluster, levels), seq_along(levels)))
	dummies = forest(X = with_factor(d))                    # the clusters are a factor
	fits[["clusters as a factor"]] = c(list(predict = function(part) predict(dummies$result, with_factor(part))), of_forest(dummies$result, dummies$seconds)[-1])
	grouped = forest(X = with_factor(d), factors = "ordered")
	fits[["clusters as an ordered factor"]] = c(list(predict = function(part) predict(grouped$result, with_factor(part))), of_forest(grouped$result, grouped$seconds)[-1])
	fits
}
fit_once = function(name, rep){
	data = make_data(name, rep)
	fits = fit_all(name, data$train, rep)
	rmse = function(fit, part) sqrt(mean((part$y - suppressWarnings(fit$predict(part)))^2))
	or_na = function(x) if (is.null(x)) NA else x
	truth = if (name %in% names(simulations)) simulations[[name]]$variances else c(intercept = NA, slope = NA, error = NA)
	do.call(rbind, lapply(names(fits), function(method){
		fit = fits[[method]]
		new = data$new
		new$cluster = rep(NA, nrow(new$X))
		data.frame(data = name, repetition = rep, method = method, n = length(data$train$y), clusters = length(unique(data$train$cluster)), rmse_known = rmse(fit, data$known), rmse_new = rmse(fit, new), seconds = fit$seconds,
			trees = fit$trees, oob = or_na(fit$oob), oob_known = or_na(fit$oob_known), oob_new = or_na(fit$oob_new), intercept = or_na(fit$intercept), slope = or_na(fit$slope), error = or_na(fit$error),
			iterations = or_na(fit$iterations), converged = or_na(fit$converged), seconds_with_errors = or_na(fit$seconds_with_errors), true_intercept = truth[["intercept"]], true_slope = truth[["slope"]], true_error = truth[["error"]],
			version = as.character(utils::packageVersion("YARF")))
	}))
}

data_sets = c(names(simulations), without_clusters)
chosen = arg("data", NA)
if (!is.na(chosen)){
	chosen = strsplit(chosen, ";", fixed = TRUE)[[1]]
	stopifnot(chosen %in% data_sets)
	data_sets = chosen
}
invisible(utils::capture.output(set_YARF_num_cores(1)))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) #of the repetitions
jobs = expand.grid(data = data_sets, rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), stringsAsFactors = FALSE)
# f(i) for each i, each in a new process, as threads that were started in this one can make its copies hang. mclapply() makes none for one core.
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
