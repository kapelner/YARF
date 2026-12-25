# Fits forests to the same training data and compares their errors on test data:
#   default    YARF(X, y)
#   converged  YARF(X, y, fit_until_convergence = TRUE)
#   tight      the same with half of the default tolerance
#
#   Rscript compare.R --reps 40 --cores 4 --out fits.csv [--data "Friedman;sonar"] [--shard 1/4]
#
# All get the same seed, so their first trees are the same and only the number of trees differs. Every fit uses one thread;
# repetitions run at the same time on --cores processes. summarize.R makes the report.
suppressPackageStartupMessages(library(YARF))

args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
reps = as.integer(arg("reps", 40))
cores = as.integer(arg("cores", 4))
out = arg("out", "fits.csv")
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))

# --- simulated data: a function that draws n observations ---
friedman = function(n, noise, p = 10){
	X = as.data.frame(matrix(runif(n * p), n))
	list(X = X, y = 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5] + rnorm(n, sd = noise))
}
simulated = list(
	"Friedman" = function(n) friedman(n, 1),
	"Friedman, noisy" = function(n) friedman(n, 5),
	"Friedman, 20% missing" = function(n){
		data = friedman(n, 1)
		data$X[matrix(runif(n * 10) < 0.2, n)] = NA
		data
	},
	"linear, 50 features" = function(n){
		X = as.data.frame(matrix(rnorm(n * 50), n))
		list(X = X, y = as.vector(as.matrix(X[, 1 : 10]) %*% rep(1, 10)) + rnorm(n, sd = 2))
	},
	"Friedman, 2 classes" = function(n){
		data = friedman(n, 0)
		data$y = factor(ifelse(runif(n) < stats::plogis(data$y - 14.4), "yes", "no"), levels = c("no", "yes"))
		data
	},
	"Friedman, 4 classes" = function(n){
		data = friedman(n, 2)
		data$y = cut(data$y, c(-Inf, 11, 14.4, 18, Inf), labels = c("a", "b", "c", "d"))
		data
	}
)

# --- real data: all observations; a fifth of them, drawn anew each time, are for the test ---
read_data = function(...){
	env = new.env()
	load(file.path(here, "..", ...), env)
	env
}
from_package = function(file, name){ #the response is the last column
	data = read_data("..", "YARF", "data", file)[[name]]
	list(X = data[, -ncol(data), drop = FALSE], y = as.numeric(data[[ncol(data)]]))
}
from_uci = function(name){
	env = read_data("Data", paste0(name, ".RData"))
	stopifnot(length(ls(env)) == 1)
	data = env[[ls(env)]]
	list(X = as.data.frame(data$X), y = factor(data$y))
}
real = list(
	"automobile" = from_package("automobile.RData", "automobile"),
	"triazine" = from_package("benchmark_datasets.RData", "triazine"),
	"red wine" = from_package("benchmark_datasets.RData", "wine.red")
)
for (name in c("australian_credit", "breast_cancer", "german_credit", "haberman", "ionosphere", "liver", "musk", "parkinsons", "sonar", "tic", "transfusion", "voting")){
	real[[gsub("_", " ", name)]] = from_uci(name)
}

draw = function(name){
	if (name %in% names(simulated)){
		train = simulated[[name]](500)
		test = simulated[[name]](5000)
		return(list(X = train$X, y = train$y, X_test = test$X, y_test = test$y))
	}
	data = real[[name]]
	test = sample(length(data$y), round(length(data$y) / 5))
	list(X = data$X[-test, , drop = FALSE], y = data$y[-test], X_test = data$X[test, , drop = FALSE], y_test = data$y[test])
}

compare_once = function(name, rep){
	set.seed(1e6 + 1000 * rep + match(name, c(names(simulated), names(real))))
	data = draw(name)
	regression = is.numeric(data$y)
	# 1 - R^2 with the variance of the training responses, which is the unit of the tolerance, or the misclassification rate
	error = function(mod){
		y_hat = predict(mod, data$X_test)
		if (regression) mean((y_hat - data$y_test)^2) / mean((data$y - mean(data$y))^2) else mean(y_hat != data$y_test)
	}
	build = function(...){
		seconds = system.time({
			utils::capture.output(mod <- suppressWarnings(YARF(data$X, data$y, seed = rep, verbose = FALSE, ...)))
			YARF:::cpp_forest_wait(YARF:::forest_pointer(mod))
		})[["elapsed"]]
		status = YARF:::cpp_forest_status(YARF:::forest_pointer(mod))
		list(error = error(mod), trees = status$num_trees_completed, seconds = seconds, converged = status$converged, tolerance = mod$tolerance)
	}
	converged = build(fit_until_convergence = TRUE)
	fits = list(default = build(), converged = converged, tight = build(fit_until_convergence = TRUE, tolerance = converged$tolerance / 2))
	do.call(rbind, lapply(names(fits), function(forest) data.frame(
		data = name, source = if (name %in% names(real)) "real" else "simulated", task = if (regression) "regression" else "classification",
		n = length(data$y), p = ncol(data$X), rep = rep, forest = forest, fits[[forest]]
	)))
}

chosen = arg("data", NA)
chosen = if (is.na(chosen)) c(names(simulated), names(real)) else strsplit(chosen, ";", fixed = TRUE)[[1]]
stopifnot(chosen %in% c(names(simulated), names(real)))
invisible(utils::capture.output(set_YARF_num_cores(1)))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) #of the repetitions
jobs = expand.grid(name = chosen, rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), stringsAsFactors = FALSE)
results = parallel::mclapply(seq_len(nrow(jobs)), function(i) compare_once(jobs$name[i], jobs$rep[i]), mc.cores = cores, mc.preschedule = FALSE)
failed = vapply(results, inherits, logical(1), "try-error")
if (any(failed)){
	stop(sum(failed), " of ", length(failed), " comparisons failed, first ", jobs$name[which(failed)[1]], ": ", results[[which(failed)[1]]])
}
utils::write.csv(do.call(rbind, results), out, row.names = FALSE)
