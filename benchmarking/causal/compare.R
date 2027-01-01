# Causal forests, YARF_causal(), against the package grf and simpler ways, on simulations whose effects are known.
#
#   Rscript compare.R --design effects --reps 20 --sizes "500;2000" --cores 3 --out effects.csv [--data "smooth;rare"] [--shard 1/4]
#   Rscript compare.R --design averages --reps 400 --sizes 500 --cores 3 --out averages.csv
#
# effects: how far the effects of 1000 new observations are from the truth, and how often it is within 1.96 standard errors for 200 of them. averages: whether the confidence intervals of average effects hold what they
# say, and how often the test finds differences between effects, where there are some and where there are none. Each fit has one thread and a process of its own; --cores of them run at the same time. What is done is
# kept in <out>.parts, so a run that was stopped goes on. Linux or macOS. summarize.R makes the report, with the pass mark.
suppressPackageStartupMessages(library(YARF))

args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
design = match.arg(arg("design", "effects"), c("effects", "averages"))
reps = as.integer(arg("reps", if (design == "effects") 20 else 400))
sizes = as.integer(strsplit(arg("sizes", if (design == "effects") "500;2000" else "500"), ";", fixed = TRUE)[[1]])
stopifnot(sizes %in% c(500, 2000, 8000)) # the seeds depend on them
cores = as.integer(arg("cores", 3))
out = arg("out", paste0(design, ".csv"))
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
source(file.path(here, "simulations.R"))
has_grf = requireNamespace("grf", quietly = TRUE)
chosen = strsplit(arg("data", paste(names(effect_simulations), collapse = ";")), ";", fixed = TRUE)[[1]]
stopifnot(chosen %in% names(effect_simulations))
NUM_TREES = 2000 # the default of both packages

quietly = function(expr){
	utils::capture.output(result <- suppressWarnings(expr))
	result
}
timed = function(f) list(seconds = system.time(result <- quietly(f()))[["elapsed"]], result = result)
draw = function(name, n, rep, offset){
	set.seed(offset + 1000 * rep + 10 * match(name, names(effect_simulations)) + match(n, c(500, 2000, 8000)))
	draw_effects(name, n)
}
causal = function(d, rep) YARF_causal(d$X, d$y, d$treatment, seed = rep, verbose = FALSE)
grf_causal = function(d, rep) grf::causal_forest(as.matrix(d$X), d$y, d$treatment, num.trees = NUM_TREES, num.threads = 1, seed = rep)

# --- the effect of each observation ---
NUM_WITH_SE = 200
of_effects = function(name, n, rep){
	d = draw(name, n, rep, 3e6)
	two_arms = !isTRUE(effect_simulations[[name]]$continuous)
	some = seq_len(NUM_WITH_SE)
	rows = list()
	add = function(method, tau, seconds, se = NULL) rows[[length(rows) + 1]] <<- data.frame(data = name, n = n, repetition = rep, method = method, rmse = sqrt(mean((tau - d$effect_test)^2)),
		bias = mean(tau - d$effect_test), covered = if (is.null(se)) NA else mean(abs(tau[some] - d$effect_test[some]) <= 1.96 * se, na.rm = TRUE), se = if (is.null(se)) NA else sqrt(mean(se^2, na.rm = TRUE)),
		without_se = if (is.null(se)) NA else mean(is.na(se)), seconds = seconds)
	fit = timed(function() causal(d, rep))
	add("YARF_causal", predict(fit$result, d$X_test), fit$seconds, quietly(predict(fit$result, d$X_test[some, ], se = TRUE))$se.fit)
	average = quietly(YARF_average_effect(fit$result))$estimate
	add("average", rep(average, nrow(d$X_test)), fit$seconds) # the same effect for everybody
	if (has_grf){
		fit = timed(function() grf_causal(d, rep))
		add("grf", predict(fit$result, as.matrix(d$X_test))$predictions, fit$seconds, sqrt(predict(fit$result, as.matrix(d$X_test[some, ]), estimate.variance = TRUE)$variance.estimates))
	}
	if (two_arms){ # the difference of two forests, one for each arm
		fit = timed(function() lapply(0:1, function(arm) YARF(d$X[d$treatment == arm, ], d$y[d$treatment == arm], num_trees = NUM_TREES / 2, seed = rep + arm, verbose = FALSE, calculate_oob_error = FALSE)))
		add("two forests", predict(fit$result[[2]], d$X_test) - predict(fit$result[[1]], d$X_test), fit$seconds)
	}
	# one forest with the treatment as a feature, and by how much its prediction rises with it
	with = function(X, treatment) cbind(X, treatment = treatment)
	fit = timed(function() YARF(with(d$X, d$treatment), d$y, num_trees = NUM_TREES, seed = rep, verbose = FALSE, calculate_oob_error = FALSE))
	at = if (two_arms) cbind(0, 1)[rep(1, nrow(d$X_test)), ] else effect_simulations[[name]]$treatment(d$X_test) + cbind(-0.5, 0.5)[rep(1, nrow(d$X_test)), ]
	add("one forest", predict(fit$result, with(d$X_test, at[, 2])) - predict(fit$result, with(d$X_test, at[, 1])), fit$seconds)
	do.call(rbind, rows)
}

# --- averages and the test ---
TARGETS = c("all", "treated", "control", "overlap")
true_averages = function(name){ # of the population
	simulation = effect_simulations[[name]]
	set.seed(1)
	X = uniform(1e6, simulation$p)
	e = simulation$treatment(X)
	effect = simulation$effect(X)
	if (isTRUE(simulation$continuous)) return(c(all = mean(effect), treated = NA, control = NA, overlap = mean(effect)))
	of = function(weights) sum(weights * effect) / sum(weights)
	c(all = mean(effect), treated = of(e), control = of(1 - e), overlap = of(e * (1 - e)))
}
WITH_GRF = 50 # repetitions, as it is not in the pass mark here
of_averages = function(name, n, rep){
	d = draw(name, n, rep, 4e7)
	rows = list()
	add = function(method, target, estimate, se, p = NA) rows[[length(rows) + 1]] <<- data.frame(data = name, n = n, repetition = rep, method = method, target = target, truth = if (target == "test") NA else truths[[name]][[target]],
		estimate = estimate, se = se, p = p)
	fit = quietly(causal(d, rep))
	targets = TARGETS[if (isTRUE(effect_simulations[[name]]$continuous)) c(1, 4) else 1 : 4]
	for (target in targets) with(quietly(YARF_average_effect(fit, target)), add("YARF_causal", target, estimate, se))
	add("YARF_causal", "test", NA, NA, quietly(YARF_heterogeneity(fit))$p_value)
	if (has_grf && rep <= WITH_GRF){
		fit = quietly(grf_causal(d, rep))
		for (target in targets){
			found = quietly(grf::average_treatment_effect(fit, target.sample = target))
			add("grf", target, found[[1]], found[[2]])
		}
		add("grf", "test", NA, NA, quietly(grf::test_calibration(fit))[2, 4])
	}
	do.call(rbind, rows)
}

invisible(utils::capture.output(set_YARF_num_cores(1)))
if (design == "averages") truths = sapply(chosen, true_averages, simplify = FALSE)
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) #of the repetitions
jobs = expand.grid(name = chosen, rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), n = sizes, stringsAsFactors = FALSE)
parts = paste0(out, ".parts")
dir.create(parts, showWarnings = FALSE)
one = function(i) with(jobs[i, ], {
	file = file.path(parts, paste0(paste(name, n, rep, sep = "-"), ".rds"))
	if (!file.exists(file)){
		found = (if (design == "effects") of_effects else of_averages)(name, n, rep)
		saveRDS(found, paste0(file, ".new"))
		file.rename(paste0(file, ".new"), file)
	}
	readRDS(file)
})
# each in a new process, also with one core
results = if (cores > 1) parallel::mclapply(seq_len(nrow(jobs)), one, mc.cores = cores, mc.preschedule = FALSE) else lapply(seq_len(nrow(jobs)), function(i) parallel::mccollect(parallel::mcparallel(one(i)))[[1]])
failed = !vapply(results, is.data.frame, logical(1))
if (any(failed)){
	first = which(failed)[1]
	stop(sum(failed), " of ", length(failed), " fits failed, first ", paste(jobs[first, ], collapse = " "), ": ", results[[first]])
}
results = do.call(rbind, results)
results$version = as.character(utils::packageVersion("YARF"))
utils::write.csv(results, out, row.names = FALSE)
