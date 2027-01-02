# Are the standard errors of single effects as large as the effects vary from one data set to the next? 20 fixed observations, many data sets.
#   Rscript standard_errors.R --reps 60 --cores 3 [--n 500] [--data "step;confounding;rare"]
suppressPackageStartupMessages(library(YARF))
args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
source(file.path(here, "simulations.R"))
n = as.integer(arg("n", 500))
invisible(utils::capture.output(set_YARF_num_cores(1)))
report = do.call(rbind, lapply(strsplit(arg("data", "step;confounding;rare"), ";", fixed = TRUE)[[1]], function(name){
	set.seed(77)
	new = uniform(20, effect_simulations[[name]]$p)
	truth = effect_simulations[[name]]$effect(new)
	fits = parallel::mclapply(seq_len(as.integer(arg("reps", 60))), function(rep){
		set.seed(6e7 + rep)
		d = draw_effects(name, n, 1)
		suppressWarnings(predict(YARF_causal(d$X, d$y, d$treatment, seed = rep, verbose = FALSE), new, se = TRUE))
	}, mc.cores = as.integer(arg("cores", 3)), mc.preschedule = FALSE)
	effects = sapply(fits, `[[`, "fit")
	errors = sapply(fits, `[[`, "se.fit")
	centers = rowMeans(effects)
	data.frame(data = name, n = n, spread = sqrt(mean(apply(effects, 1, var))), se = sqrt(mean(errors^2, na.rm = TRUE)), bias = sqrt(mean((centers - truth)^2)),
		truth_covered = 100 * mean(abs(effects - truth) <= 1.96 * errors, na.rm = TRUE), mean_covered = 100 * mean(abs(effects - centers) <= 1.96 * errors, na.rm = TRUE), missing = 100 * mean(is.na(errors)))
}))
print(report, digits = 3)
