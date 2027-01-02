# With how many trees do all single effects have a standard error? Its variance can be estimated to be negative, and there is none then. 200 new observations, and the same first two forests for all numbers of trees.
#   Rscript missing_standard_errors.R [--reps 3] [--n 2000] [--trees "2000;4000;8000"] [--data "none;step;useless"]
suppressPackageStartupMessages(library(YARF))
args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
source(file.path(here, "simulations.R"))
invisible(utils::capture.output(set_YARF_num_cores(1)))
for (rep in seq_len(as.integer(arg("reps", 3)))) for (name in strsplit(arg("data", "none;step;useless"), ";", fixed = TRUE)[[1]]){
	set.seed(7e7 + rep)
	d = draw_effects(name, as.integer(arg("n", 2000)), 200)
	first = suppressWarnings(YARF_causal(d$X, d$y, d$treatment, seed = rep, num_trees = 50, verbose = FALSE))
	for (num_trees in as.integer(strsplit(arg("trees", "2000;4000;8000"), ";", fixed = TRUE)[[1]])){
		fit = suppressWarnings(YARF_causal(d$X, d$y, d$treatment, first$y_hat, first$propensity, seed = rep, num_trees = num_trees, verbose = FALSE))
		found = suppressWarnings(predict(fit, d$X_test, se = TRUE))
		cat(name, "repetition", rep, "trees", num_trees, "missing", 100 * mean(is.na(found$se.fit)), "%, truth covered", round(100 * mean(abs(found$fit - d$effect_test) <= 1.96 * found$se.fit, na.rm = TRUE)), "%\n")
	}
}
