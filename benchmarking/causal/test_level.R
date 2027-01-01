# Which test finds differences between effects, and none where there are none? Run before YARF_heterogeneity() was written, to choose one by its level. Its seeds are not those of compare.R.
#
#   Rscript test_level.R --reps 250 --cores 3 [--n 500] [--data "constant;none"]
#
# All are the z of b in y~ = a w~ m + b w~ (effect - m), the best linear predictor of Chernozhukov et al., with m the mean of the predicted effects and standard errors HC3. They differ in the forest that predicts the effects:
#   oob           one forest, out of bag, as in test_calibration() of grf
#   sequential    the data are divided into five parts. Each but the first is tested with a forest for the parts before it, and the four z are added and divided by 2 (Luedtke and van der Laan 2016; Wager 2024)
#   last          only the last part of these
#   crossfit      each part with a forest for all others, and one regression for all parts; crossfit_centered: with the m of each part
#   grf           test_calibration()
# The results in README.md are from a first version, which used the same functions of the engine before they had their interface, with 600 trees and 300 for each part, and R's sandwich is used here instead of it.
suppressPackageStartupMessages(library(YARF))
args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
source(file.path(here, "simulations.R"))
effect_simulations$weak = list(p = 10, treatment = half, mean = trend, effect = function(X) 0.6 * (X[, 1] > 0.5)) # for the power
n = as.integer(arg("n", 500))
FOLDS = 5
z_of = function(y, w, effects, m = mean(effects)){
	fit = lm(y ~ 0 + I(w * m) + I(w * (effects - m)))
	coef(fit)[[2]] / sqrt(sandwich::vcovHC(fit, type = "HC3")[2, 2])
}
one = function(name, rep){
	set.seed(5e6 + rep)
	d = draw_effects(name, n, 1)
	quietly = function(expr) suppressWarnings(expr)
	fit = quietly(YARF_causal(d$X, d$y, d$treatment, num_trees = 600, seed = rep, verbose = FALSE))
	y = fit$y - fit$y_hat
	w = fit$treatment - fit$propensity
	part = rep_len(seq_len(FOLDS), n)
	predicted = function(from, to) predict(quietly(YARF_causal(d$X[from, ], d$y[from], d$treatment[from], fit$y_hat[from], fit$propensity[from], num_trees = 300, seed = rep, verbose = FALSE)), d$X[to, ])
	z = vapply(2 : FOLDS, function(k) z_of(y[part == k], w[part == k], predicted(part < k, part == k)), 0)
	others = numeric(n)
	for (k in seq_len(FOLDS)) others[part == k] = predicted(part != k, part == k)
	c(oob = z_of(y, w, fit$effects_oob), sequential = sum(z) / sqrt(FOLDS - 1), last = z[FOLDS - 1], crossfit = z_of(y, w, others), crossfit_centered = z_of(y, w, others, ave(others, part)),
		grf = if (requireNamespace("grf", quietly = TRUE)) grf::test_calibration(grf::causal_forest(as.matrix(d$X), d$y, d$treatment, num.trees = 600, num.threads = 1, seed = rep))[2, 3])
}
invisible(utils::capture.output(set_YARF_num_cores(1)))
for (name in strsplit(arg("data", "constant;none"), ";", fixed = TRUE)[[1]]){
	z = do.call(rbind, parallel::mclapply(seq_len(as.integer(arg("reps", 250))), function(rep) one(name, rep), mc.cores = as.integer(arg("cores", 3)), mc.preschedule = FALSE))
	cat(name, "\n")
	print(round(rbind("rejected, %" = 100 * colMeans(z > qnorm(0.95)), "mean of z" = colMeans(z), "sd of z" = apply(z, 2, sd)), 2))
}
