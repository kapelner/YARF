# Are the standard errors of YARF_importance() right? Draws the same data again and again. The spread of the importances over these data sets is what the standard errors of
# each single data set should say.
#
#   Rscript importance.R --reps 200 --cores 4 --out fits [--data "regression, n = 500"] [--shard 1/4]
#
# Writes fits-importance.csv, with a row for each variable or group and repetition. Every fit uses one thread; repetitions run at the same time on --cores processes.
# summarize_importance.R makes the report.
suppressPackageStartupMessages(library(YARF))
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
source(file.path(here, "common.R"))

NUM_TREES = 300
NUM_SUBSAMPLES = 50
friedman = function(X) 10 * sin(pi * X$x1 * X$x2) + 20 * (X$x3 - 0.5)^2 + 10 * X$x4 + 5 * X$x5
five_and_noise = function(n) stats::setNames(as.data.frame(matrix(runif(n * 8), n)), c(paste0("x", 1 : 5), paste0("noise", 1 : 3)))
regression = function(n) function(){
	X = five_and_noise(n)
	list(X = X, y = friedman(X) + rnorm(n))
}
classification = function(n) function(){
	X = five_and_noise(n)
	list(X = X, y = factor(ifelse(runif(n) < plogis((friedman(X) - 14) / 1.5), "a", "b")))
}
#two features that are nearly the same, a factor, and groups
groups = function(n) function(){
	X = data.frame(a = rnorm(n), color = factor(sample(c("red", "green", "blue", "white"), n, replace = TRUE)), b = rnorm(n), noise1 = rnorm(n), noise2 = rnorm(n))
	X$twin = X$a + rnorm(n, sd = 0.3)
	list(X = X, y = 2 * X$a + c(red = 2, green = 0, blue = -2, white = 0)[as.character(X$color)] + X$b + rnorm(n),
		covariates = list("a and its twin" = c("a", "twin"), color = "color", b = "b", "noise, 2 features" = c("noise1", "noise2")))
}
settings = list(
	"regression, n = 500" = regression(500),
	"regression, n = 1500" = regression(1500),
	"classification, n = 500" = classification(500),
	"classification, n = 1500" = classification(1500),
	"groups, n = 500" = groups(500)
)

fit_once = function(name, rep){
	set.seed(1e6 + 1000 * rep + match(name, names(settings)))
	data = settings[[name]]()
	mod = YARF(data$X, data$y, num_trees = NUM_TREES, mtry = max(1, ncol(data$X) %/% 3), seed = rep, calculate_oob_error = FALSE, verbose = FALSE)
	table = YARF_importance(mod, covariates = data$covariates, num_subsamples = NUM_SUBSAMPLES)$table
	list(importance = data.frame(setting = name, rep = rep, variable = table$name, matters = !grepl("^noise", table$name), importance = table$importance, standard_error = table$standard_error))
}

run_study(fit_once, names(settings), 200)
