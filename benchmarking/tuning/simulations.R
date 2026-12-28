# Simulated data for the choice of the rules of YARF_tune(), so that they need not be chosen on the data sets of ../data_sets.R, which judge them. To be sourced.
#   others[[name]](n)     n observations: a list with X and y. It uses R's random numbers.
uniform = function(n, p) as.data.frame(matrix(runif(n * p), n))
others = list(
	"Friedman 2" = function(n){
		X = uniform(n, 6)
		a = 100 * X[, 1]; b = pi * (40 + 520 * X[, 2]); d = 1 + 10 * X[, 4]
		y = sqrt(a^2 + (b * X[, 3] - 1 / (b * d))^2)
		list(X = X, y = y + rnorm(n, sd = 125))
	},
	"steps" = function(n){
		X = uniform(n, 8)
		list(X = X, y = 2 * (X[, 1] > 0.5) * (X[, 2] > 0.3) + (X[, 3] > 0.7) - (X[, 4] < 0.2) + rnorm(n, sd = 0.3))
	},
	"smooth, noisy" = function(n){
		X = uniform(n, 5)
		list(X = X, y = sin(3 * X[, 1]) + X[, 2] * X[, 3] + rnorm(n, sd = 1))
	},
	"sparse" = function(n){
		X = uniform(n, 40)
		list(X = X, y = 4 * X[, 1] + 3 * abs(X[, 2] - 0.5) + 2 * X[, 3] * X[, 4] + rnorm(n, sd = 0.5))
	},
	"nearly no noise" = function(n){
		X = uniform(n, 4)
		list(X = X, y = 10 * X[, 1] * X[, 2] + sin(6 * X[, 3]) + rnorm(n, sd = 0.05))
	},
	"circles" = function(n){
		X = uniform(n, 6)
		inside = (X[, 1] - 0.5)^2 + (X[, 2] - 0.5)^2 < 0.13
		list(X = X, y = factor(ifelse(xor(inside, runif(n) < 0.1), "in", "out")))
	},
	"noisy classes" = function(n){
		X = uniform(n, 8)
		list(X = X, y = factor(ifelse(runif(n) < plogis(2 * (X[, 1] + X[, 2] - 1)), "yes", "no")))
	},
	"three classes" = function(n){
		X = as.data.frame(matrix(rnorm(n * 10), n))
		score = cbind(X[, 1] + X[, 2], X[, 3] * 1.5, X[, 4] - X[, 5]) + matrix(rnorm(n * 3, sd = 0.7), n)
		list(X = X, y = factor(c("a", "b", "c")[max.col(score)]))
	}
)
