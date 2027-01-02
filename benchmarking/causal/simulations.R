# Simulations of treatments whose effect is known for each observation. Fixed before any result was seen.
#
# Each has p, and from the features the propensity (or the mean of a continuous treatment), the mean response at the mean treatment, and the effect.
uniform = function(n, p) as.data.frame(matrix(stats::runif(n * p), n))
steps = function(x) 1 + stats::plogis(20 * (x - 1 / 3)) # equation 28 of Wager and Athey (2018)
zero = function(X) rep(0, nrow(X))
half = function(X) rep(0.5, nrow(X))
trend = function(X) 2 * X[, 3] + X[, 4]
effect_simulations = list(
	none = list(p = 10, treatment = half, mean = trend, effect = zero),
	constant = list(p = 10, treatment = half, mean = trend, effect = function(X) rep(1, nrow(X))),
	smooth = list(p = 10, treatment = half, mean = zero, effect = function(X) steps(X[, 1]) * steps(X[, 2])),                    # from 1 to 4
	step = list(p = 10, treatment = half, mean = trend, effect = function(X) 2 * (X[, 1] > 0.5 & X[, 2] > 0.3)),
	useless = list(p = 60, treatment = half, mean = trend, effect = function(X) steps(X[, 1]) * steps(X[, 2])),                  # 56 of 60 features do nothing
	confounding = list(p = 10, treatment = function(X) (1 + stats::dbeta(X[, 3], 2, 4)) / 4, mean = function(X) 2 * X[, 3] - 1,  # table 1 of Athey, Tibshirani and Wager (2019)
		effect = function(X) steps(X[, 1]) * steps(X[, 2])),
	rare = list(p = 10, treatment = function(X) rep(0.05, nrow(X)), mean = trend, effect = function(X) 1 + 2 * X[, 1]),
	continuous = list(p = 10, treatment = function(X) X[, 3], continuous = TRUE, mean = trend, effect = function(X) 1 + X[, 1] + (X[, 2] > 0.5)),
	binary = list(p = 10, treatment = half, binary = TRUE, mean = function(X) 0.3 + 0.2 * X[, 3], effect = function(X) 0.4 * (X[, 1] > 0.5))
)

# mean is that of the response for the treatment 0.5, or for a continuous one at its mean
draw_effects = function(name, n, n_test = 1000){
	simulation = effect_simulations[[name]]
	X = uniform(n, simulation$p)
	level = simulation$treatment(X)
	effect = simulation$effect(X)
	if (isTRUE(simulation$continuous)){
		treatment = level + stats::rnorm(n)
		mu = simulation$mean(X) + (treatment - level) * effect
	} else {
		treatment = as.numeric(stats::runif(n) < level)
		mu = simulation$mean(X) + (treatment - 0.5) * effect
	}
	y = if (isTRUE(simulation$binary)) as.numeric(stats::runif(n) < mu) else mu + stats::rnorm(n)
	X_test = uniform(n_test, simulation$p)
	list(X = X, y = y, treatment = treatment, effect = effect, X_test = X_test, effect_test = simulation$effect(X_test))
}
