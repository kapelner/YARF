# YARF_importance(type = "sobol") against the Sobol-MDA of its authors: are the values the same, and do they tell what matters from noise and from a useless copy?
# All values are in % of the variance of the responses. The true value of a feature is the variance that no function of the others can explain, E[Var(f(X) | the others)]: this is what the estimate tends to for a forest that comes close to f.
importance_data = function(make, truth, copy = integer(), n = 1000) function() c(make(n), list(truth = truth, copy = copy))
# the true values for a linear function of normal features: the squares of the coefficients times the variance of each feature given the others
linear_truth = function(b, sigma) b^2 / diag(solve(sigma))
correlated_features = function(n, sigma) as.data.frame(as.matrix(normal_features(n, ncol(sigma))) %*% chol(sigma))
with_copy = diag(10)
with_copy[1, 4] = with_copy[4, 1] = 0.96
group = diag(10)
group[1 : 5, 1 : 5] = 0.7 + 0.3 * diag(5)
linear = function(b, sigma) function(n){X = correlated_features(n, sigma); list(X = X, y = as.vector(as.matrix(X) %*% b) + rnorm(n))}
# of 10 sin(pi x1 x2): the mean over x1 of its variance over x2, by numbers
of_sine = local({x = (seq_len(1000) - 0.5) / 1000; mean(vapply(x, function(one) mean((10 * sin(pi * one * x))^2) - mean(10 * sin(pi * one * x))^2, 0))})

judge = function(time, d, value){ # value: for each column of X, as a share of the variance of y
	value = 100 * value
	truth = 100 * d$truth / stats::var(d$y)
	known = length(d$truth) > 0
	useful = which(d$truth > 0)
	useless = which(d$truth == 0)
	pairs = if (known) outer(value[useful], value[useless], function(a, b) (a > b) + 0.5 * (a == b))
	fitted_by(time, c(right_pairs = if (known) mean(pairs) else NA, off_truth = if (known) mean(abs(value - truth)) else NA, copy = if (length(d$copy) == 0) NA else value[[d$copy]]),
		data.frame(item = names(d$X), key = "importance", value = value, truth = if (known) truth else NA))
}
of_yarf = function(d, seed){
	time = timed(YARF_importance(YARF(d$X, d$y, seed = seed, verbose = FALSE), type = "sobol"))
	table = time$result$table
	judge(time, d, table$importance[match(names(d$X), table$name)] / stats::var(d$y))
}
of_sobolmda = function(d, rep, ...){
	# this package is called ranger. Its values are shares of the variance
	time = timed(ranger(x = d$X, y = d$y, importance = "sobolMDA", num.threads = 1, seed = rep, ...))
	value = time$result$variable.importance[names(d$X)]
	stopifnot(!anyNA(value))
	judge(time, d, value)
}
comparison = list(
	title = "`YARF_importance(type = \"sobol\")` and sobolMDA", reps = 30, limit = 1200,
	data = list(
		"Friedman" = importance_data(function(n) friedman(n, 1), c(of_sine, of_sine, 400 / 180, 100 / 12, 25 / 12, rep(0, 5))),
		# the fourth feature is a copy of the first, with a correlation of 0.96, and has no effect
		"useless copy" = importance_data(linear(c(2, 1, 1, rep(0, 7)), with_copy), linear_truth(c(2, 1, 1, rep(0, 7)), with_copy), 4),
		# five features with correlations of 0.7, of which two have an effect, and two independent ones with an effect
		"correlated group" = importance_data(linear(c(1, 1, 0, 0, 0, 1, 1, 0, 0, 0), group), linear_truth(c(1, 1, 0, 0, 0, 1, 1, 0, 0, 0), group)),
		"interaction" = importance_data(function(n){X = normal_features(n, 10); list(X = X, y = 2 * sign(X[, 1] * X[, 2]) + X[, 3] + rnorm(n))}, c(4, 4, 1, rep(0, 7))),
		"red wine" = function(){data = draw("red wine"); list(X = data$X, y = data$y)}
	),
	methods = list(
		"YARF" = list(package = "YARF", fit = function(d, rep) of_yarf(d, rep)),
		# how much two runs of the same method differ
		"YARF, another seed" = list(package = "YARF", fit = function(d, rep) of_yarf(d, 10000 + rep)),
		# Its default mtry is the square root of the number of features, and that of YARF a third: both are 3 for the 10 or 11 features here. So are the 500 trees and the nodes of 5
		"sobolMDA" = list(package = "sobolMDA", fit = function(d, rep){
			stopifnot(floor(sqrt(ncol(d$X))) == usual_mtry(d$X, d$y))
			of_sobolmda(d, rep)
		})
	),
	pairs = list(c("YARF", "sobolMDA")),
	measures = list(
		right_pairs = list(label = "useful features above useless ones, % of the pairs", better = "higher", scale = "points"),
		off_truth = list(label = "mean distance from the true value, % of the variance", better = "lower", scale = "plain"),
		copy = list(label = "value of the useless copy, % of the variance", better = "zero", scale = "plain"),
		disagreement = list(label = "mean distance from the values of `YARF`, % of the variance", better = "neither", scale = "plain"),
		correlation = list(label = "correlation with the values of `YARF`", better = "neither", scale = "plain")
	),
	extra = function(details){
		of = split(details, paste(details$data, details$repetition, sep = "\r"))
		do.call(rbind, lapply(of, function(all){
			base = all[all$method == "YARF", ]
			if (nrow(base) == 0) return(NULL)
			do.call(rbind, lapply(split(all[all$method != "YARF", ], all$method[all$method != "YARF"]), function(other){
				x = base$value[match(other$item, base$item)]
				data.frame(other[1, c("comparison", "data", "repetition", "method")], measure = c("disagreement", "correlation"), value = c(mean(abs(other$value - x)), stats::cor(other$value, x)), row.names = NULL)
			}))
		}))
	},
	sections = function(details){
		d = stats::aggregate(details$value, details[c("data", "item", "method")], mean)
		truth = stats::aggregate(details$truth, details[c("data", "item")], mean, na.action = NULL)
		lines = c("The mean values of each feature, in % of the variance of the responses:", "")
		methods = intersect(names(comparison$methods), d$method)
		rows = unique(details[c("data", "item")])
		cells = vapply(methods, function(method) sprintf("%.2f", d$x[match(paste(rows$data, rows$item, method), paste(d$data, d$item, d$method))]), character(nrow(rows)))
		true = truth$x[match(paste(rows$data, rows$item), paste(truth$data, truth$item))]
		c(lines, table_of(c("data", "feature", "true value", methods), cbind(rows$data, rows$item, ifelse(is.na(true), "", sprintf("%.2f", true)), matrix(cells, ncol = length(methods)))))
	}
)
