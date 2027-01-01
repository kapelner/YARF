# YARF_mixed() against MixRF: errors for new observations of known and of new clusters, and the variances. The simulations of ../mixed: 9 features of which 3 matter, and errors with the variance 1.
hajjem = function(X) 2 * X[, 1] + X[, 2]^2 + 4 * (X[, 3] > 0) + 2 * log(abs(X[, 1])) * X[, 3]
# sizes: of the clusters. intercept and slope: the variances of the effects. of_cluster: two of the features that matter have one value for each cluster
clustered = function(sizes, intercept = 0, slope = 0, of_cluster = FALSE) function(){
	make = function(sizes, b){
		cluster = rep(seq_along(sizes), sizes)
		X = normal_features(length(cluster), 9)
		if (of_cluster){
			X[, 2] = b$x2[cluster]
			X[, 3] = b$x3[cluster]
		}
		list(X = X, y = 0.8 * hajjem(X) + b$intercept[cluster] + b$slope[cluster] * X[, 1] + rnorm(nrow(X)), cluster = cluster)
	}
	effects = function(G) list(intercept = rnorm(G, sd = sqrt(intercept)), slope = rnorm(G, sd = sqrt(slope)), x2 = rnorm(G), x3 = rnorm(G))
	b = effects(length(sizes))
	list(train = make(sizes, b), known = make(rep(ceiling(2000 / length(sizes)), length(sizes)), b), new = make(rep(5, 400), effects(400)), intercept = intercept, slope = slope)
}
paper = rep(c(1, 3, 5, 7, 9), each = 20)                # 100 clusters, 500 observations
few = rep(c(20, 40, 60, 80, 100), 2)                    # 10 clusters, 600 observations
judge = function(time, d, known, new, intercept, slope, iterations) fitted_by(time, c(rmse_known = rmse(d$known$y, known), rmse_new = rmse(d$new$y, new), intercept_off = intercept - d$intercept,
	slope_off = if (d$slope > 0) slope - d$slope else NA, iterations = iterations))
of_yarf = function(d, rep){
	# without the folds for the errors of new data, as MixRF has none
	time = timed(YARF_mixed(d$train$X, d$train$y, d$train$cluster, random = if (d$slope > 0) "V1", num_folds = 0, seed = rep, verbose = FALSE))
	mod = time$result
	judge(time, d, predict(mod, d$known$X, d$known$cluster), predict(mod, d$new$X, NA), mod$covariance[1, 1], if (d$slope > 0) mod$covariance[2, 2], mod$num_iterations)
}
of_mixrf = function(d, ...){
	data = cbind(d$train$X, cluster = factor(d$train$cluster))
	time = timed(MixRF(Y = d$train$y, X = d$train$X, random = if (d$slope > 0) "(1 + V1 | cluster)" else "(1 | cluster)", data = data, ...))
	mod = time$result
	# it has no predict(): the forest, plus the effects of the cluster
	b = as.matrix(mod$RandomEffects$cluster)[as.character(d$known$cluster), , drop = FALSE]
	plus = b[, 1] + if (d$slope > 0) b[, "V1"] * d$known$X[, 1] else 0
	variances = attr(lme4::VarCorr(mod$MixedModel)$cluster, "stddev")^2
	judge(time, d, predict(mod$forest, d$known$X) + plus, predict(mod$forest, d$new$X), variances[[1]], if (d$slope > 0) variances[[2]], mod$IterationsUsed)
}
comparison = list(
	title = "`YARF_mixed()` and MixRF", reps = 20, limit = 2700,
	data = list(
		"no effect" = clustered(paper),
		"small effects" = clustered(paper, intercept = 0.9),
		"large effects" = clustered(paper, intercept = 8),
		"few large clusters" = clustered(few, intercept = 8),
		"random slopes" = clustered(paper, intercept = 2, slope = 4),
		"features of clusters" = clustered(paper, intercept = 2, of_cluster = TRUE)
	),
	# The forests have the same defaults: 500 trees, a third of the features, nodes of 5. MixRF takes no others
	methods = list(
		"YARF" = list(package = "YARF", fit = of_yarf),
		# With its defaults it mostly does not stop before hundreds of forests, which take a quarter of an hour for one fit, so it is only run on two data sets
		"MixRF" = list(package = "MixRF", only = c("small effects", "random slopes"), fit = function(d, rep) of_mixrf(d)),
		# as many forests at most as YARF_mixed() builds by default, instead of 1000
		"MixRF, at most 50 forests" = list(package = "MixRF", fit = function(d, rep) of_mixrf(d, MaxIterations = 50))
	),
	pairs = list(c("YARF", "MixRF"), c("YARF", "MixRF, at most 50 forests")),
	measures = list(
		rmse_known = list(label = "RMSE, known clusters", better = "lower", scale = "percent"),
		rmse_new = list(label = "RMSE, new clusters", better = "lower", scale = "percent"),
		intercept_off = list(label = "variance of the intercepts minus the true one", better = "zero", scale = "plain"),
		slope_off = list(label = "variance of the slopes minus the true one", better = "zero", scale = "plain"),
		iterations = list(label = "forests built", better = "neither", scale = "plain")
	)
)
