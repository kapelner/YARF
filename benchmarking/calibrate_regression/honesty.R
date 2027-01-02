# Is the out-of-bag error after YARF_calibrate() that for new data? The line of an observation is fitted without it, but the out-of-bag predictions of the others come from trees that saw it.
#
#   Rscript honesty.R --reps 20 --cores 2 --out honesty.csv
#
# Large leaves are the worst case: with no signal, an out-of-bag prediction is then nearly the mean of the other responses, which is the lower, the higher that of the observation is.
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
source(file.path(here, "common.R"))

TREES = 500
# 40 clusters of 5, with an effect of each and the same features in most of a cluster
clustered = function(rep, signal){
	set.seed(5e6 + rep)
	draw_clusters = function(num) {
		X = features(num)[rep(seq_len(num), each = 5), ]
		X[, 10] = runif(5 * num)
		mean = signal * 5 * X[, 1]
		list(X = X, y = mean + rep(rnorm(num), each = 5) + rnorm(5 * num, sd = 0.5), mean = mean, cluster = rep(seq_len(num), each = 5))
	}
	train = draw_clusters(40)
	test = draw_clusters(1000)
	list(X = train$X, y = train$y, clusters = train$cluster, X_test = test$X, y_test = test$mean, variance = 1.25)
}
row = function(data, rep, leaves, method, y, y_hat, y_oob, true, slope) data.frame(data = data, repetition = rep, leaves = leaves, method = method, reported = sqrt(mean((y - y_oob)^2, na.rm = TRUE)), true = true,
	r_squared = 1 - mean((y - y_oob)^2, na.rm = TRUE) / mean((y - mean(y))^2), slope = slope)
fit_once = function(name, rep, leaves){
	with_clusters = startsWith(name, "clusters")
	data = if (with_clusters) clustered(rep, endsWith(name, "signal")) else data_of(name, rep)
	n = length(data$y)
	fit = YARF(data$X, data$y, num_trees = TREES, nodesize = c("default" = 5, "n / 10" = n %/% 10, "n / 2" = n %/% 2)[[leaves]], clusters = data$clusters, seed = rep, verbose = FALSE)
	y_hat = predict(fit, data$X_test)
	one = function(method, lowest, without, clusters = data$clusters){
		line = lines_of(data$y, fit$y_oob, lowest)
		row(name, rep, leaves, method, data$y, NULL, on_lines(if (without) lines_of(data$y, fit$y_oob, lowest, clusters, TRUE) else line, fit$y_oob), rmse(data, on_lines(line, y_hat)), line$slope)
	}
	rbind(
		row(name, rep, leaves, "forest", data$y, NULL, fit$y_oob, rmse(data, y_hat), 1),
		one("line", 0, TRUE), one("line, fitted with the observation", 0, FALSE), one("any slope", -Inf, TRUE),
		if (with_clusters) one("line, without the observation only", 0, TRUE, NULL)
	)
}
jobs = expand.grid(name = c("only noise, 50 rows", "only noise, 200 rows", "only noise, 1000 rows", "much noise, 100 rows", "much noise", "Friedman, 50 rows", "Friedman, 200 rows", "clusters, only noise", "clusters, signal"),
	leaves = c("default", "n / 10", "n / 2"), rep = repetitions, stringsAsFactors = FALSE)
utils::write.csv(apart(seq_len(nrow(jobs)), function(i) fit_once(jobs$name[i], jobs$rep[i], jobs$leaves[i]), cores), arg("out", "honesty.csv"), row.names = FALSE)
