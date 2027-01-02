# Two ways to smooth a forest, as prototypes: to be sourced, with `here` set to this folder.
#   smoothing_kernel()   Liu, Luong, Boley and Schmidt (2025, https://arxiv.org/abs/2505.06852)
#   smoothing_ranbu()    RanBu of Mendonca dos Santos, Izbicki and Esteves (2025, https://arxiv.org/abs/2510.23624)
# Each takes a fitted forest and returns a list with `y_oob`, the out-of-bag predictions by which the settings were chosen, and `predict`, a function of new data.
Rcpp::sourceCpp(file.path(here, "prototypes.cpp"), cacheDir = Sys.getenv("SMOOTHING_CACHE", tempdir()))

RELATIVE_WIDTHS = c(0, 0.05, 0.1, 0.2, 0.3, 0.5, 0.8) #standard deviations of the features
BANDWIDTHS = c(0.05, 0.1, 0.15, 0.2, 0.3, 0.5, 1) #of RanBu
WIDTH_RANGE = c(0.01, 5)
NUM_STEPS = 30
NUM_TREES_FOR_GRADIENTS = 100

# the data as the trees see them. New data remember what they were, which the engine asks for
matrix_of = function(fit, X = NULL) if (is.null(X)) YARF:::engine("features", fit) else structure(YARF:::engine("new_features", fit, list(new_data = X)), table = X)
# the leaf of each row in each tree. oob: -1 where the sample of the tree has the row
leaves_of = function(fit, M, oob = FALSE) YARF:::engine("node_ids", fit, c(list(only_oob = oob), if (!is.null(attr(M, "table"))) list(new_data = attr(M, "table"))))
trees_of = function(fit) lapply(seq_len(fit$num_trees), function(t){
	nodes = YARF:::engine("tree_nodes", fit, list(tree = t))
	stopifnot(all(vapply(nodes$left_levels, is.null, logical(1))))
	place = function(ids){
		at = match(ids, nodes$id) - 1L
		ifelse(is.na(at), -1L, at)
	}
	list(feature = ifelse(nodes$is_leaf, -1L, nodes$split_attribute - 1L), left = place(nodes$left), right = place(nodes$right), on_missing = nodes$split_on_missing, missing_right = nodes$send_missing_data_right,
		value = as.numeric(nodes$split_value), y = nodes$y_pred)
})
mse = function(y, y_hat) mean((y - y_hat)^2, na.rm = TRUE)
line_through = function(y, y_oob) unname(stats::coef(stats::lm(y ~ y_oob)))
on_line = function(line, y_hat) if (is.na(line[2])) rep(line[1], length(y_hat)) else line[1] + line[2] * y_hat
# lm() without the observation itself, for errors
line_oob = function(y, y_oob){
	model = stats::lm(y ~ y_oob, na.action = stats::na.exclude)
	y - stats::residuals(model) / (1 - stats::hatvalues(model))
}

# Every tree is averaged over points around x, from a normal distribution with a width for each feature. Features with two values (dummies) and missing values are not smoothed.
#   "one":       the same number of standard deviations for all features and trees, by the out-of-bag error of the forest (STE in the paper)
#   "features":  a width for each feature, for all trees (STE-PD), by that error too, with gradients. For the time, by the first 100 trees
#   "trees":     a width for each feature and tree by the out-of-bag errors of single trees: the paper's recommendation, EST-PD, with its line (equations 15 and 16)
# line: a line through the out-of-bag predictions after that, as in equation 3
# errors: those of RELATIVE_WIDTHS if they are known already, to save time
smoothing_kernel = function(fit, widths = "one", line = TRUE, trees = trees_of(fit), errors = NULL){
	M = matrix_of(fit)
	leaves = leaves_of(fit, M, oob = TRUE)
	y = fit$y
	spread = apply(M, 2, stats::sd, na.rm = TRUE)
	spread[apply(M, 2, function(x) length(unique(x[!is.na(x)])) <= 2)] = 0
	pooled = widths == "trees"
	if (is.null(errors)){
		errors = vapply(RELATIVE_WIDTHS, function(width){
			smoothed = smooth_trees(trees, M, leaves, matrix(width * spread), pooled)
			mse(y, if (pooled) smoothed$single else smoothed$y_hat)
		}, 1)
	}
	best = RELATIVE_WIDTHS[which.min(errors)]
	chosen = matrix(best * spread)
	if (widths != "one"){
		# Adam (Kingma and Ba, 2015), as in the paper, on the logarithms of the widths. The best step counts, not the last one
		used = if (pooled) seq_along(trees) else seq_len(min(NUM_TREES_FOR_GRADIENTS, length(trees)))
		log_width = matrix(log(max(best, 0.05)), ncol(M), if (pooled) length(trees) else 1)
		first = second = 0 * log_width
		lowest = Inf
		for (step in seq_len(NUM_STEPS)){
			now = smooth_trees(trees[used], M, leaves[, used, drop = FALSE], exp(log_width) * spread, pooled, y)
			error = if (pooled) colMeans((now$single - y)^2, na.rm = TRUE) else mse(y, now$y_hat)
			if (step == 1){
				lowest = rep(Inf, length(error))
				best_width = log_width
			}
			better = !is.na(error) & error < lowest
			lowest[better] = error[better]
			best_width[, better] = log_width[, better]
			first = 0.9 * first + 0.1 * now$gradient
			second = 0.99 * second + 0.01 * now$gradient^2
			log_width = log_width - 0.2 * (first / (1 - 0.9^step)) / (sqrt(second / (1 - 0.99^step)) + 1e-10)
			log_width[] = pmin(pmax(log_width, log(WIDTH_RANGE[1])), log(WIDTH_RANGE[2]))
		}
		chosen = exp(best_width) * spread
	}
	smoothed = smooth_trees(trees, M, leaves, chosen, pooled)
	coefficients = if (!line) c(0, 1) else if (pooled) line_through(rep(y, ncol(smoothed$single)), as.vector(smoothed$single)) else line_through(y, smoothed$y_hat)
	list(errors = errors, y_oob = if (line && !pooled) line_oob(y, smoothed$y_hat) else on_line(coefficients, smoothed$y_hat), setting = if (widths == "one") best else stats::median((chosen / spread)[spread > 0, ]),
		predict = function(X){
			M_new = matrix_of(fit, X)
			on_line(coefficients, smooth_trees(trees, M_new, matrix(0L, nrow(M_new), length(trees)), chosen, pooled)$y_hat)
		})
}

# h: one number, or several to choose from by the out-of-bag error. The leaves of an observation in the trees whose sample does not have it are compared with those of all others.
smoothing_ranbu = function(fit, h = BANDWIDTHS, line = FALSE){
	M = matrix_of(fit)
	training_leaves = leaves_of(fit, M)
	y_oob = ranbu(leaves_of(fit, M, oob = TRUE), training_leaves, fit$y, h, TRUE)
	best = which.min(apply(y_oob, 2, function(y_hat) mse(fit$y, y_hat)))
	y_oob = y_oob[, best]
	coefficients = if (line) line_through(fit$y, y_oob) else c(0, 1)
	list(y_oob = if (line) line_oob(fit$y, y_oob) else y_oob, setting = h[best], predict = function(X) on_line(coefficients, ranbu(leaves_of(fit, matrix_of(fit, X)), training_leaves, fit$y, h[best], FALSE)[, 1]))
}
