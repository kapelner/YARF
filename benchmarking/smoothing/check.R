# Are the prototypes right? Stops if not.
#   Rscript check.R
suppressPackageStartupMessages(library(YARF))
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
source(file.path(here, "prototypes.R"))
invisible(utils::capture.output(set_YARF_num_cores(1)))
same = function(what, a, b, tolerance){
	difference = max(abs(a - b))
	cat(sprintf("%-75s largest difference %.2g\n", what, difference))
	stopifnot(difference < tolerance)
}
set.seed(1)
n = 150
X = data.frame(a = runif(n), b = rnorm(n), c = factor(sample(c("u", "v", "w"), n, TRUE)), d = round(runif(n), 1))
y = 3 * X$a + (X$b > 0) * 2 + (X$c == "v") + rnorm(n, sd = 0.3)
X$a[sample(n, 30)] = NA
X$c[sample(n, 10)] = NA
new = X[1 : 40, ]
new$b = new$b + 0.01
fit = YARF(X, y, num_trees = 30, seed = 1, verbose = FALSE)
trees = trees_of(fit)
M = matrix_of(fit)
M_new = matrix_of(fit, new)
all_trees = matrix(0L, nrow(M_new), 30)
smooth = function(M, leaves, widths, ...) smooth_trees(trees, M, leaves, widths, FALSE, ...)
same("without smoothing: the predictions of the forest", smooth(M_new, all_trees, matrix(0, ncol(M), 1))$y_hat, predict(fit, new), 1e-10)
same("the same out of bag", smooth(M, leaves_of(fit, M, oob = TRUE), matrix(0, ncol(M), 1))$y_hat, fit$y_oob, 1e-10)

# equation 2 by simulation: the mean of the forest over points around x
width = ifelse(colnames(M) %in% c("a", "b"), 0.2, 0)
direct = vapply(1 : 5, function(i){
	near = M_new[rep(i, 40000), ]
	near = near + matrix(rnorm(length(near)), nrow(near)) * rep(width, each = nrow(near))
	mean(smooth(near, matrix(0L, nrow(near), 30), matrix(0, ncol(M), 1))$y_hat)
}, 1)
same("smoothed: a mean over 40000 points around x", smooth(M_new, all_trees, matrix(width))$y_hat[1 : 5], direct, 0.03)

# the gradients against differences
leaves = leaves_of(fit, M, oob = TRUE)
loss = function(log_width) mean((smooth(M, leaves, matrix(ifelse(width > 0, exp(log_width), 0)))$y_hat - y)^2, na.rm = TRUE)
at = log(pmax(width, 0.01))
differences = vapply(seq_along(at), function(j) (loss(replace(at, j, at[j] + 0.01)) - loss(replace(at, j, at[j] - 0.01))) / 0.02, 1)
same("gradients of the error of the forest", as.vector(smooth(M, leaves, matrix(width), y)$gradient), differences, 2e-4)
every = matrix(width, length(width), 30)
of_trees = function(t, log_width){
	now = every
	now[, t] = ifelse(width > 0, exp(log_width), 0)
	mean((smooth_trees(trees, M, leaves, now, TRUE)$single - y)^2, na.rm = TRUE)
}
differences = vapply(seq_along(at), function(j) (of_trees(3, replace(at, j, at[j] + 0.01)) - of_trees(3, replace(at, j, at[j] - 0.01))) / 0.02, 1)
same("gradients of the errors of single trees", smooth_trees(trees, M, leaves, every, TRUE, y)$gradient[, 3], differences, 2e-4)

# equation 2 of RanBu
in_same_leaf = function(a, b) outer(seq_len(nrow(a)), seq_len(nrow(b)), Vectorize(function(i, k) mean(a[i, ] == b[k, ])))
weights = exp(-((1 - in_same_leaf(leaves_of(fit, M_new), leaves_of(fit, M))) / 0.2)^2)
same("RanBu", smoothing_ranbu(fit, 0.2)$predict(new), as.vector(weights %*% y / rowSums(weights)), 1e-10)
direct = vapply(1 : 20, function(i){
	out = leaves[i, ] >= 0
	weights = exp(-((1 - colMeans(t(leaves_of(fit, M)[, out]) == leaves[i, out])) / 0.2)^2)
	sum(weights[-i] * y[-i]) / sum(weights[-i])
}, 1)
same("RanBu out of bag", smoothing_ranbu(fit, 0.2)$y_oob[1 : 20], direct, 1e-10)
slope = lm(y ~ fit$y_oob)
left_out = vapply(1 : 10, function(i) unname(predict(lm(y ~ x, data.frame(y = y, x = fit$y_oob)[-i, ]), data.frame(x = fit$y_oob[i]))), 1)
same("the line without the observation itself", line_oob(y, fit$y_oob)[1 : 10], left_out, 1e-10)
