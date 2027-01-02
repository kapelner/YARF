# Do weighted least squares splits of y~ / w~ with the weights w~^2 (approach A) find the splits that the gradients of generalized random forests find? One node, all splits on one feature, no forest.
# With S the sum of w~^2 on a side and t the slope of y~ on w~ through the origin there, and A, t_P, the means of the node:
#   A:    S_L S_R / (S_L + S_R) (t_L - t_R)^2                                              = sum over the sides of (sum w~ (y~ - t_P w~))^2 / S_side     (exactly)
#   GRF:  sum over the sides of (sum (w~ - mean) (y~ - mean - t_P (w~ - mean)))^2 / (A^2 n_side), with A the mean of (w~ - mean)^2                       (equations 9 and 20)
# So they differ in the intercept, and in what a side counts: its sum of squares S_side here, its number of observations n_side times A there.
#   Rscript criterion.R
criteria = function(y, w){ # in the order of the feature. For each split the gain by both, and by the slopes with an intercept of their own (equation 5)
	n = length(y); left = seq_len(n - 1)
	both = function(v) { l = cumsum(v)[left]; cbind(l, sum(v) - l) }
	N = cbind(left, n - left)
	S = both(w^2)
	slope = both(w * y) / S
	t_P = sum(w * y) / sum(w^2)
	wc = w - mean(w); yc = y - mean(y)
	A = mean(wc^2)
	rho = wc * (yc - sum(wc * yc) / sum(wc^2) * wc) / A
	C = function(u, v) both(u * v) - both(u) * both(v) / N
	exact = C(w, y) / C(w, w)
	list(A = S[, 1] * S[, 2] / rowSums(S) * (slope[, 1] - slope[, 2])^2, as_residuals = rowSums(both(w * (y - t_P * w))^2 / S), grf = rowSums(both(rho)^2 / N), exact = N[, 1] * N[, 2] / n^2 * (exact[, 1] - exact[, 2])^2)
}
set.seed(1)
look = function(n, e, jump, intercept = 0, reps = 2000){
	out = replicate(reps, {
		w = (runif(n) < e) - e
		while (!any(w > 0)) w = (runif(n) < e) - e
		x = seq_len(n) / n
		y = intercept + w * (1 + jump * (x > 0.5)) + rnorm(n)
		k = criteria(y, w)
		stopifnot(isTRUE(all.equal(k$A, k$as_residuals)))
		allowed = 5:(n - 5)                       # at least 5 observations on a side
		treated = cumsum(w > 0)
		arms = which(pmin(treated, max(treated) - treated)[seq_len(n - 1)] >= 5 & pmin(seq_len(n) - treated, sum(w < 0) - (seq_len(n) - treated))[seq_len(n - 1)] >= 5)
		best = function(g, among) if (length(among) == 0 || anyNA(g)) NA else among[which.max(g[among])] / n
		c(correlation = cor(k$A[allowed], k$grf[allowed], method = "spearman"), A = best(k$A, allowed), grf = best(k$grf, allowed), A_arms = best(k$A, arms), grf_arms = best(k$grf, arms))
	})
	off = function(v) mean(abs(v - 0.5), na.rm = TRUE)
	round(c(n = n, e = e, jump = jump, intercept = intercept, correlation = mean(out[1, ], na.rm = TRUE), same_split = mean(out["A", ] == out["grf", ], na.rm = TRUE), off_A = off(out["A", ]), off_grf = off(out["grf", ]),
		at_edge_A = mean(pmin(out["A", ], 1 - out["A", ]) < 0.1, na.rm = TRUE), at_edge_grf = mean(pmin(out["grf", ], 1 - out["grf", ]) < 0.1, na.rm = TRUE), off_A_arms = off(out["A_arms", ]), off_grf_arms = off(out["grf_arms", ])), 3)
}
# off: how far the chosen split is from the true one, in shares of the node. at_edge: how often it is among the outer 10% on either side. arms: with at least 5 treated and 5 untreated observations on each side
print(as.data.frame(rbind(look(200, 0.5, 1), look(200, 0.5, 0), look(200, 0.05, 2), look(1000, 0.05, 2), look(1000, 0.05, 0), look(200, 0.5, 1, intercept = 0.5), look(1000, 0.05, 2, intercept = 0.5))))
