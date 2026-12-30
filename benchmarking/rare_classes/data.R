# The data of this benchmark. To be sourced after ../data_sets.R, with `benchmarking` set to its folder.
#   draw_rare(name)   as draw() there; for simulated data with `truth`, the true probabilities of the classes for the test data
#   rare_names        all of them
#
# Real data: those of ../data_sets.R whose rarest class has less than 40% of the observations. All have two classes: the only one there with more, "Friedman, 4 classes", is balanced.
# Simulated data: the Friedman function f of ten uniform columns, of which five matter. Two classes: the rare one has the probability plogis(f - c). Three classes: f with normal noise
# (standard deviation 2), cut at two values. c and the cuts give the rare class the share in the name.
friedman_mean = function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
uniform = function(n, p) as.data.frame(matrix(stats::runif(n * p), n))
some_means = local({
	set.seed(1)
	friedman_mean(uniform(2e5, 5))
})
center_for = function(share) stats::uniroot(function(c) mean(stats::plogis(some_means - c)) - share, c(0, 40), tol = 1e-9)$root
cuts_for = function(shares) stats::uniroot(function(c) mean(stats::pnorm(some_means - c, sd = 2)) - shares, c(0, 40), tol = 1e-9)$root

two_classes = function(share, p = 10){
	c = center_for(share)
	function(n){
		X = uniform(n, p)
		truth = stats::plogis(friedman_mean(X) - c)
		list(X = X, y = factor(ifelse(stats::runif(n) < truth, "rare", "common"), levels = c("common", "rare")), truth = cbind(common = 1 - truth, rare = truth))
	}
}
three_classes = function(){
	cuts = c(cuts_for(0.2), cuts_for(0.04)) # 80%, 16% and 4%
	function(n){
		X = uniform(n, 10)
		f = friedman_mean(X)
		above = cbind(1, stats::pnorm(f - cuts[1], sd = 2), stats::pnorm(f - cuts[2], sd = 2), 0)
		list(X = X, y = cut(f + stats::rnorm(n, sd = 2), c(-Inf, cuts, Inf), labels = c("common", "middle", "rare")),
			truth = cbind(common = above[, 1] - above[, 2], middle = above[, 2] - above[, 3], rare = above[, 3] - above[, 4]))
	}
}
rare_simulated = list("20% rare" = two_classes(0.2), "5% rare" = two_classes(0.05), "1% rare" = two_classes(0.01), "5% rare, 50 columns" = two_classes(0.05, 50), "80, 16 and 4%" = three_classes())
rare_real = Filter(function(name) is.factor(real[[name]]$y) && min(prop.table(table(real[[name]]$y))) < 0.4, names(real))
rare_names = c(names(rare_simulated), rare_real)

draw_rare = function(name){
	if (!(name %in% names(rare_simulated))) return(draw(name))
	train = rare_simulated[[name]](2000)
	test = rare_simulated[[name]](10000)
	list(X = train$X, y = train$y, X_test = test$X, y_test = test$y, truth = test$truth)
}
