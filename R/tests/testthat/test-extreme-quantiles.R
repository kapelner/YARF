#extreme quantiles: predict(type = "extreme")

extreme_of = function(mod, new, quantiles = c(0.99, 0.999), ...) predict(mod, new, type = "extreme", quantiles = quantiles, ...)

#The weights of the training observations for each of these rows, by the nodes of the trees. counts: which observations have a weight. trees: a matrix, does the tree count for the row?
weights_for = function(mod, new, counts, weights, trees = NULL){
	ids = cpp_forest_node_ids(YARF:::forest_pointer(mod), prepare_new_data(mod, new), FALSE, 1L)
	n = length(counts)
	t(sapply(seq_len(nrow(ids)), function(i) rowMeans(sapply(seq_len(ncol(ids)), function(t){
		if (!is.null(trees) && !trees[i, t]) return(rep(NaN, n))
		w = tabulate(node_rows(mod, t, ids[i, t]), n) * weights * counts
		w / sum(w)
	}), na.rm = TRUE)))
}
quantile_with = function(w, y, alpha){
	of_response = tapply(w, y, sum)
	of_response = of_response[of_response > 0]
	as.numeric(names(of_response))[which(cumsum(of_response) >= alpha - 1e-9)[1]]
}
loss_of_tail = function(par, z, w, penalty = 0, center = 0){
	scale = exp(par[1])
	shape = par[2]
	if (shape < -0.9 || shape > 3 || any(1 + shape * z / scale <= 0)) return(1e10)
	sum(w * (log(scale) + (if (abs(shape) < 1e-8) z / scale else (1 + 1 / shape) * log(1 + shape * z / scale)))) + penalty * (shape - center)^2
}
#by a search that knows nothing of the engine, from several places
fit_tail = function(z, w, penalty = 0, center = 0){
	found = lapply(c(-0.5, 0.1, 0.6), function(shape) stats::optim(c(log(max(z) * max(0.3, -1.1 * shape)), shape), loss_of_tail, z = z, w = w, penalty = penalty, center = center, control = list(reltol = 1e-14, maxit = 5000)))
	best = found[[which.min(sapply(found, `[[`, "value"))]]
	c(scale = exp(best$par[1]), shape = best$par[2])
}
in_sample = function(mod) sapply(seq_len(mod$num_trees), function(t) seq_len(mod$n) %in% unlist(mod$bootstrap_indices[[t]]))

set.seed(3)
m = 300
X = data.frame(a = round(stats::runif(m), 3), b = round(stats::runif(m), 3), f = factor(sample(c("u", "v"), m, TRUE)))
y = round(3 * X$a + (1 + X$a) * stats::qexp(stats::runif(m)), 3)
new = data.frame(a = c(0.05, 0.31, 0.5, 0.77, 0.95), b = c(0.9, 0.2, NA, 0.4, 0.6), f = factor(c("u", "v", "u", "v", "u")))

test_that("extreme quantiles are those of a direct calculation", {
	id = rep(1 : 100, each = 3)
	w = rep(c(0, 1, 2.5), 100)
	for (arguments in list(list(), list(weights = w), list(clusters = id), list(replace = FALSE, sample_fraction = 0.5), list(split_rule = "extratrees"), list(poisson_bootstrap = TRUE))){
		mod = do.call(fit, c(list(X, y, nodesize = 30), arguments))
		for (penalty in c(0.01, Inf)){
			found = extreme_of(mod, new, extreme_from = 0.75, extreme_penalty = penalty)
			tail = attr(found, "tail")
			weights = if (is.null(arguments$weights)) rep(1, m) else w
			out = !in_sample(mod)
			if (!is.null(arguments$clusters)) out = apply(out, 2, function(out) ave(out, id, FUN = min) == 1)
			of_train = weights_for(mod, X, rep(TRUE, m), weights, out)
			z = y - apply(of_train, 1, function(w) if (all(is.nan(w))) NA else quantile_with(w, y, 0.75))
			known = !is.na(z)
			above = known & z > 0 & weights > 0
			center = fit_tail(z[above], weights[above])[["shape"]]
			of_new = weights_for(mod, new, known, weights)
			for (i in seq_len(nrow(new))){
				threshold = quantile_with(weights_for(mod, new[i, ], rep(TRUE, m), weights), y, 0.75)
				use = above & of_new[i, ] > 0
				expect_equal(tail[i, "threshold"], threshold, ignore_attr = TRUE)
				expect_equal(tail[i, "excesses"], sum(of_new[i, use])^2 / sum(of_new[i, use]^2), ignore_attr = TRUE)
				if (is.finite(penalty)){
					#the engine has found nothing worse, and nearly the same
					loss = function(par) loss_of_tail(par, z[use], of_new[i, use] / 0.25, penalty, center)
					by_hand = fit_tail(z[use], of_new[i, use] / 0.25, penalty, center)
					expect_lte(loss(c(log(tail[i, "scale"]), tail[i, "shape"])), loss(c(log(by_hand[1]), by_hand[2])) + 1e-7)
					expect_equal(tail[i, "shape"], by_hand[["shape"]], tolerance = 1e-3, ignore_attr = TRUE, info = names(arguments)[1])
				} else {
					expect_equal(tail[i, "shape"], center, tolerance = 1e-3, ignore_attr = TRUE)
				}
				expect_equal(found[i, ], threshold + tail[i, "scale"] / tail[i, "shape"] * ((c(0.01, 0.001) / 0.25)^-tail[i, "shape"] - 1), tolerance = 1e-6, ignore_attr = TRUE)
			}
		}
		expect_identical(with_cores(3, extreme_of(mod, new)), extreme_of(mod, new))
	}
})

test_that("the result has names, the order that is asked for, and starts at the ordinary quantile", {
	mod = fit(X, y, nodesize = 30)
	expect_identical(colnames(predict(mod, new, type = "extreme")), c("99%", "99.5%", "99.9%"))
	found = extreme_of(mod, new, c(0.999, 0.8, 0.9995))
	expect_identical(colnames(found), c("99.9%", "80%", "99.95%"))
	expect_identical(found[, "80%"], predict(mod, new, type = "quantiles", quantiles = 0.8)[, 1])
	expect_true(all(found[, 3] > found[, 1] & found[, 1] > found[, 2]))
	expect_identical(dimnames(attr(found, "tail")), list(NULL, c("threshold", "scale", "shape", "excesses")))
	expect_identical(dim(extreme_of(mod, new[1, ], 0.99)), c(1L, 1L))
	#in blocks
	many = rep(1 : 5, 150)
	expect_equal(unclass(with_cores(3, extreme_of(mod, new[many, ]))), extreme_of(mod, new)[many, ], ignore_attr = TRUE)
	#in other units
	expect_equal(as.vector(extreme_of(fit(X, 1024 * y, nodesize = 30), new, 0.999)), 1024 * found[, 1], tolerance = 1e-4)
})

test_that("thresholds of the training data have not seen their own response: pure noise", {
	set.seed(5)
	noise = stats::rnorm(1000)
	features = data.frame(a = stats::runif(1000), b = stats::runif(1000))
	mod = fit(features, noise, num_trees = 200)
	found = YARF:::engine("predict", mod, list(new_data = features[1, ], type = "extreme", quantiles = 0.99))
	expect_equal(found$of_all[["excesses"]] / 1000, 0.2, tolerance = 0.2)
	#those of all trees are pulled up by the response, so far fewer would be above them
	seen = predict(mod, features, type = "quantiles", quantiles = 0.8)[, 1]
	expect_lt(mean(noise > seen), 0.12)
})

test_that("honest trees, and models that are copied, saved, merged, extended or pruned", {
	honest = fit(X, y, honest = TRUE, nodesize = 10, num_trees = 60)
	found = extreme_of(honest, new)
	expect_true(all(is.finite(found)))
	expect_identical(attr(found, "tail")[, "threshold"], predict(honest, new, type = "quantiles", quantiles = 0.8)[, 1])
	expect_identical(extreme_of(round_trip(honest), new), found)
	mod = fit(X, y, weights = rep(1 : 3, 100), nodesize = 20)
	found = extreme_of(mod, new)
	expect_identical(extreme_of(yarf_duplicate(mod), new), found)
	expect_identical(extreme_of(round_trip(mod), new), found)
	expect_identical(extreme_of(quiet(YARF_add_trees(mod, 10)), new), extreme_of(fit(X, y, weights = rep(1 : 3, 100), nodesize = 20, num_trees = 30), new))
	expect_true(all(is.finite(extreme_of(quiet(YARF_merge(mod, fit(X, y, weights = rep(1 : 3, 100), nodesize = 20, seed = 2))), new))))
	expect_true(all(is.finite(extreme_of(prune_YARF_model(fit(X, y, nodesize = 20), prune = "alpha", alpha = 0.5), new))))
	expect_identical(extreme_of(mod, new), found)
	of_formula = fit(y ~ log(a + 1) + b, data = data.frame(X, y = y), nodesize = 20)
	expect_true(all(is.finite(extreme_of(of_formula, new))))
})

test_that("custom functions: those for the trees count, and those for predictions give a warning", {
	usual = fit(X, y, nodesize = 30)
	found = extreme_of(usual, new)
	expect_warning(from_leaves <- extreme_of(fit(X, y, nodesize = 30, node_assign_script = js("function assignYhatToNode(node) { return 1; }")), new), "your node_assign_script")
	expect_identical(from_leaves, found)
	expect_warning(aggregated <- extreme_of(fit(X, y, nodesize = 30, aggregation_script = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }")), new), "your aggregation_script")
	expect_identical(aggregated, found)
	expect_warning(extreme_of(YARF_shrink(yarf_duplicate(usual), 10), new), "YARF_shrink")
	expect_warning(extreme_of(fit(X, y, nodesize = 30, monotone = c(a = 1)), new), "monotone")
	#splits
	custom = fit(X, y, nodesize = 30, cost_single_node_calc_script = js("function nodeCost(node) { const y = node.node_ys(); const m = y.reduce((a, b) => a + b, 0) / y.length; return y.reduce((a, b) => a + (b - m) * (b - m), 0); }"))
	from_js = extreme_of(custom, new)
	expect_true(all(is.finite(from_js)))
	expect_error(extreme_of(fit(X, y, prepare_tree_script = js("function prepareTree(tree, yarf) { tree.y = yarf.data.y.map(v => -v); }")), new), "prepare_tree_script")
	
	skip_if_no_compiler()
	expect_identical(extreme_of(fit(X, y, nodesize = 30, cost_single_node_calc_script = sse_cost), new), from_js)
	expect_warning(from_cpp <- extreme_of(fit(X, y, nodesize = 30, node_assign_script = "double assignYhatToNode(Node& node) { return 1; }"), new), "your node_assign_script")
	expect_identical(from_cpp, found)
})

test_that("warnings if there is too little to learn from", {
	#where no response is above its quantile
	flat = data.frame(a = 1 : 200)
	y_flat = c(rep(0, 100), stats::qexp((1 : 100) / 101))
	mod = fit(flat, y_flat, nodesize = 10, num_trees = 50)
	expect_warning(expect_warning(found <- extreme_of(mod, data.frame(a = c(5, 180))), "for 1 of 2 rows"), "responses are above their quantile")
	expect_identical(is.na(found[, 1]), c(TRUE, FALSE))
	expect_identical(attr(found, "tail")[1, ], c(threshold = 0, scale = NA, shape = NA, excesses = 0))
	expect_warning(extreme_of(fit(X[1 : 60, ], y[1 : 60]), new), "responses are above their quantile")
	expect_warning(extreme_of(fit(X, y, num_trees = 3, nodesize = 20), new), "have no out-of-bag quantile")
	missing_y = replace(y, 1 : 20, NA)
	known_mean = js("function assignYhatToNode(node) { const y = Array.from(node.node_ys()).filter(v => !Number.isNaN(v)); return y.length == 0 ? NaN : y.reduce((a, b) => a + b, 0) / y.length; }")
	cost = js("function nodeCost(node) { return 1 / node.nodeSize(); }")
	some = suppressWarnings(fit(X, missing_y, nodesize = 30, allow_missingness_in_y = TRUE, calculate_oob_error = FALSE, node_assign_script = known_mean, cost_single_node_calc_script = cost))
	expect_true(all(is.finite(suppressWarnings(extreme_of(some, new)))))
})

test_that("errors", {
	mod = fit(X, y, nodesize = 30)
	expect_error(extreme_of(mod, new, 0.5), "from 'extreme_from' = 0.8")
	expect_error(extreme_of(mod, new, 1), "below 1")
	for (wrong in list(NA_real_, numeric(), "0.99", 1.1)) expect_error(extreme_of(mod, new, wrong), "quantiles")
	for (wrong in list(0, 1, NA_real_, c(0.8, 0.9), -1)) expect_error(extreme_of(mod, new, extreme_from = wrong), "extreme_from")
	for (wrong in list(-1, NA_real_, NaN, "a", c(0, 1))) expect_error(extreme_of(mod, new, extreme_penalty = wrong), "extreme_penalty")
	expect_error(predict(mod, new, type = "quantiles", extreme_from = 0.9), "no effect without type")
	expect_error(predict(mod, new, extreme_penalty = 1), "no effect without type")
	expect_error(predict(mod, new, quantiles = 0.99), "no effect without type")
	expect_error(extreme_of(mod, new, se = TRUE), "no standard errors")
	expect_error(extreme_of(mod, new, interval = "oob"), "only for type")
	expect_error(extreme_of(fit(X_reg, y_cls), X_reg), "Only a regression")
	expect_error(extreme_of(quiet(YARFCART(X, y, verbose = FALSE)), new), "no observation is out of bag")
	expect_error(extreme_of(fit(X, rep(1, m)), new), "nothing is known about the tail")
})
