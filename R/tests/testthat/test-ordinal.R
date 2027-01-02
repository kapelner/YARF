ordinal_fit = function(..., num_trees = 20, seed = 1) quiet(YARF_ordinal(..., num_trees = num_trees, seed = seed, verbose = FALSE))
set.seed(3)
X_ord = X_miss
X_ord$f = factor(c("u", "v", "w"))[1 + X_reg$c %% 3]
y_ord = cut(y_reg + rnorm(n, sd = 0.7), c(-Inf, -1, 1, 2, 4, Inf), labels = c("awful", "bad", "fair", "good", "great"), ordered_result = TRUE)
ranks = as.numeric(y_ord)
K = nlevels(y_ord)
ord_weights = rep(c(0, 1, 2.5), 50)
ord_clusters = c(rep(1 : 20, 5), rep(21, 40), 22 : 31)

#the definitions of all measures, from the table of the classes
direct_measures = function(y, predicted, w = rep(1, length(y)), K = nlevels(y)){
	known = !is.na(y) & !is.na(predicted) & w > 0
	joint = matrix(0, K, K)
	for (i in which(known)) joint[as.integer(y)[i], as.integer(predicted)[i]] = joint[as.integer(y)[i], as.integer(predicted)[i]] + w[i]
	joint = joint / sum(joint)
	chance = outer(rowSums(joint), colSums(joint))
	distance = abs(row(joint) - col(joint))
	youden = vapply(which(rowSums(joint) > 0), function(k) joint[k, k] / sum(joint[k, ]) + sum(joint[-k, -k]) / sum(joint[-k, ]) - 1, 0)
	c(kappa_quadratic = 1 - sum(distance^2 * joint) / sum(distance^2 * chance), kappa_linear = 1 - sum(distance * joint) / sum(distance * chance), mae = sum(distance * joint), accuracy = sum(diag(joint)), youden = mean(youden))
}
direct_rps = function(y, P, w = rep(1, length(y))) weighted.mean(rowSums((t(apply(P, 1, cumsum)) - outer(as.integer(y), seq_len(ncol(P)), "<="))^2), w, na.rm = TRUE)
#shares of the classes with the weights of the forest
direct_probabilities = function(mod, y){
	P = YARF_proximity(mod$forest, type = "gap")
	vapply(levels(y), function(level) rowSums(P[, y == level, drop = FALSE]), numeric(nrow(P)))
}
cut_at = function(x, cuts, y) factor(levels(y)[rowSums(outer(x, cuts, ">")) + 1], levels = levels(y), ordered = TRUE)

test_that("the forest is that of YARF() for the numbers of the classes, and its predictions are cut", {
	for (w in list(NULL, ord_weights)) for (clusters in list(NULL, ord_clusters)){
		mod = ordinal_fit(X_ord, y_ord, classes = "middle", weights = w, clusters = clusters, num_trees = 60)
		plain = fit(X_ord, ranks, weights = w, clusters = clusters, num_trees = 60)
		expect_equal(mod$cuts, c("awful|bad" = 1.5, "bad|fair" = 2.5, "fair|good" = 3.5, "good|great" = 4.5))
		expect_identical(predict(mod, X_ord, type = "score"), predict(plain, X_ord))
		expect_identical(predict(mod, X_ord), cut_at(predict(plain, X_ord), 1 : 4 + 0.5, y_ord))
		expect_identical(mod$y_oob, cut_at(plain$y_oob, 1 : 4 + 0.5, y_ord))
		weights = if (is.null(w)) rep(1, n) else w
		expect_equal(mod$measures_oob[1 : 5], direct_measures(y_ord, mod$y_oob, weights))
		expect_null(mod$measures_oob_uncorrected)
		if (is.null(w)) expect_equal(unname(mod$probabilities_oob), unname(direct_probabilities(mod, y_ord)))
		expect_equal(mod$measures_oob[["rps"]], direct_rps(y_ord, mod$probabilities_oob, weights))
		#each score of a class times its probability is the prediction
		expect_equal(drop(mod$probabilities_oob %*% 1 : K), plain$y_oob)
		P = predict(mod, X_ord, type = "prob")
		expect_equal(drop(P %*% 1 : K), predict(plain, X_ord))
		expect_equal(rowSums(P), rep(1, n))
		expect_equal(unname(predict(mod, X_ord, type = "cumulative")), unname(t(apply(P, 1, cumsum))))
		expect_true(all(apply(predict(mod, X_ord, type = "cumulative"), 1, diff) >= 0))
	}
})

test_that("the cuts have the best value of their measure of all cuts", {
	rows = 1 : 45
	y = factor(pmin(ranks[rows], 4), 1 : 4, ordered = TRUE)
	w = ord_weights[rows] + 0.5
	for (measure in c("kappa_quadratic", "kappa_linear", "mae", "accuracy", "youden")){
		mod = ordinal_fit(X_ord[rows, ], y, measure = measure, weights = w, nodesize = 12, num_trees = 50)
		x = fit(X_ord[rows, ], as.numeric(y), weights = w, nodesize = 12, num_trees = 50)$y_oob
		values = sort(unique(x))
		between = c(-Inf, head(values, -1) + diff(values) / 2, Inf)
		all_cuts = expand.grid(seq_along(between), seq_along(between), seq_along(between))
		all_cuts = all_cuts[all_cuts[, 1] <= all_cuts[, 2] & all_cuts[, 2] <= all_cuts[, 3], ]
		#the measures of all of them, from the cumulated weights of the classes
		joint = function(at) vapply(1 : 4, function(j) c(0, cumsum(tapply(w * (as.integer(y) == j), factor(x, values), sum)))[at], numeric(length(at)))
		pieces = list(joint(all_cuts[, 1]), joint(all_cuts[, 2]) - joint(all_cuts[, 1]), joint(all_cuts[, 3]) - joint(all_cuts[, 2]), rep(tapply(w, y, sum), each = nrow(all_cuts)) - joint(all_cuts[, 3]))
		shares = tapply(w, y, sum) / sum(w)
		loss = switch(measure, kappa_quadratic = outer(1 : 4, 1 : 4, "-")^2, accuracy = 1 - diag(4), youden = NULL, abs(outer(1 : 4, 1 : 4, "-")))
		if (measure == "youden") loss = outer(1 : 4, 1 : 4, function(i, j) ifelse(i == j, 0, (1 / shares[i] + 1 / (1 - shares[j])) / 4))
		total = rowSums(vapply(1 : 4, function(k) drop(pieces[[k]] %*% loss[, k]), numeric(nrow(all_cuts)))) / sum(w)
		if (grepl("kappa", measure)) total = total / (rowSums(vapply(1 : 4, function(k) rowSums(pieces[[k]]) * sum(shares * loss[, k]), numeric(nrow(all_cuts)))) / sum(w))
		best = if (measure == "mae") min(total) else 1 - min(total)
		expect_equal(mod$measures_oob_uncorrected[[measure]], best, label = measure)
		expect_equal(direct_measures(y, cut_at(x, mod$cuts, y), w)[[measure]], best, label = measure)
		expect_equal(mod$measures_oob[1 : 5], direct_measures(y, mod$y_oob, w))
	}
	#one class for all is no better than any other choice, if there is nothing to learn, and kappa is 0 then
	constant = ordinal_fit(data.frame(a = rep(1, 40)), factor(rep(1 : 2, 20), ordered = TRUE), num_trees = 50)
	expect_lte(constant$measures_oob[["kappa_quadratic"]], 0)
})

test_that("the honest classes come from cuts that were chosen without the fold", {
	#as many folds as clusters, so that each is one, and two classes, so that there is only one cut. cpp_tests/test_ordinal.cpp has more classes and folds
	two = factor(ranks > 3, ordered = TRUE)
	mod = ordinal_fit(X_ord, two, clusters = ord_clusters, folds = length(unique(ord_clusters)), num_trees = 60)
	x = fit(X_ord, as.numeric(two), clusters = ord_clusters, num_trees = 60)$y_oob
	kappa = function(predicted, rows) direct_measures(two[rows], factor(predicted, c(FALSE, TRUE))[rows])[["kappa_quadratic"]]
	for (cluster in unique(ord_clusters)){
		rows = ord_clusters != cluster
		values = sort(unique(x[rows]))
		cuts = head(values, -1) + diff(values) / 2
		kappas = vapply(cuts, function(cut) kappa(x > cut, rows), 1)
		best = cuts[kappas > max(kappas) - 1e-9]
		#there can be several best ones
		expect_true(any(vapply(best, function(cut) all((x[!rows] > cut) == (mod$y_oob[!rows] == "TRUE")), NA)), info = cluster)
	}
	expect_equal(mod$measures_oob[1 : 5], direct_measures(two, mod$y_oob))
})

test_that("blocks of observations in the order of time are not divided", {
	in_blocks = (seq_along(y_ord) - 1) %/% 10
	mod = ordinal_fit(X_ord, y_ord, clusters = in_blocks, folds = 15, num_trees = 60)
	expect_equal(mod$measures_oob[1 : 5], direct_measures(y_ord, mod$y_oob))
	expect_error(ordinal_fit(X_ord, y_ord, clusters = in_blocks, folds = 16), "only 15 clusters")
})

test_that("medians", {
	median = ordinal_fit(X_ord, y_ord, classes = "median")
	expect_null(median$cuts)
	expect_identical(as.integer(predict(median, X_ord)), unname(apply(predict(median, X_ord, type = "cumulative"), 1, function(F) which(F >= 0.5 - 1e-12)[1])))
	expect_identical(as.integer(median$y_oob), unname(apply(median$probabilities_oob, 1, function(p) which(cumsum(p) >= 0.5 - 1e-12)[1])))
	#of all classes, the median has the lowest expected distance
	P = predict(median, X_ord, type = "prob")
	expected = P %*% abs(outer(1 : K, 1 : K, "-"))
	expect_equal(expected[cbind(1 : n, as.integer(predict(median, X_ord)))], apply(expected, 1, min))
})

test_that("scores of one's own", {
	own = c(-3, 0, 1, 1.5, 20)
	for (classes in c("cuts", "middle", "median")){
		mod = ordinal_fit(X_ord, y_ord, scores = own, classes = classes)
		expect_identical(unname(mod$scores), own)
		expect_identical(predict(mod, X_ord, type = "score"), predict(fit(X_ord, own[ranks]), X_ord))
		if (classes == "middle") expect_equal(unname(mod$cuts), c(-1.5, 0.5, 1.25, 10.75))
	}
	expect_output(print(mod), "as given")
	#with other units, all is the same. Powers of 2, so that nothing is rounded
	mod = ordinal_fit(X_ord, y_ord)
	other = ordinal_fit(X_ord, y_ord, scores = 4 * 1 : 5)
	expect_identical(other$y_oob, mod$y_oob)
	expect_identical(other$cuts, 4 * mod$cuts)
	#cuts for probabilities are those for the mean distance
	expect_identical(ordinal_fit(X_ord, y_ord, measure = "rps")$cuts, ordinal_fit(X_ord, y_ord, measure = "mae")$cuts)
})

test_that("nothing is learned from noise, and the errors say so", {
	skip_on_cran()
	kappas = vapply(1 : 30, function(r){
		set.seed(r)
		X = as.data.frame(matrix(runif(500), 100))
		y = factor(sample(4, 100, TRUE, 4 : 1), 1 : 4, ordered = TRUE)
		cuts = ordinal_fit(X, y, seed = r, num_trees = 100)
		c(cuts$measures_oob[["kappa_quadratic"]], cuts$measures_oob_uncorrected[["kappa_quadratic"]])
	}, numeric(2))
	errors = apply(kappas, 1, sd) / sqrt(30)
	expect_lt(mean(kappas[1, ]), 2.5 * errors[1])
	expect_gt(mean(kappas[2, ]), 5 * errors[2]) #what the choice makes of noise
})

test_that("formulas, threads, seeds and saving", {
	mod = ordinal_fit(X_ord, y_ord, clusters = ord_clusters, weights = ord_weights)
	other = with_cores(3, ordinal_fit(X_ord, y_ord, clusters = ord_clusters, weights = ord_weights))
	same = setdiff(names(mod), "forest")
	expect_identical(other[same], mod[same])
	for (type in c("response", "prob", "cumulative", "score")) expect_identical(with_cores(3, predict(mod, X_ord, type = type)), predict(mod, X_ord, type = type))
	data = data.frame(X_ord, grade = y_ord)
	from_formula = ordinal_fit(grade ~ a + I(b^2) + f, data)
	expect_identical(from_formula$y_oob, ordinal_fit(data.frame(a = X_ord$a, "I(b^2)" = X_ord$b^2, f = X_ord$f, check.names = FALSE), y_ord)$y_oob)
	expect_identical(predict(from_formula, data[1 : 5, ]), predict(from_formula, data)[1 : 5])
	set.seed(5)
	a = quiet(YARF_ordinal(X_ord, y_ord, num_trees = 5))
	set.seed(5)
	expect_identical(quiet(YARF_ordinal(X_ord, y_ord, num_trees = 5))$y_oob, a$y_oob)
	file = tempfile(fileext = ".rds")
	on.exit(unlink(file))
	saved = ordinal_fit(X_ord, y_ord, serialize = TRUE)
	saveRDS(saved, file)
	for (type in c("response", "prob")) expect_identical(predict(readRDS(file), X_ord, type = type), predict(saved, X_ord, type = type))
})

test_that("settings of the forest", {
	for (arguments in list(list(honest = TRUE), list(replace = FALSE), list(poisson_bootstrap = TRUE), list(split_rule = "absolute"), list(split_rule = "extratrees"), list(factors = "ordered"), list(strata = y_ord, sample_sizes = "balanced"), list(max_leaves = 4))){
		label = names(arguments)[1]
		mod = do.call(ordinal_fit, c(list(X_ord, y_ord, num_trees = 60, classes = "middle"), arguments))
		plain = do.call(fit, c(list(X_ord, ranks, num_trees = 60), arguments))
		expect_identical(predict(mod, X_ord, type = "score"), predict(plain, X_ord), label = label)
		expect_identical(mod$y_oob, cut_at(plain$y_oob, 1 : 4 + 0.5, y_ord), label = label)
		#with honest = TRUE the shares are those of the half that estimates, so here too the mean of the scores is the prediction
		if (label != "split_rule") expect_equal(drop(predict(mod, X_ord, type = "prob") %*% 1 : K), predict(plain, X_ord), label = label)
		expect_false(anyNA(mod$probabilities_oob))
		expect_gt(do.call(ordinal_fit, c(list(X_ord, y_ord, num_trees = 60), arguments))$measures_oob[["kappa_quadratic"]], 0.3)
	}
	#monotone in the features, so in the classes
	mod = ordinal_fit(X_reg, y_ord, monotone = c(a = 1))
	path = data.frame(a = seq(-2, 2, 0.1), b = 0.4, c = 2)
	expect_false(is.unsorted(as.integer(predict(mod, path))))
	#samples of one's own, and observations that are never out of bag
	samples = rep(list(1 : 100, 51 : 150), 10)
	mod = ordinal_fit(X_ord, y_ord, bootstrap_indices = samples)
	expect_identical(is.na(mod$y_oob), 1 : n %in% 51 : 100)
	expect_equal(mod$num_oob_obs_missing, 50)
	everything = rep(list(1 : n), 20)
	expect_error(ordinal_fit(X_ord, y_ord, bootstrap_indices = everything), "no out-of-bag prediction")
	expect_true(all(is.na(ordinal_fit(X_ord, y_ord, bootstrap_indices = everything, classes = "median")$y_oob)))
	#until convergence, and with a time limit
	mod = ordinal_fit(X_ord, y_ord, num_trees = 2000, fit_until_convergence = TRUE, tolerance = 0.02)
	expect_lt(YARF_progress(mod$forest, FALSE)$num_trees_completed, 2000)
	mod = ordinal_fit(X_ord, y_ord, num_trees = 1e5, max_seconds = 0.2)
	expect_lt(YARF_progress(mod$forest, FALSE)$num_trees_completed, 1e5)
	expect_output(print(mod), "weighted kappa, quadratic")
	without = ordinal_fit(X_ord, y_ord, calculate_oob_error = FALSE)
	expect_output(print(without), "no out-of-bag errors")
	expect_identical(without$cuts, ordinal_fit(X_ord, y_ord)$cuts)
})

test_that("classes without observations, two classes and many classes", {
	levels = c("none", levels(y_ord)[1 : 2], "gap", levels(y_ord)[3 : 5], "never")
	y = factor(as.character(y_ord), levels = levels, ordered = TRUE)
	for (classes in c("cuts", "middle", "median")) for (scores in list("ranks", (1 : 8)^2)){
		mod = ordinal_fit(X_ord, y, classes = classes, scores = scores)
		expect_false(any(predict(mod, X_ord) %in% c("none", "gap", "never")))
		expect_identical(is.na(unname(mod$scores)), levels %in% c("none", "gap", "never"))
		expect_true(all(predict(mod, X_ord, type = "prob")[, c("none", "gap", "never")] == 0))
		expect_equal(mod$measures_oob[1 : 5], direct_measures(y, mod$y_oob))
	}
	#the numbers of the classes count those without observations
	expect_identical(ordinal_fit(X_ord, y, classes = "middle")$cuts[["bad|gap"]], 4)
	two = factor(ranks > 3, ordered = TRUE)
	mod = ordinal_fit(X_ord, two)
	expect_gt(mod$measures_oob[["kappa_quadratic"]], 0.5)
	#with two classes both kappas are the same
	expect_equal(mod$measures_oob[["kappa_quadratic"]], mod$measures_oob[["kappa_linear"]])
	many = factor(rank(y_reg, ties.method = "first"), ordered = TRUE)
	expect_gt(ordinal_fit(X_ord, many)$measures_oob[["kappa_quadratic"]], 0.5)
	expect_error(ordinal_fit(X_ord, factor(rep("a", n), levels = c("a", "b"), ordered = TRUE)), "two classes")
	expect_error(ordinal_fit(X_ord, y_ord, weights = as.numeric(y_ord == "bad")), "two classes")
})

test_that("missing responses", {
	y = replace(y_ord, c(3, 50, 120), NA)
	expect_error(ordinal_fit(X_ord, y), "missing")
	known_mean = js("function assignYhatToNode(node) { const y = node.node_ys().filter(v => !isNaN(v)); return y.length === 0 ? 3 : y.reduce((a, b) => a + b, 0) / y.length; }")
	known_cost = js("function nodeCost(node) { const y = node.node_ys().filter(v => !isNaN(v)), m = y.reduce((a, b) => a + b, 0) / y.length; let s = 0; for (const v of y) s += (v - m) * (v - m); return s; }")
	mod = ordinal_fit(X_ord, y, allow_missingness_in_y = TRUE, node_assign_script = known_mean, cost_single_node_calc_script = known_cost, num_trees = 50)
	expect_false(anyNA(mod$y_oob))
	expect_equal(mod$measures_oob[1 : 5], direct_measures(y, mod$y_oob))
	expect_gt(mod$measures_oob[["kappa_quadratic"]], 0.4)
})

test_that("what is not supported is an error", {
	expect_error(fit(X_ord, y_ord), "YARF_ordinal")
	expect_error(ordinal_fit(X_ord, ranks), "ordered factor")
	expect_error(ordinal_fit(X_ord, factor(as.character(y_ord))), "ordered factor")
	expect_error(ordinal_fit(X_ord, y_ord[-1]), "number of responses")
	expect_error(ordinal_fit(X_ord, y_ord, num_tres = 5), "num_tres")
	expect_error(ordinal_fit(X_ord, y_ord, Xy = X_ord), "Xy")
	expect_error(ordinal_fit(X_ord, y_ord, wait = FALSE), "wait")
	expect_error(ordinal_fit(X_ord, y_ord, class_weights = 1 : 5), "class_weights")
	expect_error(ordinal_fit(X_ord, y_ord, split_rule = "poisson"), "counts")
	expect_error(ordinal_fit(X_reg, y_ord, monotone = c(a = 1), classes = "median"), "monotone")
	expect_error(ordinal_fit(X_ord, y_ord, scores = c(1, 2, 2, 3, 4)), "rise")
	expect_error(ordinal_fit(X_ord, y_ord, scores = "optimized"), "ranks")
	expect_error(ordinal_fit(X_ord, y_ord, classes = "votes"), "classes")
	expect_error(ordinal_fit(X_ord, y_ord, scores = 1 : 4), "each of the 5")
	expect_error(ordinal_fit(X_ord, y_ord, weights = -(1 : n)), "weights")
	expect_error(ordinal_fit(X_ord, y_ord, weights = 1), "weights")
	#what would have no effect
	expect_error(ordinal_fit(X_ord, y_ord, classes = "middle", measure = "mae"), "nothing to choose")
	expect_error(ordinal_fit(X_ord, y_ord, classes = "middle", folds = 3), "folds")
	expect_error(ordinal_fit(X_ord, y_ord, calculate_oob_error = FALSE, folds = 3), "folds")
	expect_error(ordinal_fit(X_ord, y_ord, folds = 200), "only 150 observations")
	expect_error(ordinal_fit(X_ord, y_ord, folds = 40, clusters = ord_clusters), "only 31 clusters")
	mod = ordinal_fit(X_ord, y_ord)
	expect_error(predict(mod, X_ord, interval = "oob"), "interval")
	expect_error(predict(mod, newdata = X_ord), "new_data")
	expect_error(predict(mod, X_ord, type = "quantiles"), "type")
	#functions for forests would take the scores for numbers
	for (name in c("YARF_importance", "YARF_export", "YARF_serialize", "YARF_shrink", "YARF_add_trees", "YARF_calibrate", "YARF_threshold", "YARF_proximity")) expect_error(quiet(get(name, envir = asNamespace("YARF"))(mod)), "no model of YARF", info = name)
})

expect_custom_ordinal = function(scripts, ...){
	mod = do.call(ordinal_fit, c(list(X_reg, y_ord), scripts, list(...)))
	alone = do.call(fit, c(list(X_reg, ranks), scripts, list(...)))
	label = paste(names(scripts), collapse = ", ")
	expect_identical(predict(mod, X_reg, type = "score"), predict(alone, X_reg), label = label)
	expect_false(identical(predict(mod, X_reg, type = "score"), predict(ordinal_fit(X_reg, y_ord, ...), X_reg, type = "score")), label = label)
	expect_identical(predict(mod, X_reg), cut_at(predict(alone, X_reg), mod$cuts, y_ord), label = label)
	invisible(mod)
}

test_that("all custom functions work for the forest, in JavaScript", {
	for (scripts in list(
		list(mtry_script = js("function tryVars(node) { return [0, node.rng().rand() < 0.5 ? 1 : 2]; }")),
		list(split_vals_script = js("function tryVals(node, j) { return [0, 0.5, 2]; }")),
		list(make_node_to_leaf_script = js("function makeNodeIntoLeaf(node) { return node.nodeSize() < 30; }")),
		list(cost_single_node_calc_script = js("function nodeCost(node) { const y = node.node_ys(), m = median(y); let s = 0; for (const v of y) s += Math.abs(v - m); return s; }")),
		list(cost_both_children_calc_script = js("function totalChildrenCost(l, r) { return Math.max(l.cost(), r.cost()); }")),
		list(missing_direction_script = js("function missingDirection(node, j, value) { return 0; }"), split_vals_script = js("function tryVals(node, j) { return [0.5]; }")),
		list(split_candidates_script = js("function trySplits(node) { return [{features: [0, 1], values: [node.rng().rand()]}]; }"), split_direction_script = js("function goesRight(x, split) { return x[0] + x[1] > split.values[0]; }")),
		list(choose_split_script = js("function chooseSplit(node, c) { let best = -1, cost = node.cost(); for (let k = 0; k < c.size(); k++) if (c.get(k).cost < cost) { cost = c.get(k).cost; best = k; } return node.depth > 2 ? -1 : best; }")),
		list(split_priority_script = js("function splitPriority(node, split) { return -node.depth; }"), max_leaves = 6),
		list(node_assign_script = js("function assignYhatToNode(node) { return median(node.node_ys()); }")),
		list(leaf_predict_script = js("function predictAtLeaf(leaf, x) { return leaf.y_pred + shift * x[0]; }"), shared_scripts = js("const shift = 0.1;")),
		list(aggregation_script = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }")),
		list(prepare_tree_script = js("function prepareTree(tree, yarf) { const y = yarf.data.y; for (let i = 0; i < y.length; i++) y[i] = y[i] * y[i]; tree.y = y; }"))
	)) mod = expect_custom_ordinal(scripts)
	#medians take neither leaves nor an aggregation
	leaves = list(leaf_predict_script = js("function predictAtLeaf(leaf, x) { return 5; }"))
	aggregation = list(aggregation_script = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }"))
	for (scripts in list(leaves, aggregation)) expect_error(do.call(ordinal_fit, c(list(X_reg, y_ord, classes = "median"), scripts)), "no effect")
	expect_warning(predict(do.call(ordinal_fit, c(list(X_reg, y_ord), aggregation)), X_reg, type = "prob"), "aggregation_script")
	expect_error(ordinal_fit(X_reg, y_ord, node_assign_script = js("function assignYhatToNode(node) { return [node.y_mean(), 7]; }")), "one number")
	#a custom cost sees the numbers of the classes
	mod = ordinal_fit(X_reg, y_ord, oob_cost_calculation_script = js("function oobCost(y_hat, y) { return y_hat < y ? 3 * (y - y_hat) : y_hat - y; }"))
	distance = ranks - as.integer(mod$y_oob)
	expect_equal(mod$y_oob_costs, ifelse(distance > 0, 3 * distance, -distance))
	expect_equal(mod$y_oob_average_cost, mean(mod$y_oob_costs))
	expect_output(print(mod), "your cost")
	converged = ordinal_fit(X_reg, y_ord, num_trees = 100, fit_until_convergence = TRUE, convergence_script = js("function hasConverged(costs, yarf) { return costs.length >= 12; }"))
	expect_equal(YARF_progress(converged$forest, FALSE)$num_trees_completed, 12)
})

test_that("custom functions in C++", {
	skip_if_no_compiler()
	expect_custom_ordinal(list(cost_single_node_calc_script = "double nodeCost(Node& node) { VectorXd y = node.node_ys(); double m = median(y), s = 0; for (double v : y) s += std::abs(v - m); return s; }", choose_split_script = first_lowest))
	expect_custom_ordinal(list(node_assign_script = "double assignYhatToNode(Node& node) { return median(node.node_ys()); }", leaf_predict_script = "double predictAtLeaf(const Node& leaf, const VectorXd& x) { return leaf.y_pred + 0.1 * x[0]; }"))
	expect_custom_ordinal(list(aggregation_script = "double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { return median(y_hats); }"))
	mod = ordinal_fit(X_reg, y_ord, oob_cost_calculation_script = "double oobCost(double y_hat, double y) { return y; }")
	expect_equal(mod$y_oob_costs, ranks)
})
