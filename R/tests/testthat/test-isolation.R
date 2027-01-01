#Isolation forests, against the paper's algorithm and against the trees themselves

set.seed(21)
n_iso = 400
X_iso = data.frame(a = round(rnorm(n_iso), 3), b = round(rnorm(n_iso), 3), c = round(runif(n_iso), 3))
X_iso[1 : 4, 1 : 2] = c(6, -6, 6, -6, 6, 6, -6, -6)
X_mixed_iso = data.frame(X_iso, f = factor(sample(c("u", "v", "w"), n_iso, TRUE)), g = sample(c("yes", "no"), n_iso, TRUE))
X_mixed_iso$a[10 : 30] = NA
X_mixed_iso$f[25 : 40] = NA
isolate = function(X = X_iso, ..., num_trees = 60, seed = 1) quiet(YARF_isolation(X, ..., num_trees = num_trees, seed = seed, verbose = FALSE))
c_of = function(k) ifelse(k < 2, 0, vapply(k, function(k) 2 * sum(1 / seq_len(max(k - 1, 1))) - 2 * (k - 1) / k, 0))
#with so few trees that some observations are in the samples of all
few = function(...) suppressWarnings(isolate(...))
#the mean over both sides where the value is missing. x: a row of the matrix of the features
length_by_hand = function(tab, x, at = 1){
	node = tab[at, ]
	if (node$is_leaf) return(node$depth - 1 + c_of(node$size))
	sides = match(c(node$left, node$right), tab$id)
	value = x[node$split_attribute]
	if (is.na(value)) return(sum(tab$size[sides] * c(length_by_hand(tab, x, sides[1]), length_by_hand(tab, x, sides[2]))) / node$size)
	length_by_hand(tab, x, if (value <= node$split_value) sides[1] else sides[2])
}

test_that("scores are those of the lengths of the ways, out of bag and for new observations", {
	for (X in list(X_iso, X_mixed_iso)){
		fit = isolate(X)
		M = prepare_new_data(fit$forest, X)
		expect_identical(anyNA(M), anyNA(X))
		tables = all_trees(fit$forest)
		rows = c(1 : 3, 12, 27, 35, 90, 400)
		by_hand = t(sapply(rows, function(i) sapply(tables, length_by_hand, M[i, ])))
		oob = t(sapply(rows, function(i) !sapply(fit$forest$bootstrap_indices, function(s) i %in% s)))
		expect_equal(fit$num_trees_oob[rows], rowSums(oob))
		expect_equal(fit$path_length_oob[rows], rowSums(by_hand * oob) / rowSums(oob))
		expect_equal(fit$score_oob, 2^(-fit$path_length_oob / c_of(200)))
		expect_equal(predict(fit, X[rows, ], type = "path_length"), rowMeans(by_hand))
		expect_equal(predict(fit, X[rows, ]), 2^(-rowMeans(by_hand) / c_of(200)))
		expect_identical(with_cores(3, isolate(X))[1 : 3], fit[1 : 3])
	}
	expect_identical(fit$X, X_mixed_iso)
	expect_true(all(fit$score_oob > 0 & fit$score_oob < 1))
	expect_setequal(order(isolate()$score_oob, decreasing = TRUE)[1 : 4], 1 : 4)
})

test_that("the trees are those of the paper", {
	fit = isolate()
	expect_equal(fit[c("sample_size", "max_depth")], list(sample_size = 200L, max_depth = 9L))
	expect_equal(few(X_iso[rep(1 : 400, 2), ], num_trees = 5)$sample_size, 256)
	expect_equal(few(X_iso[rep(1 : 400, 2), ], num_trees = 5)$max_depth, 9)
	#ceiling(log2(sample_size)) splits
	for (size in list(c(2, 2), c(3, 3), c(4, 3), c(5, 4), c(256, 9), c(257, 10))) expect_equal(few(sample_size = size[1], num_trees = 2)$max_depth, size[2])
	#each node is divided, unless it is as deep as allowed or nothing varies
	for_nodes(fit$forest, function(node, rows, t) {
		expect_true(node$size == 1 || node$depth == 9)
		expect_false(anyDuplicated(rows) > 0)
	}, leaves = TRUE, trees = 1 : 20)
	#the distribution of the lengths, against the algorithm of the paper in some lines of R
	X = as.matrix(X_iso[1 : 60, ])
	new = rbind(c(0, 0, 0.5), c(3, 3, 0.1), c(8, -8, 2))
	way = function(rows, x, depth){
		varies = which(apply(X[rows, , drop = FALSE], 2, function(column) length(unique(column)) > 1))
		if (depth == 4 || length(varies) == 0) return(depth + c_of(length(rows)))
		q = varies[sample.int(length(varies), 1)]
		p = runif(1, min(X[rows, q]), max(X[rows, q]))
		way(rows[(X[rows, q] < p) == (x[q] < p)], x, depth + 1)
	}
	set.seed(1)
	slow = apply(new, 1, function(x) replicate(1500, way(sample(60, 16), x, 0)))
	fast = predict(isolate(X_iso[1 : 60, ], sample_size = 16, num_trees = 20000), stats::setNames(as.data.frame(new), names(X_iso)), type = "path_length")
	expect_lt(max(abs(colMeans(slow) - fast) / (apply(slow, 2, sd) / sqrt(1500))), 4)
})

test_that("without outliers, training and new observations have the same scores, and missing values do not count as unusual", {
	set.seed(5)
	X = as.data.frame(matrix(round(rnorm(4000), 3), 1000))
	X[matrix(runif(4000) < 0.02, 1000)] = NA
	fit = isolate(X, num_trees = 300)
	some = apply(is.na(X), 1, any)
	expect_lt(abs(mean(fit$score_oob[some]) - mean(fit$score_oob[!some])), 0.02)
	new = as.data.frame(matrix(round(rnorm(4000), 3), 1000))
	expect_gt(stats::wilcox.test(fit$score_oob, predict(fit, new))$p.value, 0.001)
	expect_lt(abs(mean(fit$score_oob) - mean(predict(fit, new))), 0.01)
	#nothing is known of this one, so it gets the mean of the observations in the samples
	nothing = X[1, ]
	nothing[] = NA_real_
	of_samples = vapply(all_trees(fit$forest), function(tab) with(tab[tab$is_leaf, ], sum(size * (depth - 1 + c_of(size))) / 256), 0)
	expect_equal(predict(fit, nothing, type = "path_length"), mean(of_samples))
	#columns without any value, constant ones and equal rows do no harm
	odd = isolate(data.frame(X[1 : 50, ], none = NA_real_, same = 1))
	expect_false(anyNA(odd$score_oob))
	expect_equal(isolate(X[rep(3, 50), ])$score_oob, rep(0.5, 50))
	#the seed of R
	set.seed(3); one = few(X, seed = NULL, num_trees = 5)
	set.seed(3); expect_identical(few(X, seed = NULL, num_trees = 5)$score_oob, one$score_oob)
})

test_that("a factor is drawn as often as a number", {
	set.seed(6)
	X = data.frame(a = round(rnorm(600), 3), f = factor(sample(letters[1 : 10], 600, TRUE), levels = letters), g = sample(c("x", "y"), 600, TRUE))
	first = function(fit) table(factor(vapply(all_trees(fit$forest), function(tab) c("a", rep("f", 10), rep("g", 2))[tab$split_attribute[1]], ""), c("a", "f", "g")))
	expect_gt(stats::chisq.test(first(isolate(X, num_trees = 600)))$p.value, 0.001)
	expect_gt(stats::chisq.test(first(isolate(X, num_trees = 600, feature_weights = c(f = 2))), p = c(1, 2, 1) / 4)$p.value, 0.001)
	expect_equal(unname(isolate(X)$forest$feature_weights), c(1, 1 / 10, 1 / 2))
	expect_equal(unname(isolate(X, feature_weights = c(3, 1, 2))$forest$feature_weights), c(3, 1 / 10, 1))
	expect_null(isolate()$forest$feature_weights)
	expect_warning(scores <- predict(isolate(X), data.frame(a = 0, f = c("a", "new", NA), g = "x")), "f_new")
	expect_length(scores, 3)
	expect_false(few(data.frame(a = X$a), num_trees = 3)$forest$n == 0)
})

test_that("samples, clusters, limits and saving", {
	samples = lapply(1 : 30, function(t) ((t - 1) %% 4) * 100 + 1 : 100)
	fit = isolate(bootstrap_indices = samples, num_trees = 30)
	expect_equal(fit$sample_size, 100)
	expect_equal(fit$num_trees_oob, rep(c(22, 22, 23, 23), each = 100))
	expect_error(isolate(bootstrap_indices = lapply(samples, function(s) c(s, 5)), num_trees = 30), "twice")
	expect_error(isolate(bootstrap_indices = samples, num_trees = 30, sample_size = 50), "no effect")
	clusters = rep(1 : 100, 4)
	fit = isolate(clusters = clusters, sample_size = 100)
	for (s in fit$forest$bootstrap_indices[1 : 10]) expect_length(unique(clusters[s]), length(s) / 4)
	expect_equal(fit$num_trees_oob[1 : 100], fit$num_trees_oob[101 : 200])
	expect_warning(all <- isolate(sample_size = 400), "in the samples of all trees")
	expect_true(all(is.na(all$score_oob)) && all(is.na(all$path_length_oob)))
	expect_output(print(all), "No observation")
	expect_length(predict(all, X_iso), 400)
	expect_equal(isolate(max_depth = 2)$max_depth, 2)
	expect_lte(max(tree_table(isolate(max_depth = 3)$forest)$depth), 3)
	timed = few(max_seconds = 1e-6, num_trees = 1000)
	expect_lt(timed$forest$num_trees_completed, 1000)
	expect_equal(max(timed$num_trees_oob) <= timed$forest$num_trees_completed, TRUE)
	expect_output(print(timed), paste(timed$forest$num_trees_completed, "trees"))
	file = tempfile(fileext = ".rds")
	saved = isolate(X_mixed_iso, serialize = TRUE)
	saveRDS(saved, file)
	expect_identical(predict(readRDS(file), X_mixed_iso), predict(saved, X_mixed_iso))
	expect_output(print(saved, num = 2), "outliers")
})

test_that("custom functions in JavaScript", {
	sums = list(
		split_candidates_script = js("function trySplits(node) {
			const a = node.node_Xs_by_feature(0), b = node.node_Xs_by_feature(1);
			let low = Infinity, high = -Infinity;
			for (let i = 0; i < a.length; i++) { low = Math.min(low, a[i] + b[i]); high = Math.max(high, a[i] + b[i]); }
			return low < high ? [{features: [0, 1], values: [low + node.rng().rand() * (high - low)]}] : [];
		}"),
		split_direction_script = js("function goesRight(x, split) { return x[0] + x[1] > split.values[0]; }"))
	set.seed(8)
	a = round(rnorm(300), 3)
	X = data.frame(a = a, b = round(-a + rnorm(300, sd = 0.05), 3))
	X[1, ] = c(0.9, 0.9) #only the sum is unusual
	slanted = do.call(isolate, c(list(X, mtry = 0), sums))
	expect_equal(which.max(predict(slanted, X)), 1)
	#out of bag, nobody knows how far outside it is: it is where the highest of the sample is
	expect_lte(rank(-slanted$score_oob)[1], 10)
	expect_lt(slanted$score_oob[1], predict(slanted, X)[1])
	expect_gt(rank(-predict(isolate(X), X))[1], 1)
	M = as.matrix(X[1 : 5, ])
	expect_length(predict(slanted, X[1 : 5, ]), 5)
	#a cost of the features, that prefers to divide the second one, whatever the random response
	cost = js("function nodeCost(node) { const b = node.node_Xs_by_feature(1); let m = 0, s = 0; for (const v of b) m += v / b.length; for (const v of b) s += (v - m) * (v - m); return s; }")
	guided = isolate(cost_single_node_calc_script = cost, mtry = 3)
	used = function(fit) mean(vapply(all_trees(fit$forest), function(tab) tab$split_attribute[1] == 2, NA))
	expect_gt(used(guided), 0.7)
	expect_lt(used(isolate()), 0.6)
	expect_true(all(is.finite(guided$score_oob)))
	always_a = isolate(mtry_script = js("function tryVars(node) { return [0]; }"))
	expect_setequal(unlist(lapply(all_trees(always_a$forest), function(tab) tab$split_attribute[!tab$is_leaf])), 1)
	first = isolate(choose_split_script = js("function chooseSplit(node, c) { return c.size() > 0 ? 0 : -1; }"))
	expect_equal(first$score_oob, isolate()$score_oob)
	small = isolate(make_node_to_leaf_script = js("function makeNodeIntoLeaf(node) { return node.nodeSize() < 50; }"))
	expect_gt(min(unlist(lapply(all_trees(small$forest), function(tab) tab$size[!tab$is_leaf]))), 49)
	expect_lte(max(vapply(all_trees(isolate(max_leaves = 5, split_priority_script = js("function splitPriority(node, split) { return node.nodeSize(); }"))$forest), function(tab) sum(tab$is_leaf), 0)), 5)
	expect_warning(half <- isolate(prepare_tree_script = js("function prepareTree(tree, forest) { tree.bootstrap_indices = Array.from({length: 50}, (_, i) => i * 2); }")), "samples of all trees")
	expect_equal(half$num_trees_oob[1 : 4], c(0, 60, 0, 60))
	expect_equal(half$score_oob[2], 2^(-half$path_length_oob[2] / c_of(50)))
})

test_that("custom functions in C++", {
	skip_if_no_compiler()
	fit = isolate(mtry = 0,
		split_candidates_script = "std::vector<CustomSplit> trySplits(Node& node) { const VectorXd a = node.node_Xs_by_feature(0); return {{{0}, {a.minCoeff() + node.rng().rand() * (a.maxCoeff() - a.minCoeff())}}}; }",
		split_direction_script = "bool goesRight(const VectorXd& x, const CustomSplit& split) { return x[0] > split.values[0]; }")
	expect_equal(order(-abs(X_iso$a))[1 : 4] %in% order(-fit$score_oob)[1 : 8], rep(TRUE, 4))
	first = isolate(choose_split_script = "int chooseSplit(Node& node, const Candidates& c) { return c.size() > 0 ? 0 : -1; }")
	expect_equal(first$score_oob, isolate()$score_oob)
	cost = isolate(mtry = 3, cost_single_node_calc_script = "double nodeCost(Node& node) { const VectorXd b = node.node_Xs_by_feature(1); return (b.array() - b.mean()).square().sum(); }")
	expect_gt(mean(vapply(all_trees(cost$forest), function(tab) tab$split_attribute[1] == 2, NA)), 0.7)
})

test_that("what makes no sense is an error, with the reason", {
	impossible = list(y = 1, Xy = 1, data = 1, replace = TRUE, sample_fraction = 0.5, n_max_per_tree = 5, strata = 1, sample_sizes = 1, weights = 1, class_weights = 1, honest = TRUE, other_indices = 1, poisson_bootstrap = TRUE, split_rule = "extratrees",
		split_vals_script = "x", monotone = 1, factors = "ordered", always_try = 1, feature_penalty = 0.1, redraw_constant = TRUE, min_leaf_size = 2, use_missing_data = FALSE, replace_missing_data_with_x_j_bar = TRUE, missing_direction_script = "x",
		calculate_oob_error = TRUE, wait = FALSE, fit_until_convergence = TRUE, aggregation_script = "x", node_assign_script = "x", leaf_predict_script = "x", oob_cost_calculation_script = "x", interaction_constraints = 1, tolerance = 1, blocks = 5, oob_gap = 5, times = 1)
	for (name in names(impossible)) expect_error(do.call(isolate, impossible[name]), paste0("does not take '", name, "'"))
	expect_error(isolate(num_tree = 5, sample_sise = 3), "sample_sise")
	expect_error(quiet(YARF_isolation(X_iso, 5, 20, 4, 1, FALSE, 3)), "need their names")
	expect_error(isolate(mtry = 2), "compete")
	expect_error(isolate(num_random_splits = 2), "compete")
	expect_error(isolate(mtry = 1), NA)
	expect_error(isolate(max_leaves = 5), "split_priority_script")
	expect_error(isolate(nodesize = 1), "at least 2")
	expect_error(isolate(sample_size = 401), "at most all 400")
	expect_error(isolate(sample_size = 1), "at least 2")
	expect_error(isolate(max_depth = 1), "only its root")
	expect_error(isolate(as.matrix(X_iso)), "must be a table")
	expect_error(isolate(sample_size = 2.5), "sample_size")
	expect_error(isolate(num_trees = 0), "num_trees")
	expect_error(print(few(num_trees = 5), num = -1), "num")
	expect_error(isolate(X_iso[1 : 3, ]), "rows")
	fit = few(num_trees = 5)
	expect_error(predict(fit, X_iso, interval = "oob"), "does not know the argument(s) 'interval'", fixed = TRUE)
	expect_error(predict(fit, X_iso, type = "prob"), "type")
	expect_error(suppressWarnings(predict(fit, X_iso[, 1 : 2])), "not found")
	for (f in list(YARF_importance, YARF_shrink, YARF_add_trees, YARF_calibrate, YARF_proximity, YARF_outliers, YARF_serialize, yarf_duplicate, illustrate_trees, query_variable_counts)) expect_error(f(fit), "YARF")
	expect_error(YARF_export(fit, tempfile()), "YARF")
	expect_error(YARF_merge(fit, fit), "YARF")
})

test_that("what is printed", {
	X = data.frame(X_mixed_iso, more = TRUE, last = 1)
	X$a[1] = 6.25
	fit = few(X, num_trees = 50)
	top = order(fit$score_oob, decreasing = TRUE)[1 : 3]
	printed = utils::capture.output(print(fit, num = 3))
	expect_match(printed[1], "^YARF v[0-9.]+, isolation forest$")
	expect_identical(printed[2], "50 trees on samples of 200, training data n = 400 and p = 7")
	expect_match(printed[4], "^   Min. 1st Qu.  Median    Mean 3rd Qu.    Max. $")
	expect_equal(as.numeric(strsplit(trimws(printed[5]), " +")[[1]]), as.numeric(signif(summary(fit$score_oob), 3)), tolerance = 2e-3)
	#as data.frame does it, but for <NA>, and at most six columns
	table = data.frame(row = top, score = round(fit$score_oob[top], 3), X[top, 1 : 6])
	expect_identical(gsub(" +", " ", printed[7 : 10]), gsub("<NA>", "NA", gsub(" +", " ", utils::capture.output(print(table, row.names = FALSE)))))
	expect_length(utils::capture.output(print(fit, num = 0)), 5)
	expect_identical(quiet(print(fit)), fit)
})
