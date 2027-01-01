#honest trees: one half of the sample chooses the splits, the other one estimates the leaves
honest = function(...) fit(..., honest = TRUE)
samples_of = function(mod, t) YARF:::cpp_samples_of_tree(YARF:::forest_pointer(mod), t - 1L)
halves_of = function(mod){
	samples = lapply(1 : mod$num_trees, function(t) samples_of(mod, t))
	list(splits = lapply(samples, `[[`, "bootstrap_indices"), estimates = lapply(samples, `[[`, "other_indices"))
}

#---- the same by hand ----

#The splits of an ordinary tree of the splitting half, leaves with too few estimating observations replaced by their siblings, and then what `value` makes of the rows in the leaves
right_side = function(M, rows, node){
	x = M[rows, node$split_attribute]
	if (node$split_on_missing) is.na(x) else ifelse(is.na(x), node$send_missing_data_right, x > node$split_value)
}
add_rows = function(M, tree, rows){
	if (is.null(tree$node)) return(list(rows = c(tree$rows, rows)))
	right = right_side(M, rows, tree$node)
	tree$left = add_rows(M, tree$left, rows[!right])
	tree$right = add_rows(M, tree$right, rows[right])
	tree
}
tree_by_hand = function(M, tab, rows, enough){
	grow = function(id, rows){
		node = tab[match(id, tab$id), ]
		if (node$is_leaf) return(list(rows = rows))
		right = right_side(M, rows, node)
		tree = list(node = node, left = grow(node$left, rows[!right]), right = grow(node$right, rows[right]))
		few = function(daughter) is.null(daughter$node) && !enough(daughter$rows)
		if (few(tree$left)) add_rows(M, tree$right, tree$left$rows) else if (few(tree$right)) add_rows(M, tree$left, tree$right$rows) else tree
	}
	grow(tab$id[1], rows)
}
#the rows in the leaf of each observation
leaves_by_hand = function(M, tree){
	result = vector("list", nrow(M))
	go = function(tree, at){
		if (length(at) == 0) return()
		if (is.null(tree$node)){
			result[at] <<- list(tree$rows)
			return()
		}
		right = right_side(M, at, tree$node)
		go(tree$left, at[!right])
		go(tree$right, at[right])
	}
	go(tree, seq_len(nrow(M)))
	result
}
#a list for each tree with the rows in the leaf of each observation. The ordinary trees must get the same random numbers, so for classes their leaves draw none
by_hand = function(mod, X, y, least = 1, ...){
	halves = halves_of(mod)
	ordinary = fit(X, y, bootstrap_indices = halves$splits, other_indices = halves$estimates, min_leaf_size = least, num_trees = mod$num_trees,
		node_assign_script = if (is.factor(y)) js("function assignYhatToNode(node) { return 1; }"), ...)
	M = mod$model_matrix_training_data
	w = if (is.null(mod$weights)) rep(1, nrow(M)) else mod$weights
	lapply(1 : mod$num_trees, function(t) leaves_by_hand(M, tree_by_hand(M, tree_table(ordinary, t), halves$estimates[[t]], function(rows) length(rows) >= least && any(w[rows] > 0))))
}
#The same with the splits of the honest trees themselves, for responses that are often equal: ordinary trees do not split nodes without a gain
by_own_splits = function(mod){
	M = mod$model_matrix_training_data
	halves = halves_of(mod)
	lapply(1 : mod$num_trees, function(t) leaves_by_hand(M, tree_by_hand(M, tree_table(mod, t), halves$estimates[[t]], function(rows) TRUE)))
}
#n x trees: f of the rows in the leaves
in_leaves = function(leaves, f) sapply(leaves, function(of_tree) vapply(of_tree, f, numeric(1)))

test_that("honest forests are those of a direct calculation", {
	w = rep(c(0, 1, 2.5), n / 3)
	mean_of = function(rows) mean(y_reg[rows])
	for (X in list(X_reg, X_miss)){
		mod = honest(X, y_reg)
		trees = in_leaves(by_hand(mod, X, y_reg), mean_of)
		expect_equal(YARF:::cpp_forest_num_outputs(mod$forest$pointer), 1)
		expect_equal(predict(mod, X), rowMeans(trees))
		oob = sapply(1 : 20, function(t) samples_of(mod, t)$is_oob)
		expect_equal(mod$y_oob, rowSums(trees * oob) / rowSums(oob))
	}
	#leaves of at least 4 observations of both halves
	mod = honest(X_miss, y_reg, min_leaf_size = 4, no_missing_data_split_rule = "CONDITIONAL_ON_QUANTILE")
	leaves = by_hand(mod, X_miss, y_reg, 4, no_missing_data_split_rule = "CONDITIONAL_ON_QUANTILE")
	expect_equal(predict(mod, X_miss), rowMeans(in_leaves(leaves, mean_of)))
	expect_gte(min(unlist(lapply(all_trees(mod), function(tab) tab$size[tab$is_leaf]))), 4)
	#weights: a leaf whose observations all have the weight 0 is empty
	mod = honest(X_miss, y_reg, weights = w)
	expect_equal(predict(mod, X_miss), rowMeans(in_leaves(by_hand(mod, X_miss, y_reg, weights = w), function(rows) weighted.mean(y_reg[rows], w[rows]))))
	#other ways to split. With absolute errors, leaves are medians
	for (rule in c("absolute", "rank", "extratrees")){
		mod = honest(X_miss, y_reg, split_rule = rule)
		#absolute errors and ranks are often not lowered by any split, and only honest trees are split then
		leaves = if (rule == "extratrees") by_hand(mod, X_miss, y_reg, split_rule = rule) else by_own_splits(mod)
		expect_equal(predict(mod, X_miss), rowMeans(in_leaves(leaves, if (rule == "absolute") function(rows) median(y_reg[rows]) else mean_of)))
	}
	mod = honest(X_miss, y_count, split_rule = "poisson", max_leaves = 6)
	expect_equal(predict(mod, X_miss), rowMeans(in_leaves(by_hand(mod, X_miss, y_count, split_rule = "poisson", max_leaves = 6), function(rows) mean(y_count[rows]))))
})

test_that("class probabilities of honest forests are the shares in the estimating half", {
	w = rep(c(0.5, 1, 2.5), n / 3)
	#gini and entropy; class weights choose splits but do not count in probabilities
	for (arguments in list(list(), list(split_rule = "entropy"), list(weights = w), list(strata = rep(1 : 3, n / 3)))){
		mod = do.call(honest, c(list(X_miss, y_cls, mtry = 3), arguments))
		leaves = by_own_splits(mod)
		of = if (is.null(arguments$weights)) rep(1, n) else w
		for (class in levels(y_cls))
			expect_equal(predict(mod, X_miss, type = "prob")[, class], rowMeans(in_leaves(leaves, function(rows) sum(of[rows] * (y_cls[rows] == class)) / sum(of[rows]))), ignore_attr = TRUE)
	}
	#the votes are for a most frequent class of the estimating half
	mod = honest(X_reg, y_cls)
	for_nodes(mod, leaves = TRUE, function(node, rows, t){
		shares = table(y_cls[rows])
		expect_equal(unname(shares[node$y_pred]), max(shares))
	})
})

test_that("nodes whose choosing observations have equal responses are split until nodesize, but not in ordinary trees", {
	set.seed(6)
	features = data.frame(u = runif(200), v = runif(200), g = factor(sample(letters[1 : 5], 200, TRUE)))
	twice = rbind(features, features) #the first half chooses, the second one estimates
	halves = list(bootstrap_indices = rep(list(1 : 200), 5), other_indices = rep(list(201 : 400), 5))
	of_second = runif(200) < features$u
	for (y in list(factor(c(rep("no", 200), ifelse(of_second, "yes", "no"))), c(rep(0, 200), of_second))){
		type = if (is.factor(y)) "prob" else "response"
		last = function(P) if (is.matrix(P)) P[, 2] else P
		for (arguments in list(list(), list(split_rule = "extratrees"), list(factors = "ordered"), list(weights = rep(1 : 2, 200)), list(max_depth = 5), list(split_rule = if (is.factor(y)) "entropy" else "poisson"))){
			make = function(...) do.call(fit, c(list(twice, y, num_trees = 5, nodesize = 15, mtry = "all"), halves, arguments, list(...)))
			mod = make(honest = TRUE)
			w = if (is.null(arguments$weights)) rep(1, 400) else arguments$weights
			P = 0
			for (t in 1 : 5){
				tab = tree_table(mod, t)
				#each choosing observation has a copy that estimates, so sizes are the same in both halves
				expect_true(all(tab$size[tab$is_leaf] < 15 | tab$depth[tab$is_leaf] == max(0, arguments$max_depth)))
				expect_true(all(tab$size[!tab$is_leaf] >= 15))
				value = numeric(200)
				for (id in tab$id[tab$is_leaf]){
					rows = node_rows(mod, t, id)
					expect_gt(min(rows), 200)
					value[rows - 200] = weighted.mean(of_second[rows - 200], w[rows])
				}
				P = P + value / 5
			}
			expect_equal(last(predict(mod, features, type = type)), P, ignore_attr = TRUE)
			if (is.null(arguments$max_depth)) expect_gt(cor(P, features$u), 0.7) #the tree depends on u only by the estimating half
			expect_true(all(vapply(all_trees(make()), nrow, 0) == 1))
			expect_identical(with_cores(3, last(predict(make(honest = TRUE), features, type = type))), last(predict(mod, features, type = type)))
		}
		#splits that did not look at the responses have no impurity importance, and those out of bag need trees with other samples
		expect_equal(YARF_importance(fit(twice, y, num_trees = 5, honest = TRUE, bootstrap_indices = halves$bootstrap_indices, other_indices = halves$other_indices), type = "impurity")$table$importance, c(0, 0, 0))
	}
	#a cost of your own decides itself whether there is a gain
	cost = js("function nodeCost(node) { const y = node.node_ys(); let m = 0, s = 0; for (const v of y) m += v / y.length; for (const v of y) s += (v - m) * (v - m); return s; }")
	expect_true(all(vapply(all_trees(fit(twice, c(rep(0, 200), of_second), num_trees = 5, honest = TRUE, bootstrap_indices = halves$bootstrap_indices, other_indices = halves$other_indices, cost_single_node_calc_script = cost)), nrow, 0) == 1))
})

test_that("honest forests are monotone also where the estimating half contradicts the splits", {
	set.seed(3)
	X = data.frame(a = runif(300), b = runif(300), c = runif(300))
	moved = transform(X, a = a + 0.2, b = b - 0.2)
	for (seed in 1 : 5) for (y in list(rnorm(300), factor(rbinom(300, 1, 0.5)))){ #nothing but noise
		mod = honest(X, y, monotone = c(a = 1, b = -1), mtry = 3, nodesize = 5, seed = seed)
		of = function(new) if (is.factor(y)) predict(mod, new, type = "prob")[, 2] else predict(mod, new)
		expect_gte(min(of(moved) - of(X)), -1e-12)
	}
})

test_that("a boosted step, an offset and mixed effects work with honest trees and responses that are often equal", {
	y = round(y_reg / 3) #few values
	models = list(
		quiet(YARF_boost_once(X_reg, y, honest = TRUE, num_trees = 20, seed = 1, verbose = FALSE)),
		quiet(YARF_offset(X_reg, y, honest = TRUE, num_trees = 20, seed = 1, verbose = FALSE)),
		quiet(suppressWarnings(YARF_mixed(X_reg, y, clusters = rep(1 : 30, 5), honest = TRUE, num_trees = 20, max_iterations = 3, min_iterations = 2, seed = 1, verbose = FALSE)))
	)
	for (mod in models[1 : 2]) expect_true(all(is.finite(predict(mod, X_reg))))
	expect_true(all(is.finite(predict(models[[3]], X_reg, clusters = rep(1 : 30, 5)))))
})

#---- samples ----

test_that("the sample of an honest tree is drawn without replacement and divided into halves", {
	mod = honest(X_reg, y_reg)
	halves = halves_of(mod)
	for (t in 1 : 20){
		s = halves$splits[[t]]
		e = halves$estimates[[t]]
		expect_length(e, 37) #floor(75 / 2)
		expect_length(s, 38)
		expect_length(unique(c(s, e)), 75)
		expect_setequal(c(s, e), mod$bootstrap_indices[[t]])
	}
	expect_gt(length(unique(lapply(halves$splits, sort))), 19)
	expect_null(mod$other_indices)
	expect_false(mod$replace)
	expect_length(halves_of(honest(X_reg, y_reg, sample_fraction = 1))$estimates[[1]], 75)
	expect_length(halves_of(honest(X_reg, y_reg, n_max_per_tree = 21))$splits[[1]], 11)
	#each observation is about as often in either half
	many = halves_of(honest(X_reg, y_reg, num_trees = 400))
	for (half in many) expect_lt(max(abs(tabulate(unlist(half), n) / 400 - 0.25)), 0.1)
	#the halves follow from the sample and the seed of the tree, so the forest is the same if the samples are given
	expect_identical(predict(honest(X_reg, y_reg, bootstrap_indices = mod$bootstrap_indices), X_reg), predict(mod, X_reg))
	#or both halves
	given = honest(X_reg, y_reg, bootstrap_indices = halves$splits, other_indices = halves$estimates)
	expect_identical(predict(given, X_reg), predict(mod, X_reg))
	expect_identical(given$y_oob, mod$y_oob)
	#ordinary forests are as they were
	expect_identical(all_trees(fit(X_reg, y_reg, honest = FALSE)), all_trees(fit(X_reg, y_reg)))
})

test_that("an observation in either half is not out of bag, and all others are", {
	check = function(mod, used = function(rows) 1 : n %in% rows){
		halves = halves_of(mod)
		all = YARF_all_oob_results_matrix(mod)
		single = sapply(1 : mod$num_trees, function(t) samples_of(mod, t)$is_oob)
		for (t in 1 : mod$num_trees){
			in_tree = used(c(halves$splits[[t]], halves$estimates[[t]]))
			expect_identical(single[, t], !in_tree)
		}
		expect_identical(unname(!is.na(all)), unname(single))
	}
	check(honest(X_miss, y_reg))
	check(honest(X_miss, y_cls))
	expect_equal(mean(is.na(YARF_all_oob_results_matrix(honest(X_reg, y_reg)))), 0.5)
	id = rep(1 : 50, 3)
	check(honest(X_miss, y_reg, clusters = id), function(rows) id %in% id[rows])
	#also without honest = TRUE
	check(fit(X_reg, y_reg, bootstrap_indices = same_rows(20), other_indices = same_rows(20)))
	#The test that matters: with responses that nothing explains, the out-of-bag error must not be below their variance, but the error of the observations in either half is
	set.seed(5)
	noise = rnorm(n)
	mod = honest(X_reg, noise, num_trees = 300)
	expect_gt(mod$rmse_oob^2, mean((noise - mean(noise))^2))
	expect_lt(mean((predict(mod, X_reg) - noise)^2), 0.9 * mod$rmse_oob^2)
})

test_that("clusters are on one side, and strata on both", {
	id = rep(1 : 50, 3)
	mod = honest(X_reg, y_reg, clusters = id, sample_fraction = 0.6)
	halves = halves_of(mod)
	for (t in 1 : 20){
		expect_length(intersect(id[halves$splits[[t]]], id[halves$estimates[[t]]]), 0)
		expect_length(unique(id[halves$estimates[[t]]]), 15)
	}
	#given samples that divide clusters are no clusters on one side
	expect_error(honest(X_reg, y_reg, clusters = id, bootstrap_indices = same_rows(20)), NA)
	expect_error(honest(X_reg, y_reg, clusters = id, bootstrap_indices = rep(list(1 : 60), 20), other_indices = rep(list(61 : 150), 20)), "cluster in common")
	#a rare class is in both halves
	rare = factor(rep(c("no", "yes"), c(142, 8)))
	mod = honest(X_reg, rare, sample_sizes = c(no = 11, yes = 4), num_trees = 100)
	halves = halves_of(mod)
	for (half in halves) expect_true(all(vapply(half, function(rows) sum(rows > 142), 0) == 2))
	expect_setequal(vapply(halves$estimates, function(rows) sum(rows <= 142), 0), 5 : 6) #a coin decides about the last one
	balanced = halves_of(honest(X_reg, rare, sample_sizes = "balanced"))
	expect_length(balanced$splits[[1]], 4) #half of 8 for each class, without replacement
	#one observation of each class cannot be in both halves, but no half is empty
	expect_true(all(lengths(unlist(halves_of(honest(X_reg, rare, sample_sizes = c(1, 1), num_trees = 50)), recursive = FALSE)) == 1))
})

test_that("the forest does not depend on the threads, on when trees are added or on copies", {
	id = rep(1 : 50, 3)
	for (arguments in list(list(X_miss, y_reg), list(X_miss, y_cls, sample_sizes = "balanced"), list(X_miss, y_reg, clusters = id, min_leaf_size = 3, weights = rep(0 : 2, 50)))){
		type = if (is.factor(arguments[[2]])) "prob" else "response"
		make = function(...) do.call(honest, c(arguments, list(...)))
		mod = make()
		expect_true(mod$honest)
		same = function(other){
			expect_identical(predict(other, X_miss, type = type), predict(mod, X_miss, type = type))
			expect_identical(other$y_oob, mod$y_oob)
			expect_true(other$honest)
		}
		same(with_cores(4, make()))
		same(quiet(yarf_duplicate(mod)))
		same(quiet(YARF_add_trees(make(num_trees = 8), 12)))
		same(round_trip(mod))
		same(quiet(yarf_duplicate(round_trip(mod))))
		same(quiet(YARF_add_trees(round_trip(make(num_trees = 8)), 12)))
		saved = tempfile()
		quiet(YARF_serialize(mod))
		saveRDS(mod, saved)
		same(readRDS(saved))
		merged = quiet(YARF_merge(mod, make(seed = 2)))
		expect_equal(merged$num_trees, 40)
		if (type == "response") expect_equal(predict(merged, X_miss), (predict(mod, X_miss) + predict(make(seed = 2), X_miss)) / 2)
		expect_identical(halves_of(round_trip(mod)), halves_of(mod))
	}
	expect_error(YARF_merge(honest(X_reg, y_reg), fit(X_reg, y_reg, replace = FALSE, sample_fraction = 0.5, seed = 2)), "honest")
	halves = halves_of(honest(X_reg, y_reg))
	given = honest(X_reg, y_reg, bootstrap_indices = halves$splits, other_indices = halves$estimates)
	few = honest(X_reg, y_reg, bootstrap_indices = halves$splits[1 : 8], other_indices = halves$estimates[1 : 8], num_trees = 8)
	expect_identical(predict(quiet(YARF_add_trees(few, 12, halves$splits[9 : 20], halves$estimates[9 : 20])), X_reg), predict(given, X_reg))
	expect_identical(predict(quiet(yarf_duplicate(given)), X_reg), predict(given, X_reg))
	expect_identical(predict(round_trip(given), X_reg), predict(given, X_reg))
	#in the background, with a limit of time and until it converges
	slow = honest(X_reg, y_reg, wait = FALSE)
	quiet(YARF_wait(slow))
	expect_identical(predict(slow, X_reg), predict(given, X_reg))
	expect_gte(quiet(YARF(X_reg, y_reg, honest = TRUE, max_seconds = 0.2, num_trees = 5000, verbose = FALSE))$num_trees_completed, 1)
	until = quiet(YARF_wait(YARF(X_reg, y_reg, honest = TRUE, fit_until_convergence = TRUE, tolerance = 0.05, seed = 1, verbose = FALSE)))
	expect_true(all(is.finite(predict(until, X_reg))))
	expect_output(print(given), "Honest trees")
	expect_false(any(grepl("Honest", capture.output(print(fit(X_reg, y_reg))))))
	#a file of an ordinary model has nothing new
	expect_false(round_trip(fit(X_reg, y_reg))$honest)
})

#---- what reads the leaves ----

test_that("nodes, quantiles, proximities, SHAP values and importances use the estimating half", {
	w = rep(c(0, 1, 2.5), n / 3)
	mod = honest(X_miss, y_reg)
	leaves = by_hand(mod, X_miss, y_reg)
	halves = halves_of(mod)
	for_nodes(mod, function(node, rows, t){
		expect_true(all(rows %in% halves$estimates[[t]]))
		expect_equal(node$cost, sse(y_reg[rows]))
		expect_length(rows, node$size)
	})
	expect_true(all(vapply(all_trees(mod), function(tab) tab$size[1], 0) == 37))
	#forest weights
	W = matrix(0, n, n)
	for (of_tree in leaves) for (i in 1 : n) W[i, ] = W[i, ] + tabulate(of_tree[[i]], n) / length(of_tree[[i]]) / 20
	expect_equal(predict(mod, X_miss), drop(W %*% y_reg))
	quantiles = predict(mod, X_miss, type = "quantiles", quantiles = c(0.1, 0.5))
	expect_equal(unname(quantiles[, 2]), vapply(1 : n, function(i) min(y_reg[vapply(y_reg, function(q) sum(W[i, y_reg <= q]) >= 0.5 - 1e-12, NA) & W[i, ] > 0]), 0))
	#those of type = "gap" give the out-of-bag prediction
	G = YARF_proximity(mod, type = "gap")
	seen = rowSums(is.na(G)) == 0
	expect_equal(drop(unclass(G)[seen, ] %*% y_reg), mod$y_oob[seen], ignore_attr = TRUE)
	#SHAP values add up, with the means of the estimating half as the baseline
	shap = predict(mod, X_miss[1 : 20, ], type = "shap")
	expect_equal(attr(shap, "baseline"), mean(vapply(halves$estimates, function(rows) mean(y_reg[rows]), 0)))
	expect_equal(attr(shap, "baseline") + rowSums(shap), predict(mod, X_miss[1 : 20, ]), ignore_attr = TRUE)
	#the mean decrease in impurity, from the nodes, whose costs are those above
	decreases = c(a = 0, b = 0, c = 0)
	for (tab in all_trees(mod)) for (r in which(!tab$is_leaf)){
		of_daughters = sum(tab$cost[match(c(tab$left[r], tab$right[r]), tab$id)])
		decreases[tab$split_attribute[r]] = decreases[tab$split_attribute[r]] + (tab$cost[r] - of_daughters) / tab$size[1] / 20
	}
	table = YARF_importance(mod, type = "impurity")$table
	expect_equal(stats::setNames(table$importance, table$name)[names(decreases)], decreases)
	#all types, also with weights, classes, clusters and standard errors
	for (other in list(mod, honest(X_miss, y_cls, weights = w), honest(X_miss, y_reg, clusters = rep(1 : 50, 3)), honest(X_split, y_cls, factors = "ordered"))){
		for (type in YARF:::cpp_importance_types()){
			result = YARF_importance(other, type = type, num_subsamples = 3)
			expect_true(all(is.finite(result$table$importance)) && all(is.finite(result$table$standard_error)), info = type)
			expect_true("a" %in% head(result$table$name, 2), info = type)
			expect_identical(with_cores(3, YARF_importance(other, type = type, num_subsamples = 3)), result)
		}
	}
	#MDI+ does not let the observations that chose the splits into the regressions: their responses change nothing
	one = halves$splits[[1]]
	tree = function(y) honest(X_reg, y, num_trees = 1, bootstrap_indices = halves$splits[1], other_indices = halves$estimates[1], max_leaves = 2, mtry = 3)
	other_y = y_reg
	other_y[one] = 2 * y_reg[one] #the same split
	expect_identical(tree_table(tree(other_y))$split_value, tree_table(tree(y_reg))$split_value)
	expect_identical(YARF_importance(tree(other_y), type = "mdi_plus")$table, YARF_importance(tree(y_reg), type = "mdi_plus")$table)
	expect_equal(rowSums(predict(mod, X_miss[1 : 5, ], type = "mdi_plus")) + attr(predict(mod, X_miss[1 : 5, ], type = "mdi_plus"), "baseline"), 
		rowSums(predict(quiet(yarf_duplicate(mod)), X_miss[1 : 5, ], type = "mdi_plus")) + attr(predict(mod, X_miss[1 : 5, ], type = "mdi_plus"), "baseline"))
})

test_that("nothing in an honest tree but its splits comes from the responses of the splitting half", {
	#Responses of the splitting half that are 10 times as large and moved choose the same splits, and if only they are changed, the predictions stay the same
	halves = halves_of(honest(X_miss, y_reg, num_trees = 1))
	one = function(y, ...) fit(X_miss, y, num_trees = 1, bootstrap_indices = halves$splits, other_indices = halves$estimates, ...)
	y = y_reg
	y[halves$splits[[1]]] = 16 * y[halves$splits[[1]]]
	everything = function(mod) list(predict(mod, X_miss), tree_table(mod)[-1, ], tree_table(mod)$y_pred, predict(mod, X_miss, type = "quantiles"), predict(mod, X_miss, type = "shap"), 
		YARF_importance(mod, type = "impurity")$table, unclass(YARF_proximity(mod, type = "leaf")))
	expect_identical(everything(one(y, honest = TRUE)), everything(one(y_reg, honest = TRUE)))
	expect_false(identical(predict(one(y), X_miss), predict(one(y_reg), X_miss)))
})

test_that("standard errors count an observation in either half", {
	mod = honest(X_reg, y_reg, num_trees = 400)
	halves = halves_of(mod)
	N = mapply(function(s, e) tabulate(c(s, e), n), halves$splits, halves$estimates)
	trees = YARF_predict_all_trees(mod, X_reg[1 : 6, ])
	#Efron's infinitesimal jackknife for samples without replacement, equation 13 of Wager and Athey (2018), less its bias with a finite number of trees (Wager, Hastie and Efron, 2014)
	M = (N - 0.5) / (1 - 0.5)
	direct = apply(trees, 1, function(of_row) sum((M %*% (of_row - mean(of_row)) / 400)^2) - sum(rowMeans(M^2) - rowMeans(M)^2) * mean((of_row - mean(of_row))^2) / 400)
	result = suppressWarnings(predict(mod, X_reg[1 : 6, ], se = TRUE, se_calibrate = FALSE))
	expect_equal(unname(result$se.fit), unname(ifelse(direct < 0, NA, sqrt(pmax(0, direct)))))
	expect_false(all(is.na(result$se.fit)))
	#with clusters and probabilities too
	expect_error(suppressWarnings(predict(honest(X_reg, y_cls, clusters = rep(1 : 75, 2), num_trees = 200), X_reg[1 : 3, ], type = "prob", se = TRUE)), NA)
	#given halves with an observation that comes twice are no samples without replacement
	twice = lapply(halves$splits, function(rows) c(rows, rows[1]))
	expect_error(predict(honest(X_reg, y_reg, num_trees = 200, bootstrap_indices = twice, other_indices = halves$estimates), X_reg[1 : 3, ], se = TRUE), "twice")
})

test_that("intervals, sets, calibration, thresholds, shrinkage, trimming, monotone features and the rest work", {
	mod = honest(X_miss, y_reg, num_trees = 60)
	errors = y_reg - mod$y_oob
	band = predict(mod, X_miss[1 : 5, ], interval = "oob", level = 0.9)
	expect_true(all(band[, "lwr"] - band[, "fit"] >= min(errors) - 1e-9 & band[, "upr"] - band[, "fit"] <= max(errors) + 1e-9))
	band = predict(mod, X_miss[1 : 5, ], interval = "conformal", level = 0.9)
	expect_true(all(band[, "lwr"] < band[, "fit"] & band[, "fit"] < band[, "upr"]))
	two = factor(y_reg > 1)
	classes = honest(X_miss, two, num_trees = 60)
	expect_true(is.logical(predict(classes, X_miss[1 : 5, ], interval = "conformal", level = 0.9)))
	calibrated = YARF_calibrate(classes)
	expect_equal(rowSums(predict(calibrated, X_miss, type = "prob")), rep(1, n), ignore_attr = TRUE)
	expect_s3_class(predict(YARF_threshold(classes), X_miss), "factor")
	expect_error(YARF_threshold(honest(X_miss, two, bootstrap_indices = same_rows(20))), "given")
	#shrinking: from the means of the estimating half
	shrunk = YARF_shrink(honest(X_miss, y_reg), 7)
	tab = tree_table(shrunk)
	root = node_rows(shrunk, 1, tab$id[1])
	leaf = which(tab$is_leaf)[1]
	expected = mean(y_reg[root])
	path = leaf
	while (tab$id[path[1]] != tab$id[1]) path = c(match(tab$parent[path[1]], tab$id), path)
	means = vapply(path, function(r) mean(y_reg[node_rows(shrunk, 1, tab$id[r])]), 0)
	expect_equal(tab$y_pred[leaf], means[1] + sum(diff(means) / (1 + 7 / tab$size[head(path, -1)])))
	expect_equal(predict(quiet(yarf_duplicate(shrunk)), X_miss), predict(shrunk, X_miss))
	expect_equal(predict(YARF_shrink(shrunk, 0), X_miss), predict(honest(X_miss, y_reg), X_miss))
	expect_error(YARF_shrink(honest(X_miss, y_reg)), NA)
	trimmed = prune_YARF_model(honest(X_miss, y_reg), prune = "alpha", alpha = 1)
	for_nodes(trimmed, leaves = TRUE, function(node, rows, t) expect_equal(node$y_pred, mean(y_reg[rows])))
	by_hand = honest(X_miss, y_reg)
	prune_YARF_model(by_hand, js("function pruneIf(node) { return node.depth >= 3; }"))
	for_nodes(by_hand, leaves = TRUE, function(node, rows, t) expect_equal(node$y_pred, mean(y_reg[rows])))
	#monotone: the bounds are those of the estimating half
	for (y in list(-y_reg, two)){
		for (sign in c(-1, 1)){
			mod = honest(X_reg, y, monotone = c(a = sign), num_trees = 30)
			grid = X_reg[rep(1 : 20, each = 15), ]
			grid$a = rep(seq(-2, 2, length.out = 15), 20)
			values = matrix(if (is.factor(y)) predict(mod, grid, type = "prob")[, 2] else predict(mod, grid), 15)
			expect_gte(min(sign * diff(values)), -1e-12)
		}
	}
	expect_error(plot(YARF_importance(honest(X_reg, y_reg))), NA)
	tuned = quiet(YARF_tune(X_reg, y_reg, tune = c("mtry", "nodesize"), mtry = 1 : 2, nodesize = c(3, 8), num_trees = 40, seed = 1, verbose = FALSE, honest = TRUE))
	expect_identical(predict(tuned$model, X_reg), predict(honest(X_reg, y_reg, mtry = tuned$best$mtry, nodesize = tuned$best$nodesize, num_trees = 40), X_reg))
	expect_error(YARF_tune(X_reg, y_reg, tune = "sample_fraction", honest = TRUE), "honest = TRUE")
	expect_s3_class(YARFBAG(X_reg, y_reg, honest = TRUE, num_trees = 5, seed = 1, verbose = FALSE), "YARF")
	tree = quiet(YARFCART(X_reg, y_reg, honest = TRUE, seed = 1, verbose = FALSE))
	expect_equal(tree_table(tree)$size[1], 75)
	expect_true(all(is.finite(predict(honest(X_split, y_reg, factors = "ordered"), X_split))))
	#tests that draw other samples, and forests that are fitted again
	for (method in c("refit", "exchange", "negative")){
		test = suppressWarnings(quiet(do.call(cov_importance_test, c(list(honest(X_reg, y_reg, num_trees = 40), if (method != "negative") "a", method = method, seed = 1), if (method == "refit") list(num_permutation_samples = 5, plot = FALSE)))))
		expect_true(all(is.finite(if (method == "negative") test$table$pval else test$pval)), info = method)
	}
	expect_error(quiet(YARF_select(honest(X_reg, y_reg, num_trees = 40))), NA)
	roc = quiet(YARFROC(X_reg, two, honest = TRUE, num_trees = 20, seed = 1, plot = FALSE, verbose = FALSE))
	expect_true(nrow(roc) > 2)
})

test_that("honest trees work with all else", {
	expect_works_together(y_reg, list(honest = TRUE))
	expect_works_together(y_cls, list(honest = TRUE))
	expect_works_together(y_reg, list(honest = TRUE, split_rule = "rank"), trims = FALSE)
})

#---- custom functions ----

estimates_in_leaves = function(mod){
	halves = halves_of(mod)
	for_nodes(mod, leaves = TRUE, function(node, rows, t){
		expect_true(all(rows %in% halves$estimates[[t]]))
		expect_equal(node$y_pred, max(y_reg[rows]))
	})
}

test_that("custom functions for leaves are honest, whether they were written for ordinary trees or for other indices", {
	own = honest(X_miss, y_reg, node_assign_script = js("function assignYhatToNode(node) { return Math.max(...node.node_ys()); }"))
	estimates_in_leaves(own)
	other = honest(X_miss, y_reg, node_assign_script = js("function assignYhatToNode(node) { return Math.max(...node.other_ys()); }"))
	expect_identical(all_trees(other), all_trees(own))
	#the prediction can also be set by the cost, as the help of cost_single_node_calc_script says
	cost = "function nodeCost(node) { const y = node.node_ys(); node.y_pred = Math.max(...y); let m = 0, s = 0; for (const v of y) m += v / y.length; for (const v of y) s += (v - m) * (v - m); return s; }"
	by_cost = honest(X_miss, y_reg, cost_single_node_calc_script = js(cost), node_assign_script = js("function assignYhatToNode(node) { return node.y_pred; }"))
	estimates_in_leaves(by_cost)
	#leaf_predict and aggregation
	usual = predict(honest(X_miss, y_reg), X_miss)
	for (ys in c("node_ys", "other_ys")){
		mod = honest(X_miss, y_reg, leaf_predict_script = js(paste0("function predictAtLeaf(leaf, x) { let s = 0; const y = leaf.", ys, "(); for (const v of y) s += v; return s / y.length; }")))
		expect_equal(predict(mod, X_miss), usual)
	}
	for (weights in c("weights", "other_weights")){
		script = js(paste0("function aggregateYhatsIntoOneYhat(y_hats, query, yarf) { const w = query.", weights, "(); let s = 0; for (let i = 0; i < w.length; i++) s += w[i] * yarf.data.y[i]; return s; }"))
		mod = honest(X_miss, y_reg, aggregation_script = script)
		expect_equal(predict(mod, X_miss), usual)
		expect_equal(round_trip(mod, custom_functions = TRUE)$y_oob, mod$y_oob)
		later = honest(X_miss, y_reg) #whose nodes were dropped
		YARF_set_aggregation_method(later, script)
		expect_equal(predict(later, X_miss), usual)
	}
	several = honest(X_miss, y_reg, node_assign_script = js("function assignYhatToNode(node) { return [node.y_mean(), node.otherSize()]; }"))
	expect_equal(unname(predict(several, X_miss)[, 1]), usual)
})

test_that("custom functions for the splits see both halves apart", {
	#every node: what it has of both halves when it is split
	remember = js("function chooseSplit(node, c) { 
		let best = -1, cost = node.cost(); 
		for (let k = 0; k < c.size(); k++) if (c.get(k).cost < cost && c.left_other_indices(k).length >= 5 && c.right_other_indices(k).length >= 5) { best = k; cost = c.get(k).cost; } 
		if (node.depth == 1) { node.set_other_info('splits', node.indices()); node.set_other_info('estimates', node.other_node_indices()); }
		return best; }")
	mod = honest(X_miss, y_reg, choose_split_script = remember)
	for (tab in all_trees(mod)) expect_gte(min(tab$size), 5) #so no leaf had to be removed
	for_nodes(mod, function(node, rows, t) expect_equal(node$cost, sse(y_reg[rows]))) #afterwards
	#stopping, split values, directions and priorities
	halves = halves_of(mod)
	stops = honest(X_miss, y_reg, make_node_to_leaf_script = js("function makeNodeIntoLeaf(node) { return node.nodeSize() < 12 || node.otherSize() < 12; }"))
	expect_lt(mean(lengths(lapply(all_trees(stops), `[[`, "id"))), 12)
	for (arguments in list(
		list(split_vals_script = js("function tryVals(node, j) { return j < 2 ? [0, 0.5] : [2]; }")),
		list(missing_direction_script = js("function missingDirection(node, j, split_value) { return 1; }")),
		list(split_priority_script = js("function splitPriority(node, split) { return node.nodeSize(); }"), max_leaves = 4),
		list(mtry_script = js("function tryVars(node) { return [0, 2]; }")),
		list(after_node_birth_function_script = js("function nodeAfterNodeBirth(node) { node.set_other_info('size', [node.nodeSize(), node.otherSize()]); }")),
		list(cost_both_children_calc_script = js("function totalChildrenCost(left, right) { return left.cost() + right.cost(); }")),
		list(split_candidates_script = js("function trySplits(node) { return [{features: [0, 1], values: [node.rng().rand()]}, {features: [2], values: [2]}]; }"),
			split_direction_script = js("function goesRight(x, split) { return x[split.features[0]] > split.values[0]; }")),
		list(oob_cost_calculation_script = js("function oobCost(y_hat, y) { return Math.abs(y_hat - y); }")),
		list(prepare_tree_script = js("function prepareTree(tree, yarf) { if (tree.tree_num > 0) tree.weights = tree.data.y.map((v, i) => 1 + i % 2); }")))){
		mod = do.call(honest, c(list(X_reg, y_reg), arguments))
		w = rep(1, n)
		halves = halves_of(mod)
		for_nodes(mod, leaves = TRUE, trees = 1 : 5, function(node, rows, t){
			if (t > 1 && !is.null(arguments$prepare_tree_script)) w = 1 + (seq_len(n) - 1) %% 2
			expect_equal(node$y_pred, weighted.mean(y_reg[rows], w[rows]))
			expect_true(all(rows %in% halves$estimates[[t]]))
		})
		expect_identical(predict(round_trip(mod, custom_functions = TRUE), X_reg), predict(mod, X_reg))
	}
	#the hook can change the halves, but they must stay apart
	expect_error(honest(X_reg, y_reg, prepare_tree_script = js("function prepareTree(tree, yarf) { tree.other_indices = tree.bootstrap_indices; }")), "in common")
	expect_error(honest(X_reg, y_reg, prepare_tree_script = js("function prepareTree(tree, yarf) { tree.other_indices = []; }")), "cannot be honest")
	chosen = honest(X_reg, y_reg, prepare_tree_script = js("function prepareTree(tree, yarf) { tree.bootstrap_indices = [0, 1, 2, 3, 4, 5, 6, 7]; tree.other_indices = [20, 21, 22]; }"))
	expect_equal(predict(chosen, X_reg[1, ]) >= min(y_reg[21 : 23]) && predict(chosen, X_reg[1, ]) <= max(y_reg[21 : 23]), TRUE)
})

test_that("compiled custom functions work as those in JavaScript", {
	skip_if_no_compiler()
	usual = predict(honest(X_miss, y_reg), X_miss)
	#as in test-hooks-honest.R, and as in forests of one's own that are not honest = TRUE
	old = honest(X_miss, y_reg, node_assign_script = "double assignYhatToNode(Node& node) { return node.otherSize() == 0 ? node.y_mean() : node.other_ys().mean(); }")
	expect_equal(predict(old, X_miss), usual)
	expect_equal(predict(honest(X_miss, y_reg, cost_single_node_calc_script = sse_cost, node_assign_script = "double assignYhatToNode(Node& node) { return node.y_mean(); }"), X_miss), usual)
	weights = "double aggregateYhatsIntoOneYhat(MatrixXd& y_hats, const Query& query, Forest& yarf) { return (query.weights() - query.other_weights()).norm() < 1e-12 ? query.other_weights().dot(yarf.data.y) : NAN; }"
	expect_equal(predict(honest(X_miss, y_reg, aggregation_script = weights), X_miss), usual)
})

#---- errors ----

test_that("what cannot be honest is an error", {
	expect_error(honest(X_reg, y_reg, replace = TRUE), "without replacement")
	expect_error(honest(X_reg, y_reg, poisson_bootstrap = TRUE), "without replacement")
	expect_error(fit(X_reg, y_reg, honest = NA), "honest")
	expect_error(honest(X_reg, y_reg, other_indices = same_rows(20)), "bootstrap_indices")
	expect_error(honest(X_reg, y_reg, bootstrap_indices = same_rows(20), other_indices = same_rows(20)), "in common")
	expect_error(honest(X_reg, y_reg, bootstrap_indices = same_rows(20), other_indices = rep(list(integer()), 20)), "some for each tree")
	expect_error(honest(X_reg, y_reg, bootstrap_indices = rep(list(c(1L, 1L)), 20)), "at least two")
	expect_error(honest(X_reg, y_reg, n_max_per_tree = 1), "at least two")
	expect_error(honest(X_reg, y_reg, feature_penalty = 0.5), "feature_penalty")
	expect_error(honest(X_reg, y_reg, weights = c(1, rep(0, n - 1))), "positive weight")
	expect_error(YARF_rules(honest(X_reg, y_reg)), "honest")
	expect_error(honest(X_reg, y_reg, sample_fraction = 1.2), "at most 1")
	#copies of an observation are on one side
	expect_length(intersect(unlist(halves_of(honest(X_reg, y_reg, bootstrap_indices = rep(list(rep(1 : n, 2)), 20)))$splits[1]), 1), 1 * (1 %in% halves_of(honest(X_reg, y_reg, bootstrap_indices = rep(list(rep(1 : n, 2)), 20)))$splits[[1]]))
	twice = halves_of(honest(X_reg, y_reg, bootstrap_indices = rep(list(rep(1 : n, 2)), 20)))
	for (t in 1 : 20) expect_length(intersect(twice$splits[[t]], twice$estimates[[t]]), 0)
})
