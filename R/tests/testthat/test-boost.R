#The one-step boosted forest, against its two forests fitted by hand

set.seed(11)
n_boost = 120
X_boost = data.frame(a = round(runif(n_boost), 2), b = round(runif(n_boost), 2), f = factor(sample(c("u", "v", "w"), n_boost, TRUE)))
y_boost = round(5 * X_boost$a + 3 * (X_boost$f == "v") + round(rnorm(n_boost, sd = 0.3), 2), 2)
w_boost = rep(c(1, 2, 0.5), n_boost / 3)
new_boost = rbind(X_boost[1 : 10, ], data.frame(a = c(0, 1), b = 0.5, f = c("u", "w")))
boost = function(X = X_boost, y = y_boost, ..., num_trees = 30, seed = 1) quiet(YARF_boost_once(X, y, ..., num_trees = num_trees, seed = seed, verbose = FALSE))
samples_of = function(mod) if (is.null(mod$bootstrap_indices)) YARF:::drawn_samples(mod) else mod$bootstrap_indices
#the definition: fit both forests again with the same samples without a part of the data, of which nothing else is known
expect_left_out = function(mod, ..., second = list(...)){
	first = mod$forests$first
	expect_setequal(mod$fold, seq_len(mod$oob_folds))
	for (k in unique(mod$fold)){
		out = which(mod$fold == k)
		without = function(forest) lapply(samples_of(forest), function(rows) rows[!(rows %in% out)])
		#1e6 and not the mean: it must not matter
		again = fit(first$X, replace(first$y, out, 1e6), ..., num_trees = first$num_trees, bootstrap_indices = without(first), seed = 1, allow_missingness_in_y = TRUE, draws_by_node = first$draws_by_node)
		of_first = predict(again, first$X[out, ])
		residuals = replace(first$y - again$y_oob, out, 1e6)
		residuals[is.na(residuals)] = 1e6
		args = c(list(first$X, residuals, num_trees = mod$forests$second$num_trees, bootstrap_indices = without(mod$forests$second), seed = 2, draws_by_node = mod$forests$second$draws_by_node), second)
		expect_equal(mod$y_oob_first[out], of_first)
		expect_equal(mod$y_oob[out], of_first + predict(do.call(fit, args), first$X[out, ]))
	}
}

test_that("it is the sum of a forest and one for its out-of-bag residuals", {
	mod = boost(oob_folds = 3)
	first = fit(X_boost, y_boost, num_trees = 30)
	second = fit(X_boost, y_boost - first$y_oob, num_trees = 30, seed = 2)
	expect_identical(mod$forests$first$y_oob, first$y_oob)
	expect_identical(predict(mod, new_boost), predict(first, new_boost) + predict(second, new_boost))
	expect_left_out(mod)
	expect_lte(diff(range(table(mod$fold))), 1)
	expect_equal(mod$residuals, y_boost - mod$y_oob)
	expect_equal(mod$rmse_oob, sqrt(mean(mod$residuals^2)))
	expect_equal(mod$mae_oob, mean(abs(mod$residuals)))
	expect_equal(mod$pseudo_rsq_oob, 1 - sum(mod$residuals^2) / sum((y_boost - mean(y_boost))^2))
	expect_equal(mod$rmse_oob_first, sqrt(mean((y_boost - mod$y_oob_first)^2)))
	expect_output(print(mod), "both forests")
	expect_identical(with_cores(3, boost(oob_folds = 3))[c("y_oob", "rmse_oob")], mod[c("y_oob", "rmse_oob")])
	none = boost(calculate_oob_error = FALSE)
	expect_null(none$y_oob)
	expect_identical(predict(none, new_boost), predict(mod, new_boost))
	expect_output(print(none), "No errors were calculated")
})

test_that("settings and functions of the second forest replace those of both", {
	mod = boost(nodesize = 3, mtry = 2, second = list(nodesize = 20, mtry = NULL, num_trees = 11, seed = 5), calculate_oob_error = FALSE)
	first = fit(X_boost, y_boost, num_trees = 30, nodesize = 3, mtry = 2)
	expect_identical(predict(mod, new_boost), predict(first, new_boost) + predict(fit(X_boost, y_boost - first$y_oob, num_trees = 11, nodesize = 20, seed = 5), new_boost))
	#the same samples in both, variant I of the paper
	same = boost(second = list(seed = 1), replace = FALSE, sample_fraction = 0.3, calculate_oob_error = FALSE)
	expect_identical(samples_of(same$forests$first), samples_of(same$forests$second))
	other = boost(replace = FALSE, sample_fraction = 0.3, calculate_oob_error = FALSE)
	expect_false(identical(samples_of(other$forests$first), samples_of(other$forests$second)))
})

test_that("weights, missing values and responses, and the ways to draw samples", {
	X = X_boost
	X$a[1 : 20] = NA
	X$f[15 : 30] = NA
	expect_left_out(boost(X, weights = w_boost, oob_folds = 3), weights = w_boost)
	y = replace(y_boost, c(3, 40), NA)
	expect_error(boost(X, y, allow_missingness_in_y = TRUE), "custom functions that can take them")
	#such functions are only needed for the first forest, as the trees of the second do not have these observations
	of_known = list(node_assign_script = js("function assignYhatToNode(node) { let s = 0, num = 0; for (const v of node.node_ys()) if (!Number.isNaN(v)) { s += v; num++; } return num ? s / num : 0; }"),
		cost_single_node_calc_script = js("function nodeCost(node) { let s = 0, num = 0, sse = 0; for (const v of node.node_ys()) if (!Number.isNaN(v)) { s += v; num++; } for (const v of node.node_ys()) if (!Number.isNaN(v)) sse += (v - s / num) ** 2; return sse; }"))
	none = list(node_assign_script = NULL, cost_single_node_calc_script = NULL)
	mod = do.call(boost, c(list(X, y, weights = w_boost, allow_missingness_in_y = TRUE, oob_folds = 3, second = none), of_known))
	expect_false(any(c(3, 40) %in% unlist(mod$forests$second$bootstrap_indices)))
	do.call(expect_left_out, c(list(mod, weights = w_boost), of_known, list(second = list(weights = w_boost))))
	known = !is.na(y)
	expect_false(anyNA(mod$y_oob))
	expect_equal(mod$rmse_oob, sqrt(weighted.mean((y - mod$y_oob)[known]^2, w_boost[known])))
	expect_equal(mod$pseudo_rsq_oob, 1 - sum((w_boost * (y - mod$y_oob)^2)[known]) / sum((w_boost * (y - weighted.mean(y[known], w_boost[known]))^2)[known]))
	expect_identical(mod$num_oob_obs_missing, 0L)
	for (args in list(list(replace = FALSE, sample_fraction = 0.2), list(poisson_bootstrap = TRUE), list(strata = X_boost$f, sample_sizes = c(u = 20, v = 10, w = 5)), list(n_max_per_tree = 40),
			list(bootstrap_indices = lapply(1 : 30, function(t) (0 : 59 + 4 * t) %% n_boost + 1)))){
		expect_left_out(do.call(boost, c(args, list(oob_folds = 2))))
	}
})

test_that("clusters stay together in both forests and in the parts", {
	clusters = rep(1 : 20, each = 6)[order(rep(1 : 6, 20))]
	mod = boost(clusters = clusters, oob_folds = 4)
	expect_left_out(mod, clusters = clusters)
	expect_true(all(tapply(mod$fold, clusters, function(fold) length(unique(fold))) == 1))
	for (forest in mod$forests) for (rows in samples_of(forest)) expect_true(all(table(clusters[unique(rows)]) == 6))
	#20 clusters are too few for this level, 120 observations would not be
	expect_warning(predict(mod, new_boost, interval = "oob"), "of only 20 clusters")
	expect_error(boost(clusters = clusters, oob_folds = 21), "only 20 clusters")
})

test_that("other settings of a forest", {
	expect_left_out(boost(split_rule = "absolute", min_leaf_size = 3, oob_folds = 2), split_rule = "absolute", min_leaf_size = 3)
	expect_left_out(boost(split_rule = "rank", factors = "ordered", oob_folds = 2), split_rule = "rank", factors = "ordered")
	expect_left_out(boost(X_boost[c("a", "b")], monotone = c(a = 1), oob_folds = 2), monotone = c(a = 1))
	positive = abs(y_boost)
	expect_error(boost(y = positive, split_rule = "poisson"), "residuals")
	mod = boost(y = positive, split_rule = "poisson", second = list(split_rule = NULL), oob_folds = 2)
	expect_left_out(mod, split_rule = "poisson", second = list())
	#as many trees as there was time for, or as were needed
	expect_warning(short <- boost(max_seconds = 1e-9, second = list(max_seconds = NULL), num_trees = 200, oob_folds = 2), "samples of all trees")
	expect_lt(short$forests$first$num_trees_completed, 200)
	expect_length(short$y_oob, n_boost)
	converged = boost(num_trees = 300, fit_until_convergence = TRUE, tolerance = 0.05, oob_folds = 2)
	expect_lt(converged$forests$first$num_trees_completed, 300)
	expect_false(anyNA(converged$y_oob))
	expect_output(print(converged), paste(converged$forests$first$num_trees_completed, "trees"))
})

test_that("a formula and Xy give the same model", {
	mod = boost()
	Xy = cbind(X_boost, y = y_boost)
	by_formula = boost(y ~ ., Xy)
	expect_identical(by_formula$y_oob, mod$y_oob)
	expect_identical(predict(by_formula, new_boost), predict(mod, new_boost))
	computed = boost(y ~ I(a^2) + f, Xy, calculate_oob_error = FALSE)
	expect_identical(predict(computed, new_boost), predict(computed$forests$first, new_boost) + predict(computed$forests$second, new_boost))
	expect_identical(quiet(YARF_boost_once(Xy = Xy, num_trees = 30, seed = 1, verbose = FALSE))$y_oob, mod$y_oob)
})

test_that("intervals are the quantiles of the errors", {
	mod = boost(oob_folds = 3)
	p = predict(mod, new_boost, interval = "oob", level = 0.8)
	expect_identical(p[, "fit"], predict(mod, new_boost))
	smallest = function(share) sort(mod$residuals)[ceiling(share * n_boost - 1e-9)]
	expect_equal(p[, "lwr"], p[, "fit"] + smallest(0.1))
	expect_equal(p[, "upr"], p[, "fit"] + smallest(0.9))
})

test_that("custom functions work in each forest, which sees its own responses", {
	#JavaScript for all, so that this needs no compiler
	max_of_residuals = js("function assignYhatToNode(node) { return Math.max(...node.node_ys()); }")
	mod = boost(second = list(node_assign_script = max_of_residuals), oob_folds = 2)
	expect_left_out(mod, second = list(node_assign_script = max_of_residuals))
	second = mod$forests$second
	expect_equal(second$y, y_boost - mod$forests$first$y_oob)
	ids = YARF:::cpp_forest_node_ids(second$forest$pointer, second$model_matrix_training_data, FALSE, 1L)
	in_tree = samples_of(second)
	expected = sapply(1 : 30, function(t) sapply(1 : n_boost, function(i) max(second$y[intersect(in_tree[[t]], which(ids[, t] == ids[i, t]))])))
	expect_equal(YARF_predict_all_trees(second, X_boost), expected)
	
	cost = js("function nodeCost(node) { const y = node.node_ys(), m = median(y); let s = 0; for (const v of y) s += Math.abs(v - m); return s; }")
	middle = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }")
	expect_left_out(boost(cost_single_node_calc_script = cost, aggregation_script = middle, oob_folds = 2), cost_single_node_calc_script = cost, aggregation_script = middle)
	#only the first
	expect_left_out(boost(aggregation_script = middle, second = list(aggregation_script = NULL), oob_folds = 2), aggregation_script = middle, second = list())
	two = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return [1, 2]; }")
	expect_error(suppressMessages(boost(aggregation_script = two)), "the first one predicts 2")
	expect_error(suppressMessages(boost(second = list(aggregation_script = two))), "the second one predicts 2")
})

test_that("every custom function of a forest works in both", {
	X = X_boost
	X$a[1 : 20] = NA
	each = list(
		list(mtry_script = "function tryVars(node) { return [0, 1]; }"),
		list(split_vals_script = "function tryVals(node, j) { return [0.25, 0.5, 0.75]; }"),
		list(make_node_to_leaf_script = "function makeNodeIntoLeaf(node) { return node.depth > 2; }"),
		list(cost_both_children_calc_script = "function totalChildrenCost(left, right) { return left.cost() + 2 * right.cost(); }"),
		list(node_assign_script = "function assignYhatToNode(node) { return node.get_other_info('half')[0]; }", 
			after_node_birth_function_script = "function nodeAfterNodeBirth(node) { node.set_other_info('half', [node.y_mean() / 2]); }"),
		list(leaf_predict_script = "function predictAtLeaf(leaf, x) { return leaf.y_mean() + shift(x[1]); }", shared_scripts = "function shift(b) { return b / 10; }"),
		list(missing_direction_script = "function missingDirection(node, j, split_value) { return 1; }"),
		list(split_candidates_script = "function trySplits(node) { return [{features: [0, 1], values: [1]}]; }", split_direction_script = "function goesRight(x, split) { return x[0] + x[1] > split.values[0]; }"),
		list(choose_split_script = "function chooseSplit(node, c) { let best = -1, cost = node.cost(); for (let k = 0; k < c.size(); k++) if (c.get(k).cost < cost) { best = k; cost = c.get(k).cost; } return best; }"),
		list(split_priority_script = "function splitPriority(node, split) { return -node.depth; }", max_leaves = 5),
		list(prepare_tree_script = "function prepareTree(tree, yarf) { tree.y = yarf.data.y.map((y) => 2 * y); }")
	)
	for (args in each){
		args = lapply(args, function(arg) if (is.character(arg)) js(arg) else arg)
		mod = do.call(boost, c(list(X), args, list(num_trees = 15, oob_folds = 2)))
		plain = boost(X, num_trees = 15, calculate_oob_error = FALSE)
		if (is.null(args$choose_split_script)) for (which in 1 : 2) expect_false(identical(predict(mod$forests[[which]], new_boost), predict(plain$forests[[which]], new_boost)), info = names(args)[1])
		do.call(expect_left_out, c(list(mod), args))
	}
	#when each forest has enough trees
	enough = function(num) js(sprintf("function hasConverged(oob_costs, yarf) { return oob_costs.length >= %d; }", num))
	expect_error(boost(convergence_script = enough(12)), "fit_until_convergence")
	mod = boost(convergence_script = enough(12), second = list(convergence_script = enough(17)), fit_until_convergence = TRUE, num_trees = 100, oob_folds = 2)
	expect_identical(vapply(mod$forests, function(forest) as.numeric(forest$num_trees_completed), 1), c(first = 12, second = 17))
	#a cost for each forest by itself
	cost = js("function oobCost(y_hat, y) { return Math.abs(y_hat - y); }")
	mod = boost(oob_cost_calculation_script = cost, oob_folds = 2)
	expect_equal(mod$forests$second$y_oob_average_cost, mean(abs(mod$forests$second$y - mod$forests$second$y_oob)))
	expect_identical(mod$y_oob, boost(oob_folds = 2)$y_oob)
})

test_that("the same in C++", {
	skip_if_no_compiler()
	mean_plus = "double assignYhatToNode(Node& node) { return node.y_mean() + 0.1; }"
	middle = "double aggregateYhatsIntoOneYhat(MatrixXd& y_hats, const Query& query, Forest& yarf) { std::vector<double> y(y_hats.data(), y_hats.data() + y_hats.size()); std::sort(y.begin(), y.end()); return y[y.size() / 2]; }"
	mod = boost(cost_single_node_calc_script = sse_cost, node_assign_script = mean_plus, aggregation_script = middle, second = list(aggregation_script = NULL), oob_folds = 2)
	expect_left_out(mod, cost_single_node_calc_script = sse_cost, node_assign_script = mean_plus, aggregation_script = middle, second = list(cost_single_node_calc_script = sse_cost, node_assign_script = mean_plus))
	chosen = boost(choose_split_script = first_lowest, oob_folds = 2)
	expect_equal(chosen$y_oob, boost(oob_folds = 2)$y_oob)
	#trees that learn from each other: boosting inside of both
	learn = "void prepareTree(Tree& tree, Forest& yarf) {
		VectorXd r = yarf.data.y;
		for (int s = 0; s < tree.tree_num; s++) r -= 0.3 * yarf.fitted(s);
		tree.y.assign(r.data(), r.data() + r.size());
	}"
	add = "double aggregateYhatsIntoOneYhat(MatrixXd& y_hats, const Query& query, Forest& yarf) { return 0.3 * y_hats.sum() * yarf.num_trees / y_hats.rows(); }"
	expect_left_out(boost(prepare_tree_script = learn, aggregation_script = add, oob_folds = 2), prepare_tree_script = learn, aggregation_script = add)
})

test_that("the errors are honest: noise cannot be predicted", {
	#the sums of out-of-bag predictions would also fail this in the other direction only, so there is a signal below
	r2 = vapply(1 : 12, function(seed){
		set.seed(seed)
		X = as.data.frame(matrix(round(runif(300), 3), 100))
		y = round(rnorm(100), 3)
		boost(X, y, seed = seed, num_trees = 60)$pseudo_rsq_oob
	}, numeric(1))
	expect_lt(mean(r2) + 2 * sd(r2) / sqrt(12), 0)
	#a response that is a wild outlier cannot change its own prediction
	mod = boost()
	wild = boost(y = replace(y_boost, 7, 1000))
	expect_equal(wild$y_oob[7], mod$y_oob[7])
})

test_that("it lowers the bias of a strong signal", {
	set.seed(3)
	X = as.data.frame(matrix(round(runif(1500), 3), 300))
	y = 10 * X$V1 + 5 * X$V2
	mod = boost(X, y, num_trees = 100)
	expect_lt(mod$rmse_oob, 0.8 * mod$rmse_oob_first)
	expect_error(expect_output(print(mod), "does not help"))
	noise = boost(X, round(rnorm(300), 3))
	expect_output(print(noise), "does not help")
})

test_that("saving", {
	mod = boost(serialize = TRUE, oob_folds = 2)
	later = boost(oob_folds = 2)
	quiet(YARF_serialize(later))
	for (saved in list(mod, later)){
		file = tempfile()
		saveRDS(saved, file)
		again = readRDS(file)
		expect_identical(predict(again, new_boost, interval = "oob", level = 0.8), predict(mod, new_boost, interval = "oob", level = 0.8))
	}
	expect_error(YARF_export(mod, tempfile()), "YARF_boosted_once")
})

test_that("what makes no sense is an error", {
	expect_error(YARF_boost_once(X_boost, X_boost$f), "regressions only")
	expect_error(boost(f ~ ., X_boost), "regressions only")
	expect_error(YARF_boost_once(X_boost, y_boost, 5), "need their names")
	expect_error(boost(num_tree = 5), "no argument 'num_tree'")
	expect_error(boost(mtry = 1, mtry = 2), "'mtry' is there twice")
	expect_error(boost(second = list(ntree = 5)), "no argument 'ntree'")
	expect_error(boost(second = list(5)), "names")
	expect_error(boost(second = list(weights = w_boost)), "same for both")
	expect_error(boost(wait = FALSE), "wait")
	expect_error(boost(class_weights = "balanced"), "class_weights")
	expect_error(boost(oob_folds = 1))
	expect_error(boost(oob_folds = 5, calculate_oob_error = FALSE), "no effect")
	expect_error(boost(replace = FALSE, sample_fraction = 1), "smaller samples")
	expect_warning(boost(num_trees = 3, oob_folds = 2), "in the samples of all trees")
	mod = boost(calculate_oob_error = FALSE)
	expect_error(predict(mod, new_boost, interval = "oob"), "no out-of-bag errors")
	expect_error(predict(mod, new_boost, se = TRUE), "no standard errors")
	expect_error(predict(mod, new_boost, type = "quantiles"), "only has type")
	expect_error(predict(mod, new_boost, interval = "conformal"), "conformal")
	expect_error(predict(mod, new_boost, level = 0.9), "no effect")
	expect_error(predict(mod, newdata = new_boost), "newdata")
	#functions for forests do not take it
	of_forests = Filter(function(name) identical(names(formals(getExportedValue("YARF", name)))[1], "yarf_mod"), getNamespaceExports("YARF"))
	expect_gt(length(of_forests), 20)
	for (name in setdiff(of_forests, "YARF_serialize")) expect_error(getExportedValue("YARF", name)(mod), "Must inherit from class .YARF.", info = name)
	expect_error(YARF_merge(mod, mod))
})
