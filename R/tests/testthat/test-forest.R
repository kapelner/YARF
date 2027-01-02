test_that("a small classification forest fits and predicts", {
	X = iris[1:30, 1:4]
	y = factor(rep(c("a", "b"), each = 15))
	mod = fit(X, y, num_trees = 2, seed = 42)
	expect_s3_class(mod, "YARF")
	expect_length(predict(mod, X), nrow(X))
	expect_silent(first_order_interaction_investigator(mod, plot = FALSE, num_var_plot = Inf))
})

expect_forests = function(fixture, ...){
	for (name in names(fixture)){
		f = fixture[[name]]
		for (num_cores in c(1, 3)){
			mod = with_cores(num_cores, fit(f$X, f$y, num_trees = f$num_trees, seed = f$seed, bootstrap_indices = f$bootstrap_indices, ...))
			expect_identical(mod$y_oob, f$y_oob, info = name)
			expect_identical(with_cores(num_cores, predict(mod, f$X)), f$pred, info = name)
			expect_identical(unname(YARF_all_oob_results_matrix(mod)), unname(f$oob_matrix), info = name)
			expect_identical(query_variable_counts(mod), f$counts, info = name)
			expect_identical(first_order_interaction_investigator(mod, plot = FALSE)$interaction_counts, f$interactions, info = name)
		}
	}
}

test_that("forests are those of the Java engine of YARF 1.2.0", {
	skip_if_no_compiler()
	#one feature without missing values: given the bootstrap indices, these forests need no random numbers
	#the Java engine weighted the sums of squared errors of the daughters by their sizes
	expect_forests(readRDS(test_path("fixtures", "java_forests.rds")),
		cost_both_children_calc_script = "double totalChildrenCost(Node& leftNode, Node& rightNode) {
			const double l = leftNode.nodeSize(), r = rightNode.nodeSize();
			return (l * leftNode.cost() + r * rightNode.cost()) / (l + r);
		}")
})

test_that("forests are those of YARF 2.0.0", {
	#a change of these results is a change of what a seed gives: it needs an entry in NEWS and a new fixture
	expect_forests(readRDS(test_path("fixtures", "forests.rds")))
})

test_that("mtry features are drawn uniformly", {
	X = as.data.frame(matrix(rnorm(n * 6), n))
	mod = fit(X, rowSums(X), num_trees = 3000, mtry = 1, nodesize = 100, bootstrap_indices = rep(list(1 : n), 3000))
	at_root = sapply(all_trees(mod), function(tab) tab$split_attribute[1])
	expect_gt(chisq.test(table(factor(at_root, 1 : 6)))$p.value, 1e-4)
})

test_that("every tree of a model with a seed has its own random numbers", {
	X = as.data.frame(matrix(rnorm(n * 8), n))
	same_rows = rep(list(1 : n), 100)
	mod = fit(X, rowSums(X), num_trees = 100, mtry = 1, bootstrap_indices = same_rows)
	at_root = sapply(all_trees(mod), function(tab) tab$split_attribute[1])
	expect_setequal(at_root, 1 : 8) #with mtry = 1, the feature drawn at the root
	expect_lt(max(table(at_root)), 35)
	expect_false(any(duplicated(mod$forest$settings$tree_seeds)))
	seeds_of = function(seed, num_trees) fit(X[1 : 5, ], 1 : 5 + 0, num_trees = num_trees, seed = seed, nodesize = 1)$forest$settings$tree_seeds
	expect_false(any(duplicated(unlist(lapply(-2 : 50, seeds_of, num_trees = 1000)))))
	expect_identical(seeds_of(3, 5), seeds_of(3, 9)[1 : 5])
})

test_that("a seed fixes the whole forest", {
	a = fit(X_reg, y_reg, seed = 1)
	b = fit(X_reg, y_reg, seed = 1)
	expect_identical(a$bootstrap_indices, b$bootstrap_indices)
	expect_identical(all_trees(a), all_trees(b))
	expect_false(identical(a$bootstrap_indices, fit(X_reg, y_reg, seed = 2)$bootstrap_indices))
	expect_identical(lengths(a$bootstrap_indices), rep(as.integer(n), 20))
	expect_identical(lengths(fit(X_reg, y_reg, n_max_per_tree = 30)$bootstrap_indices), rep(30L, 20))
	expect_identical(range(unlist(a$bootstrap_indices)), c(1L, as.integer(n)))
})

test_that("results depend on the seed but not on the number of cores", {
	for (y in list(y_reg, y_cls)){
		one = with_cores(1, fit(X_miss, y, seed = 5, bootstrap_indices = rep(list(1 : n), 20)))
		four = with_cores(4, fit(X_miss, y, seed = 5, bootstrap_indices = rep(list(1 : n), 20)))
		expect_identical(all_trees(one), all_trees(four))
		expect_identical(with_cores(1, predict(one, X_miss)), with_cores(4, predict(four, X_miss)))
	}
	expect_false(identical(all_trees(fit(X_reg, y_reg, seed = 1, bootstrap_indices = rep(list(1 : n), 20))), 
		all_trees(fit(X_reg, y_reg, seed = 2, bootstrap_indices = rep(list(1 : n), 20)))))
	set.seed(9); a = fit(X_reg, y_reg, seed = NULL)
	set.seed(9); b = fit(X_reg, y_reg, seed = NULL)
	expect_identical(all_trees(a), all_trees(b))
})

test_that("the nodes of a tree are consistent", {
	mod = fit(X_miss, y_reg)
	M = mod$model_matrix_training_data
	for (t in 1 : 5){
		tab = tree_table(mod, t)
		for (r in seq_len(nrow(tab))){
			node = tab[r, ]
			idx = cpp_node_indices(mod$forest$pointer, t - 1L, node$id)
			expect_length(idx, node$size)
			expect_equal(node$cost, sum((y_reg[idx] - mean(y_reg[idx]))^2))
			if (node$is_leaf){
				expect_equal(node$y_pred, mean(y_reg[idx]))
				next
			}
			left = cpp_node_indices(mod$forest$pointer, t - 1L, node$left)
			right = cpp_node_indices(mod$forest$pointer, t - 1L, node$right)
			expect_identical(sort(c(left, right)), sort(idx))
			x = M[left, node$split_attribute]
			x_right = M[right, node$split_attribute]
			if (node$split_on_missing){
				expect_true(!anyNA(x) && all(is.na(x_right)))
			} else {
				expect_true(all(x <= node$split_value, na.rm = TRUE) && all(x_right > node$split_value, na.rm = TRUE))
			}
		}
		expect_setequal(cpp_node_indices(mod$forest$pointer, t - 1L, tab$id[1]), mod$bootstrap_indices[[t]])
	}
})

test_that("splits have the lowest cost: the total squared error or the mean Gini impurity", {
	sse = function(y) sum((y - mean(y))^2)
	gini = function(y) 1 - sum((table(y) / length(y))^2)
	#the lowest cost of all splits of a node, by brute force
	lowest_cost = function(M, y, cost){
		lowest = Inf
		for (j in 1 : ncol(M)){
			x = M[, j]
			values = sort(unique(x))
			lefts = lapply(head(values, -1), function(v) x <= v)
			lefts = c(lapply(lefts, function(l) l & !is.na(x)), lapply(lefts, function(l) l | is.na(x)), list(!is.na(x)))
			for (left in lefts){
				if (any(left) && !all(left)) lowest = min(lowest, cost(y[left], y[!left]))
			}
		}
		lowest
	}
	costs = list(
		reg = function(l, r) sse(l) + sse(r),
		cls = function(l, r) (length(l) * gini(l) + length(r) * gini(r)) / (length(l) + length(r))
	)
	ys = list(reg = y_reg, cls = y_cls)
	for (type in names(ys)){
		y = ys[[type]]
		mod = fit(X_miss, y, num_trees = 2, mtry = "all")
		M = mod$model_matrix_training_data
		for (t in 1 : 2){
			tab = tree_table(mod, t)
			rows = function(id) cpp_node_indices(mod$forest$pointer, t - 1L, id)
			for (r in which(!tab$is_leaf)){
				idx = rows(tab$id[r])
				chosen = costs[[type]](y[rows(tab$left[r])], y[rows(tab$right[r])])
				expect_equal(chosen, lowest_cost(M[idx, , drop = FALSE], y[idx], costs[[type]]), info = paste(type, t, r))
			}
		}
	}
})

test_that("predictions are the means of the trees, out of bag where asked", {
	mod = fit(X_reg, y_reg)
	by_tree = YARF_predict_all_trees(mod, X_reg)
	expect_equal(predict(mod, X_reg), rowMeans(by_tree))
	cls = fit(X_reg, y_cls, num_trees = 4) #many ties
	expect_identical(predict(cls, X_reg), predict(cls, X_reg))
	oob = YARF_all_oob_results_matrix(mod)
	in_bag = sapply(mod$bootstrap_indices, function(b) 1 : n %in% b)
	expect_identical(is.na(oob), in_bag)
	expect_equal(oob[!in_bag], by_tree[!in_bag])
	expect_equal(mod$y_oob, ifelse(rowSums(!in_bag) == 0, NA, rowMeans(oob, na.rm = TRUE)))
})

test_that("the bagging and tree wrappers and the tests of covariates work", {
	expect_s3_class(quiet(YARFBAG(X_reg, y_reg, num_trees = 5, verbose = FALSE)), "YARF")
	cart = quiet(YARFCART(X_reg, y_reg, verbose = FALSE, calculate_oob_error = FALSE))
	expect_length(predict(cart, X_reg), n)
	expect_type(quiet(cov_importance_test(fit(X_reg, y_reg), "a", num_permutation_samples = 2, plot = FALSE))$pval, "double")
	expect_type(quiet(cov_importance_test(fit(X_reg, y_cls), num_permutation_samples = 2, plot = FALSE))$pval, "double")
	mod = fit(X_reg, y_reg)
	mod = quiet(YARF_update_with_oob_validation_results(mod))
	expect_length(mod$y_oob, 120)
	expect_length(quiet(YARF_update_with_oob_test_results(mod))$y_oob, 30)
})

test_that("validation and test results of a classification are those of their rows", {
	mod = fit(X_reg, y_cls)
	validation = quiet(YARF_update_with_oob_validation_results(mod))
	test = quiet(YARF_update_with_oob_test_results(validation))
	rows = list(mod$validation_test_indices[1 : 120], mod$validation_test_indices[121 : 150])
	for (i in 1 : 2){
		part = list(validation, test)[[i]]
		expect_identical(part$y_oob, mod$y_oob[rows[[i]]])
		expect_equal(unname(data.matrix(part$confusion_matrix)[1 : 3, 1 : 3]), unclass(unname(table(y_cls[rows[[i]]], part$y_oob))), ignore_attr = TRUE)
		expect_equal(part$misclassification_error, mean(y_cls[rows[[i]]] != part$y_oob, na.rm = TRUE))
	}
	#a class without observations
	y = factor(y_cls, levels = c(levels(y_cls), "none"))
	confusion = fit(X_reg, y)$confusion_matrix
	expect_true(all(confusion["actual none", 1 : 4] == 0))
	expect_identical(dim(confusion), c(5L, 5L))
})

test_that("YARF_wait() gives the model that YARF() gives when it waits itself", {
	parts = c("rmse_oob", "y_oob", "pseudo_rsq_oob", "misclassification_error", "confusion_matrix", "num_trees_completed")
	for (y in list(y_reg, y_cls)){
		waited = fit(X_miss, y, num_trees = 300)
		mod = fit(X_miss, y, num_trees = 300, wait = FALSE)
		expect_silent(done <- YARF_wait(mod))
		expect_true(YARF_progress(done, console_message = FALSE)$done)
		expect_equal(unclass(done)[parts], unclass(waited)[parts])
		expect_identical(predict(done, X_reg), predict(waited, X_reg))
		expect_equal(unclass(YARF_wait(done))[parts], unclass(waited)[parts]) #a complete one comes back at once
	}
	mod = fit(X_reg, y_reg, num_trees = 5000, fit_until_convergence = TRUE, tolerance = 0.01)
	done = YARF_wait(mod, calculate_oob_error = FALSE)
	expect_true(cpp_forest_status(done$forest$pointer)$converged)
	expect_null(done$rmse_oob)
	expect_error(YARF_wait(list()), "YARF")
	expect_error(YARF_wait(mod, calculate_oob_error = NA))
})

test_that("interrupting YARF_wait() does not halt the model, and a halted one is not waited for", {
	mod = fit(X_reg, y_reg, num_trees = 100000, bootstrap_indices = rep(list(1 : n), 100000), wait = FALSE)
	expect_error({
		on.exit(setTimeLimit())
		setTimeLimit(elapsed = 0.3, transient = TRUE)
		YARF_wait(mod)
	}, "time limit")
	setTimeLimit()
	status = cpp_forest_status(mod$forest$pointer)
	expect_true(status$building)
	expect_false(status$stopped)
	expect_silent(YARF_stop(mod, verbose = FALSE))
	expect_output(YARF_stop(mod), "stopped")
	done = YARF_wait(mod)
	completed = YARF_progress(done, console_message = FALSE)$num_trees_completed
	expect_true(completed > 0 && completed < 100000)
	expect_false(is.null(done$rmse_oob))
})

test_that("an asynchronous model can be followed and stopped", {
	mod = fit(X_reg, y_reg, num_trees = 100000, bootstrap_indices = rep(list(1 : n), 100000), wait = FALSE)
	Sys.sleep(0.3)
	expect_output(progress <- YARF_progress(mod), "trees completed")
	expect_false(progress$done)
	expect_output(YARF_stop(mod))
	while (cpp_forest_status(mod$forest$pointer)$building) Sys.sleep(0.01)
	done = cpp_forest_status(mod$forest$pointer)
	expect_true(done$stopped && done$num_trees_completed > 0 && done$num_trees_completed < 100000)
	expect_output(YARF_progress(mod), "halted")
	expect_false(anyNA(predict(mod, X_reg)))
	#dropping a model that is being built stops its threads
	mod = fit(X_reg, y_reg, num_trees = 100000, bootstrap_indices = rep(list(1 : n), 100000), wait = FALSE)
	rm(mod); expect_no_error(gc())
})

until_convergence = function(...){
	mod = fit(..., fit_until_convergence = TRUE)
	cpp_forest_wait(mod$forest$pointer)
	mod
}
status_of = function(mod) cpp_forest_status(mod$forest$pointer)

test_that("a forest is built until more trees would hardly improve R^2", {
	mod = until_convergence(X_reg, y_reg, num_trees = 3000, tolerance = 0.005)
	status = status_of(mod)
	B = status$num_trees_completed
	expect_true(status$converged)
	expect_lt(B, 3000)
	y_hats = cpp_forest_predict_all_trees(mod$forest$pointer, mod$model_matrix_training_data, TRUE, 1L)[, 1 : B]
	gap = function(trees) mean(apply(y_hats[, trees], 1, var, na.rm = TRUE)) / length(trees) / mean((y_reg - mean(y_reg))^2)
	expect_equal(status$gap, gap(1 : B))
	expect_lte(status$gap, 0.005)
	expect_gt(gap(1 : (B - 1)), 0.005) #not later than needed
	costs = cpp_forest_oob_costs_by_iteration(mod$forest$pointer)
	expect_length(costs, B)
	oob = quiet(YARF_update_with_oob_results(mod))
	expect_equal(tail(costs, 1), sum(oob$residuals^2, na.rm = TRUE) / sum((y_reg - mean(y_reg))^2))
})

test_that("a classification is built until its error is stable, and a smaller tolerance needs more trees", {
	trees = sapply(c(0.02, 0.01), function(tolerance){
		status = status_of(until_convergence(X_reg, y_cls, num_trees = 5000, tolerance = tolerance))
		expect_true(status$converged)
		expect_lte(status$gap, tolerance)
		status$num_trees_completed
	})
	expect_lt(trees[1], trees[2])
	expect_lt(trees[2], 5000)
})

test_that("trees that may depend on each other need a rule of their own for convergence", {
	skip_if_no_compiler()
	script = "void prepareTree(Tree& tree, Forest& yarf) { }"
	expect_warning(mod <- until_convergence(X_reg, y_reg, num_trees = 40, prepare_tree_script = script), "convergence_script")
	expect_warning(until_convergence(X_reg, y_reg, num_trees = 40, prepare_tree_script = script,
		convergence_script = "bool hasConverged(const VectorXd& oob_costs, Forest& yarf) { return oob_costs.size() >= 5; }"), NA)
})

test_that("the default tolerance depends on the type of the response", {
	expect_identical(fit(X_reg, y_reg)$tolerance, 0.001)
	expect_identical(fit(X_reg, y_cls)$tolerance, 0.005)
	expect_identical(fit(X_reg, y_cls, tolerance = 0.2)$tolerance, 0.2)
	cost = "double oobCost(double y_hat, double y) { return std::abs(y_hat - y); }"
	expect_error(fit(X_reg, y_reg, oob_cost_calculation_script = cost, fit_until_convergence = TRUE), "tolerance")
})

test_that("the progress of a forest that has not converged tells how many trees it needs", {
	mod = until_convergence(X_reg, y_reg, num_trees = 50, tolerance = 1e-4)
	status = status_of(mod)
	expect_false(status$converged)
	expect_identical(status$num_trees_completed, 50L)
	expect_equal(status$num_trees_needed, ceiling(50 * status$gap / 1e-4))
	expect_output(progress <- YARF_progress(mod), paste("about", status$num_trees_needed, "trees"))
	expect_identical(progress$gap, status$gap)
})

test_that("saved models work in another session", {
	mod = fit(X_miss, y_cls, serialize = TRUE)
	file = tempfile(fileext = ".rds")
	saveRDS(mod, file)
	back = readRDS(file)
	expect_true(YARF:::cpp_is_dead(back$forest$pointer))
	expect_identical(predict(back, X_miss), predict(fit(X_miss, y_cls, bootstrap_indices = mod$bootstrap_indices), X_miss))
	columns = setdiff(names(tree_table(mod)), c("id", "parent", "left", "right"))
	for (t in 1 : 20) expect_identical(tree_table(back, t)[columns], tree_table(mod, t)[columns])
	expect_identical(YARF_all_oob_results_matrix(back), YARF_all_oob_results_matrix(mod))
	
	saveRDS(fit(X_reg, y_reg), file)
	expect_error(predict(readRDS(file), X_reg), "was not serialized")
	bytes = mod$forest$bytes
	for (size in c(3, 30, 200, length(bytes) - 1)){
		file = tempfile()
		writeBin(bytes[seq_len(size)], file)
		expect_error(YARF_import(file), "damaged|not a|no YARF")
	}
	expect_error(YARF:::forest_pointer(structure(list(), class = "YARF")), "YARF 1.x")
})

test_that("missing values are replaced by averages and modes", {
	X = data.frame(a = c(1, NA, 3, NA), f = factor(c("u", "v", NA, "v")), none = NA_real_)
	expect_identical(fit(X, 1 : 4 + 0, replace_missing_data_with_x_j_bar = TRUE, nodesize = 1)$X,
		data.frame(a = c(1, 2, 3, 2), f = factor(c("u", "v", "v", "v"))))
	expect_false(anyNA(predict(fit(X_miss, y_reg, replace_missing_data_with_x_j_bar = TRUE), X_reg)))
})

test_that("nearly equal split values and tied classes are handled", {
	#the midpoint of neighboring doubles is one of them
	x = 1 + .Machine$double.eps * rep(0 : 3, each = 30)
	y = rep(c(1, 5, 2, 9), each = 30) + rep(c(0, 0.1, 0.2), 40)
	mod = fit(data.frame(x = x), y, num_trees = 5, bootstrap_indices = rep(list(1 : 120), 5))
	for (t in 1 : 5){
		tab = tree_table(mod, t)
		for (r in which(!tab$is_leaf)){
			left = cpp_node_indices(mod$forest$pointer, t - 1L, tab$left[r])
			right = cpp_node_indices(mod$forest$pointer, t - 1L, tab$right[r])
			expect_true(all(x[left] <= tab$split_value[r]) && all(x[right] > tab$split_value[r]))
		}
	}
	mod = fit(X_reg, y_cls, num_trees = 2)
	votes = matrix(as.integer(cpp_forest_predict_all_trees(mod$forest$pointer, mod$model_matrix_training_data, FALSE, 1L)), ncol = 2)
	p = as.integer(predict(mod, X_reg))
	expect_true(all(p == votes[, 1] | p == votes[, 2]))
})

test_that("samples are drawn when they are needed, and are the same whenever", {
	stored = function(mod) .subset2(mod, "bootstrap_indices")
	mod = fit(X_miss, y_reg, serialize = TRUE)
	expect_null(stored(mod))
	expect_identical(mod$bootstrap_indices, fit(X_miss, y_cls)$bootstrap_indices)
	expect_identical(mod[["bootstrap_indices"]], mod$bootstrap_indices)
	expect_null(mod$no_such_component)
	given = fit(X_miss, y_reg, bootstrap_indices = mod$bootstrap_indices)
	expect_identical(stored(given), mod$bootstrap_indices)
	expect_identical(all_trees(given), all_trees(mod))
	expect_identical(given$y_oob, mod$y_oob)
	#the root has the observations of the sample
	expect_equal(sort(cpp_node_indices(mod$forest$pointer, 3L, 0L)), sort(mod$bootstrap_indices[[4]]))
	rds = tempfile(); file = tempfile()
	saveRDS(mod, rds)
	back = readRDS(rds)
	expect_identical(back$bootstrap_indices, mod$bootstrap_indices)
	expect_identical(quiet(YARF_update_with_oob_results(back))$y_oob, mod$y_oob)
	YARF_export(mod, file)
	expect_identical(YARF_import(file)$bootstrap_indices, mod$bootstrap_indices)
})

test_that("a model that converges does not hold samples for trees that it did not build", {
	mod = until_convergence(X_reg, y_reg, num_trees = NULL, tolerance = 0.01)
	expect_lt(status_of(mod)$num_trees_completed, 1000)
	expect_lt(as.numeric(utils::object.size(unclass(mod))), 1e6)
	expect_length(mod$bootstrap_indices, 10000)
})

test_that("a duplicate has the samples of the model, with and without a seed", {
	for (seed in list(4, NULL)){
		mod = fit(X_reg, y_reg, seed = seed, n_max_per_tree = 40)
		copy = quiet(yarf_duplicate(mod))
		expect_identical(copy$bootstrap_indices, mod$bootstrap_indices)
		if (!is.null(seed)) expect_identical(all_trees(copy), all_trees(mod))
	}
})

test_that("the error after each tree leaves out observations without a response, as the final one does", {
	unknown = seq(3, n, by = 7)
	set.seed(1)
	samples = lapply(1 : 400, function(t) sample(setdiff(1 : n, unknown), n, TRUE)) #trees need responses, so those without one are only out of bag
	w = rep(c(1, 2, 0.5), length.out = n)
	errors = function(mod) YARF:::engine("convergence", mod, list(trail_pts = 0))$oob_cost_by_iteration
	for (y in list(y_reg, y_cls)) for (weights in list(NULL, w)){
		make = function(y, X = X_reg) until_convergence(X, y, num_trees = 400, tolerance = 0.03, bootstrap_indices = samples, weights = weights, allow_missingness_in_y = TRUE)
		mod = make(replace(y, unknown, NA))
		quiet(YARF_wait(mod))
		mod = quiet(YARF_update_with_oob_results(mod))
		found = errors(mod)
		expect_length(found, status_of(mod)$num_trees_completed)
		expect_false(anyNA(found[-(1 : 20)]))
		judged = setdiff(which(!is.na(mod$y_oob)), unknown)
		of_judged = if (is.null(weights)) rep(1, length(judged)) else w[judged]
		mean_of = function(x) stats::weighted.mean(x, of_judged)
		expect_equal(tail(found, 1), if (is.factor(y)) mean_of(y[judged] != mod$y_oob[judged]) else mean_of((y[judged] - mod$y_oob[judged])^2) / mean_of((y[judged] - mean_of(y[judged]))^2), tolerance = if (is.factor(y)) 0.15 else 1e-8) #ties are broken at random
		expect_true(is.finite(status_of(mod)$gap))
		#what these observations look like does not matter for when to stop
		other = X_reg
		other[unknown, ] = other[rev(unknown), ]
		again = make(replace(y, unknown, NA), other)
		quiet(YARF_wait(again))
		expect_equal(errors(again), found)
		expect_equal(status_of(again)$gap, status_of(mod)$gap)
	}
})

test_that("with a custom aggregation the error after each tree is only computed for those who want it", {
	skip_if_no_compiler()
	costs = function(mod) cpp_forest_oob_costs_by_iteration(mod$forest$pointer)
	mean_script = "double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { return y_hats.mean(); }"
	mod = until_convergence(X_reg, y_reg, num_trees = 300, tolerance = 0.02, aggregation_script = mean_script)
	expect_length(costs(mod), 0)
	B = status_of(mod)$num_trees_completed
	expect_true(status_of(mod)$converged)
	#the rule of a script sees them all
	never = "bool hasConverged(const VectorXd& oob_costs, Forest& yarf) { return false; }"
	scripted = until_convergence(X_reg, y_reg, num_trees = B, aggregation_script = mean_script, convergence_script = never)
	expect_equal(costs(scripted), costs(until_convergence(X_reg, y_reg, num_trees = B, tolerance = 1e-12)))
	expect_identical(predict(scripted, X_reg), predict(mod, X_reg))
	#a complete model has no errors to plot, unless there were costs all along
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
	expect_output(shown <- YARF_convergence(mod), "no errors to plot")
	expect_length(shown$num_trees, 0)
	shown = quiet(YARF_convergence(scripted))
	expect_identical(shown$num_trees, seq_len(B))
	expect_identical(shown$oob_cost_by_iteration, costs(scripted))
	#several numbers need a cost, as before
	two = "std::vector<double> aggregateYhatsIntoOneYhat(MatrixXd& y_hats, const Query& query, Forest& yarf) { return {y_hats.col(0).mean(), 1}; }"
	mod = fit(X_reg, y_reg, num_trees = 200, fit_until_convergence = TRUE, aggregation_script = two)
	expect_error(cpp_forest_wait(mod$forest$pointer), "2 numbers.*oob_cost_calculation_script")
	expect_identical(status_of(mod)$num_trees_completed, 1L)
})

test_that("YARF_convergence() has the errors of all trees if the model is completed while it draws", {
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
	mod = quiet(YARF(X_reg, y_reg, num_trees = 2000, seed = 1, fit_until_convergence = TRUE, tolerance = 1e-12, verbose = FALSE))
	call_engine = YARF:::engine
	#the model is completed right after the errors were read for the first time
	testthat::local_mocked_bindings(engine = function(what, yarf_mod, ...){
		result = call_engine(what, yarf_mod, ...)
		if (what == "convergence") call_engine("wait", yarf_mod)
		result
	}, .package = "YARF")
	shown = quiet(YARF_convergence(mod, time_delay_in_seconds = 0.1))
	expect_identical(shown$num_trees, 1 : 2000)
	expect_length(shown$oob_cost_by_iteration, 2000)
	#the same if it is halted then
	mod = quiet(YARF(X_reg, y_reg, num_trees = 1e5, seed = 1, wait = FALSE, verbose = FALSE))
	halted = FALSE
	testthat::local_mocked_bindings(engine = function(what, yarf_mod, ...){
		result = call_engine(what, yarf_mod, ...)
		if (what == "convergence" && !halted){
			halted <<- TRUE
			call_engine("stop", yarf_mod)
			while (call_engine("status", yarf_mod)$building) Sys.sleep(0.01)
		}
		result
	}, .package = "YARF")
	shown = quiet(YARF_convergence(mod, time_delay_in_seconds = 0.1))
	#the errors begin when they are asked for, but go on to the last tree
	expect_identical(tail(shown$num_trees, 1), call_engine("status", mod)$num_trees_completed)
})

test_that("a model that converges is the same with any number of cores", {
	for (y in list(y_reg, y_cls)){
		build = function(cores) with_cores(cores, until_convergence(X_reg, y, num_trees = 3000, tolerance = if (is.factor(y)) 0.02 else 0.005))
		one = build(1)
		expect_true(status_of(one)$converged)
		for (i in 1 : 3){
			many = build(4)
			expect_identical(status_of(many)[c("num_trees_completed", "gap")], status_of(one)[c("num_trees_completed", "gap")])
			expect_identical(cpp_forest_oob_costs_by_iteration(many$forest$pointer), cpp_forest_oob_costs_by_iteration(one$forest$pointer))
			expect_identical(predict(many, X_reg), predict(one, X_reg))
			expect_identical(quiet(YARF_update_with_oob_results(many))$y_oob, quiet(YARF_update_with_oob_results(one))$y_oob)
		}
	}
})

test_that("the validation part and the permutations come from the seed of the model, not from R", {
	set.seed(1)
	before = .Random.seed
	a = fit(X_reg, y_reg)
	first = quiet(cov_importance_test(a, "c", num_permutation_samples = 5, plot = FALSE))
	expect_identical(.Random.seed, before)
	set.seed(2)
	b = fit(X_reg, y_reg)
	expect_identical(a$validation_test_indices, b$validation_test_indices)
	expect_identical(sort(a$validation_test_indices), seq_len(n))
	expect_false(identical(fit(X_reg, y_reg, seed = 2)$validation_test_indices, a$validation_test_indices))
	expect_identical(quiet(cov_importance_test(b, "c", num_permutation_samples = 5, plot = FALSE)), first)
	other = quiet(cov_importance_test(a, "c", num_permutation_samples = 5, plot = FALSE, seed = 9))
	expect_false(identical(other$permutation_samples_of_error, first$permutation_samples_of_error))
	expect_identical(other$observed_error_estimate, first$observed_error_estimate)
})

test_that("a Poisson bootstrap draws how often each observation is in a sample", {
	mod = fit(X_miss, y_reg, num_trees = 300, poisson_bootstrap = TRUE, serialize = TRUE)
	samples = mod$bootstrap_indices
	expect_identical(samples, mod$bootstrap_indices)
	expect_gt(length(unique(lengths(samples))), 10)
	expect_lt(abs(mean(lengths(samples)) - n), 4 * sqrt(n / 300))
	#the engine grew the trees on these samples
	expect_equal(sort(cpp_node_indices(mod$forest$pointer, 3L, 0L)), sort(samples[[4]]))
	given = fit(X_miss, y_reg, num_trees = 300, bootstrap_indices = samples, draws_by_node = TRUE) #not the default for given samples
	expect_identical(all_trees(given), all_trees(mod))
	expect_identical(given$y_oob, mod$y_oob)
	expect_identical(with_cores(4, fit(X_miss, y_reg, num_trees = 300, poisson_bootstrap = TRUE))$y_oob, mod$y_oob)
	#the usual bootstrap is the default
	expect_false(fit(X_miss, y_reg)$poisson_bootstrap)
	expect_identical(unique(lengths(fit(X_miss, y_reg)$bootstrap_indices)), as.integer(n))
	#saved and read
	rds = tempfile()
	saveRDS(mod, rds)
	back = readRDS(rds)
	expect_identical(back$bootstrap_indices, samples)
	expect_identical(predict(back, X_miss), predict(mod, X_miss))
	back = round_trip(mod)
	expect_true(back$poisson_bootstrap)
	expect_identical(back$bootstrap_indices, samples)
	expect_identical(back$y_oob, mod$y_oob)
	expect_identical(quiet(yarf_duplicate(back))$y_oob, mod$y_oob)
})

test_that("a Poisson bootstrap with other arguments and functions", {
	small = fit(X_reg, y_reg, num_trees = 300, poisson_bootstrap = TRUE, n_max_per_tree = 30)
	expect_lt(abs(mean(lengths(small$bootstrap_indices)) - 30), 4 * sqrt(30 / 300))
	for (seed in list(4, NULL)){
		mod = fit(X_reg, y_reg, seed = seed, poisson_bootstrap = TRUE, n_max_per_tree = 40)
		expect_identical(quiet(yarf_duplicate(mod))$bootstrap_indices, mod$bootstrap_indices)
	}
	bag = quiet(YARFBAG(X_reg, y_reg, num_trees = 20, seed = 1, poisson_bootstrap = TRUE, verbose = FALSE))
	expect_identical(bag$bootstrap_indices, fit(X_reg, y_reg, poisson_bootstrap = TRUE)$bootstrap_indices)
	expect_s3_class(YARF_importance(mod, num_subsamples = 5), "YARF_importance")
	tuned = quiet(YARF_tune(X_reg, y_reg, tune = "sample_fraction", sample_fraction = c(0.5, 1), num_trees = 50, seed = 1, poisson_bootstrap = TRUE, verbose = FALSE))$model
	again = fit(X_reg, y_reg, num_trees = 50, poisson_bootstrap = TRUE, n_max_per_tree = tuned$forest$settings$sample_size)
	expect_identical(tuned$bootstrap_indices, again$bootstrap_indices)
	expect_identical(predict(tuned, X_reg), predict(again, X_reg))
	expect_error(fit(X_reg, y_reg, poisson_bootstrap = TRUE, bootstrap_indices = same_rows(20)), "'poisson_bootstrap' says how samples are drawn, but 'bootstrap_indices' gives them")
	expect_error(quiet(YARFBAG(X_reg, y_reg, num_trees = 20, poisson_bootstrap = TRUE, bootstrap_indices = same_rows(20), verbose = FALSE)), "poisson_bootstrap")
	expect_false(fit(X_reg, y_reg, bootstrap_indices = same_rows(20))$poisson_bootstrap)
	expect_error(fit(X_reg, y_reg, n_max_per_tree = 30, bootstrap_indices = same_rows(20)), "'n_max_per_tree' says how samples are drawn, but 'bootstrap_indices' gives them")
	expect_error(fit(X_reg, y_reg, poisson_bootstrap = NA), "poisson_bootstrap")
	expect_error(YARFROC(X_reg, factor(y_reg > 1), poisson_bootstrap = TRUE), "poisson_bootstrap")
	#sample_fraction sets the mean size. How often a row is drawn cannot depend on others
	expect_identical(fit(X_reg, y_reg, poisson_bootstrap = TRUE, sample_fraction = 0.2)$bootstrap_indices, fit(X_reg, y_reg, poisson_bootstrap = TRUE, n_max_per_tree = 30)$bootstrap_indices)
	for (sampling in list(list(replace = FALSE), list(strata = y_cls), list(sample_sizes = "balanced"), list(clusters = rep(1 : 30, 5)))){
		expect_error(do.call(fit, c(list(X_reg, y_cls, poisson_bootstrap = TRUE), sampling)), names(sampling))
	}
	#more trees, merged models, and given samples with clusters
	few = fit(X_reg, y_reg, num_trees = 12, poisson_bootstrap = TRUE)
	expect_identical(quiet(YARF_add_trees(few, 8))$y_oob, fit(X_reg, y_reg, poisson_bootstrap = TRUE)$y_oob)
	expect_error(YARF_merge(few, fit(X_reg, y_reg, seed = 2)), "samples")
	expect_equal(quiet(YARF_merge(few, fit(X_reg, y_reg, seed = 2, poisson_bootstrap = TRUE)))$num_trees, 32)
})

test_that("redraw_constant: a node is no leaf only because the features that were drawn are constant in it", {
	X = expand.grid(a = 0 : 1, b = 0 : 1, c = 0 : 1)[rep(1 : 8, 25), ]
	y = 4 * X$a + 2 * X$b + X$c
	leaves_of = function(...) get_tree_num_nodes_leaves_max_depths(fit(..., num_trees = 30, mtry = 1, nodesize = 1))$num_leaves
	for (y in list(y, factor(y))){
		expect_lt(mean(leaves_of(X, y)), 6)
		for (args in list(list(), list(weights = rep(1 : 2, 100)), list(feature_weights = c(1, 2, 3)), list(max_leaves = 8), list(split_rule = "extratrees"), list(interaction_constraints = list(c("a", "b", "c"))))){
			expect_true(all(do.call(leaves_of, c(list(X, y, redraw_constant = TRUE), args)) == 8))
		}
		#a feature with weight 0 is never tried
		expect_true(all(leaves_of(X, y, feature_weights = c(1, 1, 0), redraw_constant = TRUE) == 4))
	}
	#whether a value is missing is a split too
	some = data.frame(a = ifelse(X$a == 1, NA, 1), b = X$b)
	expect_true(all(leaves_of(some, 2 * X$a + X$b, redraw_constant = TRUE) == 4))
	#continuous features: no node is affected
	expect_identical(all_trees(fit(X_reg[1 : 2], y_reg, redraw_constant = TRUE)), all_trees(fit(X_reg[1 : 2], y_reg)))
	expect_error(fit(X, 1 : 200, redraw_constant = NA), "redraw_constant")
	expect_error(fit(X, 1 : 200, redraw_constant = TRUE, mtry_script = js("function tryVars(node) { return [0]; }")), "redraw_constant")
})

test_that("a model keeps redraw_constant", {
	X = data.frame(a = X_reg$c, b = rep(0 : 1, n / 2), c = factor(rep(1 : 3, n / 3)))
	mod = fit(X, y_reg, mtry = 1, redraw_constant = TRUE)
	expect_true(mod$redraw_constant)
	expect_false(identical(all_trees(mod), all_trees(fit(X, y_reg, mtry = 1))))
	expect_identical(all_trees(with_cores(4, fit(X, y_reg, mtry = 1, redraw_constant = TRUE))), all_trees(mod))
	expect_identical(all_trees(quiet(yarf_duplicate(mod))), all_trees(mod))
	back = round_trip(mod)
	expect_true(back$redraw_constant)
	expect_identical(all_trees(quiet(yarf_duplicate(back))), all_trees(mod))
	few = fit(X, y_reg, mtry = 1, redraw_constant = TRUE, num_trees = 12)
	more = quiet(YARF_add_trees(few, 8))
	#the nodes of the first trees get other numbers, with and without redraw_constant
	rules_of = function(mod) lapply(all_trees(mod), function(tree) tree[!(names(tree) %in% c("id", "parent", "left", "right"))])
	expect_identical(rules_of(more), rules_of(mod))
	expect_identical(YARF_predict_all_trees(more, X), YARF_predict_all_trees(mod, X))
	expect_error(YARF_merge(mod, fit(X, y_reg, mtry = 1, seed = 2)), "redraw_constant")
})
