set.seed(2)
X_and = data.frame(matrix(round(runif(300 * 8), 3), 300), f = factor(rep(c("u", "v", "w"), 100)))
y_and = 4 * (X_and$X1 > 0.4 & X_and$X2 > 0.4 & X_and$f != "u") + rnorm(300, sd = 0.3)

test_that("an interaction of three variables, one of them a factor, is found and stable", {
	mod = fit(X_and, y_and, num_trees = 50, max_leaves = 8)
	result = YARF_interactions(mod, num_bootstraps = 10, num_intersections = 200)
	expect_s3_class(result, "YARF_interactions")
	top = result$table[1 : 4, ]
	expect_true("X1 x X2 x f" %in% top$name)
	row = result$table[result$table$name == "X1 x X2 x f", ]
	expect_gte(row$stability, 0.9)
	expect_identical(row$features[[1]], c("X1", "X2", "f"))
	expect_lt(max(result$table$stability[!vapply(result$table$features, function(set) all(set %in% c("X1", "X2", "f")), NA)], 0), row$stability)
	expect_equal(sum(result$weights), 1)
	expect_setequal(names(sort(result$weights, decreasing = TRUE)[1 : 3]), c("X1", "X2", "f"))
	expect_length(result$losses, 3)
	expect_lt(result$losses[3], result$losses[1])
	expect_identical(with_cores(3, YARF_interactions(mod, num_bootstraps = 10, num_intersections = 200)), result)
	expect_output(print(result), "X1 x X2 x f")
	expect_error(YARF_interactions(mod, class = "high"), "classifications")
	expect_false(identical(YARF_interactions(mod, num_bootstraps = 10, num_intersections = 200, seed = 5), result))
})

test_that("the prevalence is the share of the paths, by hand", {
	w = rep(c(1, 2, 0), 100)
	y = factor(ifelse(y_and > 2, "yes", "no"))
	mod = fit(X_and, y, num_trees = 5, weights = w)
	M = YARF:::pre_process_new_data(X_and, mod)
	feature = YARF:::cpp_feature_columns(YARF:::training_columns(mod))
	paths = lapply(1 : 5, function(t){
		tab = tree_table(mod, t)
		lapply(1 : 300, function(i){
			node = tab[1, ]
			seen = c()
			while (!node$is_leaf){
				seen = c(seen, feature[node$split_attribute])
				node = tab[match(if (M[i, node$split_attribute] <= node$split_value) node$left else node$right, tab$id), ]
			}
			seen
		})
	})
	sets = list(c(1, 2), c(1, 2, 9), 9)
	for (class in 0 : 2){
		counted = w * (class == 0 | as.integer(y) == class)
		by_hand = sapply(sets, function(set) mean(sapply(paths, function(p) sum(counted * vapply(p, function(seen) all(set %in% seen), NA)) / sum(counted))))
		expect_equal(YARF:::cpp_prevalence_on_paths(YARF:::forest_pointer(mod), lapply(sets, as.integer), class, 1L), by_hand)
	}
})

test_that("interactions of all kinds of models", {
	y = factor(ifelse(y_and > 2, "yes", "no"))
	for (arguments in list(list(factors = "ordered"), list(clusters = rep(1 : 100, 3)), list(strata = rep(1 : 2, 150), sample_sizes = c(50, 60)), list(split_rule = "extratrees"), list(split_rule = "entropy"), list(feature_weights = c(X1 = 2, X3 = 0)), list(mtry = 7),
			list(feature_penalty = 0.2), list(monotone = c(X1 = 1)), list(interaction_constraints = list(c("X1", "X2"))), list(weights = rep(c(0, 1, 2), 100), class_weights = "balanced"), list(replace = FALSE))){
		mod = do.call(fit, c(list(X_and, y, max_leaves = 8), arguments))
		result = YARF_interactions(mod, class = "yes", num_bootstraps = 3, num_intersections = 50)
		if ("interaction_constraints" %in% names(arguments)) expect_true(all(result$table$name == "X1 x X2")) else expect_true("X1 x X2" %in% result$table$name, info = names(arguments)[1])
		if ("feature_weights" %in% names(arguments)) expect_identical(result$weights[["X3"]], 0)
	}
	script = fit(X_and, y, mtry_script = js("function tryVars(node) { return [0, 1]; }"))
	expect_error(YARF_interactions(script), "mtry_script") #it leaves nothing to the weights
	expect_true(all(YARF_interactions(script, num_iterations = 1, num_bootstraps = 3)$table$name == "X1 x X2"))
	X = X_and
	X$X1[1 : 40] = NA
	expect_gt(nrow(YARF_interactions(YARF_shrink(prune_YARF_model(fit(X, y_and), prune = "alpha", alpha = 1), 5), num_bootstraps = 3, num_intersections = 50)$table), 0)
	expect_identical(nrow(YARF_interactions(fit(X, rep(1, 300)), num_bootstraps = 3)$table), 0L) #no splits
	expect_error(YARF_interactions(fit(X_and, y_and, bootstrap_indices = rep(list(1 : 300), 20))), "bootstrap_indices")
	pruned = fit(X_and, y_and)
	prune_YARF_model(pruned, js("function pruneIf(node) { return node.depth >= 3; }"))
	expect_error(YARF_interactions(pruned), "pruned")
	expect_error(YARF_interactions(fit(X_and, y), class = "maybe"), "class")
})
