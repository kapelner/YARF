#all but the time and the seed, which only one of the two may have been given
#expect_identical() takes a second for large lists, also if they are the same
expect_same = function(a, b, info = NULL) if (identical(a, b)) expect_true(TRUE) else expect_identical(a, b, info = info)
expect_same_forest = function(a, b){
	expect_same(all_trees(a), all_trees(b))
	plain = function(x) if (is.data.frame(x)) structure(x, row.names = seq_len(nrow(x))) else x #the rows are numbered again, as `remove` counts them
	for (name in setdiff(names(b), c("forest", "t0", "seed"))) expect_same(plain(a[[name]]), plain(b[[name]]), info = name)
	for (name in setdiff(names(b$forest$settings), "seed")) if (!isTRUE(all.equal(a$forest$settings[[name]], b$forest$settings[[name]]))) expect_equal(a$forest$settings[[name]], b$forest$settings[[name]], info = name)
	type = if (b$pred_type == "classification") "prob" else "response"
	expect_same(predict(a, b$X[1 : 9, , drop = FALSE], type = type), predict(b, b$X[1 : 9, , drop = FALSE], type = type))
}
counts_of_update = function(mod) YARF:::engine("update_counts", mod)
#copied trees have other numbers
places = function(mod) lapply(all_trees(mod), function(tab) tab[setdiff(names(tab), c("id", "parent", "left", "right"))])
old = 1 : 110
new = 111 : 150
gone = c(2, 3, 50, 110)
now = c(setdiff(old, gone), new)

test_that("a model with new observations, without some, or both is that of these data", {
	settings = list(
		list(y_reg), list(y_cls), list(y_reg, X = X_miss), list(y_cls, X = X_miss, no_missing_data_split_rule = "CONDITIONAL_ON_QUANTILE"),
		list(y_reg, X = X_split), list(y_cls, X = X_split, factors = "ordered"), list(y_reg, poisson_bootstrap = TRUE, draws_by_node = FALSE), list(y_reg, replace = FALSE, mtry = 2), list(y_reg, sample_fraction = 0.4, nodesize = 12),
		list(y_reg, n_max_per_tree = 31), list(y_cls, sample_sizes = "balanced"), list(y_cls, sample_sizes = c(high = 5, low = 6, mid = 7)), list(y_cls, class_weights = "balanced", mtry = "all"),
		list(y_reg, X = X_split, feature_weights = c(a = 3), always_try = "c", monotone = c(a = 1), max_leaves = 9, max_depth = 6, min_leaf_size = 2),
		list(y_count, split_rule = "poisson"), list(y_reg, split_rule = "extratrees", num_random_splits = 2), list(y_reg, X = X_split, interaction_constraints = list(c("a", "b")), feature_penalty = 0.3, redraw_constant = TRUE)
	)
	settings = c(settings, list(
		list(y_reg, honest = TRUE), list(y_cls, X = X_miss, honest = TRUE, draws_by_node = TRUE), list(y_reg, honest = TRUE, n_max_per_tree = 60, min_leaf_size = 3), list(y_cls, honest = TRUE, sample_sizes = "balanced"),
		list(y_reg, X = X_split, honest = TRUE, factors = "ordered", sample_fraction = 0.7, monotone = c(a = 1)), list(y_reg, honest = TRUE, draws_by_node = TRUE, split_rule = "extratrees")
	))
	for (arguments in settings){
		y = arguments[[1]]
		X = if (is.null(arguments$X)) X_reg else arguments$X
		arguments = arguments[!(names(arguments) %in% c("", "X"))]
		make = function(rows) do.call(fit, c(list(X[rows, ], y[rows]), arguments))
		mod = make(old)
		before = all_trees(mod)
		expect_same_forest(YARF_update(mod, X[new, ], y[new]), make(c(old, new)))
		expect_same_forest(with_cores(3, YARF_update(mod, X[new, rev(names(X))], y[new], remove = gone)), make(now))
		expect_same_forest(YARF_update(mod, remove = gone), make(setdiff(old, gone)))
		expect_same(all_trees(mod), before)
	}
	#in several steps
	mod = YARF_update(YARF_update(YARF_update(fit(X_miss[old, ], y_reg[old]), X_miss[111 : 120, ], y_reg[111 : 120]), remove = gone), X_miss[121 : 150, ], y_reg[121 : 150])
	expect_same_forest(mod, fit(X_miss[now, ], y_reg[now]))
})

test_that("weights, strata, clusters and other data of the new observations are needed", {
	w = rep(c(1, 0, 2.5), 50)
	groups = rep(c("x", "z", "y"), 50)
	people = rep(1 : 30, 5)
	other = data.frame(id = 1 : 150)
	expect_same_forest(YARF_update(fit(X_reg[old, ], y_reg[old], weights = w[old]), X_reg[new, ], y_reg[new], gone, weights_new = w[new]), fit(X_reg[now, ], y_reg[now], weights = w[now]))
	expect_same_forest(YARF_update(fit(X_reg[old, ], y_reg[old], strata = groups[old]), X_reg[new, ], y_reg[new], gone, strata_new = groups[new]), fit(X_reg[now, ], y_reg[now], strata = groups[now]))
	expect_same_forest(YARF_update(fit(X_reg[old, ], y_reg[old], clusters = people[old]), X_reg[new, ], y_reg[new], gone, clusters_new = people[new]), fit(X_reg[now, ], y_reg[now], clusters = people[now]))
	expect_same_forest(YARF_update(fit(X_reg[old, ], y_reg[old], Xother = other[old, , drop = FALSE]), X_reg[new, ], y_reg[new], gone, Xother_new = other[new, , drop = FALSE]),
		fit(X_reg[now, ], y_reg[now], Xother = other[now, , drop = FALSE]))
	expect_same_forest(YARF_update(fit(X_reg[old, ], y_reg[old], clusters = people[old], weights = w[old], honest = TRUE), X_reg[new, ], y_reg[new], gone, clusters_new = people[new], weights_new = w[new]),
		fit(X_reg[now, ], y_reg[now], clusters = people[now], weights = w[now], honest = TRUE))
	expect_error(YARF_update(fit(X_reg[old, ], y_reg[old], weights = w[old]), X_reg[new, ], y_reg[new]), "'weights_new' is needed")
	expect_error(YARF_update(fit(X_reg[old, ], y_reg[old], strata = groups[old]), X_reg[new, ], y_reg[new]), "'strata_new' is needed")
	expect_error(YARF_update(fit(X_reg[old, ], y_reg[old], clusters = people[old]), X_reg[new, ], y_reg[new], clusters_new = 1), "'clusters_new' is needed")
	expect_error(YARF_update(fit(X_reg[old, ], y_reg[old], Xother = other[old, , drop = FALSE]), X_reg[new, ], y_reg[new]), "'Xother_new' is needed")
	expect_error(YARF_update(fit(X_reg[old, ], y_reg[old]), X_reg[new, ], y_reg[new], weights_new = w[new]), "has no 'weights'")
	expect_error(YARF_update(fit(X_reg[old, ], y_reg[old]), X_reg[new, ], y_reg[new], Xother_new = other[new, , drop = FALSE]), "has no 'Xother'")
	#none are needed to take some out
	expect_same_forest(YARF_update(fit(X_reg[old, ], y_reg[old], weights = w[old]), remove = gone), fit(X_reg[setdiff(old, gone), ], y_reg[setdiff(old, gone)], weights = w[setdiff(old, gone)]))
})

test_that("levels that come and go are those of the new data", {
	X = data.frame(X_reg, f = factor(rep(c("p", "q"), length.out = 150), levels = c("p", "r", "q")), stringsAsFactors = FALSE)
	X$f[c(120, 140)] = "r"
	for (factors in c("dummies", "ordered")){
		#the factor of the new rows has all levels, so their order is known
		expect_same_forest(YARF_update(fit(X[old, ], y_reg[old], factors = factors, mtry = "all"), X[new, ], y_reg[new]), fit(X, y_reg, factors = factors, mtry = "all"))
		mod = YARF_update(fit(X, y_reg, factors = factors), remove = c(120, 140))
		expect_same_forest(mod, fit(X[-c(120, 140), ], y_reg[-c(120, 140)], factors = factors))
	}
	#characters: unknown ones come last
	X$f = as.character(X$f)
	mod = YARF_update(fit(transform(X, f = factor(f))[old, ], y_reg[old]), X[new, ], y_reg[new])
	expect_identical(levels(mod$X$f), c("p", "q", "r"))
	expect_same_forest(YARF_update(fit(X[old, ], y_reg[old]), X[new, ], y_reg[new]), fit(X, y_reg))
	ranks = c("low", "mid", "high")
	X$f = factor(ranks[1 + (1 : 150) %% 2], levels = ranks[1 : 2], ordered = TRUE)
	mod = fit(X[old, ], y_reg[old])
	X_new = X[new, ]
	X_new$f = factor(ranks[1 + (1 : 40) %% 3], levels = ranks, ordered = TRUE)
	expect_identical(levels(YARF_update(mod, X_new, y_reg[new])$X$f), ranks)
	X_new$f = as.character(X_new$f)
	expect_error(YARF_update(mod, X_new, y_reg[new]), "place in the order is not known")
	#a class that is new
	mod = YARF_update(fit(X_reg[old, ], factor(c("a", "b")[1 + old %% 2])), X_reg[new, ], rep(c("b", "c"), 20))
	expect_identical(mod$y_levels, c("a", "b", "c"))
	expect_true(all(mod$y[new] == rep(2 : 3, 20)))
})

test_that("models from formulas, with changed leaves, from files and with custom functions", {
	homes = data.frame(X_reg, y = y_reg)
	mod = fit(y ~ . - b + log(b + 1), homes[old, ])
	all = fit(y ~ . - b + log(b + 1), homes)
	expect_same_forest(YARF_update(mod, homes[new, ]), all)
	expect_same_forest(YARF_update(mod, homes[new, names(X_reg)], homes$y[new]), all)
	expect_error(YARF_update(mod, homes[new, names(X_reg)]), "does not have the response")
	change = function(mod) YARF_shrink(prune_YARF_model(mod, prune = "alpha", alpha = 0.5), 10)
	expect_same(all_trees(YARF_update(change(fit(X_reg[old, ], y_reg[old])), X_reg[new, ], y_reg[new])), all_trees(change(fit(X_reg, y_reg))))
	for (arguments in list(list(y_cls, sample_sizes = "balanced", class_weights = "balanced"), list(y_reg, n_max_per_tree = 110), list(y_reg, poisson_bootstrap = TRUE))){
		y = arguments[[1]]
		back = round_trip(do.call(fit, c(list(X_split[old, ], y[old]), arguments[-1])))
		expect_same(all_trees(YARF_update(back, X_split[new, ], y[new])), all_trees(do.call(fit, c(list(X_split, y), arguments[-1]))))
	}
	#a copy knows whether the size of the samples was chosen, or follows from the data
	for (arguments in list(list(y_reg), list(y_reg, n_max_per_tree = 110), list(y_reg, sample_fraction = 0.5), list(y_cls, sample_sizes = "balanced"), list(y_cls, sample_sizes = "balanced", sample_fraction = 0.8))){
		y = arguments[[1]]
		make = function(rows) do.call(fit, c(list(X_reg[rows, ], y[rows]), arguments[-1]))
		expect_same_forest(YARF_update(quiet(yarf_duplicate(make(old))), X_reg[new, ], y[new]), make(1 : 150))
	}
	calibrated = YARF_update(quiet(YARF_calibrate(fit(X_reg[old, ], factor(ifelse(y_reg[old] > 1, "a", "b")), num_trees = 40))), remove = 1)
	expect_false(is.null(calibrated$calibration))
	scripted = function(rows) fit(X_reg[rows, ], y_reg[rows], trees_per_round = 2, max_leaves = 4, aggregation_script = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }"),
		prepare_tree_script = js("
		function prepareTree(tree, yarf) {
			const r = Array.from(yarf.data.y), first = tree.tree_num - tree.tree_num % 2;
			for (let t = 0; t < first; t++) { const f = yarf.fitted(t); for (let i = 0; i < r.length; i++) r[i] -= 0.1 * f[i]; }
			tree.y = r;
		}"))
	expect_same_forest(YARF_update(scripted(old), X_reg[new, ], y_reg[new], gone), scripted(now))
	#an aggregation that was set later
	mod = fit(X_reg[old, ], y_reg[old])
	YARF_set_aggregation_method(mod, js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return 7; }"))
	expect_true(all(predict(YARF_update(mod, remove = 1), X_reg[1 : 3, ]) == 7))
	merged = quiet(YARF_merge(fit(X_reg[old, ], y_reg[old]), fit(X_reg[old, ], y_reg[old], seed = 2)))
	expect_same(places(YARF_update(merged, X_reg[new, ], y_reg[new])), places(quiet(YARF_merge(fit(X_reg, y_reg), fit(X_reg, y_reg, seed = 2)))))
})

test_that("models that converged, ran out of time or were halted", {
	for (y in list(y_reg, y_cls)){ #with ties between classes
		converges = function(rows) quiet(YARF_wait(fit(X_reg[rows, ], y[rows], fit_until_convergence = TRUE, tolerance = 0.02, num_trees = 1000)))
		mod = YARF_update(converges(old), X_reg[new, ], y[new])
		expect_identical(mod$num_trees_completed, converges(1 : 150)$num_trees_completed)
		expect_identical(mod$y_oob, converges(1 : 150)$y_oob)
	}
	limited = fit(X_reg[old, ], y_reg[old], num_trees = 1e5, max_seconds = 0.01)
	mod = YARF_update(limited, X_reg[new, ], y_reg[new])
	expect_same_forest(mod, fit(X_reg, y_reg, num_trees = limited$num_trees_completed))
})

test_that("the threshold for rare classes is that of a new model", {
	set.seed(3)
	y = factor(ifelse(runif(150) < 0.1 + 0.3 * (X_reg$a > 0.5), "rare", "usual"))
	make = function(rows, y, ...) fit(X_reg[rows, ], y[rows], ...)
	for (arguments in list(list(), list(sample_sizes = "balanced"), list(class_weights = "balanced"), list(poisson_bootstrap = TRUE, draws_by_node = FALSE))){
		for (threshold in list("prevalence", c(rare = 0.3))){
			for (change in list(identity, function(mod) suppressWarnings(quiet(YARF_calibrate(mod))))){
				made = function(rows) YARF_threshold(change(do.call(make, c(list(rows, y, num_trees = 40), arguments))), threshold)
				mod = YARF_update(made(old), X_reg[new, ], y[new])
				all = made(c(old, new))
				expect_same_forest(mod, all)
				expect_identical(predict(mod, X_reg), predict(all, X_reg))
				expect_false(identical(predict(mod, X_reg), predict(YARF_threshold(mod, "none"), X_reg)))
				expect_same_forest(YARF_update(made(old), X_reg[new, ], y[new], gone), made(now))
			}
		}
	}
	expect_null(YARF_update(YARF_threshold(make(old, y), "none"), remove = 1)$threshold)
	#the shares in the data can be computed for other classes, but not those that were given
	new_class = factor(c("a", "c")[1 + new %% 2])
	two = make(old, factor(c("b", "a")[1 + (1 : 150) %% 2]))
	three = YARF_update(YARF_threshold(two), X_reg[new, ], new_class)
	expect_identical(three$y_levels, c("a", "b", "c"))
	expect_identical(three$y_oob, YARF_threshold(YARF_update(two, X_reg[new, ], new_class))$y_oob)
	expect_error(YARF_update(YARF_threshold(two, c(b = 0.4)), X_reg[new, ], new_class), "numbers for the classes a, b, but the classes would be a, b, c.*none")
	#they go with their names if the order of the classes changes
	mod = YARF_update(YARF_threshold(make(old, y_cls), c(high = 0.2, low = 0.3, mid = 0.5)), X_reg[new, ], y_cls[new])
	expect_same_forest(mod, YARF_threshold(make(1 : 150, y_cls), c(mid = 0.5, low = 0.3, high = 0.2)))
})

#whatever predict() computes from the samples, the leaves and the training data: intervals, quantiles, standard errors, probabilities
expect_same_answers = function(a, b){
	X_new = b$X[c(1, 5, 9, 30, 60), , drop = FALSE] + 0.01
	asks = if (b$pred_type == "regression"){
		list(list(interval = "oob", level = 0.8), list(interval = "conformal", level = 0.8), list(type = "quantiles", quantiles = c(0.05, 0.5, 0.8)), list(se = TRUE), list(type = "mdi_plus"))
	} else {
		list(list(interval = "conformal", level = 0.8), list(type = "prob", se = TRUE))
	}
	for (ask in asks){
		of = function(mod) suppressWarnings(do.call(predict, c(list(mod, X_new), ask)))
		expect_identical(of(a), of(b), info = paste(names(ask), ask, collapse = ", "))
	}
}

test_that("intervals, quantiles and standard errors are those of a new model", {
	people = rep(1 : 30, 5)
	w = rep(c(1, 0.5, 2.5), 50)
	for (arguments in list(list(y_reg), list(y_cls), list(y_reg, poisson_bootstrap = TRUE, draws_by_node = FALSE), list(y_reg, clusters = people), list(y_reg, weights = w), list(y_reg, replace = FALSE, sample_fraction = 0.5))){
		y = arguments[[1]]
		of_rows = function(name, rows) if (!is.null(arguments[[name]])) arguments[[name]][rows]
		make = function(rows) do.call(fit, c(list(X_reg[rows, ], y[rows], num_trees = 100, clusters = of_rows("clusters", rows), weights = of_rows("weights", rows)), arguments[setdiff(names(arguments), c("", "clusters", "weights"))]))
		mod = make(old)
		expect_same_answers(mod, make(old))
		expect_same_answers(YARF_update(mod, X_reg[new, ], y[new], gone, clusters_new = of_rows("clusters", new), weights_new = of_rows("weights", new)), make(now))
	}
	#a model with nodes of 1% of the observations and more, as YARF_tune() tries them now
	expect_same_answers(YARF_update(fit(X_reg[old, ], y_reg[old], nodesize = 40), X_reg[new, ], y_reg[new]), fit(X_reg, y_reg, nodesize = 40))
})

test_that("models with extremely randomized trees and settings that need the ranks", {
	make = function(rows) fit(X_miss[rows, ], y_reg[rows], split_rule = "extratrees", no_missing_data_split_rule = "CONDITIONAL_ON_QUANTILE")
	expect_same_forest(YARF_update(make(old), X_miss[new, ], y_reg[new], gone), make(now))
})

test_that("what cannot be updated says so", {
	mod = fit(X_reg[old, ], y_reg[old])
	expect_error(YARF_update(mod), "nothing to update")
	expect_error(YARF_update(mod, X_reg[new, ]), "'y_new' is missing")
	expect_error(YARF_update(mod, X_reg[new, ], y_reg[old]), "each of the 40")
	expect_error(YARF_update(mod, y_new = 1, remove = 1), "no observations for them")
	expect_error(YARF_update(mod, X_reg[new, ], y_cls[new]), "regression")
	expect_error(YARF_update(fit(X_reg[old, ], y_cls[old]), X_reg[new, ], y_reg[new]), "classification")
	expect_error(YARF_update(mod, X_reg[new, 1 : 2], y_reg[new]), "these columns of the training data: c")
	expect_warning(YARF_update(mod, cbind(X_reg, z = 1)[new, ], y_reg[new]), "ignored: z")
	expect_error(YARF_update(mod, transform(X_reg, a = "x")[new, ], y_reg[new]), "X_new\\$a' has values of class character")
	expect_error(YARF_update(mod, transform(X_reg, a = NA)[new, ], c(NA, y_reg[new][-1])), "missing data in your response")
	expect_error(YARF_update(mod, remove = 111), "remove")
	expect_error(YARF_update(mod, remove = c(1, 1)), "remove")
	expect_error(YARF_update(mod, remove = old), "No observations are left")
	expect_error(YARF_update(fit(X_reg, y_reg, bootstrap_indices = same_rows(20)), remove = 1), "were given")
	expect_error(YARF_update(fit(X_reg, y_reg, other_indices = same_rows(20)), remove = 1), "were given")
	expect_error(YARF_update(quiet(YARFCART(X_reg, y_reg, verbose = FALSE)), remove = 1), "were given")
	expect_error(YARF_update(fit(X_miss, y_reg, replace_missing_data_with_x_j_bar = TRUE), remove = 1), "replaced by averages")
	expect_error(YARF_update(prune_YARF_model(fit(X_reg, y_reg), js("function pruneIf(node) { return node.depth >= 3; }")), remove = 1), "prune then")
	expect_error(YARF_update(fit(X_reg, y_reg, num_trees = 1e5, wait = FALSE), remove = 1), "still being built")
})

test_that("models that are more than a forest are refused, and so are their forests for what another part leaves over", {
	data = data.frame(X_reg, y = y_reg)
	boosted = quiet(YARF_boost_once(y ~ ., data = data, num_trees = 20, seed = 1, calculate_oob_error = FALSE, verbose = FALSE))
	offset = quiet(YARF_offset(y ~ ., data = data, penalty = 1, num_trees = 20, seed = 1, verbose = FALSE))
	mixed = quiet(suppressWarnings(YARF_mixed(X_reg, y_reg, clusters = rep(1 : 30, 5), num_trees = 20, max_iterations = 3, min_iterations = 2, num_folds = 0, seed = 1, verbose = FALSE)))
	expect_error(YARF_update(boosted, data[1 : 3, ]), "YARF_boost_once\\(\\)")
	expect_error(YARF_update(offset, data[1 : 3, ]), "YARF_offset\\(\\)")
	expect_error(YARF_update(mixed, X_reg[1 : 3, ], y_reg[1 : 3]), "YARF_mixed\\(\\)")
	linear = YARF_local_linear(fit(X_reg, y_reg), penalty = 1)
	expect_error(YARF_update(linear, X_reg[1 : 3, ], y_reg[1 : 3]), "YARF_local_linear\\(\\)")
	expect_same_forest(YARF_update(linear$forest, X_reg[1 : 3, ], y_reg[1 : 3]), fit(X_reg[c(1 : 150, 1 : 3), ], y_reg[c(1 : 150, 1 : 3)])) #an ordinary one
	#with a formula, the response of the new data would be taken for a residual
	expect_error(YARF_update(boosted$forests$second, data[1 : 3, ]), "part of a model of YARF_boost_once")
	expect_error(YARF_update(offset$forest, data[1 : 3, ]), "part of a model of YARF_offset")
	expect_error(YARF_update(mixed$forest, X_reg[1 : 3, ], y_reg[1 : 3]), "part of a model of YARF_mixed")
	for (changed in list(round_trip(offset$forest), quiet(yarf_duplicate(offset$forest)), quiet(YARF_add_trees(offset$forest, 5)), YARF_shrink(offset$forest, 2))){
		expect_error(YARF_update(changed, data[1 : 3, ]), "part of a model of YARF_offset")
	}
	#the first forest is an ordinary one
	expect_same_forest(YARF_update(boosted$forests$first, data[1 : 3, ]), quiet(YARF(y ~ ., data = data[c(1 : 150, 1 : 3), ], num_trees = 20, seed = 1, verbose = FALSE)))
})

test_that("these models can have Poisson bootstrap samples and random numbers by node", {
	boosted = quiet(YARF_boost_once(X_reg, y_reg, num_trees = 20, seed = 1, poisson_bootstrap = TRUE, verbose = FALSE))
	expect_true(boosted$forests$second$draws_by_node)
	offset = quiet(YARF_offset(X_reg, y_reg, num_trees = 20, seed = 1, poisson_bootstrap = TRUE, verbose = FALSE))
	mixed = quiet(suppressWarnings(YARF_mixed(X_reg, y_reg, clusters = rep(1 : 30, 5), num_trees = 20, max_iterations = 3, min_iterations = 2, seed = 1, poisson_bootstrap = TRUE, verbose = FALSE)))
	for (mod in list(boosted$forests$first, boosted$forests$second, offset$forest, mixed$forest)){
		expect_true(mod$draws_by_node)
		expect_same(all_trees(mod), all_trees(fit(mod$X, mod$y, seed = mod$forest$settings$seed, poisson_bootstrap = TRUE)))
	}
})

test_that("random numbers by node are an option that a model keeps", {
	for (arguments in list(list(X_reg, y_reg, honest = TRUE), list(X_miss, y_cls, honest = TRUE), list(X_miss, y_reg), list(X_split, y_cls, factors = "ordered"), list(X_reg, y_reg, poisson_bootstrap = TRUE), list(X_reg, y_reg, split_rule = "extratrees"), list(X_reg, y_reg, max_leaves = 9))){
		make = function(...) do.call(fit, utils::modifyList(c(arguments, draws_by_node = TRUE), list(...)))
		mod = make()
		expect_true(mod$draws_by_node)
		expect_false(identical(all_trees(mod), all_trees(make(draws_by_node = FALSE))))
		expect_same(all_trees(with_cores(4, make())), all_trees(mod))
		back = round_trip(mod)
		expect_true(back$draws_by_node)
		expect_same(places(back), places(mod))
		expect_null(.subset2(back, "bootstrap_indices")) #they can be drawn again
		expect_same(all_trees(quiet(yarf_duplicate(back))), all_trees(mod))
		expect_same(places(quiet(YARF_add_trees(make(num_trees = 12), 18))), places(make(num_trees = 30)))
		expect_error(YARF_merge(mod, make(draws_by_node = FALSE, seed = 2)), "draws_by_node")
		expect_equal(quiet(YARF_merge(mod, make(seed = 2)))$num_trees, 40)
	}
	expect_false(fit(X_reg, y_reg)$draws_by_node)
	expect_error(fit(X_reg, y_reg, draws_by_node = NA), "draws_by_node")
	expect_true(quiet(YARF_tune(X_reg, y_reg, tune = "nodesize", nodesize = c(1, 5), num_trees = 20, seed = 1, draws_by_node = TRUE, verbose = FALSE))$model$draws_by_node)
	expect_true(quiet(YARFCART(X_reg, y_reg, draws_by_node = TRUE, verbose = FALSE))$draws_by_node)
	expect_true(quiet(YARFBAG(X_reg, y_reg, num_trees = 3, draws_by_node = TRUE, verbose = FALSE))$draws_by_node)
})

test_that("random numbers by node are the default with Poisson bootstraps only", {
	poisson = fit(X_reg, y_reg, poisson_bootstrap = TRUE)
	expect_true(poisson$draws_by_node)
	expect_same_forest(poisson, fit(X_reg, y_reg, poisson_bootstrap = TRUE, draws_by_node = TRUE))
	without = fit(X_reg, y_reg, poisson_bootstrap = TRUE, draws_by_node = FALSE)
	expect_false(without$draws_by_node)
	expect_false(identical(all_trees(without), all_trees(poisson)))
	expect_true(quiet(YARFBAG(X_reg, y_reg, num_trees = 3, poisson_bootstrap = TRUE, verbose = FALSE))$draws_by_node)
	expect_false(quiet(YARFBAG(X_reg, y_reg, num_trees = 3, verbose = FALSE))$draws_by_node)
	expect_true(quiet(YARF_tune(X_reg, y_reg, tune = "nodesize", nodesize = c(1, 5), num_trees = 20, seed = 1, poisson_bootstrap = TRUE, verbose = FALSE))$model$draws_by_node)
	#samples that are given are not Poisson bootstraps
	expect_error(fit(X_reg, y_reg, poisson_bootstrap = TRUE, bootstrap_indices = same_rows(20)), "'poisson_bootstrap' says how samples are drawn, but 'bootstrap_indices' gives them")
	expect_false(fit(X_reg, y_reg, bootstrap_indices = same_rows(20))$draws_by_node)
	#so an update is fast without another argument
	expect_gt(counts_of_update(YARF_update(fit(X_reg[old, ], y_reg[old], poisson_bootstrap = TRUE), X_reg[new, ], y_reg[new]))$searched, 0)
})

test_that("observations keep their numbers, on which their places in Poisson bootstrap samples depend", {
	make = function(rows) fit(X_reg[rows, ], y_reg[rows], poisson_bootstrap = TRUE, draws_by_node = TRUE)
	counts = function(mod) vapply(mod$bootstrap_indices, tabulate, integer(mod$n), nbins = mod$n)
	mod = make(old)
	added = YARF_update(mod, X_reg[new, ], y_reg[new])
	expect_same_forest(added, make(1 : 150))
	expect_null(added$row_numbers)
	expect_identical(counts(added)[old, ], counts(mod))
	some = YARF_update(added, remove = gone)
	expect_identical(some$row_numbers, as.integer(now))
	expect_identical(counts(some), counts(added)[now, ])
	#the order of the steps does not matter
	expect_same_forest(YARF_update(YARF_update(mod, remove = gone[1 : 3]), X_reg[c(new, 1), ], y_reg[c(new, 1)], remove = 107), YARF_update(YARF_update(mod, X_reg[c(new, 1), ], y_reg[c(new, 1)]), remove = gone))
	#a model that has lost its last observations gives new ones other numbers
	expect_identical(YARF_update(YARF_update(mod, remove = 1), remove = 1)$row_numbers, 3 : 110)
	#copies, files and more trees
	back = round_trip(some)
	expect_identical(back$row_numbers, some$row_numbers)
	expect_same(all_trees(quiet(yarf_duplicate(some))), all_trees(some))
	expect_same(all_trees(YARF_update(back, X_reg[1 : 2, ], y_reg[1 : 2])), all_trees(YARF_update(some, X_reg[1 : 2, ], y_reg[1 : 2])))
	expect_same(places(quiet(YARF_add_trees(back, 5)))[1 : 20], places(some))
	expect_equal(quiet(YARF_importance(some, num_subsamples = 3))$table |> nrow(), 3)
	expect_error(YARF_merge(some, fit(X_reg[now, ], y_reg[now], poisson_bootstrap = TRUE, draws_by_node = TRUE, seed = 2)), "samples")
	#the samples of the others do not depend on numbers
	expect_null(YARF_update(fit(X_reg[old, ], y_reg[old], poisson_bootstrap = TRUE, draws_by_node = FALSE), remove = 1)$row_numbers)
	expect_null(YARF_update(fit(X_reg[old, ], y_reg[old], draws_by_node = TRUE), remove = 1)$row_numbers)
})

#the same call, but the trees are built: a copy gets the samples of the model, as numbers that an observation keeps are not those of its row
refitted = function(...) quiet(yarf_duplicate(YARF_update(...)))
#all but how the samples came about
expect_same_as_refitted = function(a, b){
	expect_same(all_trees(a), all_trees(b))
	for (name in c("X", "y", "model_matrix_training_data", "training_data_features", "bootstrap_indices", "y_oob", "rmse_oob", "mae_oob", "pseudo_rsq_oob", "num_oob_obs_missing", "seed", "mtry", "nodesize", "draws_by_node")) expect_same(a[[name]], b[[name]], info = name)
	expect_same(predict(a, b$X[1 : 9, , drop = FALSE]), predict(b, b$X[1 : 9, , drop = FALSE]))
}

test_that("plain regressions with draws_by_node and poisson_bootstrap are updated tree by tree, with the same result", {
	set.seed(4)
	N = 1500
	X = data.frame(a = runif(N), b = runif(N), c = round(runif(N), 1), d = rbinom(N, 1, 0.01), e = 1)
	y = sin(6 * X$a) + 2 * X$b * X$c + rnorm(N, sd = 0.3)
	for (arguments in list(list(), list(mtry = 1, redraw_constant = TRUE), list(mtry = 1), list(nodesize = 1, sample_fraction = 0.6, max_depth = 8))){
		make = function(rows) do.call(fit, c(list(X[rows, ], y[rows], poisson_bootstrap = TRUE, draws_by_node = TRUE), arguments))
		mod = make(1 : 1000)
		expect_equal(counts_of_update(mod)$nodes, 0)
		at = 1000
		for (step in 1 : 6){
			num = c(1, 20, 0, 200, 1, 3)[step]
			gone = list(NULL, 5 : 9, 700, sample(900, 100), 1, NULL)[[step]]
			rows = if (num > 0) at + 1 : num
			update = function(from, by) with_cores(1 + step %% 3, if (num > 0) by(from, X[rows, ], y[rows], remove = gone) else by(from, remove = gone))
			next_one = update(mod, YARF_update)
			by_refits = update(mod, refitted)
			expect_gt(counts_of_update(next_one)$searched, 0)
			expect_equal(counts_of_update(by_refits)$searched, 0)
			expect_same_as_refitted(next_one, by_refits)
			mod = next_one
			at = at + num
		}
		#only added: that of YARF()
		expect_same_forest(YARF_update(make(1 : 1450), X[1451 : N, ], y[1451 : N]), make(1 : N))
	}
	mod = make(1 : 1000)
	one = YARF_update(mod, X[1001, ], y[1001])
	expect_gt(counts_of_update(YARF_update(one, X[1002, ], y[1002]))$confirmed, 0)
	#a model that somebody has looked at, and one from a file
	invisible(all_trees(mod))
	expect_same_forest(YARF_update(mod, X[1001, ], y[1001]), one)
	expect_same(places(YARF_update(round_trip(mod), X[1001, ], y[1001])), places(one))
	#the new model is as any other
	expect_same(places(round_trip(one)), places(one))
	expect_same(places(quiet(YARF_add_trees(one, 5)))[1 : 20], places(one))
	shrunk = YARF_shrink(quiet(yarf_duplicate(one)), 5)
	expect_identical(predict(YARF_shrink(one, 5), X[1 : 9, ]), predict(shrunk, X[1 : 9, ]))
})

test_that("intervals and quantiles are the same if the trees were updated", {
	mod = fit(X_reg[old, ], y_reg[old], num_trees = 100, poisson_bootstrap = TRUE, draws_by_node = TRUE)
	more = YARF_update(mod, X_reg[new, ], y_reg[new])
	expect_gt(counts_of_update(more)$searched, 0)
	expect_same_answers(more, fit(X_reg, y_reg, num_trees = 100, poisson_bootstrap = TRUE, draws_by_node = TRUE))
	expect_same_answers(YARF_update(more, remove = gone), refitted(more, remove = gone))
	expect_same_answers(YARF_update(mod, X_reg[new, ], y_reg[new], gone), refitted(mod, X_reg[new, ], y_reg[new], gone))
})

test_that("stream_max_memory_cache limits what is kept, not what comes out", {
	set.seed(4)
	X = data.frame(a = runif(2100), b = runif(2100), c = round(runif(2100), 2))
	y = sin(5 * X$a) + X$b + rnorm(2100, sd = 0.3)
	make = function(rows, ...) fit(X[rows, ], y[rows], poisson_bootstrap = TRUE, ...)
	kept = function(mod) sum(unlist(counts_of_update(mod)[c("bytes", "bytes_of_ranks", "bytes_of_leaves")]))
	full = YARF_update(make(1 : 2000), X[2001 : 2010, ], y[2001 : 2010])
	expect_equal(full$stream_max_memory_cache, 2)
	needed = kept(full) / 1e9
	expect_gt(needed, 0)
	for (limit in c(0, 0.5 * needed, Inf)) for (num_cores in c(1, 3)){
		mod = with_cores(num_cores, make(1 : 2000, stream_max_memory_cache = limit))
		first = with_cores(num_cores, YARF_update(mod, X[2001 : 2010, ], y[2001 : 2010]))
		second = with_cores(num_cores, YARF_update(first, X[2011 : 2100, ], y[2011 : 2100]))
		expect_identical(second$stream_max_memory_cache, limit)
		expect_same(all_trees(first), all_trees(full))
		expect_same(first$y_oob, full$y_oob)
		expect_same(second$y_oob, make(1 : 2100)$y_oob)
		for (one in list(mod, first, second)) expect_lte(kept(one), 1e9 * limit)
		expect_gt(counts_of_update(second)$nodes, 0) #not built again
		if (limit == Inf) expect_equal(kept(first), 1e9 * needed)
	}
	#it can be changed, and stays with the model
	other = YARF_update(full, X[2011, ], y[2011], stream_max_memory_cache = 0)
	expect_equal(kept(other), 0)
	expect_identical(YARF_update(other, X[2012, ], y[2012])$stream_max_memory_cache, 0)
	expect_equal(kept(full), 1e9 * needed)
	expect_identical(quiet(yarf_duplicate(other))$stream_max_memory_cache, 0)
	expect_identical(round_trip(make(1 : 50, stream_max_memory_cache = Inf))$stream_max_memory_cache, Inf)
	#models that are not updated tree by tree keep nothing
	expect_equal(kept(fit(X, y)), 0)
	old_version = make(1 : 100)
	old_version$stream_max_memory_cache = NULL
	expect_identical(YARF_update(old_version, remove = 1)$stream_max_memory_cache, 2)
	expect_equal(fit(X_reg, y_reg, stream_max_memory_cache = NULL)$stream_max_memory_cache, 2) #as for all arguments, NULL is the default
	for (wrong in list(-1, NA, "2", c(1, 2))) expect_error(fit(X_reg, y_reg, stream_max_memory_cache = wrong), "stream_max_memory_cache")
	expect_error(YARF_update(full, remove = 1, stream_max_memory_cache = -1), "stream_max_memory_cache")
})

test_that("all others are built again", {
	both = function(...) fit(..., poisson_bootstrap = TRUE, draws_by_node = TRUE)
	is_built = function(mod, X, ...) expect_equal(counts_of_update(YARF_update(mod, X[new, ], ...))$searched, 0)
	is_built(fit(X_reg[old, ], y_reg[old], poisson_bootstrap = TRUE, draws_by_node = FALSE), X_reg, y_reg[new])
	is_built(fit(X_reg[old, ], y_reg[old], draws_by_node = TRUE), X_reg, y_reg[new])
	is_built(fit(X_reg[old, ], y_reg[old], draws_by_node = TRUE, honest = TRUE), X_reg, y_reg[new])
	is_built(both(X_reg[old, ], y_cls[old]), X_reg, y_cls[new])
	is_built(both(X_miss[old, ], y_reg[old]), X_miss, y_reg[new])
	is_built(both(X_split[old, ], y_reg[old], factors = "ordered"), X_split, y_reg[new])
	is_built(both(X_reg[old, ], y_reg[old], weights = rep(1, 110)), X_reg, y_reg[new], weights_new = rep(1, 40))
	is_built(both(X_reg[old, ], y_reg[old], max_leaves = 5), X_reg, y_reg[new])
	is_built(both(X_reg[old, ], y_reg[old], node_assign_script = js("function assignYhatToNode(node) { return 1; }")), X_reg, y_reg[new])
	is_built(YARF_shrink(both(X_reg[old, ], y_reg[old]), 3), X_reg, y_reg[new])
	expect_gt(counts_of_update(YARF_update(both(X_reg[old, ], y_reg[old]), X_reg[new, ], y_reg[new]))$searched, 0)
	#leaves that were shrunk are the same again when this is undone
	restored = YARF_shrink(YARF_shrink(both(X_reg[old, ], y_reg[old]), 3), 0)
	expect_same_forest(YARF_update(restored, X_reg[111, ], y_reg[111]), both(X_reg[1 : 111, ], y_reg[1 : 111]))
})

#the parts of a model that do not depend on the samples, for an update that took observations out
expect_same_data = function(a, b){
	expect_same(a$X, structure(b$X, row.names = seq_len(nrow(b$X))))
	for (name in c("y", "y_levels", "n", "p", "model_matrix_training_data", "training_data_features", "predictors_which_are_factors", "validation_test_indices", "seed", "mtry", "nodesize", "factors")) expect_same(a[[name]], b[[name]], info = name)
	expect_setequal(setdiff(names(a), "row_numbers"), names(b))
	expect_identical(a$forest$settings, b$forest$settings)
}

test_that("a model is prepared for other observations as if all were new, also with factors", {
	set.seed(9)
	N = 400
	X = data.frame(a = runif(N), k = 1L, b = round(runif(N), 1), l = runif(N) > 0.5, f = factor(sample(c("z", "x", "y"), N, TRUE), levels = c("z", "x", "y")), s = sample(c("u", "v w", "t"), N, TRUE), 
		o = factor(sample(c("lo", "hi"), N, TRUE), levels = c("lo", "hi"), ordered = TRUE), stringsAsFactors = FALSE)
	y = X$a * 3 + (X$f == "x") + (X$o == "hi") + rnorm(N, sd = 0.2)
	make = function(rows, data = X) fit(data[rows, , drop = FALSE], y[rows], poisson_bootstrap = TRUE)
	first = 1 : 300
	for (columns in list("a", c("a", "k", "b"), names(X))){
		data = X[columns]
		mod = make(first, data)
		there = first
		for (step in 1 : 5){
			gone = list(NULL, 1, c(5, 8, 200), NULL, 1 : 40)[[step]]
			rows = list(301, 302 : 310, NULL, 311 : 380, 381)[[step]]
			arguments = list(mod, X_new = if (!is.null(rows)) data[rows, , drop = FALSE], y_new = y[rows], remove = gone)
			if (is.null(rows)) arguments$y_new = NULL
			next_one = do.call(YARF_update, arguments)
			expect_gt(counts_of_update(next_one)$nodes, 0)
			there = c(setdiff(there, there[gone]), rows)
			expect_same_data(next_one, make(there, data))
			expect_same_as_refitted(next_one, do.call(refitted, arguments))
			mod = next_one
		}
		expect_same_forest(YARF_update(make(first, data), data[301 : N, , drop = FALSE], y[301 : N]), make(1 : N, data))
	}
	#factors given as characters, with other levels that no row has, or in another order
	mod = make(first)
	as_text = transform(X[301 : 305, ], f = as.character(f), o = as.character(o))
	more_levels = transform(X[301 : 305, ], f = factor(as.character(f), levels = c("q", "y", "x", "z", "p")), s = factor(s))
	for (new_rows in list(as_text, more_levels, droplevels(X[301 : 305, ])[rev(names(X))])){
		expect_same_data(YARF_update(mod, new_rows, y[301 : 305]), make(1 : 305))
		expect_same_forest(YARF_update(mod, new_rows, y[301 : 305]), make(1 : 305))
	}
	#after saving, loading and copying
	for (same in list(round_trip(mod), quiet(yarf_duplicate(mod)))) expect_same_forest(YARF_update(YARF_update(same, X[301, ], y[301]), X[302, ], y[302]), make(1 : 302))
	quiet(YARF_serialize(mod))
	file = tempfile(fileext = ".rds")
	saveRDS(mod, file)
	expect_same_forest(YARF_update(readRDS(file), X[301, ], y[301]), make(1 : 301))
})

test_that("levels that come or go change the columns", {
	set.seed(10)
	X = data.frame(a = runif(203), f = c(rep(c("p", "q"), 100), "r", "p", "r"), stringsAsFactors = TRUE)
	y = X$a + (X$f == "q") + rnorm(203, sd = 0.1)
	make = function(rows) fit(X[rows, ], y[rows], poisson_bootstrap = TRUE)
	for (text in c(FALSE, TRUE)){
		new_rows = function(rows) if (text) transform(X[rows, ], f = as.character(f)) else X[rows, ]
		mod = make(1 : 200)
		mod = YARF_update(mod, new_rows(201), y[201]) #"r" is new
		expect_same_forest(mod, make(1 : 201))
		mod = YARF_update(mod, new_rows(202), y[202])
		expect_same_forest(mod, make(1 : 202))
		without = YARF_update(mod, remove = 201) #its only row goes
		expect_identical(without$training_data_features, c("a", "f_p", "f_q"))
		expect_same_data(without, make(c(1 : 200, 202)))
		expect_same_as_refitted(without, refitted(mod, remove = 201))
		again = YARF_update(without, new_rows(203), y[203]) #and comes back
		expect_identical(again$training_data_features, c("a", "f_p", "f_q", "f_r"))
		expect_same_data(again, make(c(1 : 200, 202, 203)))
		expect_same_as_refitted(again, refitted(without, new_rows(203), y[203]))
		#one goes while another row brings it: the same levels
		same = YARF_update(YARF_update(make(1 : 200), X[201, ], y[201]), new_rows(203), y[203], remove = 201)
		expect_gt(counts_of_update(same)$nodes, 0)
		expect_same_data(same, make(c(1 : 200, 203)))
	}
	#characters are sorted, as in a new model
	texts = function(rows) fit(data.frame(a = X$a, f = c("b", "d", "a")[1 + (1 : 203 > 150) + (1 : 203 > 180)], stringsAsFactors = FALSE)[rows, ], y[rows])
	expect_same_forest(YARF_update(texts(1 : 160), texts(1 : 203)$X[161 : 203, ], y[161 : 203]), texts(1 : 203))
	#what is wrong is not let through
	both = function(...) fit(..., poisson_bootstrap = TRUE)
	mod = both(X_reg[old, ], y_reg[old])
	expect_error(YARF_update(mod, X_reg[111, ], NA_real_), "missing data in your response")
	expect_error(YARF_update(mod, transform(X_reg[111, ], a = "x"), 1), "values of class")
	expect_same_as_refitted(YARF_update(mod, transform(X_reg[111, ], a = NA), 1), refitted(mod, transform(X_reg[111, ], a = NA), 1))
	expect_error(YARF_update(both(X_reg[old, ], y_reg[old], nodesize = 100), remove = 1 : 20), "nodesize")
})

test_that("models for time series are those of the longer series", {
	for (arguments in list(list(oob_gap = 3, sample_fraction = 0.1), list(oob_gap = 2, poisson_bootstrap = TRUE, sample_fraction = 0.2))){
		make = function(rows) do.call(fit, c(list(X_reg[rows, ], y_reg[rows]), arguments))
		mod = YARF_update(make(old), X_reg[new, ], y_reg[new])
		expect_same_forest(mod, make(1 : 150))
		from_file = YARF_update(round_trip(make(old)), X_reg[new, ], y_reg[new])
		expect_same(places(from_file), places(mod))
		expect_same(from_file$y_oob, mod$y_oob)
		less = YARF_update(mod, remove = gone)
		if (isTRUE(arguments$poisson_bootstrap)){
			expect_gt(counts_of_update(mod)$searched, 0)
			expect_same_as_refitted(less, refitted(mod, remove = gone))
		} else expect_same_forest(less, make(setdiff(1 : 150, gone)))
	}
	in_blocks = (1 : 150 - 1) %/% 10
	make = function(rows) fit(X_reg[rows, ], y_reg[rows], clusters = in_blocks[rows], oob_gap = 9)
	expect_warning(longer <- YARF_update(make(old), X_reg[new, ], y_reg[new], clusters_new = in_blocks[new]), "have no out-of-bag prediction") #the trees are few for this gap
	expect_warning(again <- make(1 : 150), "have no out-of-bag prediction")
	expect_same_forest(longer, again)
})

test_that("the size of the samples follows from the share that was tuned", {
	tuned = function(rows) quiet(YARF_tune(X_reg[rows, ], y_reg[rows], tune = "sample_fraction", sample_fraction = c(0.3, 0.301), num_trees = 20, seed = 1, verbose = FALSE))$model
	mod = tuned(old)
	expect_true(mod$sample_fraction %in% c(0.3, 0.301))
	expect_same(all_trees(YARF_update(mod, X_reg[new, ], y_reg[new])), all_trees(fit(X_reg, y_reg, sample_fraction = mod$sample_fraction)))
})
