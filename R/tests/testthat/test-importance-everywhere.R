#every type of importance, with every kind of forest
X_all = data.frame(X_miss, f = factor(rep(c("u", "v", "w"), n / 3)), const = 1)
y_all = round(y_reg + 2 * (X_all$f == "v"), 2)
y_num = pmax(0, round(y_all + 3))
y_two = factor(y_all > 1.5)
script = list(
	thresholds = js("function trySplits(node) { return [{features: [0, 1], values: [node.rng().rand()]}, {features: [2], values: [2]}]; }"),
	sides = js("function goesRight(x, split) { return x[split.features[0]] > split.values[0]; }"),
	pairs = js("function assignYhatToNode(node) { return [node.y_mean(), 1]; }"),
	prune = js("function pruneIf(node) { return node.depth >= 3; }"))
forests = list(
	regression = function() fit(X_all, y_all),
	classification = function() fit(X_all, y_cls),
	weights = function() fit(X_all, y_cls, weights = rep(c(0, 1, 2.5), n / 3), class_weights = "balanced"),
	clusters = function() fit(X_all, y_all, clusters = rep(1 : 50, 3), min_leaf_size = 3),
	strata = function() fit(X_all, y_cls, strata = rep(c("s", "t"), n / 2), sample_sizes = c(30, 60)),
	without_replacement = function() fit(X_all, y_all, replace = FALSE, max_leaves = 8),
	poisson_bootstrap = function() fit(X_all, y_all, poisson_bootstrap = TRUE),
	extratrees = function() fit(X_all, y_all, split_rule = "extratrees"),
	absolute = function() fit(X_all, y_all, split_rule = "absolute"),
	rank = function() fit(X_all, y_all, split_rule = "rank"),
	poisson = function() fit(X_all, y_num, split_rule = "poisson"),
	entropy = function() fit(X_all, y_cls, split_rule = "entropy"),
	ordered = function() fit(X_all, y_all, factors = "ordered"),
	ordered_classes = function() fit(X_all, y_two, factors = "ordered"),
	monotone = function() fit(X_all, y_two, monotone = c(a = 1)),
	constraints = function() fit(X_all, y_all, interaction_constraints = list(c("a", "b"), c("c", "f"))),
	penalty = function() fit(X_all, y_all, feature_penalty = 0.5),
	trimmed = function() prune_YARF_model(fit(X_all, y_all), prune = "alpha", alpha = 1),
	shrunk = function() YARF_shrink(fit(X_all, y_all), 10),
	pruned = function(){
		mod = fit(X_all, y_all)
		prune_YARF_model(mod, script$prune)
		mod
	},
	merged = function() quiet(YARF_merge(fit(X_all, y_all), fit(X_all, y_all, seed = 2))),
	imported = function() round_trip(fit(X_all, y_cls)),
	given = function(){
		set.seed(3)
		fit(X_all, y_all, bootstrap_indices = replicate(20, sample(n, n, TRUE), simplify = FALSE))
	},
	honest = function(){
		set.seed(3)
		halves = replicate(20, sample(n, 100), simplify = FALSE)
		fit(X_all, y_all, bootstrap_indices = lapply(halves, head, 50), other_indices = lapply(halves, tail, 50))
	},
	honest_trees = function() fit(X_all, y_all, honest = TRUE),
	updated = function() YARF_update(fit(X_all[1 : 140, ], y_all[1 : 140]), X_all[141 : 150, ], y_all[141 : 150], remove = 1 : 5),
	updated_trees = function() YARF_update(fit(X_reg[1 : 140, ], y_all[1 : 140], poisson_bootstrap = TRUE), X_reg[141 : 150, ], y_all[141 : 150], remove = 1 : 5),
	custom_splits = function() fit(X_all[, c("b", "a", "c")], y_all, split_candidates_script = script$thresholds, split_direction_script = script$sides),
	custom_aggregation = function() fit(X_all, y_all, aggregation_script = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return y_hats[0]; }")),
	custom_cost = function() fit(X_all, y_all, oob_cost_calculation_script = js("function oobCost(y_hat, y) { return Math.abs(y_hat - y); }")),
	several_numbers = function() suppressMessages(fit(X_all, y_all, node_assign_script = script$pairs)))
#what cannot be, and why: a part of the message
errors = list(permutation = c(several_numbers = "oob_cost_calculation_script"), conditional = c(several_numbers = "oob_cost_calculation_script"),
	sobol = c(several_numbers = "node_assign_script", custom_aggregation = "aggregation_script"))
no_standard_errors = c("pruned", "given", "honest")

for (kind in names(forests)) test_that(paste("all types of importance work for the forest", kind), {
	mod = forests[[kind]]()
	for (type in YARF:::cpp_importance_types()){
		if (kind %in% names(errors[[type]])){
			expect_error(YARF_importance(mod, type = type), errors[[type]][[kind]], info = type)
			next
		}
		result = YARF_importance(mod, type = type)
		expect_true(all(is.finite(result$table$importance)), info = type)
		expect_setequal(result$table$name, names(mod$X))
		if ("const" %in% names(mod$X)) expect_identical(result$table$importance[result$table$name == "const"], 0, info = type)
		expect_true("a" %in% head(result$table$name, 2) || kind %in% c("custom_splits", "custom_aggregation", "poisson", "ordered_classes"), info = type)
		expect_true(is.finite(result$loss) || kind == "several_numbers", info = type)
		expect_identical(with_cores(3, YARF_importance(mod, type = type)), result, info = type)
		if (kind %in% no_standard_errors){
			expect_error(YARF_importance(mod, type = type, num_subsamples = 3), "pruned|indices", info = type)
		} else {
			expect_true(all(is.finite(YARF_importance(mod, type = type, num_subsamples = 3)$table$standard_error)), info = type)
		}
	}
})

for (kind in names(forests)) test_that(paste("Local MDI+ works for the forest", kind), {
	mod = forests[[kind]]()
	if (kind == "custom_splits"){
		expect_error(predict(mod, mod$X, type = "mdi_plus"), "several columns")
		return()
	}
	values = predict(mod, mod$X[1 : 40, ], type = "mdi_plus")
	expect_true(all(is.finite(values)))
	expect_true(all(is.finite(attr(values, "baseline"))))
	expect_identical(with_cores(3, predict(mod, mod$X[1 : 40, ], type = "mdi_plus")), values)
	if (mod$pred_type == "classification"){
		expect_equal(unname(apply(values, 1 : 2, sum)), matrix(0, 40, ncol(mod$X)))
		values = values[, , 1]
	}
	if ("const" %in% names(mod$X)) expect_true(all(values[, "const"] == 0))
	expect_gt(mean(abs(values[, "a"])), 0)
})
