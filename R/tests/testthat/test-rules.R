set.seed(4)
X_rules = data.frame(size = round(runif(300, 20, 200)), age = round(rexp(300, 1 / 30)), area = factor(sample(c("center", "hills", "suburb"), 300, TRUE)), noise = round(rnorm(300), 2))
y_rules = 100 * (X_rules$size > 100) + 40 * (X_rules$area == "center") + rnorm(300, sd = 15)

test_that("rules, their means and their weights are those of a direct calculation", {
	mod = fit(X_rules, y_rules, weights = rep(c(1, 2, 0), 100))
	w = rep(c(1, 2, 0), 100)
	result = YARF_rules(mod, num_trees = 200, min_frequency = 0.1)
	rules = result$rules
	expect_true(nrow(rules) >= 3 && nrow(rules) <= 25)
	expect_true(all(rules$frequency > 0.1) && !is.unsorted(-rules$frequency))
	one = match(1, tabulate(result$conditions$rule) * (result$conditions$feature[match(seq_len(nrow(rules)), result$conditions$rule)] == 1)) #a rule on the size alone
	condition = result$conditions[result$conditions$rule == one, ]
	expect_identical(rules$rule[one], paste("size", if (condition$below) "<" else ">=", condition$value))
	expect_true(any(grepl("center", rules$rule)))
	holds = predict(result, type = "rules")
	expect_identical(unname(colSums(holds[w > 0, ])), as.numeric(rules$num_true))
	expect_equal(unname(holds[, one]), (X_rules$size < condition$value) == condition$below)
	expect_equal(rules$if_true, unname(apply(holds, 2, function(h) weighted.mean(y_rules[h], w[h]))))
	expect_equal(rules$if_false, unname(apply(holds, 2, function(h) weighted.mean(y_rules[!h], w[!h]))))
	#splits are at the quantiles
	sizes = sort(X_rules$size)
	expect_true(all(result$conditions$value[result$conditions$feature == 1] %in% sizes[1 + 30 * 1 : 9]))
	#no rule is a combination of others
	expect_equal(qr(cbind(1, holds[w > 0, ]))$rank, 1 + nrow(rules))
	#the weights are the best ones that are not negative: the conditions of Karush, Kuhn and Tucker
	G = t(t(holds) * rules$if_true + t(!holds) * rules$if_false)
	expect_equal(predict(result), drop(result$constant + G %*% rules$weight))
	r = y_rules - predict(result)
	expect_equal(sum(w * r), 0, tolerance = 1e-6)
	slope = drop(crossprod(G, w * r)) / sum(w) - result$penalty * rules$weight
	expect_true(all(rules$weight >= 0))
	expect_lt(max(abs(slope[rules$weight > 0])), 1e-3)
	expect_lt(max(slope[rules$weight == 0], -1), 1e-3)
	expect_identical(with_cores(3, YARF_rules(mod, num_trees = 200, min_frequency = 0.1))$rules, rules)
	skip_if_not_installed("glmnet")
	reference = glmnet::glmnet(G, y_rules, weights = w, alpha = 0, lambda = result$penalty * c(100, 10, 1), lower.limits = 0, standardize = FALSE, thresh = 1e-14, family = gaussian())
	expect_equal(unname(drop(as.matrix(predict(reference, G, s = result$penalty)))), predict(result), tolerance = 0.01)
})

test_that("the frequency of a rule is the share of the trees that have it", {
	#two values each, so the trees of an ordinary forest have the same splits
	X = data.frame(a = rbinom(200, 1, 0.5), b = rbinom(200, 1, 0.5), c = rbinom(200, 1, 0.5))
	y = X$a + X$b + rnorm(200)
	rules = YARF_rules(fit(X, y), num_trees = 3000, min_frequency = 0)$rules
	mod = fit(X, y, max_depth = 3, num_trees = 3000, seed = 5)
	at_root = mean(vapply(1 : 3000, function(t) tree_table(mod, t)$split_attribute[1] == 1, NA))
	expect_lt(abs(rules$frequency[rules$rule == "a < 1"] - at_root), 0.05)
})

test_that("the threshold is chosen by cross-validation", {
	mod = fit(X_rules, y_rules)
	result = YARF_rules(mod, num_trees = 200)
	tried = result$tried
	expect_false(is.unsorted(tried$num_rules))
	expect_true(all(tried$stability >= 0 & tried$stability <= 1))
	distance = tried$unexplained^2 + (0.9 - tried$stability)^2
	expect_identical(result$min_frequency, tried$min_frequency[which.min(distance)])
	expect_identical(nrow(result$rules), tried$num_rules[which.min(distance)])
	expect_lt(min(tried$unexplained), 0.4)
	expect_identical(with_cores(3, YARF_rules(mod, num_trees = 200))$tried, tried)
	expect_output(print(result), "if size .*unexplained")
	expect_false(identical(YARF_rules(mod, num_trees = 200, seed = 9)$tried, tried))
	expect_lte(nrow(YARF_rules(mod, num_trees = 200, max_rules = 3)$rules), 3)
	expect_false(any(grepl("&", YARF_rules(mod, num_trees = 100, depth = 1, min_frequency = 0)$rules$rule)))
})

test_that("rules for two classes, missing values and all kinds of models", {
	y = factor(ifelse(y_rules > 70, "dear", "cheap"))
	X = X_rules
	X$size[1 : 60] = NA
	X$age[rep(c(TRUE, FALSE), 150)] = NA
	mod = fit(X, y)
	result = YARF_rules(mod, num_trees = 200)
	prob = predict(result, X, type = "prob")
	expect_true(all(prob >= 0 & prob <= 1))
	expect_identical(levels(predict(result, X)), levels(y))
	expect_gt(mean(predict(result, X) == y), 0.75)
	expect_true(any(grepl("missing|known", YARF_rules(mod, num_trees = 100, min_frequency = 0)$rules$rule)))
	for (arguments in list(list(clusters = rep(1 : 100, 3)), list(strata = rep(1 : 2, 150), sample_sizes = c(50, 60)), list(split_rule = "extratrees"), list(class_weights = "balanced"), list(feature_weights = c(age = 3)), list(replace = FALSE, sample_fraction = 0.5),
			list(monotone = c(size = -1)), list(interaction_constraints = list("size", c("age", "area"))), list(feature_penalty = 0.5), list(min_leaf_size = 20), list(max_leaves = 3))){
		rules = YARF_rules(do.call(fit, c(list(X, y), arguments)), num_trees = 60)$rules
		expect_gt(nrow(rules), 0)
		if ("interaction_constraints" %in% names(arguments)) expect_false(any(grepl("size.*&.*(age|center|hills|suburb)", rules$rule)))
	}
	expect_identical(YARF_rules(round_trip(mod), num_trees = 200)$rules, result$rules)
	expect_equal(nrow(YARF_rules(fit(X, rep(3, 300)), num_trees = 20)$rules), 0) #nothing to split
	expect_equal(predict(YARF_rules(fit(X, rep(3, 300)), num_trees = 20)), rep(3, 300))
	expect_error(YARF_rules(fit(X_reg, y_cls)), "two classes")
	expect_error(YARF_rules(fit(X, y, factors = "ordered")), "dummies")
	expect_error(YARF_rules(fit(X_reg, y_reg, bootstrap_indices = same_rows(20))), "bootstrap_indices")
	expect_error(YARF_rules(fit(X_reg, y_reg, mtry_script = js("function tryVars(node) { return [0]; }"))), "custom functions")
	expect_error(predict(YARF_rules(fit(X_reg, y_reg), num_trees = 20), type = "prob"), "classifications")
})
