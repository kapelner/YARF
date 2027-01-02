#Causal forests: YARF_causal(), its predictions, averages and test

set.seed(5)
n_causal = 300
X_causal = data.frame(a = round(runif(n_causal), 3), b = round(runif(n_causal), 3), f = factor(sample(c("u", "v", "w"), n_causal, TRUE)))
e_causal = 0.3 + 0.4 * X_causal$b
w_causal = as.numeric(runif(n_causal) < e_causal)
effect_causal = ifelse(X_causal$a > 0.5, 3, 0)
y_causal = round(2 * X_causal$b + w_causal * effect_causal + rnorm(n_causal, sd = 0.5), 3)
new_causal = data.frame(a = c(0.1, 0.3, 0.7, 0.9), b = 0.5, f = factor(c("u", "v", "w", "u")))
causal = function(..., num_trees = 60, seed = 1) quiet(YARF_causal(..., num_trees = num_trees, seed = seed, verbose = FALSE))
few = list(num_trees = 50)
#the slope of y~ on w~ with the weights of the forest, from the rows in the leaves.
effects_by_hand = function(mod, new, weights = rep(1, mod$n)){
	forest = mod$forest
	ids = cpp_forest_node_ids(YARF:::forest_pointer(forest), new, FALSE, 1L)
	y = mod$y - mod$y_hat
	w = mod$treatment - mod$propensity
	sapply(seq_len(nrow(new)), function(i){
		alpha = numeric(mod$n)
		trees = 0
		for (t in seq_len(forest$num_trees)){
			rows = node_rows(forest, t, ids[i, t])
			alpha[rows] = alpha[rows] + weights[rows] / sum(weights[rows])
			trees = trees + 1
		}
		fit = lm(y ~ w, weights = alpha / trees, subset = alpha > 0)
		coef(fit)[[2]]
	})
}

test_that("the effects are slopes with the weights of an honest forest for y~ / w~", {
	mod = causal(X_causal, y_causal, w_causal)
	expect_s3_class(mod, "YARF_causal")
	expect_false(inherits(mod, "YARF"))
	first = function(response, seed) fit(X_causal, response, honest = TRUE, nodesize = 6, mtry = "all", num_trees = 500, seed = seed)$y_oob
	expect_identical(mod$y_hat, first(y_causal, 2))
	expect_identical(mod$propensity, first(w_causal, 3))
	w = w_causal - mod$propensity
	forest = fit(X_causal, (y_causal - mod$y_hat) / w, weights = w^2, honest = TRUE, nodesize = 20, min_leaf_size = 10, mtry = "all", num_trees = 60, calculate_oob_error = FALSE)
	expect_equal(predict(mod$forest, new_causal), predict(forest, new_causal))
	expect_equal(predict(mod, new_causal), effects_by_hand(mod, new_causal))
	expect_identical(with_cores(3, causal(X_causal, y_causal, w_causal))$effects_oob, mod$effects_oob)
	expect_lt(mean(abs(mod$effects_oob - effect_causal)), 0.6)
})

test_that("weights count in all forests and in the slopes", {
	v = rep(c(1, 2, 0), n_causal / 3)
	mod = causal(X_causal, y_causal, w_causal, weights = v)
	expect_equal(predict(mod, new_causal), effects_by_hand(mod, new_causal, weights = v))
	expect_identical(mod$y_hat, fit(X_causal, y_causal, honest = TRUE, nodesize = 6, mtry = "all", num_trees = 500, seed = 2, weights = v)$y_oob)
	#an observation without weight does not count
	other = replace(y_causal, v == 0, 1e4)
	again = causal(X_causal, other, w_causal, weights = v)
	expect_equal(predict(again, new_causal), predict(mod, new_causal))
	expect_equal(YARF_average_effect(again)$estimate, YARF_average_effect(mod)$estimate)
	expect_equal(unclass(YARF_average_effect(causal(X_causal, y_causal, w_causal, weights = 4 * v)))[1 : 4], unclass(YARF_average_effect(mod))[1 : 4])
})

test_that("out-of-bag effects do not know the observation nor its cluster", {
	groups = rep(seq_len(n_causal / 5), each = 5)
	mod = causal(X_causal, y_causal, w_causal, clusters = groups, y_hat = 1, propensity = 0.5)
	for (rows in list(1 : 5, 101 : 105)){
		other = causal(X_causal, replace(y_causal, rows, 1e5), w_causal, clusters = groups, y_hat = 1, propensity = 0.5, outcome_forest = list())
		#trees that have the cluster split at other places, but those without it are the same
		expect_equal(other$effects_oob[rows], mod$effects_oob[rows])
	}
	expect_identical(mod$y_hat, rep(1, n_causal))
	expect_null(causal(X_causal, y_causal, w_causal)$clusters)
	#and the first two forests
	first = causal(X_causal, y_causal, w_causal, clusters = groups)
	other = causal(X_causal, replace(y_causal, 1 : 5, 1e5), w_causal, clusters = groups)
	expect_equal(other$y_hat[1 : 5], first$y_hat[1 : 5])
})

test_that("average effects are those of their formulas", {
	mod = causal(X_causal, y_causal, w_causal)
	e = mod$propensity
	tau = mod$effects_oob
	w = w_causal - e
	errors = y_causal - mod$y_hat - w * tau
	scores = tau + w / (e * (1 - e)) * errors
	all = YARF_average_effect(mod)
	expect_equal(all$estimate, mean(scores))
	expect_equal(all$se, sd(scores) / sqrt(n_causal))
	expect_equal(c(all$lwr, all$upr), all$estimate + c(-1, 1) * qnorm(0.975) * all$se)
	expect_equal(YARF_average_effect(mod, level = 0.9)$upr, all$estimate + qnorm(0.95) * all$se)
	treated = w_causal == 1
	#what the treated would have without the treatment
	left = y_causal - (mod$y_hat - e * tau)
	expect_equal(YARF_average_effect(mod, "treated")$estimate, mean(left[treated]) - weighted.mean(left[!treated], (e / (1 - e))[!treated]))
	left = y_causal - (mod$y_hat + (1 - e) * tau)
	expect_equal(YARF_average_effect(mod, "control")$estimate, weighted.mean(left[treated], ((1 - e) / e)[treated]) - mean(left[!treated]))
	expect_equal(YARF_average_effect(mod, "overlap")$estimate, coef(lm(I(y_causal - mod$y_hat) ~ w))[[2]])
	for (target in c("all", "treated", "control", "overlap")){
		found = YARF_average_effect(mod, target)
		expect_lt(abs(found$estimate - 1.5), 5 * found$se)
		expect_output(print(found), "95% confidence interval")
	}
	groups = rep(seq_len(n_causal / 5), each = 5)
	clustered = causal(X_causal, y_causal, w_causal, clusters = groups)
	w = w_causal - clustered$propensity
	scores = clustered$effects_oob + w / (clustered$propensity * (1 - clustered$propensity)) * (y_causal - clustered$y_hat - w * clustered$effects_oob)
	G = n_causal / 5
	expect_equal(YARF_average_effect(clustered)$se, sqrt(sum(tapply(scores - mean(scores), groups, sum)^2) * G / (G - 1)) / n_causal)
})

test_that("the test finds differences, and the table is a regression of the scores", {
	mod = causal(X_causal, y_causal, w_causal)
	test = YARF_heterogeneity(mod, num_trees = 50)
	expect_lt(test$p_value, 1e-4)
	expect_length(test$statistics, 4)
	#with few observations, the first forest has no split, so that all its effects are the same
	expect_equal(test$statistic, sum(test$statistics, na.rm = TRUE) / sqrt(sum(!is.na(test$statistics))))
	expect_equal(test$p_value, pnorm(test$statistic, lower.tail = FALSE))
	expect_output(print(test), "They do")
	expect_identical(test$table$feature, c("(average)", "a", "b", "f_v", "f_w"))
	w = w_causal - mod$propensity
	scores = mod$effects_oob + w / (mod$propensity * (1 - mod$propensity)) * (y_causal - mod$y_hat - w * mod$effects_oob)
	expect_equal(test$table$estimate[-1], unname(coef(lm(scores ~ a + b + f, X_causal)))[-1])
	expect_equal(test$table$estimate[1], mean(scores))
	expect_identical(YARF_heterogeneity(mod, "a", 50)$table$feature, c("(average)", "a"))
	expect_identical(with_cores(3, YARF_heterogeneity(mod, num_trees = 50)), test)
	same = causal(X_causal, 2 * X_causal$b + w_causal + round(rnorm(n_causal, sd = 0.5), 3), w_causal)
	expect_gt(YARF_heterogeneity(same, num_trees = 50)$p_value, 0.001)
	expect_error(YARF_heterogeneity(mod, "z"), "z")
})

test_that("treatments with names, numbers, and responses of two classes", {
	named = causal(X_causal, y_causal, factor(w_causal, labels = c("old", "new")))
	mod = causal(X_causal, y_causal, w_causal)
	expect_identical(named$effects_oob, mod$effects_oob)
	expect_identical(named$arms, c("old", "new"))
	expect_identical(causal(X_causal, y_causal, w_causal == 1)$effects_oob, mod$effects_oob)
	expect_output(print(named), "new \\(")
	dose = round(X_causal$b + rnorm(n_causal), 2)
	mod = causal(X_causal, 2 * dose + X_causal$b, dose)
	expect_null(mod$arms)
	expect_length(mod$treatment_variance, n_causal)
	expect_lt(abs(YARF_average_effect(mod)$estimate - 2), 0.2)
	expect_lt(abs(YARF_average_effect(mod, "overlap")$estimate - 2), 0.2)
	expect_error(YARF_average_effect(mod, "treated"), "two arms")
	expect_output(print(mod), "a number")
	yes = causal(X_causal, y_causal > 1, w_causal)
	expect_true(all(abs(yes$effects_oob) <= 1.2, na.rm = TRUE))
	expect_identical(yes$effects_oob, causal(X_causal, as.numeric(y_causal > 1), w_causal)$effects_oob)
	#missing features
	missing = X_causal
	missing$a[1 : 40] = NA
	expect_false(anyNA(predict(causal(missing, y_causal, w_causal), missing)))
})

test_that("standard errors, and effects that are all the same", {
	mod = causal(X_causal, y_causal, w_causal, num_trees = 600)
	found = predict(mod, new_causal, se = TRUE)
	expect_identical(found$fit, predict(mod, new_causal))
	expect_identical(with_cores(3, predict(mod, new_causal, se = TRUE)), found)
	expect_true(all(found$se.fit > 0 & found$se.fit < 1))
	expect_length(predict(mod, X_causal[1 : 40, ], se = TRUE, se_calibrate = TRUE)$se.fit, 40)
	#with too few trees, some are missing, and a warning says how many
	few_trees = causal(X_causal, y_causal, w_causal, num_trees = 30)
	said = NULL
	errors = withCallingHandlers(predict(few_trees, X_causal, se = TRUE), warning = function(w){
		said <<- c(said, conditionMessage(w))
		invokeRestart("muffleWarning")
	})$se.fit
	expect_gt(sum(is.na(errors)), 0)
	expect_match(said, paste("The variances of", sum(is.na(errors)), "of 300 rows"), all = FALSE)
	few_trees$forest = YARF_add_trees(few_trees$forest, 570)
	expect_equal(predict(few_trees, new_causal, se = TRUE), found)
	#no errors at all
	exact = causal(X_causal, 3 * w_causal, w_causal, y_hat = 3 * e_causal, propensity = e_causal)
	expect_equal(exact$effects_oob, rep(3, n_causal))
	expect_equal(YARF_average_effect(exact)$estimate, 3)
	expect_equal(suppressWarnings(predict(exact, new_causal, se = TRUE))$se.fit, rep(0, 4), tolerance = 1e-6)
})

test_that("rare treatments and propensities of 0 and 1", {
	rare = replace(numeric(n_causal), seq(1, n_causal, 20), 1)
	expect_warning(mod <- YARF_causal(X_causal, y_causal, rare, num_trees = 60, seed = 1, verbose = FALSE), "propensity below 0.05")
	expect_true(all(is.finite(predict(mod, new_causal))))
	expect_output(print(mod), "overlap")
	expect_warning(mod <- causal(X_causal, y_causal, rare, propensity = replace(rep(0.05, n_causal), 1, 0)), "same arm")
	expect_warning(found <- YARF_average_effect(mod), "below 0.001")
	expect_true(is.finite(found$estimate))
	expect_error(causal(X_causal, y_causal, w_causal, propensity = w_causal), "fully known")
})

test_that("arguments", {
	expect_error(YARF_causal(X_causal, y_causal), "treatment")
	expect_error(causal(X_causal, y_causal, rep(1, n_causal)), "same 'treatment'")
	expect_error(causal(X_causal, y_causal, X_causal$f), "two levels")
	expect_error(causal(X_causal, y_causal, replace(w_causal, 3, NA)), "missing")
	expect_error(causal(X_causal, replace(y_causal, 3, NA), w_causal), "missing")
	expect_error(causal(X_causal, factor(y_causal > 1), w_causal), "numeric")
	expect_error(causal(X_causal, y_causal[-1], w_causal), "one for each")
	expect_error(causal(X_causal, y_causal, w_causal, propensity = 1.5), "between 0 and 1")
	expect_error(causal(X_causal, y_causal, w_causal, nodsize = 3), "nodsize")
	expect_error(causal(X_causal, y_causal, w_causal, outcome_forest = list(nodsize = 3)), "nodsize")
	expect_error(causal(X_causal, y_causal, w_causal, outcome_forest = list(weights = 3)), "weights")
	expect_error(causal(X_causal, y_causal, w_causal, outcome_forest = list(3)), "names")
	expect_error(causal(X_causal, y_causal, w_causal, y_hat = 0, outcome_forest = few), "no effect")
	expect_error(causal(X_causal, y_causal, w_causal, propensity = 0.5, propensity_forest = few), "no effect")
	expect_error(causal(X_causal, y_causal, w_causal, aggregation_script = "x"), "outcome_forest")
	expect_error(causal(X_causal, y_causal, w_causal, monotone = c(a = 1)), "monotone")
	expect_error(causal(X_causal, y_causal, w_causal, split_rule = "absolute"), "split_rule")
	expect_error(causal(X_causal, y_causal, w_causal, wait = FALSE), "wait")
	expect_error(causal(X_causal, y_causal, w_causal, oob_gap = 5), "oob_gap")
	mod = causal(X_causal, y_causal, w_causal)
	expect_error(predict(mod, new_causal, type = "prob"), "type")
	expect_error(predict(mod, new_causal, se_calibrate = TRUE), "no effect")
	expect_error(YARF_average_effect(mod, "everybody"), "target")
	expect_error(YARF_average_effect(mod, level = 1), "level")
	expect_error(YARF_average_effect(mod$forest), "YARF_causal")
	expect_error(YARF_importance(mod), "YARF_causal")
	expect_s3_class(YARF_importance(mod$forest), "YARF_importance")
	#settings reach their forests
	mod = causal(X_causal, y_causal, w_causal, nodesize = 50, split_rule = "extratrees", outcome_forest = c(few, nodesize = 30), propensity_forest = few)
	expect_identical(mod$y_hat, fit(X_causal, y_causal, honest = TRUE, nodesize = 30, mtry = "all", num_trees = 50, seed = 2)$y_oob)
	expect_equal(mod$forest$nodesize, 50)
})

test_that("models are saved", {
	mod = causal(X_causal, y_causal, w_causal, serialize = TRUE)
	file = tempfile()
	saveRDS(mod, file)
	back = readRDS(file)
	expect_identical(predict(back, new_causal), predict(mod, new_causal))
	expect_identical(YARF_average_effect(back), YARF_average_effect(mod))
	expect_identical(YARF_heterogeneity(back, num_trees = 50), YARF_heterogeneity(mod, num_trees = 50))
})

test_that("custom functions: splits in all forests, the others in the first two", {
	usual = causal(X_causal, y_causal, w_causal)
	same = causal(X_causal, y_causal, w_causal, outcome_forest = list(node_assign_script = js("function assignYhatToNode(node) { return node.y_mean(); }")))
	expect_equal(same$effects_oob, usual$effects_oob)
	mean_of_trees = js("function aggregateYhatsIntoOneYhat(y_hats) { let sum = 0; for (const y of y_hats) sum += y; return sum / y_hats.length; }")
	same = causal(X_causal, y_causal, w_causal, outcome_forest = list(aggregation_script = mean_of_trees), propensity_forest = list(aggregation_script = mean_of_trees))
	expect_equal(same$effects_oob, usual$effects_oob)
	#the cost sees y~ / w~ and the weights w~^2
	cost = js("function nodeCost(node) { const y = node.node_ys(), w = node.weights(); let total = 0, sum = 0, sse = 0;
		for (let i = 0; i < y.length; i++) { total += w[i]; sum += w[i] * y[i]; }
		for (let i = 0; i < y.length; i++) sse += w[i] * (y[i] - sum / total) ** 2;
		return sse; }")
	expect_equal(causal(X_causal, y_causal, w_causal, cost_single_node_calc_script = cost)$effects_oob, usual$effects_oob)
	skip_if_no_compiler()
	in_cpp = "double nodeCost(Node& node) { const VectorXd y = node.node_ys(), w = node.weights(); const double mean = w.dot(y) / w.sum(); return (w.array() * (y.array() - mean).square()).sum(); }"
	expect_equal(causal(X_causal, y_causal, w_causal, cost_single_node_calc_script = in_cpp)$effects_oob, usual$effects_oob)
	in_cpp = causal(X_causal, y_causal, w_causal, outcome_forest = list(node_assign_script = "double assignYhatToNode(Node& node) { return node.y_mean(); }"))
	expect_equal(in_cpp$effects_oob, usual$effects_oob)
})
