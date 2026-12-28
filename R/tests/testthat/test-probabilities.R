#the mean over the trees of the shares of the classes in the leaves, slowly
shares_by_hand = function(mod, data, weights = rep(1, mod$n), only = function(t, i) TRUE){
	ids = YARF:::cpp_forest_node_ids(YARF:::forest_pointer(mod), YARF:::pre_process_new_data(data, mod), FALSE, 1L)
	t(sapply(1 : nrow(data), function(i){
		of_trees = lapply(Filter(function(t) only(t, i), 1 : mod$num_trees), function(t){
			rows = node_rows(mod, t, ids[i, t])
			sums = tapply(weights[rows], factor(mod$y[rows], 1 : 3), sum, default = 0)
			sums / sum(sums)
		})
		Reduce(`+`, of_trees) / length(of_trees)
	}))
}

test_that("probabilities are the shares of the classes in the leaves", {
	X = cbind(X_miss, f = factor(rep(c("u", "v", "w"), n / 3)))
	w = rep(c(0.5, 2, 1), n / 3)
	for (weights in list(NULL, w)){
		mod = fit(X, y_cls, weights = weights, nodesize = 5)
		p = predict(mod, X[1 : 40, ], type = "prob")
		expect_identical(dimnames(p), list(NULL, levels(y_cls)))
		expect_equal(rowSums(p), rep(1, 40))
		expect_equal(unname(p), unname(shares_by_hand(mod, X[1 : 40, ], if (is.null(weights)) rep(1, n) else weights)))
		expect_identical(predict(mod, X, type = "response"), predict(mod, X))
		expect_identical(p, with_cores(4, predict(mod, X[1 : 40, ], type = "prob")))
	}
	expect_error(predict(mod, X, type = "votes"), "type")
	expect_error(predict(fit(X_reg, y_reg), X_reg, type = "prob"), "regression")
})

test_that("the out-of-bag probabilities have their scores", {
	mod = fit(X_reg, y_cls, nodesize = 3)
	expect_null(mod$prob_oob)
	mod = quiet(YARF_update_with_oob_results(mod, probabilities = TRUE))
	oob = shares_by_hand(mod, X_reg, only = function(t, i) !(i %in% mod$bootstrap_indices[[t]]))
	expect_equal(unname(mod$prob_oob), unname(oob))
	of_class = mod$prob_oob[cbind(1 : n, as.integer(y_cls))]
	expect_equal(mod$log_score_oob, mean(-log(pmax(of_class, .Machine$double.eps))))
	expect_equal(mod$brier_score_oob, mean(rowSums((mod$prob_oob - (outer(as.integer(y_cls), 1 : 3, `==`)))^2)))
	expect_identical(mod$num_zero_prob_oob, sum(of_class == 0))
	expect_output(print(mod), "Brier score")
	expect_null(quiet(YARF_update_with_oob_results(mod))$prob_oob)
	valid = quiet(YARF_update_with_oob_validation_results(mod, 0.6, probabilities = TRUE))
	expect_equal(nrow(valid$prob_oob), 90)
	expect_equal(nrow(quiet(YARF_update_with_oob_test_results(valid))$prob_oob), 60)
	expect_error(YARF_update_with_oob_results(fit(X_reg, y_reg), probabilities = TRUE), "regression")
	#observations in all samples
	few = quiet(YARF_update_with_oob_results(fit(X_reg, y_cls, num_trees = 2), probabilities = TRUE))
	expect_identical(is.na(few$prob_oob[, 1]), is.na(few$y_oob))
})

test_that("probabilities outlive files, and use only the trees that pass a test", {
	mod = quiet(YARF_update_with_oob_results(fit(X_miss, y_cls), probabilities = TRUE))
	back = quiet(round_trip(mod))
	for (part in c("prob_oob", "log_score_oob", "brier_score_oob", "num_zero_prob_oob")) expect_identical(back[[part]], mod[[part]])
	expect_identical(predict(back, X_miss, type = "prob"), predict(mod, X_miss, type = "prob"))
	quiet(YARF_serialize(mod))
	file = tempfile(); saveRDS(mod, file)
	expect_identical(predict(readRDS(file), X_miss, type = "prob"), predict(mod, X_miss, type = "prob"))
	third = js("function predictIf(leaf) { return leaf.tree.tree_num == 2; }")
	expect_equal(unname(predict_if(mod, X_miss, third, type = "prob")), unname(shares_by_hand(mod, X_miss, only = function(t, i) t == 3)))
	expect_warning(none <- predict_if(mod, X_miss, js("function predictIf(leaf) { return false; }"), type = "prob"), "No tree passed")
	expect_true(all(is.na(none)))
})

test_that("custom predictions do not matter, which is said", {
	mod = fit(X_reg, y_cls)
	p = predict(mod, X_reg, type = "prob")
	mod = YARF_set_aggregation_method(mod, js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return 1; }"))
	expect_warning(same <- predict(mod, X_reg, type = "prob"), "aggregation_script")
	expect_identical(same, p)
	several = suppressMessages(fit(X_reg, y_cls, node_assign_script = js("function assignYhatToNode(node) { return [1, 2]; }")))
	expect_warning(p <- predict(several, X_reg, type = "prob"), "node_assign_script")
	expect_equal(rowSums(p), rep(1, n))
	skip_if_no_compiler()
	several = suppressMessages(fit(X_reg, y_cls, node_assign_script = "std::vector<double> assignYhatToNode(Node& node) { return {1, 2}; }"))
	expect_identical(suppressWarnings(predict(several, X_reg, type = "prob")), p)
})
