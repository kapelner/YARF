data = data.frame(X_miss, f = factor(c("u", "v", "w"))[1 + X_reg$c %% 3])
total = function(shap) attr(shap, "baseline") + rowSums(shap)

test_that("the values of a regression add up to the predictions", {
	for (weights in list(NULL, rep(c(0, 1, 2.5), 50))){
		mod = fit(data, y_reg + (data$f == "u"), weights = weights)
		shap = predict(mod, data, type = "shap")
		expect_identical(dimnames(shap), list(NULL, names(data)))
		expect_equal(total(shap), predict(mod, data))
		expect_identical(with_cores(3, predict(mod, data, type = "shap")), shap)
		#the average prediction for the samples of the trees
		in_samples = sapply(1 : mod$num_trees, function(t){
			rows = mod$bootstrap_indices[[t]]
			stats::weighted.mean(YARF_predict_all_trees(mod, data)[rows, t], if (is.null(weights)) rep(1, n) else weights[rows])
		})
		expect_equal(attr(shap, "baseline"), mean(in_samples))
	}
	#a column that no tree uses gets nothing, and one that does not matter gets little
	mod = fit(cbind(X_reg, one = 1), y_reg, num_trees = 100)
	shap = predict(mod, cbind(X_reg, one = 1), type = "shap")
	expect_true(all(shap[, "one"] == 0))
	expect_equal(names(sort(colMeans(abs(shap))))[1 : 2], c("one", "c"))
	mod = YARF_shrink(prune_YARF_model(mod, prune = "alpha", alpha = 0.5), 10)
	expect_equal(total(predict(mod, mod$X, type = "shap")), predict(mod, mod$X))
})

test_that("those of a classification add up to the probabilities of the classes", {
	mod = fit(data, y_cls, weights = rep(1 : 3, 50))
	shap = predict(mod, data[1 : 20, ], type = "shap")
	expect_identical(dimnames(shap), list(NULL, names(data), levels(y_cls)))
	probabilities = sapply(levels(y_cls), function(class) rowMeans(sapply(1 : mod$num_trees, function(t){
		ids = YARF:::cpp_forest_node_ids(YARF:::forest_pointer(mod), mod$model_matrix_training_data[1 : 20, ], FALSE, 1L)[, t]
		sapply(ids, function(id) { rows = node_rows(mod, t, id); sum(((rows - 1) %% 3 + 1)[y_cls[rows] == class]) / sum((rows - 1) %% 3 + 1) })
	})))
	expect_equal(unname(sweep(apply(shap, c(1, 3), sum), 2, attr(shap, "baseline"), "+")), unname(probabilities))
	expect_equal(apply(shap, 1 : 2, sum), matrix(0, 20, 4, dimnames = list(NULL, names(data))))
	expect_equal(sum(attr(shap, "baseline")), 1)
})

test_that("formulas, one row and custom functions", {
	mod = fit(y ~ log(b + 1) + a, data = data.frame(X_reg, y = y_reg))
	shap = predict(mod, X_reg[3, ], type = "shap")
	expect_identical(colnames(shap), c("log(b + 1)", "a"))
	expect_equal(total(shap), predict(mod, X_reg[3, ]))
	#a custom split on one column belongs to it, one on two to none
	split = function(features) fit(X_reg, y_reg, mtry = 0, num_trees = 3, split_candidates_script = js(paste0("function trySplits(node) { return [{features: [", features, "], values: [2 * node.tree.rng.rand() - 1]}]; }")),
		split_direction_script = js("function goesRight(x, split) { return x[0] > split.values[0]; }"))
	mod = split("0")
	shap = predict(mod, X_reg, type = "shap")
	expect_equal(total(shap), predict(mod, X_reg))
	expect_true(all(shap[, c("b", "c")] == 0))
	expect_error(predict(split("0, 1"), X_reg, type = "shap"), "several columns")
	expect_error(predict(fit(X_reg, y_reg, aggregation_script = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }")), X_reg, type = "shap"), "custom function")
	expect_error(predict(mod, X_reg, type = "votes"), "type")
})
