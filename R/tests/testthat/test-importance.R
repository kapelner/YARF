X_imp = data.frame(a = X_miss$a, b = X_reg$b, f = factor(rep(c("u", "v", "w"), n / 3)), const = 1)
y_imp = 3 * X_reg$a + 4 * (X_imp$f == "v") + X_reg$b / 100

test_that("the importance is a table with one row for each variable, whatever the type", {
	mod = fit(X_imp, y_imp, num_trees = 50)
	result = YARF_importance(mod)
	expect_s3_class(result, "YARF_importance")
	expect_identical(names(result), c("table", "type", "loss", "unit"))
	expect_identical(names(result$table), c("name", "importance", "standard_error", "features"))
	expect_setequal(result$table$name, names(X_imp))
	expect_setequal(result$table$name[1 : 2], c("a", "f"))
	expect_false(is.unsorted(-result$table$importance))
	expect_identical(result$table$importance[result$table$name == "const"], 0)
	expect_true(all(is.na(result$table$standard_error)))
	expect_equal(result$loss, mod$rmse_oob^2)
	expect_identical(result$unit, "mean squared error")
	expect_identical(YARF_importance(mod), result)
	expect_identical(with_cores(4, YARF_importance(mod)), result)
	expect_false(identical(YARF_importance(mod, seed = 3)$table$importance, result$table$importance))
	expect_output(print(result), "mean squared error.*importance.*a ")
	expect_error(YARF_importance(mod, type = "votes"), "permutation")
	expect_error(YARF_importance(mod, covariates = "zzz"), "zzz")
	expect_error(YARF_importance(mod, subsample_size = 10), "num_subsamples")
	expect_error(YARF_importance(mod, num_subsamples = 1), "two")
})

test_that("groups of variables, by name and by number, with standard errors", {
	mod = fit(X_imp, y_imp, num_trees = 50)
	result = YARF_importance(mod, covariates = list(both = c("a", "f"), 2, last = c(3, 4)))
	expect_setequal(result$table$name, c("both", "b", "last"))
	row = match("last", result$table$name)
	expect_identical(result$table$features[[row]], c("f", "const"))
	all = YARF_importance(mod)$table
	expect_identical(result$table$importance[row], all$importance[all$name == "f"]) #the constant adds nothing
	expect_identical(YARF_importance(mod, covariates = c("b", "f"))$table$importance, all$importance[match(c("f", "b"), all$name)])
	expect_gt(result$table$importance[1], max(all$importance))
	se = YARF_importance(mod, num_subsamples = 10, subsample_size = 50)
	expect_identical(se$table$importance, all$importance)
	expect_true(all(se$table$standard_error[1 : 2] > 0))
	expect_output(print(se), "standard_error")
	given = fit(X_imp, y_imp, bootstrap_indices = same_rows(20))
	expect_error(YARF_importance(given, num_subsamples = 10), "bootstrap_indices")
	expect_error(YARF_importance(given), "out of bag")
})

test_that("the importance is that of predictions for permuted data", {
	#slowly: every observation gets a new value of `a`, and is predicted by the trees for which it is out of bag
	w = rep(c(0.5, 2, 1), n / 3)
	for (y in list(y_imp, y_cls)){
		mod = fit(X_imp, y, weights = w, num_trees = 30)
		samples = mod$bootstrap_indices
		loss = function(data){
			votes = YARF:::cpp_forest_predict_all_trees(YARF:::forest_pointer(mod), YARF:::pre_process_new_data(data, mod), FALSE, 1L)
			losses = sapply(1 : n, function(i){
				of_row = votes[i, !vapply(samples, function(s) i %in% s, NA)]
				if (is.factor(y)){
					counts = table(factor(of_row, 1 : 3))
					modes = which(counts == max(counts))
					1 - (as.integer(y)[i] %in% modes) / length(modes)
				} else (mean(of_row) - y[i])^2
			})
			sum(w * losses) / sum(w)
		}
		usual = loss(X_imp)
		by_hand = replicate(40, loss(transform(X_imp, a = sample(a)))) - usual
		result = YARF_importance(mod, covariates = "a", num_permutations = 200)
		expect_equal(result$loss, usual)
		expect_lt(abs(result$table$importance - mean(by_hand)), 4 * sd(by_hand) / sqrt(40))
	}
	expect_identical(result$unit, "misclassification rate")
})

test_that("custom costs, aggregations and several numbers", {
	cost = js("function oobCost(y_hat, y) { return Math.abs((y_hat.length ? y_hat[0] : y_hat) - y); }")
	mod = fit(X_imp, y_imp, oob_cost_calculation_script = cost)
	result = YARF_importance(mod)
	expect_equal(result$loss, mod$y_oob_average_cost)
	expect_identical(result$unit, "average custom cost")
	two = suppressMessages(fit(X_imp, y_imp, node_assign_script = js("function assignYhatToNode(node) { return [node.y_mean(), 1]; }")))
	expect_error(YARF_importance(two), "oob_cost_calculation_script")
	zero = YARF_set_aggregation_method(fit(X_imp, y_imp), js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return 0; }"))
	expect_identical(YARF_importance(zero)$table$importance, rep(0, 4))
	expect_equal(YARF_importance(quiet(round_trip(mod, custom_functions = TRUE))), result)
	skip_if_no_compiler()
	same = fit(X_imp, y_imp, oob_cost_calculation_script = "double oobCost(double y_hat, double y) { return std::abs(y_hat - y); }")
	expect_identical(YARF_importance(same), result)
})

#For each tree and each split: how far the prediction moves from the node to its daughter, times how far the response is from its mean in the node. In the sample of the tree this is the decrease in impurity
decrease_by_hand = function(mod, X, y, w = rep(1, length(y)), oob = TRUE, weights_of_classes = NULL){
	codes = if (is.factor(y)) sapply(levels(y), function(level) as.numeric(y == level)) else cbind(y)
	if (!is.null(weights_of_classes)) w = w * weights_of_classes[as.integer(y)]
	of_trees = sapply(1 : mod$num_trees, function(t){
		tab = tree_table(mod, t)
		sample = mod$bootstrap_indices[[t]]
		rows = if (oob) setdiff(seq_len(nrow(X)), sample) else sample
		total = c(sapply(names(X), function(name) 0))
		descend = function(id, inside, rows){
			node = tab[tab$id == id, ]
			if (node$is_leaf || length(rows) == 0) return()
			columns = YARF:::pre_process_new_data(X, mod)
			x = columns[, node$split_attribute]
			right = ifelse(is.na(x), node$send_missing_data_right, if (node$split_on_missing) !node$send_missing_data_right else x > node$split_value)
			mean_in = function(rows) colSums(codes[rows, , drop = FALSE] * w[rows]) / sum(w[rows])
			for (side in c(FALSE, TRUE)){
				own = rows[right[rows] == side]
				if (length(own) > 0){
					move = mean_in(inside[right[inside] == side]) - mean_in(inside)
					gain = sum(w[own] * (sweep(codes[own, , drop = FALSE], 2, mean_in(rows)) %*% move))
					name = names(X)[YARF:::cpp_feature_columns(YARF:::training_columns(mod))[node$split_attribute]]
					total[name] <<- total[name] + gain
				}
				descend(if (side) node$right else node$left, inside[right[inside] == side], own)
			}
		}
		descend(tab$id[1], sample, rows)
		total / sum(w[rows])
	})
	rowMeans(of_trees)
}
values_of = function(result, names) result$table$importance[match(names, result$table$name)]

test_that("the decrease in impurity, in and out of bag, is that of a direct calculation", {
	w = rep(c(0.5, 2, 1), n / 3)
	for (y in list(y_imp, y_cls)) for (weighted in c(FALSE, TRUE)){
		mod = if (weighted) fit(X_imp, y, num_trees = 4, weights = w) else fit(X_imp, y, num_trees = 4)
		weights = if (weighted) w else rep(1, n)
		expect_equal(values_of(YARF_importance(mod, type = "impurity"), names(X_imp)), unname(decrease_by_hand(mod, X_imp, y, weights, oob = FALSE)))
		result = YARF_importance(mod, type = "impurity_oob")
		expect_equal(values_of(result, names(X_imp)), unname(decrease_by_hand(mod, X_imp, y, weights)))
		expect_identical(result$type, "impurity_oob")
		expect_identical(with_cores(3, YARF_importance(mod, type = "impurity_oob")), result)
		expect_identical(result$unit, if (is.factor(y)) "Brier score" else "mean squared error")
		full = quiet(YARF_update_with_oob_results(mod, probabilities = is.factor(y)))
		if (is.factor(y)) expect_equal(result$loss, full$brier_score_oob) else expect_equal(result$loss, YARF_importance(mod)$loss)
	}
	balanced = fit(X_imp, y_cls, num_trees = 3, class_weights = c(high = 3))
	expect_equal(values_of(YARF_importance(balanced, type = "impurity_oob"), names(X_imp)),
		unname(decrease_by_hand(balanced, X_imp, y_cls, weights_of_classes = ifelse(levels(y_cls) == "high", 3, 1))))
	#adding a constant to the response changes nothing
	moved = YARF_importance(fit(X_imp, y_imp + 1000), type = "impurity_oob")
	expect_equal(moved$table$importance, YARF_importance(fit(X_imp, y_imp), type = "impurity_oob")$table$importance, tolerance = 1e-6)
})

test_that("noise with many values has no decrease in impurity out of bag, but a large one in the samples", {
	set.seed(5)
	for (classes in c(FALSE, TRUE)){
		values = sapply(1 : 25, function(r){
			X = data.frame(signal = rbinom(200, 1, 0.5), many = rnorm(200), two = rbinom(200, 1, 0.5))
			y = if (classes) factor(rbinom(200, 1, 0.4 + 0.2 * X$signal)) else 0.5 * X$signal + rnorm(200)
			mod = fit(X, y, num_trees = 50, seed = r)
			c(values_of(YARF_importance(mod, type = "impurity"), names(X)), values_of(YARF_importance(mod, type = "impurity_oob"), names(X)))
		})
		means = rowMeans(values)
		expect_gt(means[2], means[1]) #wrong: the noise seems to matter more than the signal
		expect_lt(abs(means[5]), 0.1 * means[2])
		expect_lt(abs(means[6]), 0.1 * means[2])
		expect_gt(means[4], 5 * means[5])
	}
})

test_that("the decrease in impurity: groups, standard errors and what has no effect", {
	mod = fit(X_imp, y_imp, num_trees = 30)
	for (type in c("impurity", "impurity_oob")){
		alone = YARF_importance(mod, type = type)
		groups = YARF_importance(mod, type = type, covariates = list(both = c("a", "f"), other = "b"))
		expect_equal(values_of(groups, "both"), sum(values_of(alone, c("a", "f")))) #each split counts once
		expect_identical(values_of(groups, "other"), values_of(alone, "b"))
		errors = YARF_importance(mod, type = type, num_subsamples = 10)$table
		expect_true(all(errors$standard_error[1 : 3] > 0))
		expect_error(YARF_importance(mod, type = type, num_permutations = 3), "num_permutations")
		expect_error(YARF_importance(mod, type = type, seed = 3), "seed")
	}
	given = fit(X_imp, y_imp, bootstrap_indices = same_rows(20))
	expect_error(YARF_importance(given, type = "impurity_oob"), "out of bag")
	raw = YARF_importance(given, type = "impurity")
	expect_true(is.na(raw$loss) && raw$table$importance[1] > 0)
})

#The projected tree of Bénard, Da Veiga and Scornet (2022), algorithm 3, as it is written there: level by level, every row has the set of nodes that it is in, as splits on the feature send it to both sides
projected_by_hand = function(mod, X, codes, w, name){
	M = YARF:::pre_process_new_data(X, mod)
	ignored = if (is.null(name)) integer() else which(YARF:::cpp_feature_columns(YARF:::training_columns(mod)) == match(name, names(X)))
	sums = matrix(0, nrow(X), ncol(codes))
	counts = numeric(nrow(X))
	for (t in 1 : mod$num_trees){
		tab = tree_table(mod, t)
		sample = mod$bootstrap_indices[[t]]
		oob = setdiff(seq_len(nrow(X)), sample)
		sets = rep(list(tab$id[1]), nrow(X))
		result = matrix(NA, nrow(X), ncol(codes))
		repeat {
			key = vapply(sets, function(set) paste(sort(set), collapse = " "), "")
			for (i in oob){
				same = sample[key[sample] == key[i]]
				if (sum(w[same]) > 0) result[i, ] = colSums(codes[same, , drop = FALSE] * w[same]) / sum(w[same])
				else key[i] = sets[[i]] = NA #empty: the prediction stays that of the level before
			}
			nodes = unlist(sets)
			if (all(tab$is_leaf[match(nodes[!is.na(nodes)], tab$id)])) break
			sets = lapply(1 : nrow(X), function(i) unlist(lapply(sets[[i]], function(id){
				if (is.na(id)) return(NA)
				node = tab[match(id, tab$id), ]
				if (node$is_leaf) return(id)
				if (node$split_attribute %in% ignored) return(c(node$left, node$right))
				x = M[i, node$split_attribute]
				right = if (is.na(x)) node$send_missing_data_right else if (node$split_on_missing) !node$send_missing_data_right else x > node$split_value
				if (right) node$right else node$left
			})))
		}
		sums[oob, ] = sums[oob, ] + result[oob, ]
		counts[oob] = counts[oob] + 1
	}
	known = counts > 0
	sum(w[known] * rowSums((sums / counts - codes)[known, , drop = FALSE]^2)) / sum(w[known])
}

test_that("the Sobol-MDA is that of forests projected by hand", {
	for (y in list(y_imp, y_cls)) for (w in list(rep(1, n), rep(c(0.5, 2, 0), n / 3))){
		codes = if (is.factor(y)) sapply(levels(y), function(level) as.numeric(y == level)) else cbind(y)
		mod = fit(X_imp, y, num_trees = 3, weights = if (all(w == 1)) NULL else w, nodesize = 8)
		result = YARF_importance(mod, type = "sobol")
		usual = projected_by_hand(mod, X_imp, codes, w, NULL)
		expect_equal(result$loss, usual)
		expect_equal(values_of(result, names(X_imp)), sapply(names(X_imp), function(name) projected_by_hand(mod, X_imp, codes, w, name)) - usual, ignore_attr = TRUE)
	}
	expect_equal(result$loss, quiet(YARF_update_with_oob_results(mod, probabilities = TRUE))$brier_score_oob)
	expect_identical(result$unit, "Brier score")
})

test_that("a useless copy of a useful feature matters neither by the Sobol-MDA nor by conditional permutation, though permuting it does harm", {
	values = sapply(1 : 10, function(r){
		set.seed(r)
		a = rnorm(300)
		X = data.frame(a, copy = a + rnorm(300, sd = 0.3), other = rnorm(300))
		mod = fit(X, 2 * a + 0.8 * X$other + rnorm(300), num_trees = 100, seed = r)
		c(values_of(YARF_importance(mod), names(X)), values_of(YARF_importance(mod, type = "sobol"), names(X)),
			values_of(YARF_importance(mod, type = "conditional"), names(X)))
	})
	means = rowMeans(values)
	expect_lt(means[8], 0.2 * means[9])
	expect_gt(means[7], 0)
	expect_gt(means[2], means[3]) #permutation: the copy matters more than a feature that has an effect
	expect_lt(means[5], 0.1 * means[6])
	expect_gt(means[4], 0)
})

#Strobl et al. (2008): in each tree, the splits on the features that go with `name` cut the whole space into a grid, and `name` is permuted within its cells. The mean over all permutations is that over all observations of the cell
conditional_by_hand = function(mod, X, y, w, name, conditions, smallest){
	M = YARF:::pre_process_new_data(X, mod)
	feature = YARF:::cpp_feature_columns(YARF:::training_columns(mod))
	own = which(feature == match(name, names(X)))
	given = which(feature %in% match(conditions, names(X)))
	loss = function(y_hat, i) if (is.factor(y)) y_hat != as.integer(y)[i] else (y_hat - y[i])^2
	goes_right = function(node, x) if (is.na(x)) node$send_missing_data_right else if (node$split_on_missing) !node$send_missing_data_right else x > node$split_value
	mean(sapply(1 : mod$num_trees, function(t){
		tab = tree_table(mod, t)
		find = function(id) tab[match(id, tab$id), ]
		oob = setdiff(seq_len(nrow(X)), mod$bootstrap_indices[[t]])
		cells = list(oob)
		queue = tab$id[1]
		while (length(queue)){
			node = find(queue[1])
			queue = queue[-1]
			if (node$is_leaf) next
			queue = c(queue, node$left, node$right)
			if (node$split_attribute %in% given) cells = unlist(lapply(cells, function(cell){
				right = vapply(cell, function(i) goes_right(node, M[i, node$split_attribute]), NA)
				if (min(sum(right), sum(!right)) >= smallest) list(cell[!right], cell[right]) else list(cell)
			}), recursive = FALSE)
		}
		predicted = function(x){
			node = tab[1, ]
			while (!node$is_leaf) node = find(if (goes_right(node, x[node$split_attribute])) node$right else node$left)
			node$y_pred
		}
		sum(sapply(cells, function(cell) sum(sapply(cell, function(i) w[i] * (mean(sapply(cell, function(k){
			x = M[i, ]
			x[own] = M[k, own]
			loss(predicted(x), i)
		})) - loss(predicted(M[i, ]), i)))))) / sum(w[oob])
	}))
}

test_that("the conditional permutation is that within the cells of a grid, by hand", {
	set.seed(4)
	X = data.frame(a = X_imp$a, near = round(X_reg$a + rnorm(n, sd = 0.5), 2), f = factor(ifelse(X_reg$a + rnorm(n) > 0, "u", "v")), far = X_reg$b)
	w = rep(c(0.5, 2, 1), n / 3)
	for (y in list(y_imp, y_cls)) for (smallest in c(1, 6)){
		mod = fit(X, y, num_trees = 3, weights = w)
		result = YARF_importance(mod, type = "conditional", num_permutations = 2000, min_correlation = 0.25, min_cell_size = smallest)
		by_hand = c(conditional_by_hand(mod, X, y, w, "a", c("near", "f"), smallest), conditional_by_hand(mod, X, y, w, "far", character(), smallest))
		expect_equal(values_of(result, c("a", "far")), by_hand, tolerance = 0.03)
		expect_identical(result$loss, YARF_importance(mod)$loss)
	}
	alone = YARF_importance(mod, type = "conditional", covariates = "a", num_permutations = 2000, min_correlation = 0.25, min_cell_size = 6)
	expect_identical(values_of(alone, "a"), values_of(result, "a"))
	expect_error(YARF_importance(mod, min_correlation = 0.5), "min_correlation")
	expect_error(YARF_importance(mod, type = "sobol", min_cell_size = 3), "min_cell_size")
})

test_that("with many correlated features, the whole grid leaves nothing to permute, but cells of some size do", {
	set.seed(2)
	common = rnorm(300)
	X = data.frame(sapply(1 : 8, function(j) common + rnorm(300, sd = 0.7)))
	mod = fit(X, 2 * X[, 1] + rnorm(300), num_trees = 50)
	first = function(...) values_of(YARF_importance(mod, ...), "X1")
	expect_lt(first(type = "conditional", min_cell_size = 1), 0.02 * first())
	expect_gt(first(type = "conditional"), 0.2 * first())
	useless = YARF_importance(mod, type = "conditional")$table
	expect_lt(max(useless$importance[-1]), 0.05 * useless$importance[1])
})

test_that("the forests for standard errors split factors in groups of levels too", {
	#the effect of a level has nothing to do with its number, so the numbers of the levels must not matter
	set.seed(1)
	level = sample(20, 400, TRUE)
	effect = sample(20)[level]
	y = effect + rnorm(400)
	error = function(order) YARF_importance(fit(data.frame(f = factor(level, levels = order), x = rnorm(400)), y, factors = "ordered", mtry = 2), covariates = "f", type = "impurity_oob", num_subsamples = 20)$table$standard_error
	by_effect = order(tapply(effect, level, mean))
	set.seed(2)
	sorted = error(by_effect)
	set.seed(2)
	expect_equal(error(1 : 20), sorted, tolerance = 0.02)
})

#the regressions of MDI+ (Agarwal et al., 2023) for tree t, with one for every observation, or cluster, that is left out. For new data also their columns there
mdi_regression_by_hand = function(mod, t, X, y, w, clusters = seq_along(y), new = X){
	matrix_of = function(X) YARF:::pre_process_new_data(X, mod)
	M = matrix_of(X)
	M_new = matrix_of(new)
	feature = YARF:::cpp_feature_columns(YARF:::training_columns(mod))
	used = w > 0
	Y = (if (is.factor(y)) sapply(levels(y), function(level) as.numeric(y == level)) else cbind(y))[used, , drop = FALSE]
	v = w[used] / mean(w[used])
	clusters = clusters[used]
	tab = tree_table(mod, t)
	columns = columns_new = list()
	owner = c()
	raw = c()
	descend = function(id, sample, rows, rows_new){
		node = tab[match(id, tab$id), ]
		if (node$is_leaf) return()
		j = node$split_attribute
		goes_right = function(M) if (node$split_on_missing) is.na(M[, j]) == node$send_missing_data_right else ifelse(is.na(M[, j]), node$send_missing_data_right, M[, j] > node$split_value)
		right = goes_right(M)
		right_new = goes_right(M_new)
		l = sum(w[sample[!right[sample]]])
		r = sum(w[sample[right[sample]]])
		column = function(rows, right) ifelse(seq_along(right) %in% rows, ifelse(right, -sqrt(l / r), sqrt(r / l)), 0)
		columns[[length(columns) + 1]] <<- column(rows, right)[used]
		columns_new[[length(columns_new) + 1]] <<- column(rows_new, right_new)
		owner <<- c(owner, feature[j])
		raw <<- union(raw, j)
		descend(node$left, sample[!right[sample]], rows[!right[rows]], rows_new[!right_new[rows_new]])
		descend(node$right, sample[right[sample]], rows[right[rows]], rows_new[right_new[rows_new]])
	}
	descend(tab$id[1], mod$bootstrap_indices[[t]], seq_len(nrow(X)), seq_len(nrow(new)))
	if (length(columns) == 0) return(list(Y = Y, v = v))
	for (j in sort(raw)){
		center = weighted.mean(M[used, j], v, na.rm = TRUE)
		x = ifelse(is.na(M[used, j]), center, M[used, j])
		scale = sqrt(sum(v * (x - center)^2) / sum(v))
		columns[[length(columns) + 1]] = (x - center) / scale
		columns_new[[length(columns_new) + 1]] = ifelse(is.na(M_new[, j]), 0, (M_new[, j] - center) / scale)
		owner = c(owner, feature[j])
	}
	Z = do.call(cbind, columns)
	center = colSums(v * Z) / sum(v)
	Z = sweep(Z, 2, center)
	regression = function(keep, penalty){ #intercept and coefficients
		A = cbind(1, Z[keep, , drop = FALSE])
		solve(crossprod(A, v[keep] * A) + diag(c(0, rep(penalty, ncol(Z)))), crossprod(A, v[keep] * Y[keep, , drop = FALSE]))
	}
	error = function(fits, own){
		B = cbind(1, sweep(Z, 2, own, "*"))
		sum(sapply(seq_along(fits), function(k){
			i = clusters == unique(clusters)[k]
			sum(v[i] * (Y[i, , drop = FALSE] - B[i, , drop = FALSE] %*% fits[[k]])^2)
		}))
	}
	penalties = 4^(10 : -3)
	all_fits = lapply(penalties, function(penalty) lapply(unique(clusters), function(cluster) regression(clusters != cluster, penalty)))
	best = which.min(sapply(all_fits, error, own = rep(1, ncol(Z))))
	list(Y = Y, v = v, owner = owner, error = error, fits = all_fits[[best]], on_all = regression(rep(TRUE, nrow(Z)), penalties[best]), new = sweep(do.call(cbind, columns_new), 2, center))
}
mdi_plus_by_hand = function(mod, X, y, w, clusters = seq_along(y)){
	rowMeans(sapply(1 : mod$num_trees, function(t){
		r = mdi_regression_by_hand(mod, t, X, y, w, clusters)
		sapply(seq_along(X), function(g) if (g %in% r$owner) r$error(r$fits, 0 * r$owner) - r$error(r$fits, as.numeric(r$owner == g)) else 0) / sum(r$v)
	}))
}
#Local MDI+ of Liang et al. (2026): observations x columns of the data x numbers of the response
local_mdi_plus_by_hand = function(mod, X, y, w, new, clusters = seq_along(y)){
	of_trees = lapply(1 : mod$num_trees, function(t){
		r = mdi_regression_by_hand(mod, t, X, y, w, clusters, new)
		list(baseline = colSums(r$v * r$Y) / sum(r$v), values = sapply(1 : ncol(r$Y), function(k) sapply(seq_along(X), function(g){
			own = which(r$owner == g)
			if (length(own) == 0) rep(0, nrow(new)) else r$new[, own, drop = FALSE] %*% r$on_all[1 + own, k]
		}), simplify = "array"))
	})
	lapply(c(baseline = "baseline", values = "values"), function(part) unname(Reduce(`+`, lapply(of_trees, `[[`, part)) / mod$num_trees))
}

test_that("MDI+ is that of regressions without each observation", {
	small = 1 : 60
	X = data.frame(a = X_imp$a, b = X_imp$b, f = X_imp$f)[small, ]
	w = rep(c(0.5, 2, 0), 20)
	for (y in list(y_imp[small], y_cls[small])){
		expect_equal(values_of(YARF_importance(fit(X, y, num_trees = 2), type = "mdi_plus"), names(X)), mdi_plus_by_hand(fit(X, y, num_trees = 2), X, y, rep(1, 60)))
		mod = fit(X, y, num_trees = 2, weights = w)
		result = YARF_importance(mod, type = "mdi_plus")
		expect_equal(values_of(result, names(X)), mdi_plus_by_hand(mod, X, y, w))
		expect_identical(result$loss, YARF_importance(mod, type = "impurity")$loss)
	}
	clustered = fit(X, y_imp[small], num_trees = 2, clusters = rep(1 : 20, 3))
	expect_equal(values_of(YARF_importance(clustered, type = "mdi_plus"), names(X)), mdi_plus_by_hand(clustered, X, y_imp[small], rep(1, 60), rep(1 : 20, 3)))
})

test_that("Local MDI+ is what each column adds to these regressions, for training data and new data", {
	small = 1 : 60
	X = data.frame(a = X_imp$a, b = X_imp$b, f = X_imp$f)[small, ]
	X$a[c(3, 17, 30)] = NA
	new = data.frame(a = X_imp$a, b = X_imp$b, f = X_imp$f)[61 : 80, ]
	new$b[1 : 4] = NA
	new$a[2] = 1000 #far outside of the training data
	expect_by_hand = function(mod, y, w, clusters = seq_along(y)){
		data = rbind(X, new)
		found = predict(mod, data, type = "mdi_plus")
		by_hand = local_mdi_plus_by_hand(mod, X, y, w, data, clusters)
		expect_equal(as.vector(found), as.vector(by_hand$values), tolerance = 1e-7)
		expect_equal(unname(attr(found, "baseline")), by_hand$baseline)
		expect_identical(with_cores(3, predict(mod, data, type = "mdi_plus")), found)
		found
	}
	for (y in list(y_imp[small], y_cls[small])) for (w in list(rep(1, 60), rep(c(0.5, 2, 0), 20))){
		found = expect_by_hand(fit(X, y, num_trees = 2, weights = if (all(w == 1)) NULL else w), y, w)
		expect_identical(dimnames(found), if (is.factor(y)) list(NULL, names(X), levels(y)) else list(NULL, names(X)))
	}
	clusters = rep(1 : 20, 3)
	expect_by_hand(fit(X, y_imp[small], num_trees = 2, clusters = clusters), y_imp[small], rep(1, 60), clusters)
})

test_that("what Local MDI+ adds up to", {
	X = X_imp
	mod = fit(X, y_imp, num_trees = 20, nodesize = 10)
	values = predict(mod, X, type = "mdi_plus")
	expect_equal(unname(colMeans(values)), rep(0, ncol(X))) #the columns of the regressions are centered
	expect_equal(attr(values, "baseline"), mean(y_imp))
	expect_true(all(values[, "const"] == 0))
	expect_gt(cor(attr(values, "baseline") + rowSums(values), y_imp), 0.9)
	#one row, whatever else is in the data, and no effect of what the leaves predict
	expect_equal(as.vector(predict(mod, X[7, ], type = "mdi_plus")), unname(values[7, ]))
	expect_identical(predict(YARF_shrink(mod, 10), X, type = "mdi_plus"), values)
	#the probabilities of the classes add up to 1
	values = predict(fit(X_imp, y_cls, num_trees = 5), X_imp, type = "mdi_plus")
	expect_equal(sum(attr(values, "baseline")), 1)
	expect_equal(apply(values, 1 : 2, sum), matrix(0, n, ncol(X_imp), dimnames = list(NULL, names(X_imp))))
	#factors split in groups of levels only have their splits
	mod = fit(X_imp, y_imp, num_trees = 5, factors = "ordered")
	values = predict(mod, X_imp, type = "mdi_plus")
	expect_equal(unname(colMeans(values)), rep(0, ncol(X_imp)))
	#a forest that cannot split
	constant = predict(fit(X_reg, rep(2, n), num_trees = 3), X_reg[1 : 2, ], type = "mdi_plus")
	expect_true(all(constant == 0))
	expect_equal(attr(constant, "baseline"), 2)
})

test_that("what Local MDI+ cannot explain is an error", {
	mod = fit(X_reg, y_reg, num_trees = 5)
	expect_error(predict(mod, X_reg, type = "mdi_plus", se = TRUE), "no standard errors")
	expect_error(predict(mod, X_reg, type = "mdi_plus", se_method = "jack"), "se = TRUE")
	infinite = X_reg[1 : 3, ]
	infinite$a[2] = Inf
	expect_error(predict(mod, infinite, type = "mdi_plus"), "infinite")
	split = function(features) fit(X_reg, y_reg, mtry = 0, num_trees = 3, split_candidates_script = js(paste0("function trySplits(node) { return [{features: [", features, "], values: [2 * node.tree.rng.rand() - 1]}]; }")),
		split_direction_script = js("function goesRight(x, split) { return x[0] > split.values[0]; }"))
	expect_error(predict(split("0, 1"), X_reg, type = "mdi_plus"), "several columns")
	values = predict(split("0"), X_reg, type = "mdi_plus")
	expect_true(all(values[, c("b", "c")] == 0))
	expect_gt(max(abs(values[, "a"])), 0)
	#custom functions for the leaves and the aggregation play no role, as for YARF_importance(type = "mdi_plus")
	median_of_trees = fit(X_reg, y_reg, num_trees = 5, aggregation_script = js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }"))
	expect_identical(predict(median_of_trees, X_reg, type = "mdi_plus"), predict(mod, X_reg, type = "mdi_plus"))
	corrected = suppressWarnings(YARF_calibrate(fit(X_reg, factor(y_reg > 1.5), num_trees = 100)))
	expect_warning(predict(corrected, X_reg[1 : 3, ], type = "mdi_plus"), "before their correction")
})
