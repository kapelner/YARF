test_that("the borders of bins are those of pretty()", {
	set.seed(3)
	for (i in 1 : 300){
		range = sort(rnorm(2, sd = 10^sample(-6 : 6, 1)) + sample(c(0, 1, 100), 1))
		num = sample(1 : 40, 1)
		h = YARF:::cpp_permutation_histogram(c(range, rep(range[1], 10 * num - 2)), 0, 1, "a", FALSE, TRUE)
		expect_equal(c(h$bins$left, tail(h$bins$right, 1)), pretty(range, num), tolerance = 1e-12)
	}
})

test_that("the bins are those of ggplot2", {
	set.seed(4)
	for (values in list(rnorm(100), round(runif(60), 1), c(0.1, 0.2, 0.3, 0.3, 0.7))){
		h = YARF:::cpp_permutation_histogram(values, 0, 1, "a", FALSE, TRUE)
		usual = layers_of(ggplot2::ggplot(data.frame(x = values), ggplot2::aes(x)) + ggplot2::geom_histogram(breaks = c(h$bins$left, tail(h$bins$right, 1))))[[1]]
		expect_equal(h$bins$count, usual$count)
	}
})

test_that("the importance is plotted, with and without error bars", {
	mod = fit(X_reg, y_reg)
	result = YARF_importance(mod, num_subsamples = 5)
	picture = drawn_by(plot(result))
	expect_s3_class(picture, "ggplot")
	layers = layers_of(picture)
	expect_length(layers, 2)
	expect_equal(layers[[1]]$x, result$table$importance)
	expect_equal(as.integer(layers[[1]]$y), 3 : 1) #the most important is on top
	expect_equal(layers[[2]]$xmax - layers[[2]]$xmin, 4 * result$table$standard_error)
	expect_length(layers_of(drawn_by(plot(YARF_importance(mod), num_bars = 2))), 1)
	expect_equal(nrow(layers_of(drawn_by(plot(YARF_importance(mod), num_bars = 2)))[[1]]), 2)
	expect_error(plot(result, num_bars = 0), "num_bars")
	#groups with the same name have a bar each
	twice = drawn_by(plot(YARF_importance(mod, covariates = list(g = "a", g = "b"))))
	expect_equal(nrow(layers_of(twice)[[1]]), 2)
})

test_that("the error of a forest that is built is plotted", {
	mod = quiet(YARF(X_reg, y_reg, fit_until_convergence = TRUE, tolerance = 0.005, seed = 1, verbose = FALSE))
	result = drawn_by(YARF_convergence(mod, time_delay_in_seconds = 0.1, trail_pts = 10))
	expect_length(result$num_trees, length(result$oob_cost_by_iteration))
	curve = YARF:::cpp_error_curve(result$oob_cost_by_iteration, length(result$num_trees), 10L, FALSE, TRUE)
	expect_equal(curve$all$points$y, result$oob_cost_by_iteration)
	layers = layers_of(YARF:::error_picture(curve$recent))
	expect_equal(layers[[1]]$x, tail(result$num_trees, 11))
})

test_that("trees are drawn with colors and widths", {
	X = data.frame(X_miss, a_name_that_is_much_longer_than_what_fits = factor(c("a level with a long name", "v", "w"))[1 + X_reg$c %% 3])
	draw = function(mod, ...){
		title = tempfile("tree")
		expect_null(illustrate_trees(mod, trees = 1, title = title, ...))
		file = list.files(dirname(title), basename(title), full.names = TRUE)
		size = file.size(file)
		unlink(file)
		expect_gt(size, 1000)
	}
	for (y in list(y_reg, y_cls)) for (factors in c("dummies", "ordered")){
		mod = fit(X, y, factors = factors, weights = rep(1 : 3, 50))
		draw(mod, max_depth = 4, color_by = "prediction")
		draw(mod, branch_width = 10, use_real_names = FALSE)
		p = YARF:::cpp_tree_picture(YARF:::forest_pointer(mod), 0L, list(max_depth = 0L, real_names = TRUE, margin = 70, leaf_distance = 80, depth_distance = 100, character_width = 4.2, font_size = 12,
			color = TRUE, branch_width = 10, show_data = FALSE, observation = numeric(), class_names = as.character(mod$y_levels)))
		tab = tree_table(mod)
		size = tab$size[match(p$nodes$id, tab$id)]
		expect_equal(p$lines$width, pmax(1, 10 * size[p$lines$row] / n))
		fill = YARF:::colors_of(p$nodes$shade, p$nodes$class, length(mod$y_levels))
		expect_false(anyNA(fill))
	}
	draw(quiet(YARFCART(X, y_reg)), color_by = "prediction", branch_width = 10)
	expect_error(illustrate_trees(mod, color_by = "size"), "color_by")
	expect_error(illustrate_trees(mod, branch_width = 0), "branch_width")
})

test_that("the path of an observation is drawn, for rows of the training data and new ones", {
	path_of = function(mod, observation){
		p = YARF:::cpp_tree_picture(YARF:::forest_pointer(mod), 1L, list(max_depth = 0L, real_names = TRUE, margin = 70, leaf_distance = 80, depth_distance = 100, character_width = 4.2, font_size = 12,
			color = FALSE, branch_width = 0, show_data = FALSE, observation = YARF:::features_of_observation(mod, observation), class_names = as.character(mod$y_levels)))
		p$nodes[p$nodes$on_path, ]
	}
	for (y in list(y_reg, y_cls)) for (factors in c("dummies", "ordered")){
		mod = fit(X_split, y, factors = factors)
		leaves = YARF:::cpp_forest_node_ids(YARF:::forest_pointer(mod), mod$model_matrix_training_data, FALSE, 1L)[, 2]
		for (i in c(1, 25, 77)){ #1 and 25 have missing values
			path = path_of(mod, i)
			expect_equal(tail(path$id, 1), leaves[i])
			expect_equal(path_of(mod, X_split[i, ]), path)
			own = strsplit(head(path$own_value, -1), "( = )|( is )")
			for (value in own){
				expected = if (value[1] %in% names(X_split)) X_split[i, value[1]] else as.numeric(paste0("f_", X_split$f[i]) == value[1])
				expect_equal(value[2], if (is.na(expected)) "missing" else as.character(expected))
			}
		}
	}
	title = file.path(tempdir(), "path")
	illustrate_trees(mod, trees = 1, observation = 3, title = title)
	expect_gt(file.size(paste0(title, "_01.png")), 1000)
	expect_error(illustrate_trees(mod, trees = 1, observation = 151), "observation")
	expect_error(illustrate_trees(mod, trees = 1, observation = X_split[1 : 2, ]), "one row")
})

test_that("the split values are those of the trees", {
	X = data.frame(X_split, o = factor(c("low", "middle", "high"))[1 + X_reg$c %% 3], stringsAsFactors = TRUE)
	X$o = factor(X$o, c("low", "middle", "high"), ordered = TRUE)
	for (factors in c("dummies", "ordered")){
		mod = fit(X, y_reg, factors = factors, weights = rep(1 : 3, 50))
		tabs = do.call(rbind, all_trees(mod))
		of_feature = function(name) tabs[!tabs$is_leaf & tabs$split_attribute %in% which(mod$training_data_features == name), ]
		for (name in c("a", "o")){
			layer = layers_of(drawn_by(plot_split_values(mod, name)))[[1]]
			splits = of_feature(name)
			values = splits$split_value[!is.na(splits$split_value)]
			expect_equal(sum(layer$ymax), length(values))
			borders = c(layer$xmin, tail(layer$xmax, 1))
			expect_equal(layer$ymax, as.vector(table(cut(values - 1e-9 * diff(borders)[1], borders, include.lowest = TRUE))))
			if (name == "o") expect_equal(borders, 1 : 3)
		}
		levels = drawn_by(plot_split_values(mod, "f"))
		if (factors == "dummies") expect_equal(layers_of(levels)[[1]]$ymax, unname(query_variable_counts(mod)[c("f_u", "f_v", "f_w")]))
	}
	expect_match(drawn_by(plot_split_values(mod, 1, num_bins = 5))$labels$subtitle, "on whether it is missing")
	expect_error(plot_split_values(mod, "f", num_bins = 5), "num_bins")
	expect_error(plot_split_values(mod, "z"), "not among")
	expect_error(plot_split_values(mod, 1.5))
	#a feature without splits
	expect_length(drawn_by(plot_split_values(fit(X_reg, y_reg, max_depth = 1), "a"))$layers, 0)
})

test_that("the first depths are those of the trees", {
	for (factors in c("dummies", "ordered")){
		mod = fit(X_split, y_cls, factors = factors, mtry = 2)
		picture = drawn_by(plot_first_depths(mod))
		parts = picture$data
		column = sub("_.*", "", mod$training_data_features)
		first = sapply(names(X_split), function(name) sapply(all_trees(mod), function(tab){
			depths = tab$depth[column[tab$split_attribute] %in% name]
			c(if (length(depths) > 0) min(depths) else max(tab$depth), length(depths) > 0)
		}), simplify = "array")
		bars = ggplot2::layer_data(picture, 2)
		expect_equal(sort(ggplot2::layer_data(picture, 1)$xmax), sort(parts$high))
		means = sort(colMeans(first[1, , ]))
		expect_equal(as.numeric(bars$label[order(-bars$y)]), unname(round(means, 2)))
		expect_equal(tapply(parts$high - parts$low, parts$row, sum), rep(20, 4), ignore_attr = TRUE)
		top = names(means)[1]
		expect_equal(sum((parts$high - parts$low)[parts$row == 1 & parts$depth == "1"]), sum(first[1, , top] == 1 & first[2, , top]))
	}
	expect_equal(nrow(ggplot2::layer_data(drawn_by(plot_first_depths(mod, c("c", "f"), num_bars = 1)), 2)), 1)
	expect_error(plot_first_depths(mod, "z"), "not among")
	expect_error(plot_first_depths(mod, num_bars = 0), "num_bars")
})

test_that("the out-of-bag predictions of a regression are plotted", {
	weights = rep(c(0, 1, 3), 50)
	for (mod in list(fit(X_miss, y_reg), fit(X_split, y_reg, weights = weights, factors = "ordered", split_rule = "absolute"), YARF_shrink(fit(X_reg, y_reg), 5))){
		picture = drawn_by(plot(mod))
		points = ggplot2::layer_data(picture, 2)
		known = !is.na(mod$y_oob)
		expect_equal(points$x, rep(mod$y_oob[known], 2))
		expect_equal(points$y, c(y_reg[known], mod$residuals[known]))
		expect_match(picture$labels$subtitle, paste0("R^2 ", sprintf("%.3f", mod$pseudo_rsq_oob)), fixed = TRUE)
		lines = ggplot2::layer_data(picture, 3)
		expect_equal(lines$y[2], 0)
		expect_equal(lines$x[1], lines$y[1])
	}
	expect_equal(nrow(ggplot2::layer_data(drawn_by(plot(mod, indices = 11 : 30)), 2)), 40)
	expect_error(plot(mod, indices = 0), "indices")
	expect_error(plot(mod, main = "title"), "no other arguments")
	expect_error(plot(fit(X_reg, y_reg, node_assign_script = js("function assignYhatToNode(node) { return [1, 2]; }"))), "2 numbers")
	many = data.frame(a = rnorm(6000), b = runif(6000))
	expect_equal(sum(YARF:::cpp_oob_diagnostics(YARF:::forest_pointer(fit(many, many$a, num_trees = 30)), NULL, 5000L, 2L)$squares$count), 12000)
})

test_that("the confusion matrix is plotted", {
	mod = fit(X_split, y_cls, class_weights = "balanced", weights = rep(1 : 3, 50))
	tables = YARF:::cpp_confusion_picture(YARF:::forest_pointer(mod), mod$y_levels, NULL, numeric(), 0L, 1L)
	expect_equal(matrix(tables$cells$count, 3, byrow = TRUE), unname(as.matrix(mod$confusion_matrix[1 : 3, 1 : 3])))
	picture = drawn_by(plot(mod))
	tiles = ggplot2::layer_data(picture, 1)
	expect_equal(nrow(tiles), 9)
	expect_match(picture$labels$subtitle, sprintf("%.1f%% are right, by their weights", 100 * mod$classification_accuracy))
	expect_equal(sum(as.numeric(sub("\n.*", "", ggplot2::layer_data(drawn_by(plot(mod, indices = 1 : 40)), 2)$label))), 40)
})

test_that("the boundaries are the predictions on a grid", {
	X = data.frame(X_split, o = factor(c("low", "middle", "high"))[1 + X_reg$c %% 3])
	X$o = factor(X$o, c("low", "middle", "high"), ordered = TRUE)
	X$chr = as.character(X$f)
	middle = function(x) if (is.numeric(x)) median(x, na.rm = TRUE) else names(which.max(table(x)))
	for (y in list(y_reg, y_cls)) for (factors in c("dummies", "ordered")){
		mod = fit(X, y, factors = factors)
		for (pair in list(c("a", "b"), c("f", "o"), c("b", "chr"))){
			picture = drawn_by(plot_boundaries(mod, pair, num_cells = 6, at = if (pair[2] == "b") data.frame(c = 4)))
			cells = picture$data
			new_data = X[rep(1, nrow(cells)), ]
			for (name in setdiff(names(X), pair)) new_data[[name]][] = if (name == "c" && pair[2] == "b") 4 else middle(X[[name]])
			as_value = function(name, x) if (is.numeric(X[[name]])) x else if (is.character(X[[name]])) sort(unique(X[[name]]))[x] else levels(X[[name]])[x]
			new_data[[pair[1]]] = as_value(pair[1], cells$x)
			new_data[[pair[2]]] = as_value(pair[2], cells$y)
			for (name in c("f", "o")) new_data[[name]] = factor(as.character(new_data[[name]]), levels(X[[name]]), ordered = name == "o")
			expect_equal(cells$value, as.numeric(predict(mod, new_data)))
			expect_equal(nrow(ggplot2::layer_data(picture, 2)), sum(stats::complete.cases(X[pair])))
		}
	}
	expect_length(drawn_by(plot_boundaries(mod, 1 : 2, num_cells = 3, num_points = 0))$layers, 1)
	expect_error(plot_boundaries(mod, c("a", "z")), "covariates")
	expect_error(plot_boundaries(mod, c("a", "b"), at = data.frame(a = 1)), "other columns")
	expect_error(plot_boundaries(mod, c("a", "b"), at = data.frame(f = "new")), "not in the training data")
	expect_error(plot_boundaries(fit(X_reg, y_reg, node_assign_script = js("function assignYhatToNode(node) { return [1, 2]; }")), 1 : 2), "2 numbers")
})

test_that("trees are drawn with the data inside", {
	file = function(title) list.files(dirname(title), basename(title), full.names = TRUE)
	for (y in list(y_reg, y_cls)) for (factors in c("dummies", "ordered")){
		mod = fit(X_split, y, factors = factors, weights = rep(1 : 3, 50))
		title = tempfile("data")
		illustrate_trees(mod, trees = 1, max_depth = 3, show_data = TRUE, title = title)
		expect_gt(file.size(file(title)), 5000)
	}
	#custom splits on two features, several outputs, medians and shrunk leaves
	custom = fit(X_reg, y_reg, num_trees = 1, split_candidates_script = js("function trySplits(node) { return [{features: [0, 1], values: [node.tree.rng.rand()]}]; }"),
		split_direction_script = js("function goesRight(x, split) { return x[0] + x[1] > split.values[0]; }"))
	outputs = fit(X_reg, y_reg, num_trees = 1, node_assign_script = js("function assignYhatToNode(node) { return [1, 2]; }"))
	for (mod in list(custom, outputs, fit(X_miss, y_reg, split_rule = "absolute"), YARF_shrink(fit(X_reg, y_reg), 5), fit(X_miss, y_reg, split_rule = "extratrees"))){
		title = tempfile("data")
		illustrate_trees(mod, trees = 1, max_depth = 3, show_data = TRUE, color_by = "prediction", branch_width = 5, observation = 2, title = title)
		expect_gt(file.size(file(title)), 5000)
	}
	expect_error(illustrate_trees(mod, show_data = 1), "show_data")
})

test_that("importance and interactions are in one matrix", {
	for (factors in c("dummies", "ordered")){
		mod = fit(X_split, y_reg, factors = factors)
		importance = YARF_importance(mod)
		cells = drawn_by(plot_importance_matrix(mod))$data
		names = importance$table$name
		expect_equal(cells$value[cells$is_importance], importance$table$importance)
		column = sub("_.*", "", mod$training_data_features)
		pairs = do.call(rbind, lapply(all_trees(mod), function(tab){
			below = tab[!tab$is_leaf & !is.na(tab$parent), ]
			data.frame(below = column[below$split_attribute], above = column[tab$split_attribute[match(below$parent, tab$id)]])
		}))
		for (a in names) for (b in setdiff(names, a)){
			expect_equal(cells$value[cells$row == match(a, names) & cells$column == match(b, names)], sum(pairs$below == a & pairs$above == b | pairs$below == b & pairs$above == a))
		}
	}
	expect_equal(nrow(drawn_by(plot_importance_matrix(mod, importance, num_features = 2))$data), 4)
	expect_equal(nrow(drawn_by(plot_importance_matrix(mod, YARF_importance(mod, covariates = list(both = c("a", "f"), "b"))))$data), 4)
	expect_error(plot_importance_matrix(mod, importance = 3), "importance")
})

test_that("a tree is written as one HTML file, whose names cannot do harm", {
	evil = "</script><script>alert('x')</script>\"&"
	X = setNames(data.frame(X_miss, factor(c(evil, "<b>gr\u00f6\u00dfe</b>", "w"))[1 + X_reg$c %% 3]), c("a", "<img src=x onerror=alert(1)>", "c", evil))
	for (factors in c("dummies", "ordered")){
		mod = fit(X, factor(c("<!--", "</svg>", "\"'&"))[as.integer(y_cls)], factors = factors)
		title = tempfile("page")
		expect_null(illustrate_trees(mod, trees = 1 : 2, title = title, file_format = "html", color_by = "prediction", show_data = TRUE, branch_width = 9, observation = 1))
		files = paste0(title, "_0", 1 : 2, ".html")
		page = paste(readLines(files[1], encoding = "UTF-8"), collapse = "\n")
		count = function(what) lengths(regmatches(page, gregexpr(what, page, fixed = TRUE)))
		expect_equal(count("<script"), 1)
		expect_equal(count("<img"), 0)
		expect_equal(count("<!--"), 0)
		expect_equal(count("role=\"treeitem\""), nrow(tree_table(mod)))
		expect_gt(count("&lt;b&gt;gr\u00f6\u00dfe&lt;/b&gt;"), 0)
	}
	expect_error(illustrate_trees(mod, trees = 1, title = title, file_format = "html", font_family = "a;}"), "font")
	expect_error(illustrate_trees(mod, trees = 1, title = title, file_format = "gif"), "file_format")
})
