drawn_by = function(expr){
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
	quiet(expr)
}
layers_of = function(picture) ggplot2::ggplot_build(picture)$data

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
