##What plots look like. What they show comes from the engine (src/yarf_plots.h) as tables with places, labels and limits, and nothing is computed here.

##private: a plot of a table with its labels and with axes that show all that the engine wants to be seen
picture_of = function(table, tables){
	picture = ggplot(table) + do.call(labs, tables$labels[lengths(tables$labels) > 0]) + theme_minimal()
	for (axis in c("x", "y")){
		limits = tables[[paste0(axis, "_limits")]]
		if (!is.null(limits) && !anyNA(limits)){
			picture = picture + (if (axis == "x") scale_x_continuous(limits = limits, breaks = if (is.null(tables$x_marks)) waiver() else tables$x_marks,
				labels = if (is.null(tables$x_names)) waiver() else tables$x_names) else scale_y_continuous(limits = limits, breaks = if (is.null(tables$y_marks)) waiver() else tables$y_marks,
				labels = if (is.null(tables$y_names)) waiver() else tables$y_names))
		}
	}
	picture
}

##private: the out-of-bag error after each tree. tables: `all` or `recent` of cpp_error_curve()
error_picture = function(tables){
	picture_of(tables$points, tables) + theme_grey() + aes(x = .data[["x"]], y = .data[["y"]]) + geom_point() + geom_line()
}

##private: two rates of a classification, with the points joined by lines from left to right. curve: a data frame that begins with both rates
curve_picture = function(curve, shade = FALSE){
	tables = for_drawing(engine_function("plot_rates", list(x = curve[[1]], y = curve[[2]], x_name = names(curve)[1], y_name = names(curve)[2])))
	picture = picture_of(tables$points, tables) + aes(x = .data[["x"]], y = .data[["y"]])
	if (nrow(tables$points) > 1){
		if (shade){
			picture = picture + geom_ribbon(aes(ymin = 0, ymax = .data[["y"]]), alpha = 0.2, fill = "#257de0")
		}
		picture = picture + geom_line(color = "#257de0")
	}
	picture + geom_point(color = "#257de0")
}
##private: a histogram of the errors of the permuted models, with that of the original one as a line. tables: of cpp_permutation_histogram()
permutation_picture = function(tables){
	picture = picture_of(tables$bins, tables) + theme(plot.title.position = "plot")
	if (nrow(tables$bins) > 0){
		picture = picture + geom_rect(aes(xmin = .data[["left"]], xmax = .data[["right"]], ymin = 0, ymax = .data[["count"]]), fill = "grey75", color = "white")
	}
	if (!is.nan(tables$line)){
		picture = picture + geom_vline(xintercept = tables$line, color = "#257de0", linewidth = 1)
	}
	picture
}

##private: bars are at the places 1, 2, ..., and the axis has their names, of which two may be the same
places_of = function(names) factor(seq_along(names))
names_at_places = function(names) stats::setNames(names, seq_along(names))

##private: a bar for each pair of features. tables: of cpp_interaction_bars()
interaction_picture = function(tables){
	bars = tables$bars
	bars$place = places_of(bars$name)
	picture_of(bars, c(tables, list(y_limits = tables$value_limits))) + geom_bar(aes(x = .data[["place"]], y = .data[["value"]]), stat = "identity") +
		scale_x_discrete(labels = names_at_places(bars$name)) +
		theme_grey() + theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5))
}

##private: horizontal bars, the first on top, with a line for the standard errors. tables: of cpp_importance_bars()
importance_picture = function(tables){
	bars = tables$bars
	bars$place = places_of(bars$name)
	#the axes are swapped
	labels = tables$labels
	labels[c("x", "y")] = labels[c("y", "x")]
	picture = picture_of(bars, list(labels = labels, x_limits = tables$value_limits)) + aes(y = .data[["place"]]) + geom_bar(aes(x = .data[["value"]]), stat = "identity", fill = "#257de0", width = 0.7) +
		scale_y_discrete(limits = rev, labels = names_at_places(bars$name)) + theme(plot.title.position = "plot", panel.grid.major.y = element_blank())
	if (is.null(labels$y)){
		picture = picture + labs(y = NULL)
	}
	if (!is.null(bars$low)){
		picture = picture + geom_errorbar(data = bars[!is.na(bars$low), ], aes(xmin = .data[["low"]], xmax = .data[["high"]]), orientation = "y", width = 0.25, color = "grey30")
	}
	picture
}

##private: the errors in the first round of YARF_tune(). tables: of cpp_tuning_plot()
tuning_picture = function(tables){
	if (!is.null(tables$medians)){ #more than two settings: a panel for each, with every combination in all of them
		return(picture_of(tables$points, tables) + aes(x = .data[["x"]], y = .data[["y"]]) + geom_point(color = "#257de0", alpha = 0.4, size = 1) +
			geom_line(data = tables$medians, group = 1, color = "#257de0") + geom_point(data = tables$best, shape = 1, size = 5, stroke = 1) +
			facet_wrap(~ .data[["setting"]], scales = "free_x") + labs(x = NULL))
	}
	points = tables$points
	picture = picture_of(points, tables) + aes(x = .data[["x"]], y = .data[["y"]])
	if (is.null(tables$line)){
		picture = picture + geom_line(color = "#257de0") + geom_point(color = "#257de0")
	} else {
		picture = picture + geom_line(aes(color = tables$line)) + geom_point(aes(color = tables$line)) + scale_color_viridis_d(end = 0.9) + labs(color = tables$legend)
	}
	picture + geom_point(data = tables$best, shape = 1, size = 5, stroke = 1)
}

##private: the colors of the engine: a shade between 0 and 1 of blue, or of the color of a class if there is one (0: none). NA for no shade. Black text can be read on all of them.
colors_of = function(shade, class = 0, num_classes = max(class)){
	full = c("#257de0", if (num_classes > 0) class_colors(num_classes))[rep_len(class, length(shade)) + 1]
	strength = ifelse(rep_len(class, length(shade)) > 0, 0.1 + 0.6 * shade, 0.03 + 0.97 * shade)
	known = !is.na(strength)
	result = rep(NA_character_, length(shade))
	if (any(known)){
		mixed = 255 - (255 - grDevices::col2rgb(full[known])) * rep(strength[known], each = 3)
		result[known] = grDevices::rgb(t(mixed), maxColorValue = 255)
	}
	result
}
##the first ones of viridis are too dark for text and for each other
class_colors = function(num_classes) grDevices::hcl.colors(101, "viridis")[round(seq(26, 101, length.out = num_classes))]

##private: names on the x axis are turned if the engine says that they are too long
turned_names = function(turn) if (turn) theme(axis.text.x = element_text(angle = 45, hjust = 1))

##private: a histogram of the cutoffs of a feature, or bars for its levels. tables: of cpp_split_values()
split_values_picture = function(tables){
	picture = picture_of(tables$bins, tables) + theme(plot.title.position = "plot") + turned_names(tables$turn_names)
	if (nrow(tables$bins) == 0){
		return(picture)
	}
	picture + geom_rect(aes(xmin = .data[["left"]], xmax = .data[["right"]], ymin = 0, ymax = .data[["count"]]), fill = "#257de0", color = "white")
}

##private: a bar for each feature, the first on top, with a part for each depth. The darker, the earlier; white: never. tables: of cpp_first_depths()
first_depths_picture = function(tables){
	bars = tables$bars
	bars$place = places_of(bars$name)
	parts = tables$parts
	parts$place = bars$place[parts$row]
	fill = colors_of(tables$shades)
	fill[is.na(fill)] = "white"
	picture_of(parts, tables) + aes(y = .data[["place"]]) +
		geom_col(aes(x = .data[["count"]], fill = .data[["depth"]]), position = position_stack(reverse = TRUE), orientation = "y", width = 0.7, color = "grey60", linewidth = 0.2, show.legend = TRUE) +
		geom_text(data = bars, aes(x = tables$text_x, label = .data[["text"]]), hjust = 0, size = 3) +
		scale_y_discrete(limits = rev, labels = names_at_places(bars$name)) + scale_fill_manual(values = stats::setNames(fill, levels(parts$depth)), drop = FALSE) +
		labs(y = NULL, fill = "depth") + theme(plot.title.position = "plot", panel.grid.major.y = element_blank())
}

##private: the actual responses and the residuals against the predictions, in two panels. tables: of cpp_oob_diagnostics()
diagnostics_picture = function(tables){
	picture = picture_of(tables$corners, list(labels = tables$labels)) + geom_blank(aes(x = .data[["x"]], y = .data[["y"]]))
	if (nrow(tables$squares) > 0){
		picture = picture + geom_rect(data = tables$squares, aes(xmin = .data[["left"]], xmax = .data[["right"]], ymin = .data[["bottom"]], ymax = .data[["top"]]), fill = colors_of(tables$squares$shade))
	} else if (is.null(tables$points$size)){
		picture = picture + geom_point(data = tables$points, aes(x = .data[["x"]], y = .data[["y"]]), color = "#257de0", alpha = 0.5, size = 1.2)
	} else {
		picture = picture + geom_point(data = tables$points, aes(x = .data[["x"]], y = .data[["y"]], size = .data[["size"]]), color = "#257de0", alpha = 0.5, show.legend = FALSE) + scale_size_area(max_size = 3)
	}
	picture + geom_segment(data = tables$lines, aes(x = .data[["from_x"]], y = .data[["from_y"]], xend = .data[["to_x"]], yend = .data[["to_y"]]), color = "grey30") +
		facet_wrap(~ .data[["panel"]], scales = "free_y", strip.position = "left") + labs(y = NULL) +
		theme(strip.placement = "outside", plot.title.position = "plot")
}

##private: the confusion matrix. tables: of cpp_confusion_picture()
confusion_matrix_picture = function(tables){
	matrix_picture(tables, colors_of(tables$cells$share)) + aes(x = .data[["predicted"]], y = .data[["actual"]])
}

##private: importance on the diagonal, interactions beside it. tables: of cpp_importance_matrix()
importance_matrix_picture = function(tables){
	cells = tables$cells
	matrix_picture(tables, ifelse(cells$is_importance, colors_of(cells$shade), colors_of(cells$shade, 2, 3))) + aes(x = .data[["column"]], y = .data[["row"]]) + labs(x = NULL, y = NULL)
}

##private: squares with text, the first row on top. tables: with cells, names and the sizes of the texts
matrix_picture = function(tables, fill){
	places = seq_along(tables$names)
	labels = tables$names
	picture_of(tables$cells, list(labels = tables$labels)) +
		geom_tile(fill = fill, color = if (length(places) <= 25) "grey80") + geom_text(aes(label = .data[["text"]]), size = tables$text_points / .pt, lineheight = 0.9) +
		scale_x_continuous(breaks = places, labels = labels, expand = c(0, 0)) + scale_y_reverse(breaks = places, labels = labels, expand = c(0, 0)) + coord_fixed() +
		theme(plot.title.position = "plot", panel.grid = element_blank(), axis.text = element_text(size = tables$name_points)) + turned_names(tables$turn_names)
}

##private: the predictions as colored cells, with the observations on top. tables: of cpp_boundaries()
boundaries_picture = function(tables){
	num_classes = max(0, tables$legend$class)
	cells = tables$cells
	fill = colors_of(cells$shade, cells$class, num_classes)
	cells$fill = ifelse(is.na(fill), "white", fill)
	legend = colors_of(tables$legend$shade, tables$legend$class, num_classes)
	picture = picture_of(cells, tables) + geom_rect(aes(xmin = .data[["left"]], xmax = .data[["right"]], ymin = .data[["bottom"]], ymax = .data[["top"]], fill = .data[["fill"]]), show.legend = TRUE)
	points = tables$points
	if (nrow(points) > 0){
		fill = colors_of(points$shade, points$class, num_classes)
		points$fill = ifelse(is.na(fill), "white", fill)
		picture = picture + geom_point(data = points, aes(x = .data[["x"]], y = .data[["y"]], fill = .data[["fill"]]), shape = 21, color = "grey30", size = 1.8, stroke = 0.4, show.legend = FALSE)
	}
	picture + scale_fill_identity(name = NULL, guide = "legend", breaks = legend, labels = tables$legend$label) +
		theme(plot.title.position = "plot", panel.grid = element_blank()) + turned_names(tables$turn_names)
}

##private: the shares of a class against its probabilities, before and after a correction. tables: of cpp_calibration_plot()
calibration_picture = function(tables){
	points = tables$points
	corrected = any(points$when == "corrected")
	picture = picture_of(points, tables) + aes(x = .data[["x"]], y = .data[["y"]], color = .data[["when"]], shape = .data[["when"]]) + geom_abline(slope = 1, intercept = 0, color = "grey60") +
		geom_line(show.legend = corrected) + geom_point(size = 2, show.legend = corrected) + scale_color_manual(name = NULL, values = c(forest = "grey30", corrected = "#257de0")) +
		scale_shape_manual(name = NULL, values = c(forest = 1, corrected = 16)) + theme(plot.title.position = "plot")
	if (nlevels(points$panel) > 1) picture + facet_wrap(~ .data[["panel"]]) + theme(panel.spacing = unit(1, "lines")) else picture + coord_fixed()
}
