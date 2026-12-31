#' Illustrate trees as image files
#'
#' Draws each tree to a file of its own. A split node shows its rule, where missing values go (\code{<-M} is left and \code{M->} right), the number of its
#' observations and its prediction; a leaf shows its prediction and size. Observations that meet the rule go left.
#'
#' With \code{color_by}, \code{branch_width}, \code{observation} or \code{show_data}, the nodes are boxes. The prediction of a split node is then what it would predict if it were a leaf: that is not known if there is a
#' \code{node_assign_script}. Leaves are as far apart as the texts need, but at least four times \code{length_in_px_per_half_split}, and long names are cut. The texts are expected to be as wide as
#' in Arial, or in proportion to \code{character_width_in_px}: with a wider font such as DejaVu Sans, take about \code{4.8} instead of \code{4.2}.
#'
#' In the plots of \code{show_data}, the feature goes from its lowest to its highest value in the node, and the responses of a regression from the lowest to the highest one of the tree. An
#' observation that is several times in the sample is one point, but counts as often in the histogram of a classification, where the weights of observations and classes count too. Of more than 200
#' observations of a regression, 200 are drawn at random. Missing values are in a strip at the side where they go, and spread at random. If the levels of a factor are split into groups, each has a
#' column, and a custom split has one for each side.
#'
#' With \code{file_format = "html"}, each tree is a page of its own for a browser, with all that the images can have. It needs neither a server nor the internet, so it can be sent to others, but it has the
#' names, levels and rules of the tree and, with \code{show_data}, observations. A click on a node, or the arrow keys, tell its whole rule with all levels, the way to it from the root, its cost and the
#' shares of the classes. A double click, or Enter, folds what is below a node, \code{+} and \code{-} change the size, and \code{0} fits the tree into the window. Trees with more than 32 leaves are folded at first.
#'
#' @param yarf_mod						The YARF model whose trees are to be illustrated
#' @param trees 						A vector of the tree indices (a subset of 1...num_trees). The default, \code{NULL}, is for all trees.
#' @param max_depth						Illustrate the tree only up to this depth. Default is \code{-1}
#' 										indicating no restriction. Images can be at most 32,767 pixels wide, so large trees need this.
#' @param background_rgb_color 			A vector with 3 elements in \code{0, 1, ..., 255} specifying the RGB color
#' 										of the background. Default is \code{c(255, 255, 255)} for white.
#' @param line_rgb_color 				A vector with 3 elements in \code{0, 1, ..., 255} specifying the RGB color
#' 										of the lines. Default is \code{c(100, 100, 100)} for grey.
#' @param text_rgb_color				A vector with 3 elements in \code{0, 1, ..., 255} specifying the RGB color
#' 										of the text. Default is \code{c(0, 0, 0)} for black.
#' @param font_family 					The font family of the text in the illustration. Default is \code{"Arial"}.
#' @param font_size 					The font size in the illustrations in pixels. Default is \code{12}.
#' @param margin_in_px 					The margin in pixels of the entire illustration (equal on all sides). Default
#' 										is \code{70}.
#' @param character_width_in_px 		Estimate as to the size of the character width in pixels. Differs based on fonts. Default is \code{4.2}.
#' @param length_in_px_per_half_split 	A quarter of the distance between neighboring leaves in pixels. Default is \code{20}.
#' @param depth_in_px_per_split 		The length of the depth of a split in pixels. Default is \code{100}.
#' @param print_at_split_node_script	A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) which creates a special custom message to be printed
#' 										at split nodes (see below). The default is \code{NULL} which prints no special message.
#'
#' 										std::string printAtSplitNode(Node& node)\{
#'
#' 											...
#'
#' 											return message; //a string
#'
#' 										\}
#'
#' @param print_at_leaf_script			A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) which creates a special custom message to be printed
#' 										at leaf nodes (see below). The default is \code{NULL} which prints no special message.
#'
#' 										std::string printAtLeaf(Node& node)\{
#'
#' 											...
#'
#' 											return message; //a string
#'
#' 										\}
#'
#' @param file_format					The format of the resulting files: \code{"png"} (the default), \code{"jpg"}, or \code{"html"} for pages that can be zoomed, folded and asked about their nodes (see below).
#' @param use_real_names				In the illustrations of split rules, set this to \code{TRUE} to use the names in the data frame
#' 										and \code{FALSE} to use "X_1", "X_2", etc. Default is \code{TRUE}.
#' @param title 						The name of the files, which may begin with the path of a directory; otherwise the file is in the
#' 										working directory. Note that "_00t.png" will be added where "t"
#' 										is the tree index and "00" is an appropriate number of leading zeroes.
#' 										Default is "yarf_mod_tree".
#' @param color_by						\code{"prediction"} fills each node with a color for its prediction. For a regression, it is the darker the higher the prediction is, from the lowest to the
#' 										highest one of the tree. For a classification, each class has a color, which is the paler the smaller the share of the class in the node is. A legend is below
#' 										the tree. The default, \code{NULL}, is for no colors.
#' @param branch_width					The width in pixels of a branch that has all observations of the tree. All others are as wide as their share of the observations (not of their weights), but at least
#' 										one pixel. The default, \code{NULL}, draws thin lines.
#' @param observation					The path of this observation is drawn with thick lines, and each split on it also has its own value: the number of a row of the training data, or a data
#' 										frame with one row of new data. The default, \code{NULL}, is for no path.
#' @param show_data						Should each node have a small plot of the observations that the tree was built from? For a regression, their responses against the feature of the split, with the cutoff and what
#' 										both sides predict; for a classification, a histogram of the feature with the classes in colors, or their shares in a leaf. Default is \code{FALSE}. See below.
#' @param open_file						Should the first file be opened by the operating system? Default is \code{FALSE}.
#' @return 								\code{NULL}, invisibly. The function is called for the files that it writes.
#'
#' @seealso \code{\link{prediction_nodes}} for the nodes as R objects
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' file = file.path(tempdir(), "my_tree")
#' illustrate_trees(fit, trees = 1, max_depth = 4, title = file, font_family = "sans")
#' list.files(tempdir(), "my_tree")
#'
#' # with a line of your own at each leaf, in JavaScript, which needs no compiler
#' illustrate_trees(fit, trees = 2, max_depth = 4, title = file, font_family = "sans",
#'   print_at_leaf_script =
#'     js("function printAtLeaf(node) { return 'cost ' + node.cost().toFixed(2); }"))
#' # a page for the browser, with the data
#' illustrate_trees(fit, trees = 1, title = file, file_format = "html", show_data = TRUE)
#' unlink(list.files(tempdir(), "my_tree", full.names = TRUE))
#'
#' @author Adam Kapelner
#' @export
illustrate_trees = function(yarf_mod,
		trees = NULL,
		max_depth = -1,
		background_rgb_color = c(255, 255, 255),
		line_rgb_color = c(100, 100, 100),
		text_rgb_color = c(0, 0, 0),
		font_family = "Arial",
		font_size = 12,
		margin_in_px = 70,
		character_width_in_px = 4.2,
		length_in_px_per_half_split = 20,
		depth_in_px_per_split = 100,
		print_at_split_node_script = NULL,
		print_at_leaf_script = NULL,
		file_format = "png",
		use_real_names = TRUE,
		title = "yarf_mod_tree",
		open_file = FALSE,
		color_by = NULL,
		branch_width = NULL,
		observation = NULL,
		show_data = FALSE
	){
	assertClass(yarf_mod, "YARF")
	assertChoice(color_by, "prediction", null.ok = TRUE)
	assertFlag(show_data)
	assertNumber(branch_width, lower = 1, finite = TRUE, null.ok = TRUE)
	if (is.null(trees)){
		trees = 1 : yarf_mod$num_trees
	}
	num_tree_digits = nchar(as.character(yarf_mod$num_trees))

	assertChoice(file_format, c("png", "jpg", "jpeg", "html"))
	set_custom_functions(yarf_mod, list(print_at_split_node = print_at_split_node_script, print_at_leaf = print_at_leaf_script))
	pointer = forest_pointer(yarf_mod)
	boxes = !is.null(color_by) || !is.null(branch_width) || !is.null(observation) || show_data
	options = list(max_depth = as.integer(max_depth), real_names = use_real_names, margin = margin_in_px, leaf_distance = 4 * length_in_px_per_half_split,
		depth_distance = depth_in_px_per_split, character_width = character_width_in_px, font_size = font_size, color = !is.null(color_by), show_data = show_data,
		branch_width = if (is.null(branch_width)) 0 else branch_width, observation = features_of_observation(yarf_mod, observation), class_names = enc2utf8(as.character(yarf_mod$y_levels)))

	for (t in trees){
		filename = paste(title, "_", str_pad(t, num_tree_digits, pad = "0"), ".", file_format, sep = "")
		if (file_format == "html"){
			page = cpp_tree_html(pointer, as.integer(t) - 1L, options, paste("Tree", t, "of", yarf_mod$num_trees), font_family, as.integer(background_rgb_color), as.integer(line_rgb_color), as.integer(text_rgb_color))
			writeLines(page, connection <- file(filename, "wb"), useBytes = TRUE)
			close(connection)
			if (open_file & t == trees[1]){
				utils::browseURL(normalizePath(filename))
			}
			next
		}
		drawing = if (boxes) cpp_tree_picture(pointer, t - 1L, options) else cpp_tree_drawing(pointer, t - 1L, as.integer(max_depth), use_real_names, margin_in_px, 4 * length_in_px_per_half_split, depth_in_px_per_split, character_width_in_px, font_size)
		draw_tree(drawing, filename, file_format,
			colors = lapply(list(background = background_rgb_color, line = line_rgb_color, text = text_rgb_color),
				function(rgb_color) grDevices::rgb(rgb_color[1], rgb_color[2], rgb_color[3], maxColorValue = 255)),
			font_family = font_family, font_size = font_size
		)
		if (open_file & t == trees[1]){
			utils::browseURL(normalizePath(filename))
		}
	}
	invisible(NULL)
}

##private: draws what cpp_tree_drawing() gives to a file
draw_tree = function(drawing, filename, file_format, colors, font_family, font_size){
	if (max(drawing$width, drawing$height) > 32767){
		stop("The illustration would be ", drawing$width, " x ", drawing$height, " pixels, but 32767 is the limit. Please set 'max_depth' or a smaller 'length_in_px_per_half_split'.")
	}
	device = if (file_format == "png") grDevices::png else grDevices::jpeg
	device(filename, width = drawing$width, height = drawing$height, units = "px", pointsize = font_size, bg = colors$background, family = font_family)
	on.exit(grDevices::dev.off())
	par(mar = c(0, 0, 0, 0), xaxs = "i", yaxs = "i")
	plot.new()
	plot.window(c(0, drawing$width), c(drawing$height, 0))
	if (!is.null(drawing$legend)){
		return(draw_boxes(drawing, colors))
	}
	lines = drawing$lines
	if (nrow(lines) > 0){
		segments(lines$from_x, lines$from_y, lines$to_x, lines$to_y, col = colors$line)
	}
	nodes = drawing$nodes
	text(nodes$label_x, nodes$label_y, nodes$label, adj = c(0, 0.5), col = colors$text)
	with_text = nodes[nzchar(nodes$text), ]
	if (nrow(with_text) > 0){
		text(with_text$text_x, with_text$text_y, with_text$text, adj = c(0, 1), col = colors$text)
	}
}

##private: the features of the observation as the trees know them, one number for each; none for NULL
features_of_observation = function(yarf_mod, observation){
	if (is.null(observation)){
		return(numeric())
	}
	if (is.data.frame(observation)){
		if (nrow(observation) != 1){
			stop("'observation' must be a data frame with one row, or the number of a row of the training data.")
		}
		return(as.numeric(prepare_new_data(yarf_mod, observation)))
	}
	assertInt(observation, lower = 1, upper = yarf_mod$n)
	as.numeric(yarf_mod$model_matrix_training_data[observation, ])
}

##private: draws what cpp_tree_picture() gives. A line of one pixel has the width 96 / 72 in a device with 72 pixels per inch.
draw_boxes = function(drawing, colors){
	nodes = drawing$nodes
	lines = drawing$lines
	pixels = 96 / 72
	for (on_path in c(FALSE, TRUE)){ #the path is on top
		some = lines[lines$on_path == on_path, ]
		if (nrow(some) > 0){
			segments(some$from_x, some$from_y, some$to_x, some$to_y, col = if (on_path) colors$text else colors$line, lwd = (if (on_path) pmax(some$width, 3) else some$width) * pixels, lend = "square")
		}
	}
	num_classes = max(0, drawing$legend$items$class)
	fill = colors_of(nodes$shade, nodes$class, num_classes)
	rect(nodes$left, nodes$bottom, nodes$right, nodes$top, col = ifelse(is.na(fill), colors$background, fill), border = ifelse(nodes$on_path, colors$text, colors$line), lwd = ifelse(nodes$on_path, 3, 1) * pixels)
	text(nodes$x, nodes$label_y, nodes$label, adj = c(0.5, 0.5), col = colors$text)
	own = nodes[nzchar(nodes$own_value), ]
	if (nrow(own) > 0){
		text(own$x, own$own_value_y, own$own_value, adj = c(0.5, 0.5), col = colors$text, font = 2)
	}
	with_text = nodes[nzchar(nodes$text), ]
	if (nrow(with_text) > 0){
		text(with_text$text_x, with_text$text_y, with_text$text, adj = c(0, 1), col = colors$text)
	}
	data = drawing$data
	if (!is.null(data$note)){
		rect(data$panels$left, data$panels$bottom, data$panels$right, data$panels$top, col = colors$background, border = NA)
		bars = data$bars
		if (nrow(bars) > 0){
			rect(bars$left, bars$bottom, bars$right, bars$top, col = colors_of(rep(1, nrow(bars)), bars$class, num_classes), border = colors$line, lwd = 0.5 * pixels)
		}
		points(data$points$x, data$points$y, pch = 16, cex = 0.5, col = grDevices::adjustcolor(colors$text, 0.45))
		marks = data$marks
		segments(marks$from_x, marks$from_y, marks$to_x, marks$to_y, col = ifelse(marks$kind == 0, colors$line, colors$text), lwd = c(1, 1.5, 2)[marks$kind + 1] * pixels, lty = c("solid", "22", "solid")[marks$kind + 1],
			lend = "butt")
		text(data$note_x, data$note_y, data$note, adj = c(0, 0.5), col = colors$text)
	}
	legend = drawing$legend
	if (!is.null(legend$title)){
		text(legend$title_x, legend$title_y, legend$title, adj = c(0, 0.5), col = colors$text)
		items = legend$items
		half = legend$size / 2
		rect(items$x - half, items$y + half, items$x + half, items$y - half, col = colors_of(items$shade, items$class, num_classes), border = colors$line)
		text(items$label_x, items$y, items$label, adj = c(0, 0.5), col = colors$text)
	}
}
