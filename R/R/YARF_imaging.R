#' Illustrate trees as image files
#'
#' Draws each tree to a file of its own. A split node shows its rule, where missing values go (\code{<-M} is left and \code{M->} right), the number of its
#' observations and its prediction; a leaf shows its prediction and size. Observations that meet the rule go left.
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
#' @param file_format					The image format of the resulting illustration. Legal values are "png" and "jpg". Default is "png".
#' @param use_real_names				In the illustrations of split rules, set this to \code{TRUE} to use the names in the data frame
#' 										and \code{FALSE} to use "X_1", "X_2", etc. Default is \code{TRUE}.
#' @param title 						The name of the file, which may begin with the path of a directory; otherwise the file is in the
#' 										working directory. Note that "_00t.png" will be added where "t"
#' 										is the tree index and "00" is an appropriate number of leading zeroes.
#' 										Default is "yarf_mod_tree".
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
		open_file = FALSE
	){
	#assert TODO
	if (is.null(trees)){
		trees = 1 : yarf_mod$num_trees
	}
	num_tree_digits = nchar(as.character(yarf_mod$num_trees))

	assertChoice(file_format, c("png", "jpg", "jpeg"))
	set_custom_functions(yarf_mod, list(print_at_split_node = print_at_split_node_script, print_at_leaf = print_at_leaf_script))
	pointer = forest_pointer(yarf_mod)

	for (t in trees){
		filename = paste(title, "_", str_pad(t, num_tree_digits, pad = "0"), ".", file_format, sep = "")
		tree = layout_tree(cpp_tree_nodes(pointer, t - 1L), max_depth)
		tree$text = cpp_tree_node_texts(pointer, t - 1L, tree$id)
		tree$label = label_nodes(tree, if (use_real_names) yarf_mod$training_data_features)
		draw_tree(tree, filename, file_format,
			colors = lapply(list(background = background_rgb_color, line = line_rgb_color, text = text_rgb_color),
				function(rgb_color) grDevices::rgb(rgb_color[1], rgb_color[2], rgb_color[3], maxColorValue = 255)),
			font_family = font_family, font_size = font_size, margin = margin_in_px, character_width = character_width_in_px,
			leaf_distance = 4 * length_in_px_per_half_split, depth_distance = depth_in_px_per_split
		)
		if (open_file & t == trees[1]){
			utils::browseURL(normalizePath(filename))
		}
	}
	invisible(NULL)
}

##private: the nodes of a tree down to max_depth as a data frame with their places: leaves are 1 apart, and a split node is midway
##between its daughters
layout_tree = function(nodes, max_depth){
	tree = as.data.frame(nodes, stringsAsFactors = FALSE)
	if (max_depth > 0){
		tree = tree[tree$depth <= max_depth, ]
	}
	tree$left_row = match(tree$left, tree$id)
	tree$right_row = match(tree$right, tree$id)
	tree$x = NA_real_
	at_end = which(is.na(tree$left_row)) #the rows are in the order parent, left, right, so these go from left to right
	tree$x[at_end] = seq_along(at_end)
	for (i in rev(which(!is.na(tree$left_row)))){ #daughters are below their parents in the table
		tree$x[i] = (tree$x[tree$left_row[i]] + tree$x[tree$right_row[i]]) / 2
	}
	tree
}

##private: the rule or prediction of each node, with its size
label_nodes = function(tree, feature_names){
	two_digits = function(x) ifelse(is.na(x), "", formatC(x, format = "f", digits = 2))
	feature = if (is.null(feature_names)) paste0("X_", tree$split_attribute) else feature_names[tree$split_attribute]
	#a custom split: the names of its features and its values
	custom = vapply(seq_len(nrow(tree)), function(i){
		features = tree$custom_features[[i]]
		names = if (is.null(feature_names)) paste0("X_", features) else feature_names[features]
		paste0(paste(names, collapse = ", "), ": custom (", paste(two_digits(tree$custom_values[[i]]), collapse = ", "), ") (", tree$size[i], ")")
	}, character(1))
	ifelse(tree$is_leaf, paste0("Leaf: ", two_digits(tree$y_pred), " (", tree$size, ")"),
		ifelse(is.na(tree$split_attribute), custom, ifelse(tree$split_on_missing, paste0(feature, " missing -> (", tree$size, ")"),
			paste0(feature, " <= ", two_digits(tree$split_value), ifelse(tree$send_missing_data_right, " M->", " <-M"), " (", tree$size, ") ", 
				two_digits(tree$y_pred)))))
}

##private: draws a tree with the places of layout_tree() to a file
draw_tree = function(tree, filename, file_format, colors, font_family, font_size, margin, character_width, leaf_distance, depth_distance){
	width = 2 * margin + leaf_distance * max(tree$x)
	height = 2 * margin + depth_distance * (max(tree$depth) - 1)
	if (max(width, height) > 32767){
		stop("The illustration would be ", width, " x ", height, " pixels, but 32767 is the limit. Please set 'max_depth' or a smaller 'length_in_px_per_half_split'.")
	}
	device = if (file_format == "png") grDevices::png else grDevices::jpeg
	device(filename, width = width, height = height, units = "px", pointsize = font_size, bg = colors$background, family = font_family)
	on.exit(grDevices::dev.off())
	par(mar = c(0, 0, 0, 0), xaxs = "i", yaxs = "i")
	plot.new()
	plot.window(c(0, width), c(height, 0))
	x = margin + leaf_distance * (tree$x - 0.5)
	y = margin + depth_distance * (tree$depth - 1)
	for (daughter in list(tree$left_row, tree$right_row)){
		i = which(!is.na(daughter))
		segments(x[i], y[i], x[daughter[i]], y[i], col = colors$line)
		segments(x[daughter[i]], y[i], x[daughter[i]], y[daughter[i]], col = colors$line)
	}
	left_end = x - nchar(tree$label) / 2 * character_width
	text(left_end, y - font_size, tree$label, adj = c(0, 0.5), col = colors$text)
	has_text = nzchar(tree$text)
	if (any(has_text)){
		text(left_end[has_text], y[has_text] + font_size / 2, tree$text[has_text], adj = c(0, 1), col = colors$text)
	}
}
