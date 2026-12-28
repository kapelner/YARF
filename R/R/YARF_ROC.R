
#' ROC and ROC-like curves
#'
#' Traces the curve of one error rate against another for a two-class response. A forest gives a class and not a score, so there is no
#' threshold to move. Instead, the proportion of the positive class in the samples of the trees is varied, and one forest is built for each
#' proportion. New proportions are tried between those that are far apart on the plot. The rates are out of bag.
#'
#' The positive class is the first level of \code{y}, so reorder the levels, e.g. with \code{\link{relevel}}, to choose the other one.
#'
#' @param X 			The covariate data frame
#' @param y 			The response, a factor with two levels. The first level is the positive class.
#' @param x_axis 		The rate on the x-axis, as a case-insensitive string. The default is \code{"FPR"}. It can be any of the following proportions:
#'   \describe{
#'     \item{\code{"tpr"}}{true positive rate ("sensitivity", "recall"): predicted positive among those truly positive}
#'     \item{\code{"fnr"}}{false negative rate ("miss rate"): predicted negative among those truly positive}
#'     \item{\code{"fpr"}}{false positive rate ("fall-out"): predicted positive among those truly negative}
#'     \item{\code{"tnr"}}{true negative rate ("specificity"): predicted negative among those truly negative}
#'     \item{\code{"ppv"}}{positive predictive value ("precision"): truly positive among those predicted positive}
#'     \item{\code{"fdr"}}{false discovery rate: truly negative among those predicted positive}
#'     \item{\code{"fomr"}}{false omission rate: truly positive among those predicted negative}
#'     \item{\code{"npv"}}{negative predictive value: truly negative among those predicted negative}
#'   }
#' @param y_axis		The rate on the y-axis: any of those of \code{x_axis}. The default is \code{"TPR"}. It must differ from \code{x_axis}, and
#'   the two may not add up to 1 by definition, as \code{"tpr"} and \code{"fnr"} do.
#' @param use_prop_data The size of the sample of each tree, as a proportion of the number of observations. The default, 1, is all of it; less is faster.
#' @param minimum_class_proportion The smallest proportion of either class in the samples. The default is 0.02.
#' @param desired_interval The largest distance wanted between neighboring points of the curve. The default is 0.05. Less gives more points and takes longer.
#' @param tolerance 	No proportion is tried between two that differ by less than this. The default is 0.001.
#' @param y_axis_fine_resolution Whether to look for more points where neighbors are far apart on the y-axis too. The default is \code{FALSE}.
#' @param plot 		Whether to draw the curve after each step, with its points joined by lines. The default is \code{TRUE}.
#' @param verbose 		Whether to print the points after each step. The default is \code{TRUE}.
#' @param ...			Additional arguments passed to \code{\link{YARF}}, such as \code{num_trees}. This cannot include arguments for the samples, which are
#'   drawn here, such as \code{bootstrap_indices} and \code{n_max_per_tree} (see \code{use_prop_data}), or \code{max_seconds}.
#' @return 			A data frame with a row for each forest: the rate on the x-axis, the rate on the y-axis (both columns are named after the rate, in lower case),
#'   and \code{p_pos}, the proportion of the positive class in the samples of its trees. To build the forest of a point again, draw samples with this
#'   proportion and pass them to \code{\link{YARF}} as \code{bootstrap_indices}.
#'
#' @seealso \code{\link{calcAUC}} for the area under the curve
#' @references Fawcett, T. (2006). An introduction to ROC analysis. Pattern Recognition Letters 27(8), 861-874,
#'   \doi{10.1016/j.patrec.2005.10.010}.
#'
#' @examples
#' two = droplevels(iris[iris$Species != "setosa", ])
#' roc = YARFROC(two[, 1:2], two$Species, num_trees = 50, desired_interval = 0.2, seed = 1,
#'   plot = FALSE, verbose = FALSE)
#' roc
#' calcAUC(roc, plot = FALSE)
#'
#' # precision against recall
#' curve = YARFROC(two[, 1:2], two$Species, x_axis = "tpr", y_axis = "ppv", num_trees = 50,
#'   desired_interval = 0.2, seed = 1, plot = FALSE, verbose = FALSE)
#' plot(curve$tpr, curve$ppv, xlab = "recall", ylab = "precision")
#'
#' @author Adam Kapelner
#' @export
YARFROC = function(X, y, 
		x_axis = "FPR", 
		y_axis = "TPR", 
		use_prop_data = 1,
		minimum_class_proportion = 0.02,
		desired_interval = 0.05, 
		tolerance = 0.001,
		y_axis_fine_resolution = FALSE,
		plot = TRUE, 
		verbose = TRUE, 
		...){
	
	assertDataFrame(X)
	assertFactor(y)
	assertCharacter(x_axis)
	assertCharacter(y_axis)
	assertNumber(use_prop_data, lower = .Machine$double.xmin, upper = 1)
	assertNumeric(minimum_class_proportion, lower = 0, upper = 1)
	assertNumeric(desired_interval, lower = 0, upper = 1)
	assertNumeric(tolerance, lower = .Machine$double.xmin)
	assertLogical(y_axis_fine_resolution)
	assertLogical(plot)
	assertLogical(verbose)
	
	x_axis = tolower(x_axis)
	y_axis = tolower(y_axis)
	
	  #all the error checking
	  if (x_axis == y_axis){
		stop("\"x_axis\" and \"y_axis\" must be different.")
	  }
	  if (!(x_axis %in% c("tpr","fnr","fpr","tnr","ppv","fdr","fomr","npv"))){
		stop("\"x_axis\" must be a legal metric.")
	  }
	  if (!(y_axis %in% c("tpr","fnr","fpr","tnr","ppv","fdr","fomr","npv"))){
		stop("\"y_axis\" must be a legal metric.")
		}
	  if (identical(c(x_axis, y_axis), c("tpr", "fnr")) || 
	  identical(c(x_axis, y_axis), c("fnr", "tpr")) ||
	  identical(c(x_axis, y_axis), c("fpr", "tnr")) ||
	  identical(c(x_axis, y_axis), c("tnr", "fpr")) ||
	  identical(c(x_axis, y_axis), c("fomr", "npv")) ||
	  identical(c(x_axis, y_axis), c("npv", "fomr")) ||
	  identical(c(x_axis, y_axis), c("ppv", "fdr")) ||
	  identical(c(x_axis, y_axis), c("fdr", "ppv"))
	  ){
	    stop("Trivial plot since y = 1 - x by definition.")
	  }
	
	y_levels = levels(y)
	num_y_levels = length(y_levels)
	if (num_y_levels != 2){
		stop("Your response must be a factor with two levels.")
	}
	
	if ("n_max_per_tree" %in% ...names()){
		stop("YARFROC() draws the samples of the trees itself: 'use_prop_data' sets their size, not 'n_max_per_tree'.")
	}
	given = intersect(...names(), c("bootstrap_indices", "replace", "sample_fraction", "strata", "sample_sizes", "clusters"))
	if (length(given) > 0){
		stop("YARFROC() draws the samples of the trees itself: '", given[1], "' cannot be given.")
	}
	
	if ("max_seconds" %in% ...names()){
		stop("YARFROC() compares forests with equally many trees, so 'max_seconds' cannot be given.")
	}
	
	#the engine fits this model for each proportion of the first class
	yarf_mod = prepare_YARF(X, y, verbose = FALSE, ...)
	as_results = function(points) stats::setNames(as.data.frame(points), c(x_axis, y_axis, "p_pos"))
	on_step = function(points){
		results = as_results(points)
		if (verbose){
			print(results)
		}
		if (plot){
			print(curve_picture(results))
		}
	}
	as_results(cpp_roc_search(forest_pointer(yarf_mod), x_axis, y_axis, use_prop_data, minimum_class_proportion, desired_interval, tolerance, 
		y_axis_fine_resolution, yarf_mod$forest$settings$seed, on_step, as.integer(get("YARF_NUM_CORES", YARF_globals))))
}

##private: the first column against the second, with the points joined by lines from left to right. Points with an undefined rate are left out.
curve_picture = function(curve, shade = FALSE){
	curve = curve[stats::complete.cases(curve[, 1 : 2]), ]
	picture = ggplot(curve, aes(x = .data[[names(curve)[1]]], y = .data[[names(curve)[2]]]))
	if (nrow(curve) > 1){
		if (shade){
			picture = picture + geom_ribbon(aes(ymin = 0, ymax = .data[[names(curve)[2]]]), alpha = 0.2, fill = "#257de0")
		}
		picture = picture + geom_line(color = "#257de0")
	}
	picture + geom_point(color = "#257de0") + xlim(0, 1) + ylim(0, 1) + labs(x = names(curve)[1], y = names(curve)[2]) + theme_minimal()
}

#' Area under a ROC-like curve
#'
#' The curve is that of the rate on the y-axis against the rate on the x-axis, whichever two were given to \code{\link{YARFROC}}. The area is only
#' over the values of x that the curve reaches: it is not extended to 0 and 1. So areas can be compared only if their curves reach about the same
#' values of x. Points where one of the rates is undefined are left out.
#'
#' @param roc_results 	The result of \code{\link{YARFROC}}: the first column is the x-axis and the second the y-axis. At least two different values of x are needed.
#' @param plot 		Whether to draw the curve, with its points joined by lines and the area under it shaded. The default is \code{TRUE}.
#' @return				The area under the points, by Simpson's rule: one number.
#'
#' @seealso \code{\link{YARFROC}}
#' @references Fawcett, T. (2006). An introduction to ROC analysis. Pattern Recognition Letters 27(8), 861-874,
#'   \doi{10.1016/j.patrec.2005.10.010}.
#'
#' @examples
#' # points of a curve can come from anywhere
#' points = data.frame(fpr = seq(0, 1, by = 0.1), tpr = sqrt(seq(0, 1, by = 0.1)))
#' calcAUC(points, plot = FALSE) # the exact area is 2/3
#' calcAUC(points)
#'
#' @author Adam Kapelner
#' @export
calcAUC = function(roc_results, plot = TRUE){
	assertDataFrame(roc_results, min.cols = 2)
	assertLogical(plot)
	
	#a rate is undefined if it is of no observations, e.g. "ppv" if none are predicted positive
	roc_results = roc_results[stats::complete.cases(roc_results[, 1 : 2]), 1 : 2]
	if (plot){
		print(curve_picture(roc_results, shade = TRUE))
	}
	#do an approximate numerical integration
	cpp_simpson_auc(roc_results[[1]], roc_results[[2]])
}
