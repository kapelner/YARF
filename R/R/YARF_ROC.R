
#' ROC and ROC-like curves
#' 
#' This generates data with a plot of an ROC curve or an ROC like curve for binary response
#' 
#' @param X 			The covariate data frame
#' @param y 			The binary response vector
#' @param x_axis 		The rate to plot on the x-axis of the ROC like plot as a 3-character case-insensitive string. 
#' 						The default is "FPR" but it canbe any of the following:
#' 
#' 							"tpr" - true positive rate (AKA "sensitivity" or "recall") i.e the number predicted positive among those truly positive
#' 							"fnr" - false negative rate (AKA "miss rate") i.e the number predicted negative among those truly positive
#' 							"fpr" - false positive rate (AKA "fall-out") i.e. the number predicted positive among those truly negative
#' 							"tnr" - true negative rate (AKA "specificity") i.e. the number predicted negative among those truly negative
#' 							"ppv" - positive predictive value i.e. the number truly positive among those predicted positive 
#' 							"fdr" - false discovery rate i.e. the number truly negative among those predicted positive
#' 							"fomr" - false omission rate i.e. the number truly positive among those predicted negative
#' 							"npv" - negative predictive value i.e. the number truly negative among those predicted negative 
#' 	
#' @param y_axis		The rate to plot on the y-axis of the ROC like plot as a 3-character string. 
#' 						The default is "TPR" but it can be any of those
#' 						listed in the documentation for the \code{x_axis} parameter. Must be different from \code{x-axis}.
#' @param use_prop_data The size of the sample of each tree, as a proportion of the number of observations. The default, 1, is all of it; less is faster.
#' @param minimum_class_proportion Smallest positive-class proportion considered while tracing the curve.
#' @param desired_interval Target spacing between adjacent metric values.
#' @param tolerance Recursion stops when candidate class proportions differ by less than this value.
#' @param y_axis_fine_resolution Whether to make an additional pass emphasizing resolution on the y-axis.
#' @param plot Whether to draw intermediate and final ROC-like plots.
#' @param verbose Whether to print progress information.
#' @param ...			Additional arguments passed to YARF construction. This cannot include \code{bootstrap_indicies}.
#' @return 				A data frame containing all
#' 						models with the percent of first class in \code{levels(y)} for the bootstrap indices to replicate
#' 						any point on the plot.
#' 
#' @author Adam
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
	
	if ("bootstrap_indices" %in% ...names()){
		stop("YARFROC() draws the samples of the trees itself: 'bootstrap_indices' cannot be given.")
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
			print(ggplot(results, aes(x = .data[[x_axis]], y = .data[[y_axis]])) + 
				xlim(0, 1) +
				ylim(0, 1) +
				geom_point() + 
				geom_smooth(method = 'loess', fill = NA))
		}
	}
	as_results(cpp_roc_search(forest_pointer(yarf_mod), x_axis, y_axis, use_prop_data, minimum_class_proportion, desired_interval, tolerance, 
		y_axis_fine_resolution, yarf_mod$forest$settings$seed, on_step, as.integer(get("YARF_NUM_CORES", YARF_globals))))
}

#' Calculates the area under the curve
#'
#' The curve is that of the rate on the y-axis against the rate on the x-axis, whichever two were given to \code{YARFROC}. The area is only
#' over the values of x that the curve reaches: it is not extended to 0 and 1. Points where one of the rates is undefined are left out.
#'
#' @param roc_results 		The results from the function \code{YARFROC}: the first column is the x-axis and the second the y-axis.
#' @param plot 				Make a plot of the curve with the area under it shaded in? Default is \code{TRUE}.
#'
#' @return					The area under the curve approximated via numerical integration.
#' @export
calcAUC = function(roc_results, plot = TRUE){
	assertDataFrame(roc_results, min.cols = 2)
	assertLogical(plot)
	
	#a rate is undefined if it is of no observations, e.g. "ppv" if none are predicted positive
	roc_results = roc_results[stats::complete.cases(roc_results[, 1 : 2]), 1 : 2]
	x_axis = colnames(roc_results)[1]
	y_axis = colnames(roc_results)[2]
	x = roc_results[[1]]
	y = roc_results[[2]]
	if (plot){
		print(ggplot(roc_results, aes(x = .data[[x_axis]], y = .data[[y_axis]])) + 
			geom_point() + 
			xlim(0, 1) +
			ylim(0, 1) +
			geom_smooth(method = 'loess', fill = NA) + 
			geom_ribbon(aes(ymin = 0, ymax = predict(loess(y ~ x))), alpha = 0.3, fill = 'green'))
	}
	#do an approximate numerical integration
	cpp_simpson_auc(x, y)
}
