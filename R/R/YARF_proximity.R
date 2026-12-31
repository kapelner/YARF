#' Proximities as a matrix
#'
#' How alike observations are to the forest. Two observations are alike if they often land in the same leaf, whatever the scale of their features and whether they are numbers or factors.
#' There are three kinds:
#' \describe{
#'   \item{\code{"leaf"}}{The share of the trees where both are in the same leaf (Breiman, 2001). For the training data it is too large, as trees separate the observations
#'     that they were built from more, or hold copies of them together.}
#'   \item{\code{"oob"}}{The same, but only among the trees where both are out of bag. \code{NaN} if there is no such tree. Data that are not the training data are always out of bag.}
#'   \item{\code{"gap"}}{RF-GAP (Rhodes et al., 2023): how much the forest uses observation j of the training data to predict i. Among the trees where i is out of bag, it is the average share that j has of the
#'     sample in the leaf of i. So the average of the responses of the training data, weighted with a row of this matrix, is the out-of-bag prediction for a regression (for new data the
#'     prediction), and for a classification it gives the probabilities of the classes. The matrix is not symmetric, its rows add up to 1, and its diagonal is 0.}
#' }
#'
#' With \code{honest = TRUE}, the sample in the description of \code{"gap"} is the half that estimates the leaves.
#'
#' With \code{"gap"}, \code{weights} of the model count as they do in the leaves. That the average is the prediction does not hold for models with custom functions for the predictions or their aggregation, or after
#' \code{\link{YARF_shrink}}, whose predictions are no averages of the responses in a leaf.
#'
#' The matrix has a number for each pair, 8 bytes each: 10,000 observations need 0.75 GB. \code{\link{YARF_outliers}} and \code{\link{YARF_map}} do without it.
#'
#' @param yarf_mod 	The YARF model object
#' @param X1 			A data frame with a row for each observation. The default, \code{NULL}, is for the training data of the model.
#' @param X2 			The same for the second observation of each pair. It must be \code{NULL} for \code{type = "gap"}.
#' @param type 		\code{"leaf"}, \code{"oob"} or \code{"gap"}: see above
#' @param rows 		Only these rows of \code{X1}, for example to do large data in parts. The default, \code{NULL}, is for all.
#' @param max_gb 		A larger result, in GB, is an error, as it could make the computer unusable. The default is 4.
#' @return 			A matrix with a row for each observation of \code{X1} and a column for each of \code{X2}
#'
#' @seealso \code{\link{compute_raw_proximity_info}} for more about each pair in each tree
#' @references Breiman, L. (2001). Random forests. Machine Learning 45(1), 5-32, \doi{10.1023/A:1010933404324}.
#'
#'   Rhodes, J. S., Cutler, A. and Moon, K. R. (2023). Geometry- and accuracy-preserving random forest proximities. IEEE Transactions on
#'   Pattern Analysis and Machine Intelligence 45(9), 10947-10959, \doi{10.1109/TPAMI.2023.3263774}.
#'
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 100, seed = 1, verbose = FALSE)
#' round(YARF_proximity(fit, iris[c(1, 51, 101), 2:4], iris[c(2, 52, 102), 2:4]), 2)
#'
#' # which flowers are used to predict the first one, and the prediction from them
#' gap = YARF_proximity(fit, type = "gap")
#' head(order(gap[1, ], decreasing = TRUE))
#' all.equal(drop(gap %*% iris$Sepal.Length), fit$y_oob)
#'
#' @author Adam Kapelner
#' @export
YARF_proximity = function(yarf_mod, X1 = NULL, X2 = NULL, type = "leaf", rows = NULL, max_gb = 4){
	assertClass(yarf_mod, "YARF")
	assertDataFrame(X1, null.ok = TRUE)
	assertDataFrame(X2, null.ok = TRUE)
	assertChoice(type, c("leaf", "oob", "gap"))
	assertNumber(max_gb, lower = 0)
	if (type == "gap" && !is.null(X2)){
		stop("The proximities of type \"gap\" are to the training data, so 'X2' cannot be given.")
	}
	n1 = if (is.null(X1)) yarf_mod$n else nrow(X1)
	n2 = if (is.null(X2)) yarf_mod$n else nrow(X2)
	if (n1 == 0 || n2 == 0){
		stop("There are no observations to compare.")
	}
	assertIntegerish(rows, lower = 1, upper = n1, any.missing = FALSE, min.len = 1, null.ok = TRUE)
	gigabytes = 8 * (if (is.null(rows)) n1 else length(rows)) * n2 / 2^30
	if (gigabytes > max_gb){
		stop("The matrix would take ", signif(gigabytes, 3), " GB. Take fewer 'rows' at a time, or allow it with 'max_gb'.")
	}
	as_matrix = function(X, name){
		if (is.null(X)){
			return(NULL)
		}
		X = features_from_formula(X, yarf_mod)
		if (!yarf_mod$use_missing_data && anyNA(X[intersect(names(yarf_mod$X), names(X))])){
			stop("'", name, "' has missing values, which this model cannot handle.")
		}
		X = pre_process_new_data(X, yarf_mod)
		storage.mode(X) = "double"
		X
	}
	cpp_proximities(forest_pointer(yarf_mod), type, as_matrix(X1, "X1"), as.integer(rows), as_matrix(X2, "X2"), as.integer(get("YARF_NUM_CORES", YARF_globals)))
}

#' Outliers, by the proximities of the forest
#'
#' An observation is an outlier if it has small proximities to all others of its class, or to all others in a regression. The score is the measure of Breiman's program for random forests: the number of
#' observations divided by the sum of the squared proximities to the class, minus the median of this in the class, and divided by its median absolute deviation. Breiman suggests to look at observations with a score above 10.
#'
#' The proximities are not kept in memory, so this works for large data too, but the time grows with the square of the number of observations.
#'
#' @param yarf_mod 	The YARF model object
#' @param type 		Which proximities to use: \code{"leaf"}, those of all trees, or \code{"oob"}, only those of trees for which both observations are out of bag. See \code{\link{YARF_proximity}}.
#' @return 			The score of each observation of the training data. It is \code{NA} if the observation was never out of bag with \code{type = "oob"}, and infinite if the others of the class
#'   do not differ, as their deviation is 0.
#'
#' @references Breiman, L. and Cutler, A. (2004). Random forests. \url{https://www.stat.berkeley.edu/~breiman/RandomForests/cc_home.htm}
#' @seealso \code{\link{YARF_proximity}}, \code{\link{YARF_map}}
#' @examples
#' # a flower with the label of another species
#' flowers = iris
#' flowers$Species[1] = "virginica"
#' fit = YARF(flowers[, 1:4], flowers$Species, num_trees = 200, seed = 1, verbose = FALSE)
#' scores = YARF_outliers(fit)
#' head(order(scores, decreasing = TRUE))
#' scores[1]
#'
#' @author Adam Kapelner
#' @export
YARF_outliers = function(yarf_mod, type = "leaf"){
	assertClass(yarf_mod, "YARF")
	assertChoice(type, c("leaf", "oob"))
	
	scores = cpp_outlier_scores(forest_pointer(yarf_mod), type, as.integer(get("YARF_NUM_CORES", YARF_globals)))
	replace(scores, is.nan(scores), NA)
}

#' A map of the observations, by the proximities of the forest
#'
#' Gives each observation of the training data a place, such that observations that are alike to the forest are close to each other: classical multidimensional scaling (Torgerson, 1952) of the proximities. As in
#' Breiman's program, the squared distance between two observations is 1 minus their proximity, the share of the trees where both are in the same leaf. In as many dimensions as there are observations, the
#' distances on the map would be exactly these.
#'
#' The matrix of the proximities is never made, so the memory grows with the number of observations and not with its square. The places are the same on every computer. A dimension could as well be
#' mirrored: here its largest coordinate, in absolute value, is positive.
#'
#' @param yarf_mod 			The YARF model object
#' @param num_dimensions 		The number of dimensions of the map. The default is 2.
#' @return 					A list with
#'   \itemize{
#'     \item \code{points}: a matrix with a row for each observation and a column for each dimension, the most important first;
#'     \item \code{eigenvalues}: how much each dimension tells, which is the sum of its squared coordinates;
#'     \item \code{share}: the same as a share of the sum over all dimensions that there are.
#'   }
#'
#' @references Torgerson, W. S. (1952). Multidimensional scaling: I. Theory and method. Psychometrika 17(4), 401-419, \doi{10.1007/BF02288916}.
#'
#'   Breiman, L. and Cutler, A. (2004). Random forests. \url{https://www.stat.berkeley.edu/~breiman/RandomForests/cc_home.htm}
#' @seealso \code{\link{YARF_proximity}}, \code{\link{YARF_outliers}}
#' @examples
#' fit = YARF(iris[, 1:4], iris$Species, num_trees = 100, seed = 1, verbose = FALSE)
#' map = YARF_map(fit)
#' map$share
#' plot(map$points, col = iris$Species, asp = 1)
#'
#' @author Adam Kapelner
#' @export
YARF_map = function(yarf_mod, num_dimensions = 2){
	assertClass(yarf_mod, "YARF")
	assertCount(num_dimensions, positive = TRUE)
	if (num_dimensions >= yarf_mod$n){
		stop("'num_dimensions' must be smaller than the number of observations.")
	}
	
	map = cpp_proximity_map(forest_pointer(yarf_mod), as.integer(num_dimensions), yarf_mod$forest$settings$seed, as.integer(get("YARF_NUM_CORES", YARF_globals)))
	colnames(map$points) = paste("dimension", seq_len(num_dimensions))
	list(points = map$points, eigenvalues = map$eigenvalues, share = map$eigenvalues / map$total)
}
