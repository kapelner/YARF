#' YARF: Yet Another Random Forests Package
#'
#' A customizable, asynchronous, and parallelized random forest implementation
#' with user-defined splitting and aggregation behavior in C++, missingness incorporated
#' in attributes, variable importance, interaction detection, and
#' tree inspection.
#'
#' Start with \code{\link{YARF}}, which builds a forest, and \code{\link{predict.YARF}}. \code{\link{YARF_custom_functions}} describes how to replace the steps of the algorithm. The vignette
#' \code{vignette("YARF", package = "YARF")} goes through all features.
#'
#' @references Breiman, L. (2001). Random forests. Machine Learning 45(1), 5-32, \doi{10.1023/A:1010933404324}.
#'
#' @examples
#' fit = YARF(iris[, 1:4], iris$Species, num_trees = 50, seed = 1, verbose = FALSE)
#' fit
#' predict(fit, iris[c(1, 51, 101), 1:4])
#'
#' @keywords internal
#' @import      stats graphics readr stringr checkmate ggplot2 gridExtra
#' @importFrom  utils packageVersion
#' @importFrom  Rcpp sourceCpp
#' @importFrom  RcppEigen RcppEigen.package.skeleton
#' @useDynLib   YARF, .registration = TRUE
##### Run "library(roxygen2); roxygenise("R", clean = TRUE)" to regenerate all Rd files and NAMESPACE and DESCRIPTION file
##### but make sure you are in the root directory of the project
##### RcppEigen is imported because custom functions are compiled with its headers when they are used: with LinkingTo alone it
##### would be missing where YARF was installed as a binary
"_PACKAGE"
