#' YARF: Yet Another Random Forests Package
#'
#' A customizable, asynchronous, and parallelized random forest implementation
#' with user-defined splitting and aggregation behavior in C++, missingness incorporated
#' in attributes, imputation, variable importance, interaction detection, and
#' tree inspection.
#'
#' @keywords internal
#' @import      stats graphics readr stringr checkmate ggplot2 gridExtra R6 Bolstad2
#' @importFrom  utils packageVersion
#' @importFrom  Rcpp sourceCpp
#' @importFrom  RcppEigen RcppEigen.package.skeleton
#' @useDynLib   YARF, .registration = TRUE
##### Run "library(roxygen2); roxygenise("YARF", clean = TRUE)" to regenerate all Rd files and NAMESPACE and DESCRIPTION file
##### but make sure you are in the root directory of the project
##### RcppEigen is imported because custom functions are compiled with its headers when they are used: with LinkingTo alone it
##### would be missing where YARF was installed as a binary
"_PACKAGE"
