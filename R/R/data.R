#' Automobile data
#'
#' Specifications and prices of 201 automobiles, for examples. It has factors and numbers, and 49 missing values.
#'
#' @format A data frame with 201 rows and 25 variables. The last, \code{log_price}, is the response. The others describe the insurance risk (\code{symboling},
#'   \code{normalized_losses}), the body, the engine and the fuel consumption (\code{city_mpg}, \code{highway_mpg}).
#' @source Schlimmer, J. (1985). Automobile. UCI Machine Learning Repository, \doi{10.24432/C5B01C}, licensed under
#'   \href{https://creativecommons.org/licenses/by/4.0/}{CC BY 4.0}. Changed: the 201 rows with a price,
#'   whose logarithm is \code{log_price}, without the variable \code{make}, and with other names.
#' @examples
#' data(automobile)
#' fit = YARF(Xy = automobile, num_trees = 50, seed = 1, verbose = FALSE)
#' fit
#' @name automobile
NULL

#' Benchmark regression datasets
#'
#' Three data frames for benchmarks of regression: \code{triazine}, \code{wine.red} and \code{wine.white}.
#'
#' @format Data frames whose last column is the response, with 186, 1,599 and 4,898 rows and 59, 12 and 12 variables.
#' @source \code{triazine}: King, R. Qualitative Structure Activity Relationships. UCI Machine Learning Repository,
#'   \doi{10.24432/C5TP54}, licensed under \href{https://creativecommons.org/licenses/by/4.0/}{CC BY 4.0}. Changed: two constant variables
#'   are left out, the variables have names, and the activity is last. The authors ask for references to the two papers below.
#'
#'   \code{wine.red} and \code{wine.white}: Cortez, P., Cerdeira, A., Almeida, F., Matos, T. and Reis, J. (2009). Wine Quality.
#'   UCI Machine Learning Repository, \doi{10.24432/C56S3T}, licensed under
#'   \href{https://creativecommons.org/licenses/by/4.0/}{CC BY 4.0}.
#' @references King, R. D., Hirst, J. D. and Sternberg, M. J. E. (1995). Comparison of artificial intelligence methods for modeling
#'   pharmaceutical QSARs. Applied Artificial Intelligence 9(2), 213-233, \doi{10.1080/08839519508945474}.
#'
#'   Hirst, J. D., King, R. D. and Sternberg, M. J. E. (1994). Quantitative structure-activity relationships by neural networks and
#'   inductive logic programming. II. The inhibition of dihydrofolate reductase by triazines. Journal of Computer-Aided Molecular Design
#'   8(4), 421-432, \doi{10.1007/BF00125376}.
#' @examples
#' data(benchmark_datasets) # makes triazine, wine.red and wine.white
#' fit = YARF(Xy = triazine, num_trees = 50, seed = 1, verbose = FALSE)
#' fit
#'
#' \donttest{
#' wine.red$quality = as.numeric(wine.red$quality)
#' fit = YARF(Xy = wine.red, num_trees = 500, seed = 1, verbose = FALSE)
#' fit
#' }
#' @name benchmark_datasets
#' @aliases triazine wine.red wine.white
NULL
