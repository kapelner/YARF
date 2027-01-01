#' How the installed package was compiled
#'
#' The package is compiled for all computers by default, and uses faster instructions (AVX2) for its innermost loops if the
#' processor has them. If you install it from source for one computer only, it can be tuned to it:
#' \preformatted{
#' Sys.setenv(YARF_PORTABLE = "0")
#' install.packages("YARF", type = "source") # or R CMD INSTALL
#' }
#' This adds \code{-O3 -march=native}. Such an installation may crash on other computers. The file
#' \code{configure} in the source of the package lists all settings. None of them changes the forests.
#'
#' @return A list: \code{portable}, \code{link_time_optimization}, \code{profile_guided_optimization}, the compiler
#'   \code{flags} that YARF adds to those of R, the \code{compiler}, and which \code{kernels} (innermost loops) are used on this
#'   processor.
#'
#' @examples
#' YARF_build_info()$kernels
#'
#' @author Adam Kapelner
#' @export
YARF_build_info = function() engine_function("build_info")
