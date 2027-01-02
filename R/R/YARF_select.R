#' Select the variables that matter
#'
#' Finds all variables that tell something about the response, by comparing them with copies whose rows are permuted: Boruta (Kursa and Rudnicki, 2010).
#'
#' In each round, a forest with the settings of your model is built for the variables and a \emph{shadow} of each: a copy whose rows are permuted, so that it tells nothing. A variable has a \emph{hit} if it is more important
#' than all shadows. A variable that tells nothing has one in at most half of the rounds. So it is \emph{confirmed} once it has significantly more hits, and \emph{rejected} once it has significantly fewer, by binomial tests whose p-values are multiplied by the number
#' of variables. Rejected variables leave the data, with their shadows. What is not decided after \code{max_rounds} is \emph{tentative}. There are always at least five shadows.
#'
#' This finds \emph{all} variables that are related to the response, also those that tell the same as others, not the fewest that predict well. For these, \code{feature_penalty} in \code{\link{YARF}} is one way, and \code{\link{YARF_importance}} with \code{type = "sobol"} tells
#' what the forest would lose without a variable.
#'
#' The observations are the same in all rounds. So a variable that is correlated with the response by chance has hits in every round, and more rounds do not help. In simulations with 300 observations and 20 variables, 0.4\% to 1.5\% of the variables of pure noise were confirmed with
#' \code{type = "permutation"}, and 1.4\% to 4.6\% with \code{"impurity_oob"}, which found somewhat more of the weak effects. A variable that matters only together with another one was confirmed in 0 to 15\% of the data sets, as the splits of a forest seldom find it.
#'
#' Do not take the out-of-bag error of a forest with the selected variables as its error for new data: the same observations have chosen the variables, so it is too low. Select within each part of a cross-validation instead.
#'
#' @section Settings of the model:
#' All settings of the model hold for the forests of all rounds, and shadows have those of their variables: weights, penalties and constraints. If \code{mtry} is the default, it is that for the number of variables and shadows
#' of the round, and otherwise the same part of it. The number of trees is that of the model, without a limit in time or a stop at convergence. Models with custom functions are errors, as these can ask for variables by their numbers, except for the aggregation and
#' the out-of-bag cost. So are models that were pruned by your own function.
#'
#' @section How it differs from the package Boruta:
#' The method is the same: shadows, hits, binomial tests and the removal of what is rejected. What differs is the forest and how it measures importance, so the two packages can decide differently, above all about weak variables. This is about Boruta 10.0.0 with its defaults, whose forests are those of the package fru.
#' \itemize{
#'   \item \strong{What importance is.} Boruta takes the loss of accuracy of each tree, averages it over the trees and divides by its standard deviation over them (a Z-score). Here it is how much the error of the \emph{whole forest} out of bag rises, as in \code{\link{YARF_importance}}. That is one
#'     number for the forest, so there is no standard deviation over trees to divide by. It tells what the forest loses, in the units of its error, and not how steady the loss is from tree to tree. Dividing can change which variable beats the best shadow.
#'   \item \strong{Five permutations.} The values of each variable and shadow are permuted five times in each forest, and the importance is the mean. This makes a round less noisy, which helps weak variables, and takes longer. In a small simulation of regressions (fewer than 20 data sets),
#'     five permutations found 98.5\% of the variables that matter and kept 2.9\% of the noise; one found 95.4\% and kept 1.1\%.
#'   \item \strong{The forest is yours.} It has the settings of your model, so variables are judged by the kind of forest that you use them in. Boruta builds forests with settings of its own, unless you pass others on. For a regression, the default \code{mtry} is a third of the variables here and the square root
#'     of their number there: trees with more candidates are slower to build, and lean more on the strongest variables. With \code{p} variables, a model with \code{mtry = round(sqrt(p / 2))} comes close to Boruta's. For a classification, both take the square root.
#'   \item \strong{What it can do besides.} Variables can be in groups that are decided together, or stay in all forests without a decision (\code{covariates}). Missing values are allowed, which the forests of fru do not take.
#'   \item \strong{What it does not do.} The importance of single rounds is not kept, only its median. There is no weaker test that decides about tentative variables in the end, as Boruta's \code{TentativeRoughFix()} does. The p-values are always corrected for the number of variables.
#' }
#'
#' @param yarf_mod 		The YARF model object, with the variables to choose from
#' @param covariates 		The names or numbers of the columns of \code{X} to decide about. The others are in all forests, without a shadow. A list has a group in each element, whose columns are selected or rejected together; a column can be in one group only. The default, \code{NULL}, is for
#'   all columns, each by itself. A factor is one variable.
#' @param type 			The type of importance, as in \code{\link{YARF_importance}}. The default is \code{"permutation"}, as in the paper. \code{"impurity_oob"} permutes nothing, and takes about as long.
#' @param alpha 			The level of the tests. The default is 0.01.
#' @param max_rounds 		The most rounds, each with a forest. The default is 100.
#' @param seed 			A seed for other shadows and forests. The default, \code{NULL}, is for the seed of the model.
#' @param verbose 		Whether to tell after each round how many are decided. The default is \code{FALSE}.
#' @return 				A list of class \code{YARF_selection} with
#'   \itemize{
#'     \item \code{selected}: the names of the confirmed variables or groups, and \code{tentative}: those that are not decided;
#'     \item \code{table}: a data frame with a row for each, the most important first: \code{name}, \code{decision} (\code{"confirmed"}, \code{"tentative"} or \code{"rejected"}), \code{importance}, the median over the rounds that it took part in, \code{hits} and \code{rounds}, how many
#'       these are;
#'     \item \code{highest_shadow}: the importance of the best shadow in each round;
#'     \item \code{type}: that of the importance.
#'   }
#'
#' @seealso \code{\link{YARF_importance}}, \code{\link{cov_importance_test}} for tests
#' @references Kursa, M. B. and Rudnicki, W. R. (2010). Feature selection with the Boruta package. Journal of Statistical Software 36(11), 1-13, \doi{10.18637/jss.v036.i11}.
#'
#'   Degenhardt, F., Seifert, S. and Szymczak, S. (2017). Evaluation of variable selection methods for random forests and omics data sets. Briefings in Bioinformatics 20(2),
#'   492-503, \doi{10.1093/bib/bbx124}.
#'
#' @examples
#' X = cbind(iris[, 2:5], noise = rnorm(150))
#' fit = YARF(X, iris$Sepal.Length, num_trees = 100, seed = 1, verbose = FALSE)
#' YARF_select(fit, max_rounds = 30)
#'
#' @author Adam Kapelner
#' @export
YARF_select = function(yarf_mod, covariates = NULL, type = "permutation", alpha = 0.01, max_rounds = 100, seed = NULL, verbose = FALSE){
	structure(as_tables(engine("select", yarf_mod, given())), class = "YARF_selection")
}

#' Print which variables were selected
#'
#' @param x 			The result of \code{\link{YARF_select}}
#' @param num_rows 	How many rows of the table to print. The default is 20.
#' @param digits 	The number of significant digits
#' @param ... 		Not used
#' @method print YARF_selection
#' @return 			\code{x}, invisibly
#'
#' @author Adam Kapelner
#' @export
print.YARF_selection = function(x, num_rows = 20, digits = 3, ...) show_summary("summary_of_selection", x, num_rows, digits)
