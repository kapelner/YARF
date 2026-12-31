#' Interactions of any number of variables
#'
#' Finds sets of two, three or more variables that often share a path from the root of a tree to a leaf, and tells how stable each set is: iterative random forests (Basu et al., 2018).
#'
#' There are three steps:
#' \enumerate{
#'   \item \code{num_iterations} forests are built one after the other. In each, a variable is tried in a split with a probability in proportion to its decrease in impurity in the forest before. So the last forests use mostly the variables that matter, and their paths are less random.
#'     The first forest has the settings of your model, and \code{feature_weights} of yours count in all of them.
#'   \item With the last of these probabilities, a forest is built for each of \code{num_bootstraps} bootstrap samples of the observations (of whole \code{clusters}, if there are any). In each forest, random intersection trees (Shah and Meinshausen, 2014) look for sets: each node of these is the path of a random
#'     observation in a random tree, and keeps the variables that it shares with the node above. What is left at the end is a set of variables that are on the same paths often.
#'   \item The stability of a set is the share of the bootstrap samples in which it was found.
#' }
#'
#' @section How to read the result:
#' Being on the same path is a \emph{hint} of an interaction, not a proof. Two variables that both matter are often on the same path also if their effects only add up. The column \code{by_chance} is the prevalence that the set would have if its variables were on the paths independently of each other, but it
#' is often close to the prevalence for true interactions too. To see whether variables interact, compare the out-of-bag errors of a forest that may split them below one another and of one that may not (\code{interaction_constraints} in \code{\link{YARF}}).
#'
#' In simulations with 500 observations and 20 variables, of which three decided together on the class, the set of the three had a stability of 1 in all of 10 data sets, and the most stable set with a useless variable 0.25 on average (0.53 with \code{num_iterations = 1}). But three variables
#' whose effects only add up were as stable.
#'
#' Trees split on what helps at once. So an interaction of variables that have no effect by themselves, such as \eqn{y = sign(x_1 x_2)}, is hard to tell from noise (Blum et al., 2024).
#'
#' @param yarf_mod 			The YARF model object. Its samples must have been drawn by YARF.
#' @param class 				For a classification: a class, to look only at the paths of its observations, as in the paper. The default, \code{NULL}, is for all observations.
#' @param num_iterations 	How many forests to build for the probabilities of the variables. The default is 3. With 1, those of the model are used. To choose it, compare \code{losses}.
#' @param num_bootstraps 	How many bootstrap samples to draw. The default is 20.
#' @param num_intersections 	How many intersection trees for each of them. The default is 500, as in the paper.
#' @param depth 				The depth of the intersection trees, up to 20. The deeper, the more often a set must be on the paths to be found. The default is 5, as in the paper. Each node has two daughters.
#' @param seed 				A seed for other forests, bootstrap samples and intersection trees. The default, \code{NULL}, is for the seed of the model.
#' @return 					A list of class \code{YARF_interactions} with
#'   \itemize{
#'     \item \code{table}: a data frame with a row for each set, the most stable first: \code{name}, \code{size}, the number of variables, \code{stability}, \code{prevalence}, the share of the paths of the observations, in the last forest of the first step, that have all variables of the set,
#'       \code{by_chance}, and \code{features}, a list with the names of the variables. A factor is one variable.
#'     \item \code{losses}: the out-of-bag loss of each forest of the first step, the mean squared error or for a classification the Brier score;
#'     \item \code{weights}: the probability of each variable in the last one, before some are drawn for a node.
#'   }
#'
#' @seealso \code{\link{first_order_interaction_investigator}} counts pairs in one forest
#' @references Basu, S., Kumbier, K., Brown, J. B. and Yu, B. (2018). Iterative random forests to discover predictive and stable high-order interactions. Proceedings of the National Academy of
#'   Sciences 115(8), 1943-1948, \doi{10.1073/pnas.1711236115}.
#'
#'   Shah, R. D. and Meinshausen, N. (2014). Random intersection trees. Journal of Machine Learning Research 15, 629-654, \url{https://jmlr.org/papers/v15/shah14a.html}.
#'
#'   Blum, R., Hiabu, M., Mammen, E. and Meyer, J. T. (2024). Pure interaction effects unseen by random forests. \href{https://arxiv.org/abs/2406.15500}{arXiv:2406.15500}.
#'
#' @examples
#' set.seed(1)
#' X = data.frame(matrix(runif(300 * 6), 300))
#' y = 3 * (X$X1 > 0.4 & X$X2 > 0.4 & X$X3 > 0.4) + rnorm(300, sd = 0.5)
#' fit = YARF(X, y, num_trees = 50, max_leaves = 8, seed = 1, verbose = FALSE)
#' YARF_interactions(fit, num_bootstraps = 10, num_intersections = 100)
#'
#' @author Adam Kapelner
#' @export
YARF_interactions = function(yarf_mod, class = NULL, num_iterations = 3, num_bootstraps = 20, num_intersections = 500, depth = 5, seed = NULL){
	assertClass(yarf_mod, "YARF")
	for (count in c("num_iterations", "num_bootstraps", "num_intersections")) assertCount(get(count), positive = TRUE, .var.name = count)
	assertInt(depth, lower = 1, upper = 20)
	assertNumber(seed, finite = TRUE, null.ok = TRUE)
	of_class = 0L
	if (!is.null(class)){
		if (yarf_mod$pred_type != "classification"){
			stop("'class' is only for classifications.")
		}
		assertChoice(as.character(class), yarf_mod$y_levels, .var.name = "class")
		of_class = match(as.character(class), yarf_mod$y_levels)
	}
	stop_if_in_time(yarf_mod, "Stable interactions")
	if (!samples_are_drawn(yarf_mod) || !is.null(yarf_mod$other_indices)){
		stop("The 'bootstrap_indices' or 'other_indices' of this model were given or come from a file, so YARF cannot build forests on other samples.")
	}
	result = cpp_stable_interactions(forest_pointer(yarf_mod), as.integer(num_iterations), as.integer(num_bootstraps), as.integer(num_intersections), as.integer(depth), of_class,
		if (is.null(seed)) yarf_mod$forest$settings$seed else floor(seed), as.integer(get("YARF_NUM_CORES", YARF_globals)))
	features = lapply(result$features, function(set) names(yarf_mod$X)[set])
	table = data.frame(name = vapply(features, paste, character(1), collapse = " x "), size = lengths(features), stability = result$stability, prevalence = result$prevalence,
		by_chance = result$by_chance, stringsAsFactors = FALSE)
	table$features = features
	structure(list(table = table, losses = result$losses, weights = stats::setNames(result$weights, names(yarf_mod$X))), class = "YARF_interactions")
}

#' Print stable interactions
#'
#' @param x 			The result of \code{\link{YARF_interactions}}
#' @param num_rows 	How many of the sets to print, the most stable first. The default is 20.
#' @param digits 	The number of significant digits
#' @param ... 		Not used
#' @method print YARF_interactions
#' @return 			\code{x}, invisibly
#'
#' @author Adam Kapelner
#' @export
print.YARF_interactions = function(x, num_rows = 20, digits = 3, ...){
	cat(nrow(x$table), if (nrow(x$table) == 1) " set" else " sets", " of variables that share paths\n", sep = "")
	if (nrow(x$table) > 0){
		print(utils::head(x$table[, c("name", "stability", "prevalence", "by_chance")], num_rows), digits = digits, row.names = FALSE)
	}
	if (nrow(x$table) > num_rows){
		cat("... and ", nrow(x$table) - num_rows, " more in $table\n", sep = "")
	}
	invisible(x)
}
