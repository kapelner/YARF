#' Add trees to a model
#'
#' Builds more trees with the settings of a model. The result is the same as if all trees had been built at once: every tree gets its random numbers from the \code{seed} of the model and its own number, whether you gave a
#' \code{seed} or not.
#'
#' @section What happens with:
#' \describe{
#'   \item{\code{fit_until_convergence} and \code{max_seconds}}{The new model has the trees that there are and \code{num_trees} more, as if this number had been asked for. It has neither a rule for convergence nor a time limit any more.}
#'   \item{A model that was halted}{by \code{\link{YARF_stop}}: trees that were given up on the way are built too, and count among the new ones.}
#'   \item{Samples that you gave}{with \code{bootstrap_indices} or \code{other_indices}: those for the new trees are needed too, unless there were more than enough from the start.}
#'   \item{\code{\link{YARF_shrink}} and \code{prune = "alpha"}}{The new trees are pruned and shrunk with the same \code{alpha} and \code{lambda}. These were chosen for fewer trees: to choose \code{lambda} again, call
#'     \code{\link{YARF_shrink}} for the result.}
#'   \item{Trees that you pruned with a function of your own}{This is an error, as the new trees would not be pruned.}
#'   \item{A \code{prepare_tree_script}}{The rounds go on. Only if the last round of trees is complete, as otherwise the new trees would be prepared at another time than if all were built at once.}
#' }
#'
#' @param yarf_mod 			The YARF model, which must be complete. It stays as it is.
#' @param num_trees 			How many trees to add
#' @param bootstrap_indices 	Only for a model whose samples you gave: a list with the indices for each new tree, as in \code{\link{YARF}}
#' @param other_indices 		The same for the other indices, if the model has them
#' @return 					A new model with all trees and its out-of-bag results
#'
#' @seealso \code{\link{YARF_merge}} for models that were built apart, and \code{\link{YARF_update}} for more observations
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' more = YARF_add_trees(fit, 50)
#' at_once = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 100, seed = 1, verbose = FALSE)
#' identical(more$y_oob, at_once$y_oob)
#'
#' @author Adam Kapelner
#' @export
YARF_add_trees = function(yarf_mod, num_trees, bootstrap_indices = NULL, other_indices = NULL){
	like_model(engine_model("add_trees", given(), list(yarf_mod)), yarf_mod)
}

#' Merge models of the same data
#'
#' Puts the trees of several models into one, for example of models that were built on several computers. The models must have the same data and settings, and different seeds.
#'
#' \code{num_trees}, \code{fit_until_convergence} and \code{max_seconds} may differ. The merged model has all completed trees, and neither a rule for convergence nor a time limit. Everything else that decides about the trees must be the same,
#' also the custom functions, and the \code{alpha} and \code{lambda} of \code{\link{prune_YARF_model}} and \code{\link{YARF_shrink}}: merge first, and choose these then. Models whose samples you gave can be merged with each other. Models with a
#' \code{prepare_tree_script} cannot, since their trees belong together.
#'
#' The merged model has no \code{seed} of its own. Ties between classes are broken as in the first model.
#'
#' @param ... 		Two or more YARF models, or one list of them. All must be complete. They stay as they are.
#' @return 		A new model with all trees and its out-of-bag results
#'
#' @seealso \code{\link{YARF_add_trees}}, and \code{\link{YARF_export}} for bringing models from other computers
#' @examples
#' first = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' second = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 2, verbose = FALSE)
#' both = YARF_merge(first, second)
#' both$num_trees
#' both$rmse_oob
#'
#' @author Adam Kapelner
#' @export
YARF_merge = function(...){
	models = list(...)
	if (length(models) == 1 && is.list(models[[1]]) && !inherits(models[[1]], "YARF")){
		models = models[[1]]
	}
	if (length(models) < 2 || !all(vapply(models, inherits, logical(1), "YARF"))){
		stop("Give two or more YARF models.")
	}
	like_model(engine_model("merge", models = models), models[[1]])
}

