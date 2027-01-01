#' Isolation forest: outliers without a response
#'
#' Finds observations that are unlike the others, when nobody has said which ones are (Liu, Ting and Zhou, 2008). Each tree divides a small sample at random: one feature, one value between its smallest and its largest in the
#' node, and so on. An observation far from the others is soon alone, so it is an outlier if its way from the root to its leaf is short on average.
#'
#' \bold{When to use it.} If you do not know what is unusual, have many observations, or features with long tails, few values or different scales, which need no scaling here. \bold{Simple distances on scaled features are often as good.}
#' In \code{benchmarking/isolation}, with 19 simulated and real data sets, its average precision was better than that of the distance to the 10th nearest neighbor on 7 and worse on 7, and better than that of the Mahalanobis distance on 6 and worse on 7. It is
#' weak if an observation is unusual only in how two features go together, as each split looks at one: then it found next to nothing (0.10, against 0.83 for the Mahalanobis distance). So compare it with
#' \code{stats::mahalanobis()}, or give such a combination as a feature.
#'
#' @section Scores:
#' The length of the way of an observation is the number of splits on it. Trees are not grown to the end, as only short ways matter, so if there are k observations of the sample in the leaf, the mean depth
#' \eqn{c(k)} that they would have below it is added (equation 1 and algorithm 3 of the paper): \eqn{c(k) = 2 H(k - 1) - 2 (k - 1) / k}, with \eqn{H(i) = 1 + 1/2 + ... + 1/i}. The score is
#' \deqn{2^{-mean length / c(sample size)}}
#' (equation 2). It is between 0 and 1. Near 1 is an outlier. 0.5 has a way as long as the average one in a random search tree; usual observations often have less. If all are about 0.5 or less, nothing stands out. The paper sees scores of at least 0.6 as candidates. The scores put observations in an order;
#' \bold{they are no probabilities, and no score is a proof}: in any data, some observation has the highest one.
#'
#' The scores of the training data, \code{score_oob}, are out of bag: only trees that do not have the observation in their samples count. So they mean the same as those of new observations. The paper uses all trees;
#' \code{predict(fit, X)} does that. In the benchmark, this hardly made a difference. But \bold{out-of-bag scores do not tell how far outside an observation is}: for a tree that has not seen it, everything beyond its sample is in the same outermost leaf, whether it is
#' a little beyond or a hundred times. A tree that has it in the sample parts it from the others sooner if it is farther away. So to compare extreme observations with one another, use \code{predict(fit, X)}. New observations have
#' the same limit.
#'
#' @section How the trees are built:
#' They are the extremely randomized trees of \code{\link{YARF}} (\code{split_rule = "extratrees"}, \code{mtry = 1}, \code{replace = FALSE}) for a response of random numbers, for which any split is an improvement. So every split that is
#' drawn is made, and the response plays no role. The differences to the paper:
#' \itemize{
#'   \item A feature that is constant in the node is not drawn (\code{redraw_constant = TRUE}). In the paper, it would be a split that divides nothing.
#'   \item \eqn{H(i)} is the exact sum. The paper has \eqn{log(i) + 0.5772}, which gives \eqn{c(2) = 0.15} where the depth is always 1.
#'   \item A sample has at most half of the observations by default, so that all have trees that do not know them.
#'   \item \emph{Factors}, which the paper leaves out: each level is a feature of its own, 0 or 1, so a split parts one level from the others. Each has the weight 1 / (number of levels), so that a factor is drawn as often as a number. A rare
#'     level is soon alone. Ordered factors are numbers.
#'   \item \emph{Missing values}, which the paper leaves out too, \bold{say nothing about an observation}: at a split of a feature whose value is missing, it goes on on both sides, which count by their shares of the sample, as in C4.5
#'     (Quinlan, 1993). So the length of its way is a mean over what the value could be. While the trees grow, missing values are drawn at random from the known ones of the column. (The way that \code{\link{YARF}} has for them would make
#'     outliers of all observations with a missing value, if there are few.) If it is itself unusual that a value is missing, add a column that says so, such as \code{is.na(x)}. A level that the training data do not have is missing too.
#' }
#'
#' @section Custom functions:
#' These arguments of \code{\link{YARF}} work, in C++ and in JavaScript: \code{split_candidates_script} with \code{split_direction_script}, for example for slanted splits, which see what splits of single features do not
#' (\code{mtry = 0} leaves only yours), \code{choose_split_script}, \code{cost_single_node_calc_script}, \code{cost_both_children_calc_script}, \code{mtry_script}, \code{make_node_to_leaf_script}, \code{split_priority_script},
#' \code{after_node_birth_function_script} and \code{prepare_tree_script}. \bold{The responses that they see are random numbers}, and missing values are filled in as above, but not for \code{split_direction_script}
#' when observations are scored. The cheapest split is made, if it costs less than the node, so a cost of your own should be one of the features.
#' If a node is not split, all of its observations have a longer way by \eqn{c(k)}, as in any leaf. With an \code{mtry_script}, a node is a leaf if the features that it returns are constant there.
#'
#' Functions for predictions, their errors or convergence are errors, as nothing is predicted. So are other arguments of \code{\link{YARF}} that are not listed here.
#'
#' @param X					A data frame with the features. There is no response.
#' @param num_trees			The number of trees. The paper has 100; more make the scores less random.
#' @param sample_size		The number of observations in the sample of each tree, drawn without replacement. The default is \code{NULL} for 256, as in the paper, but at most half of the observations. Outliers that are close to one another are
#'							easier to find in smaller samples. With all observations, there are no out-of-bag scores.
#' @param max_depth			The largest depth of a tree, where the root has 1, as in \code{\link{YARF}}. The default is \code{NULL} for \eqn{ceiling(log2(sample_size))} splits on a way, as in the paper.
#' @param seed				A number that fixes all random numbers. By default, those of R do.
#' @param verbose			Tell what happens?
#' @param ...				Other arguments of \code{\link{YARF}}: \code{clusters}, whose observations are in or out of bag together; \code{feature_weights}, where a factor counts as one column; \code{bootstrap_indices}, the samples, in which no observation may be twice;
#'							\code{nodesize}, \code{max_seconds}, \code{serialize}, \code{Xother}, \code{shared_scripts}, \code{trees_per_round} and the custom functions of the section above. \code{mtry} and \code{num_random_splits} make several random
#'							splits compete, which has a meaning only if a custom function compares them. \code{max_leaves} needs one too, which says which nodes are split first.
#' @return 					A list of the class \code{YARF_isolation}. It is not a YARF model, so functions for these do not take it.
#' \itemize{
#'   \item \code{score_oob}: the score of each observation, by trees that do not have it; \code{NA} if there is none
#'   \item \code{path_length_oob}: the mean length of its way in these trees, and \code{num_trees_oob} their number
#'   \item \code{X}, \code{sample_size}, \code{max_depth}
#'   \item \code{forest}: the YARF model with the trees, for functions such as \code{\link{illustrate_trees}}. \bold{Its predictions and errors mean nothing}, as its response is random. Its \code{X} has no missing values: they were filled in.
#' }
#' To save it with \code{saveRDS()}, give \code{serialize = TRUE}, or call \code{YARF_serialize(fit$forest)} before.
#'
#' @references Quinlan, J. R. (1993). C4.5: Programs for machine learning. Morgan Kaufmann.
#'
#'   Liu, F. T., Ting, K. M. and Zhou, Z.-H. (2008). Isolation forest. Eighth IEEE International Conference on Data Mining, 413-422, \doi{10.1109/ICDM.2008.17}.
#' @seealso \code{\link{predict.YARF_isolation}}; \code{\link{YARF_outliers}} for observations that are unlike others with the same response, by a usual forest
#' @examples
#' set.seed(1)
#' X = data.frame(a = rnorm(300), b = rnorm(300), group = factor(sample(c("u", "v"), 300, TRUE)))
#' X[1, c("a", "b")] = c(5, -5)
#' fit = YARF_isolation(X, num_trees = 200, seed = 1, verbose = FALSE)
#' fit
#' head(order(fit$score_oob, decreasing = TRUE))
#' predict(fit, data.frame(a = c(0, 6), b = c(0, 6), group = "u"))
#'
#' @author Adam Kapelner
#' @export
YARF_isolation = function(X, num_trees = 500, sample_size = NULL, max_depth = NULL, seed = NULL, verbose = TRUE, ...){
	found = engine_function("isolation", given())
	found$results$X = X
	structure(c(found$results, list(forest = as_yarf(found$models[[1]], X))), class = "YARF_isolation")
}

#' Score new observations with an isolation forest
#'
#' How unlike the training data are these? With all trees, as nothing of new observations is in a sample. For the training data themselves, \code{score_oob} of the model is the same kind of score, and this function gives the one of the paper, by
#' all trees.
#'
#' @param object		A model from \code{\link{YARF_isolation}}
#' @param new_data		A data frame with the features of the training data
#' @param type			\code{"score"}: between 0 and 1, near 1 for outliers; \code{"path_length"}: the mean length of the way to the leaf, which is short for outliers. See \code{\link{YARF_isolation}}.
#' @param ...			Nothing else is possible: anything here is an error
#' @return 				A number for each row
#' @seealso \code{\link{YARF_isolation}}, which has an example
#' @author Adam Kapelner
#' @export
predict.YARF_isolation = function(object, new_data, type = "score", ...){
	no_others(...)
	of_combined("predict_isolation", object, given("object"))
}

#' Print an isolation forest
#'
#' Its size, and the observations with the highest out-of-bag scores
#'
#' @param x				A model from \code{\link{YARF_isolation}}
#' @param num			How many observations
#' @param ...			Not used
#' @return 				The model, invisibly
#' @author Adam Kapelner
#' @export
print.YARF_isolation = function(x, num = 5, ...){
	cat(of_combined("summary_isolation", x, list(num = num)))
	invisible(x)
}
