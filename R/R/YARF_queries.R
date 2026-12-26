#' How often the variables are used in splits
#'
#' Counts say how much the forest uses a variable, not how much the variable improves the predictions. Variables with many different values offer more splits, so they are
#' used more often even if they do not matter (Strobl et al., 2007). \code{\link{cov_importance_test}} tests whether a variable matters.
#'
#' @param yarf_mod 	The YARF model object
#' @param type 		Either \code{"splits"}, the default, which counts the splits on each variable in the whole forest,
#'   or \code{"trees"}, which counts the trees that split on it at least once.
#' @return 			A named vector of counts with length \code{p}, the number of features of the model matrix, where a factor has a feature for each level. For \code{type = "trees"}, they are at
#'   most the number of trees. A split of your own on several features (see \code{split_candidates_script} of \code{\link{YARF}}) counts for each of them.
#'
#' @seealso \code{\link{query_variable_proportions_across_trees}}, \code{\link{first_order_interaction_investigator}}
#' @references Strobl, C., Boulesteix, A.-L., Zeileis, A. and Hothorn, T. (2007). Bias in random forest variable importance measures:
#'   illustrations, sources and a solution. BMC Bioinformatics 8, 25, \doi{10.1186/1471-2105-8-25}.
#'
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' query_variable_counts(fit)
#' query_variable_counts(fit, type = "trees")
#'
#' @author Adam Kapelner
#' @importFrom rlang .data
#' @export
query_variable_counts = function(yarf_mod, type = "splits"){
	assertClass(yarf_mod, "YARF")
	assertChoice(type, c("splits", "trees"))
	
	if (!(type %in% c("trees", "splits"))){
		stop("type must be \"trees\" or \"splits\"")
	}
	count_matrix = cpp_forest_attribute_counts(forest_pointer(yarf_mod), type == "trees")
	names(count_matrix) = yarf_mod$training_data_features
	count_matrix
}

#' Proportions of the variables in the splits
#'
#' The result of \code{\link{query_variable_counts}}, divided by its sum.
#'
#' @param yarf_mod 	The YARF model object
#' @param type 		Either \code{"splits"}, the default, which counts the splits on each variable in the whole forest,
#'   or \code{"trees"}, which counts the trees that split on it at least once.
#' @return 			A named vector with length \code{p}, the number of features of the model matrix, with values between
#'   0 and 1 that add up to 1. For \code{type = "trees"} too, so these are not the proportions of the trees that use a variable.
#'
#' @seealso \code{\link{query_variable_counts}}, also for the limits of such counts
#' @references Strobl, C., Boulesteix, A.-L., Zeileis, A. and Hothorn, T. (2007). Bias in random forest variable importance measures:
#'   illustrations, sources and a solution. BMC Bioinformatics 8, 25, \doi{10.1186/1471-2105-8-25}.
#'
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' sort(query_variable_proportions_across_trees(fit), decreasing = TRUE)
#'
#' @author Adam Kapelner
#' @export
query_variable_proportions_across_trees = function(yarf_mod, type = "splits"){
	assertClass(yarf_mod, "YARF")
	assertChoice(type, c("splits", "trees"))
	
	counts = query_variable_counts(yarf_mod, type)
	counts / sum(counts)
}


#' Investigate first-order interactions
#'
#' Counts the trees in which a split on one variable is somewhere below a split on the other. Pairs that are often nested may interact, but the
#' counts are also high for variables that are merely used often. In large trees nearly all pairs are nested somewhere, so shallow trees (see
#' \code{max_leaves} and \code{nodesize} of \code{\link{YARF}}) tell more.
#'
#' @param yarf_mod			The YARF model object
#' @param plot 			Whether to plot the counts, from the highest to the lowest. The default is \code{TRUE}.
#' @param only_non_self_interactions Whether to leave out the pairs of a variable with itself. The default, \code{FALSE}, shows them.
#' @param num_var_plot 	How many of the pairs to plot and to return in \code{sorted_counts}. There can be as many as p (p + 1) / 2, or p (p - 1) / 2 without the pairs of a variable with itself.
#'   The default is \code{50}, and \code{Inf} is for all.
#' @return 				A list (invisibly) with \code{interaction_counts}, a p x p matrix of the counts, each pair in its upper triangle only, and \code{sorted_counts}, a named vector of
#'   the highest counts in order.
#'
#' @seealso \code{\link{query_variable_counts}}
#' @references Kapelner, A. and Bleich, J. (2016). bartMachine: Machine learning with Bayesian additive regression trees. Journal of
#'   Statistical Software 70(4), 1-40, \doi{10.18637/jss.v070.i04}. (A similar function for Bayesian additive regression trees.)
#'
#' @examples
#' fit = YARF(iris[, 1:4], iris$Species, num_trees = 100, max_leaves = 4, seed = 1, verbose = FALSE)
#' pairs = first_order_interaction_investigator(fit, only_non_self_interactions = TRUE)
#' pairs$sorted_counts
#' pairs$interaction_counts
#'
#' @author Adam Kapelner
#' @export
first_order_interaction_investigator = function(yarf_mod, plot = TRUE, only_non_self_interactions = FALSE, num_var_plot = 50){
	assertClass(yarf_mod, "YARF")
	assertLogical(plot)
	assertLogical(only_non_self_interactions)
	if (num_var_plot != Inf){
		assertCount(num_var_plot, positive = TRUE)
	}	
	
	interaction_counts = cpp_forest_interaction_counts(forest_pointer(yarf_mod))
	rownames(interaction_counts) = yarf_mod$training_data_features
	colnames(interaction_counts) = yarf_mod$training_data_features
	
	if (only_non_self_interactions){
		diag(interaction_counts) = NA
	}
	
	features = yarf_mod$training_data_features
	ranked = cpp_rank_interactions(cpp_forest_interaction_counts(forest_pointer(yarf_mod)), yarf_mod$p, only_non_self_interactions)
	sorted_counts = array(ranked$count, dimnames = list(paste(features[ranked$first], "x", features[ranked$second])), dim = length(ranked$count))
	if (num_var_plot == Inf || num_var_plot > length(sorted_counts)){
		num_var_plot = length(sorted_counts)
	}
	sorted_counts = sorted_counts[1 : num_var_plot]
	
	if (plot){
		ggplot_df = data.frame(
				interaction = names(sorted_counts),
				relative_importance = sorted_counts
		)
		ggplot_df$interaction = factor(ggplot_df$interaction, levels = ggplot_df$interaction)
		ggplot_df = ggplot_df[ggplot_df$relative_importance > 0, ]
		
		plot(ggplot(ggplot_df) + 
			geom_bar(aes(x = .data[["interaction"]], y = .data[["relative_importance"]]), stat = "identity") +
			theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5)))
	}
	
	invisible(list(interaction_counts = interaction_counts, sorted_counts = sorted_counts))
}


#' Size and depth of each tree
#'
#' @param yarf_mod		The YARF model object
#' @return 			A list of three integer vectors with a number for each tree, \code{NA} for trees that are not completed: \code{num_nodes}, the nodes with the leaves;
#'   \code{num_leaves}, the leaves; and \code{max_depths}, the depth of the deepest leaf, where the root has depth 1.
#'
#' @seealso \code{\link{prune_YARF_model}}, \code{\link{illustrate_trees}}
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' sizes = get_tree_num_nodes_leaves_max_depths(fit)
#' summary(sizes$num_leaves)
#' summary(sizes$max_depths)
#'
#' @author Adam Kapelner
#' @export
get_tree_num_nodes_leaves_max_depths = function(yarf_mod){
	assertClass(yarf_mod, "YARF")
	cpp_forest_tree_sizes(forest_pointer(yarf_mod))
}
