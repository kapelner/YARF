#' Build a random forest
#'
#' Builds a random forest for regression or classification (Breiman, 2001). Each tree is grown on a bootstrap sample of the observations. At each node, \code{mtry} features drawn at random
#' are tried, and the node is split where the cost of the two daughters is lowest: the sum of the squared errors for a regression and the Gini impurity for a classification, as in CART (Breiman et al., 1984). The
#' forest predicts the average of the trees, or the class that most of them predict.
#'
#' Every step can be replaced by a function of your own, with the arguments that end in \code{_script}: see \code{\link{YARF_custom_functions}}.
#'
#' @section Missing values:
#' Values of the features may be missing. With \code{use_missing_data = TRUE}, the default, missingness is incorporated in attributes (Twala et al., 2008; Kapelner and Bleich, 2015): for each split, missing values are tried on both
#' sides, and whether the value is missing is tried as a split of its own. So nothing is imputed, and that a value is missing can itself help to predict.
#'
#' @section Formulas:
#' \code{YARF(price ~ ., data = homes)} takes the response and the features from a data frame. The right side names the features, with \code{+} between them; \code{.} is for all other columns, and
#' \code{- year} leaves one out. Both sides can transform columns, as in \code{log(price) ~ rooms + I(area / rooms)}. Predictions are then on the scale of the transformed response. New data need the
#' columns that the formula uses, and are transformed in the same way: \code{poly()} and \code{scale()} remember the training data, but functions such as \code{cut(area, 3)} do not.
#'
#' Interactions, such as \code{a:b} or \code{a * b}, are an error, because the trees find them themselves. There is no intercept, so \code{- 1} changes nothing. Rows with missing values are kept, and
#' factors get a column for each level, as without a formula. The formula is only for \code{X} and \code{y}: arguments such as \code{weights}, \code{strata} and \code{clusters} are vectors, not
#' names of columns.
#'
#' @section Noisy responses and few features:
#' The defaults grow each tree until its nodes are very small, and the average over the trees removes much of the noise. This is good for predictions with most data. But with a \code{nodesize} that does not grow
#' with n and bootstrap samples, the observations nearest to \code{x} keep a large weight in its prediction, however many there are. So the forest does not come closer and closer to the regression function
#' (Chetverikov, Shaikh and Wilhelm, 2026, who prove it for one feature). It matters most with few features and much noise: with a single feature, more data hardly help.
#'
#' The remedies are a larger \code{nodesize}, or smaller samples: \code{replace = FALSE} with a small \code{sample_fraction} or \code{n_max_per_tree}. How much is right depends on the data, and too much makes the forest worse, so
#' let \code{\link{YARF_tune}} choose \code{nodesize}: it also tries up to a tenth of n. A tuned forest predicts better, but this does not make confidence intervals valid.
#'
#' @section Honest trees:
#' An ordinary tree uses each response twice: to choose its splits, and to predict in the leaves. It splits off large responses because they are large, and then predicts that they are. An honest tree uses each response for one of
#' the two only. With \code{honest = TRUE}, YARF builds the double-sample trees of Wager and Athey (2018, procedure 1), as in algorithm 1 of Athey et al. (2019):
#' \enumerate{
#'   \item A sample is drawn \bold{without replacement}: the share \code{sample_fraction} of the observations, by default 0.5, as in the package grf. It is divided at random into two halves.
#'   \item One half chooses the splits, in the usual way. \code{nodesize} counts its observations.
#'   \item The other half goes down the tree and is what its leaves are made of: predictions, class probabilities and everything else that looks at them.
#' }
#' Every tree divides its sample anew, so each observation takes part in both in some trees.
#'
#' \emph{Splits without a gain.} If the choosing observations of a node all have the same response, or no split lowers their cost, an ordinary tree has a leaf there. But the estimating observations can still differ, and a leaf that is wider than \code{nodesize} asks for adds bias. So
#' an honest tree goes on until a node has fewer than \code{nodesize} choosing observations, within \code{max_depth}, \code{max_leaves} and \code{min_leaf_size}, as grf does. It cuts off the lowest values of the first of the \code{mtry} features that varies: as few as there are, but at least 5\% of the
#' observations. A missing value counts as the lowest one. This matters for classes and for responses that are often equal, such as counts, and it makes trees larger there. A custom cost function or \code{choose_split_script} decides itself whether a node is split. See
#' \code{\link{YARF_importance}} and \code{\link{query_variable_counts}} for what these splits count.
#'
#' \emph{Leaves without estimating observations} are removed: the sibling takes the place of the node above, as if that had not been split. The package grf does the same. This looks only at the features of
#' these observations, not at their responses, so the tree stays honest. \code{min_leaf_size} counts in both halves: no split leaves fewer choosing observations on a side, and leaves with fewer estimating ones are removed too. The paper asks for the latter;
#' the default is 1.
#'
#' \emph{Out of bag} for a tree are the observations in neither half. So out-of-bag errors, and all that is made from them, are as usual, from trees that have not seen the observation at all.
#'
#' \emph{Other samples.} \code{clusters}: whole clusters are on one side, and half of those drawn estimate. \code{strata} and \code{sample_sizes}: each stratum is divided into halves. \code{replace = TRUE} and
#' \code{poisson_bootstrap} are errors. With \code{bootstrap_indices} alone, the samples that you give are divided (all copies of an observation go to the same side). With \code{other_indices} too, \code{bootstrap_indices} choose the splits and \code{other_indices} estimate;
#' they must have no observation or cluster in common. The halves follow from the \code{seed}, as the samples do. \code{\link{YARFROC}}, which draws samples with replacement, divides these in the same way.
#'
#' \emph{Custom functions} all work. While a tree grows, they see both halves apart, as with \code{other_indices}: \code{node.node_ys()} etc. are the choosing half and \code{node.other_ys()} etc. the estimating one. The leaves are estimated afterwards, and from then on \bold{both are
#' the estimating half}. So a \code{node_assign_script}, \code{leaf_predict_script} or \code{aggregation_script} is honest, whether it was written for ordinary trees or for \code{other_indices}: see \code{\link{YARF_custom_functions}}.
#'
#' \emph{What is an error}, as it would not be honest: a \code{feature_penalty}, with which the splits of a tree depend on other trees, and \code{\link{YARF_rules}}, which estimates rules from the observations that chose them. With \code{monotone}, the bounds are
#' found anew from the estimating half, so the predictions are monotone.
#'
#' \emph{What the theory needs} for predictions that vary around the true mean like a normal distribution: honest trees, samples that are a smaller and smaller part of the data as n grows, splits that leave at least a certain share of the observations on each side, and
#' a chance for every feature to be split on in every node. YARF gives the first. The second is up to you, with \code{sample_fraction}. For the third, it only has \code{min_leaf_size}, a number and not a share (grf has \code{alpha}). For the fourth, \code{mtry} below the number of features gives every feature
#' a chance to be tried, but one that never lowers the cost most is never split on.
#'
#' \emph{When to use them.} \bold{Not for the best predictions}: on 21 data sets, honest forests had errors that were 14\% larger for regressions and 18\% for classifications than those of the default forest, since each tree has a quarter of the data for the splits and a quarter for the leaves.
#' They were better only where there is hardly any signal. Use them if the true mean itself is the question, above all with outliers or much noise. In a simulation where 5\% of the responses are outliers and no feature matters, ordinary forests predicted that outliers are common in some places, and more data did not help, while honest forests had nearly no bias and,
#' with 2,400 observations, a tenth of the error. Give \code{mtry = "all"} if there are up to 20 features or so, as the defaults of \code{\link{YARF}} try few of them and so have a large bias, honest or not.
#'
#' \emph{They do not make the prediction plus and minus two standard errors a confidence interval for the true mean by themselves.} The bias from leaves that are too wide remains, and it is larger than in ordinary trees. For a smooth function of two among five features, such intervals had the true mean in them in 75\% of the cases with 150 observations and in 89\% with 2,400
#' (with \code{mtry = "all"}), but for one of five among ten features in only 35 to 40\% at any size. The package grf did as well. All of this is in \code{benchmarking/honest} in the repository.
#'
#' @section Time series:
#' Observations that follow each other in time are alike. So the usual out-of-bag error is too good: for an observation that a tree has not seen, it has seen the one before and the one after. For observations in the order of time there are two remedies:
#' \itemize{
#'   \item \code{oob_gap}: an observation is out of bag for a tree only if none of the \code{oob_gap} observations before it and after it is in the sample of the tree. This changes no tree, only which trees judge it.
#'   \item \code{blocks}: the sample of a tree is made of blocks of so many observations that follow each other (Goehry et al., 2023, section 2.1). Without them, hardly any observation would have such a gap around it. There are \code{sample_fraction * n / blocks} blocks, rounded, but at least one. They are drawn
#'     with replacement, and may have observations in common.
#' }
#' With \code{blocks}, the gap is \code{blocks - 1} by default: blocks are chosen so long that observations that are farther apart hardly depend on each other, and so all that are closer count as neighbors. \code{blocks = 1} is the usual forest.
#'
#' \bold{The observations must be in the order of time}, the oldest first, and of one series. YARF cannot see this in \code{X}, so give \code{times} to be sure: the model is not built if they are not ascending. Blocks and gaps count observations, not days or hours, so a time without an observation does not count.
#'
#' \emph{Which blocks.} With \code{circular_blocks = FALSE} (the moving block bootstrap), each block begins at one of the first \code{n - blocks + 1} observations, all equally likely. So the first and the last observations are in fewer samples than others. With \code{TRUE}, the first observation follows the last one, and
#' all are equally likely, but one block can have the end and the beginning. The third way of the paper, blocks that do not overlap, needs no argument of its own: it is \code{clusters = (seq_len(n) - 1) \%/\% 24} for blocks of 24.
#'
#' \emph{How long.} The paper advises the shortest season of the data, such as 24 for hourly data with a daily pattern, or two or three times that.
#'
#' \emph{Number of trees.} With the default gap, an observation is out of bag for only about 5\% of the trees, not 37\%, so the out-of-bag predictions are those of a forest that is much smaller. Take 1,000 trees or more if you need them. For observations that are never out of bag, they are missing.
#'
#' \bold{What to expect.} In \code{benchmarking/time_series} in the repository, with 11 series, \bold{blocks did not make predictions better}, though the paper reports that they do for electric loads. With a trend they made them worse, by 33\% for the carbon dioxide in the air, and by more the longer the blocks were; with
#' circular blocks it was 12\%. What they are good for is the error. In simulations whose errors depend on time, the usual out-of-bag error was 25 to 36\% too low, that with blocks but without a gap 3 to 11\%, and that with the gap within 6\% of the true one. \code{clusters} made of blocks, with an \code{oob_gap}, did this as well as \code{blocks}.
#' For the best predictions with an honest error, fit the usual forest for the predictions, and one with blocks for the error: on no series was the usual forest clearly the worse one.
#'
#' \bold{It is not an error for the future if the series has a trend.} Out of bag, a tree has seen times before and after the observation, but forests cannot continue a trend. There, the error with the gap was still 30 and 56\% too low. Then keep the last part of the series for a test: the usual forest fitted to the first three quarters gave an
#' error that was as good a guess as that with the gap, also without a trend, but it varied more. \code{\link{YARF_offset}} can continue a trend.
#'
#' \emph{With other arguments.} \code{weights}, \code{class_weights}, \code{sample_fraction}, \code{n_max_per_tree} and all custom functions work with \code{blocks}. An error are \code{replace = FALSE}, \code{honest = TRUE}, \code{strata}, \code{sample_sizes}, \code{clusters}, \code{poisson_bootstrap} and \code{bootstrap_indices}.
#' \code{oob_gap} works with all of them. For honest trees, for samples in which nothing comes twice, and for \bold{several series}, take \code{clusters} made of blocks of each, such as \code{clusters = interaction(series, (time - 1) \%/\% 12)}. With several series, an \code{oob_gap} also counts the end of one and the beginning of the next as neighbors, which does no harm.
#'
#' \emph{What else changes.} All that is out of bag uses the gap: errors, intervals, conformal sets, importances, calibration, thresholds. Where the data are divided at random, as in \code{\link{YARF_tune}}, \code{\link{YARF_calibrate}} and the validation part, pieces of the series stay together, as long as a block or the gap. Conformal intervals lose
#' their guarantee, as this needs observations whose order does not matter. The standard errors of \code{predict(se = TRUE)}, \code{\link{YARF_rules}}, \code{\link{YARF_interactions}}, the standard errors of \code{\link{YARF_importance}}, \code{\link{YARF_boost_once}} and \code{\link{YARF_mixed}} need samples or fits that divide a series, and stop. With \code{clusters} made of blocks they work.
#' Importances permute single observations, not blocks as in section 2.3 of the paper.
#'
#' @section Building in the background:
#' With \code{wait = FALSE}, or \code{fit_until_convergence = TRUE}, the function returns at once and the trees are built in the background. The completed trees can be used at any time.
#' \code{\link{YARF_progress}} and \code{\link{YARF_convergence}} tell how far the model is, \code{\link{YARF_stop}} halts it, and \code{\link{YARF_wait}} waits until it is complete and calculates the out-of-bag
#' results. To calculate them without waiting, use \code{\link{YARF_update_with_oob_results}}.
#' 
#' @param X 								The data frame of training data, or a formula such as \code{price ~ .}: see below
#' @param y 								The vector of training responses: numeric or integer for a regression, a factor for a classification. Ordered factors
#' 											are not accepted: see \code{\link{YARF_ordinal}} for a forest that uses the order, or turn them into numbers, or into a factor without an order. As the last column of \code{Xy}, one is a classification that ignores the order. Numbers must be finite.
#' @param Xy 								The data frame of training data where the last column is the responses, instead of \code{X} and \code{y}
#' @param Xother 							A data frame of other data for the same observations, on which the trees never split. Custom functions can use it.
#' @param data								With a formula as \code{X}: the data frame that has its variables. It can also be the second argument. The default is \code{NULL}, for data in \code{X} and \code{y} or in \code{Xy}.
#' @param allow_missingness_in_y			If \code{TRUE}, missingness in the response variable, \code{y}, is allowed. Your custom functions must
#' 											handle it then: the built-in costs and predictions do not, and YARF may crash. Default is \code{FALSE}.
#' @param num_trees 						The number of trees in the RF. Default is \code{NULL} which sets the value to \code{500} 
#' 											if \code{fit_until_convergence} is set to \code{FALSE} and 10,000 if \code{fit_until_convergence} 
#' 											is set to \code{TRUE}.
#' 											
#' 											If the model is fit asynchronously via the \code{wait} parameter
#' 											being set to \code{FALSE}, this number represents a vague contract between the user and the 
#' 											software as the model fitting can be (a) halted by the user or the model can be (b) set 
#' 											to converge automatically (by setting the \code{fit_until_convergence} parameter
#' 											to \code{TRUE}). In the latter case, this parameter functions as the maximum number of trees
#' 											that can be created and thus, it is recommended that this number is very large, hence the default
#' 											of 10,000.
#' @param max_seconds						The most time for building the trees. After so many seconds no more trees are begun, but those that have begun are completed, and there is at least one, so it can take
#' 											longer by the time of a tree. The model then has fewer than \code{num_trees} trees, and \code{num_trees_completed} tells how many. How many there are depends on the
#' 											computer and what else it does: this is the only setting whose result does not follow from \code{seed}. They are the first trees of the seed, though, so
#' 											\code{num_trees = num_trees_completed} with the same \code{seed} and without \code{max_seconds} gives the same forest again. The time for the out-of-bag results comes on top. The default is
#' 											\code{NULL} for no limit.
#' @param bootstrap_indices 				A list with keys 1, 2, ..., num_trees where each value is the indices of the training data
#' 											you wish to use for each tree. The default is \code{NULL} indicating the default algorithm 
#' 											of sampling \code{1, ..., n} with replacement (i.e. the non-parametric bootstrap default). The
#' 											observations of a tree are not out of bag for it. You may
#' 											specify more than enough (i.e. more than \code{num_trees}) elements in this list. Only the first
#' 											\code{num_trees} will be used. No warning message will be displayed if you include too many. If 
#' 											this parameter is specified, \code{n_max_per_tree} and the other arguments that say how samples are drawn cannot be given.
#' @param n_max_per_tree					The number of observations drawn, with replacement, for each tree. If this parameter is specified,
#' 											\code{bootstrap_indices} cannot be given. Default is \code{NULL} for the entire dataset, \code{n}.
#' 											With \code{replace = FALSE}, they are drawn without replacement.
#' @param replace							Are the observations of a tree drawn with replacement? The default is \code{TRUE}, the bootstrap, and \code{FALSE} for \code{honest} trees, which cannot have the bootstrap. With \code{FALSE}, no observation comes twice, and a tree gets
#' 											the share \code{sample_fraction} of them, by default 0.632. The part that a bootstrap sample has at least once is as large on average.
#' @param sample_fraction					The number of observations of each tree, as a share of \code{n}. It may be above 1 if they are drawn with replacement. The best value depends on the data
#' 											(Probst et al., 2019). The default is \code{NULL} for 1, for 0.632 with \code{replace = FALSE}, and for 0.5 with \code{honest = TRUE}, where it is the share of both halves together. Near 1 without replacement, few observations are out of bag, and with 1 none.
#' @param strata							A vector or factor that puts each observation into a group. Each tree gets the same number of observations from a group: \code{sample_sizes}, or by default the
#' 											share \code{sample_fraction} (at least one). The default is \code{NULL} for no groups, or for the classes if there are \code{sample_sizes} and \code{y} is a factor.
#' @param sample_sizes						How many observations each tree gets of each of the \code{strata}: a number for each, in the order of the levels or with their names. \code{"balanced"} takes as
#' 											many of each as there are in the smallest (Chen et al., 2004), times \code{sample_fraction}, so that a rare class counts as much as the others. The out-of-bag predictions are then
#' 											those of trees that saw balanced classes: more observations are predicted to be in the rare class. The default is \code{NULL}.
#' @param clusters							A vector or factor with the cluster of each observation, such as a patient with several measurements. A tree gets whole clusters, about the share
#' 											\code{sample_fraction} of them, each equally likely, and an observation is out of bag only if nothing of its cluster was used. So the out-of-bag error is that for new clusters; without this
#' 											argument, it is too low if observations of a cluster are alike. With \code{bootstrap_indices}, the clusters only decide what is out of bag. The default is \code{NULL} for none.
#' @param blocks							For observations in the order of time: the samples of the trees are blocks of so many observations that follow each other. See the section on time series. The default is \code{NULL} for samples of single observations.
#' @param circular_blocks					Does the first observation follow the last one in the \code{blocks}? The default is \code{FALSE}.
#' @param oob_gap							An observation is out of bag only if none of so many observations before and after it is in the sample (or in \code{other_indices}). The default is \code{blocks - 1}, and 0 without \code{blocks}. It can also be used with
#' 											\code{bootstrap_indices} and \code{clusters}: a cluster is then out of bag only if all its observations are.
#' @param times								The time of each observation, only to check that they are in the order that \code{blocks} and \code{oob_gap} need: numbers, dates or times, each later than the one before, or it is an error. They are not a feature, and the model does not keep them.
#' 											The default is \code{NULL} for no check.
#' @param poisson_bootstrap				If \code{TRUE}, how often an observation is in the sample of a tree is a Poisson random number with mean 1 (or \code{sample_fraction}, or
#' 											\code{n_max_per_tree / n}), independent of the other observations (Oza and Russell, 2001). So the size of a sample is random, and
#' 											\code{n} (or \code{n_max_per_tree}) is only its mean. As in the usual bootstrap, an observation is out of bag for about 37\%
#' 											of the trees. The default is \code{FALSE} for samples of a fixed size. It cannot be used
#' 											with \code{bootstrap_indices}, \code{replace = FALSE}, \code{strata}, \code{sample_sizes}, \code{clusters} or \code{blocks}.
#' @param other_indices						An optional list with keys 1,2,..., num_trees where each value is indices of the training data
#' 											you wish to use in some custom way for each tree using a custom function, for example to estimate its leaves
#' 											from other observations than those that chose its splits ("honest" trees: Wager and Athey, 2018). If no custom function
#' 											makes use of this, it does not change the trees, unless \code{honest = TRUE}: then they estimate the leaves. However, indices specified here will not be part of 
#' 											the out-of-bag collection of indices. If this is not your wish, the elements in the vectors
#' 											specified in this list's values should be a subset of those in the values of \code{bootstrap_indices}.
#' 											The default is \code{NULL} indicating you do not wish to specify any "other" data records. 
#' @param honest							If \code{TRUE}, one half of the sample of each tree chooses its splits, and the other one estimates its leaves (Wager and Athey, 2018): see the section on honest trees. The samples are
#' 											then drawn without replacement, by default half of the observations. The default is \code{FALSE}.
#' @param mtry 								The number of variables tried at every split. The default is \code{NULL} which indicates
#' 											the out-of-box RF default which is floor(p / 3) for regression and floor(sqrt(p)) for
#' 											classification. If you want to use all possible features, set this parameter to "all".
#' 											If you want a custom function, leave this NULL and see next parameter. 0 tries no feature, only the splits of
#' 											\code{split_candidates_script}.
#' @param mtry_script						A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) which selects the variables to be greedily searched (see below)
#' 											The default is \code{NULL} which employs the \code{mtry} argument. If you specify your function
#' 											please randomize the order of the returned attributes to arbitrate ties.
#' 
#' 											  std::vector<int> tryVars(Node& node)\{
#' 
#' 											    ...
#' 
#' 											    return a vector of ints //a subset of 0,...,p-1, indices indicating the variables to perform the exhaustive search on
#' 
#' 											  \}
#' 
#' @param split_vals_script					A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) which selects the split values to be greedily searched in feature j.
#' 											The default is \code{NULL} which employs the midpoints of all sorted values.
#' 
#' 											  std::vector<double> tryVals(Node& node, int j)\{ //j is the feature number in 0,...,p-1
#' 
#' 											    ...
#' 
#' 											    return a vector of doubles //a vector of split vals to greedily assess
#' 
#' 											  \}
#' 
#' @param nodesize							The minimum number of observations that a node must have to be split. Its daughters may have fewer.
#' 											If \code{NULL} the out-of-the-box default of 5 for regression and 1 for classification 
#' 											will be used.
#' @param make_node_to_leaf_script			A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) to be used to calculate nodesize (see below).
#' 											The default is \code{NULL} where nodesize will be calculated as a static constant (see the 
#' 											\code{nodesize} argument).
#' 
#' 											  bool makeNodeIntoLeaf(Node& node)\{
#' 
#' 											    ...
#' 
#' 											    return boolean //where true makes this node into a leaf
#' 
#' 											  \}
#' 			
#' @param cost_single_node_calc_script		A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) for the cost of a potential node (when considering a split, see below). 
#' 											The default is \code{NULL} which means the out-of-the-box default of sum of squared error relative
#' 											to the sample average (if regression) and the Gini impurity (if classification). You may find it 
#' 											convenient to also make the node assignment here, by setting \code{node.y_pred}. If so, let the node assignment
#' 											function return that value: \code{double assignYhatToNode(Node& node) \{ return node.y_pred; \}}.
#' 
#' 											  double nodeCost(Node& node)\{
#' 
#' 											    ...
#' 
#' 											    return double //where a higher number indicates a higher cost
#' 
#' 											  \}
#' 
#' @param cost_both_children_calc_script	A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) for the cost of an entire split considering both the putative left and right children
#' 											nodes (see below). The default is \code{NULL} which means the out-of-the-box default for Random Forests which is
#' 											sum of left and right nodes' costs for regression and average of left and right nodes' cost (weighted by
#' 											the number of observations in each node) for classification. So a custom \code{cost_single_node_calc_script}
#' 											for regression should return a total over the observations of the node, not a mean.
#' 
#' 											  double totalChildrenCost(Node& leftNode, Node& rightNode)\{
#' 
#' 											    ...
#' 
#' 											    return double //where a higher number indicates a higher cost
#' 
#' 											  \}
#' 
#' 
#' @param node_assign_script				A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) for the prediction of a node (see below). This function is run after RF greedily finds the 
#' 											"lowest cost" split. The default is \code{NULL} corresponding to the sample average of the node responses 
#' 											in regression or the modal class during classification. 
#' 
#' 											  double assignYhatToNode(Node& node)\{
#' 
#' 											    ...
#' 
#' 											    return double //assigned as this node's predicted value ("y_hat"); or several numbers: std::vector<double> or VectorXd
#' 
#' 											  \}
#' 
#' @param after_node_birth_function_script	A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) which is executed after a node is given birth to. The default is 
#' 											\code{NULL} which implies nothing special is done, the Random Forest default. This is particularly
#' 											useful to record extra information in the node (e.g.
#' 											\code{node.other_info["name"] = \{1.5, 2\};}).
#' 
#' 											  void nodeAfterNodeBirth(Node& node)\{
#' 
#' 											    ...
#' 
#' 											  \}
#' 
#' @param aggregation_script				A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) which aggregates the predictions of the trees
#' 											for one observation (see below), also for the out-of-bag results and costs. It can be changed later by 
#' 											\code{\link{YARF_set_aggregation_method}}. The default is \code{NULL} for the average in regression and the modal class in classification.
#' 
#' 											  double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf)\{ //y_hats has the predictions of the trees
#' 
#' 											    ...
#' 
#' 											    return double //the prediction of the forest
#' 
#' 											  \}
#' 
#' 											It can also get the observation itself and its leaves: see \code{\link{YARF_custom_functions}}.
#' 
#' @param choose_split_script				A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) that chooses one of all possible splits of a node,
#' 											also of those that do not lower the cost. The default is \code{NULL} for the split with the lowest cost, if it is lower than that of the node.
#' 
#' 											  int chooseSplit(Node& node, const Candidates& candidates)\{
#' 
#' 											    ...
#' 
#' 											    return int //the position k = 0, ..., candidates.size() - 1 of the split candidates[k], or -1 to make the node a leaf
#' 
#' 											  \}
#' 
#' @param missing_direction_script			A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) that says to which side missing values of feature \code{j}
#' 											(from 0) go if a node is split at \code{split_value}. It is asked for each split tried if the node, its \code{other_indices} included, has missing values in the feature, and otherwise 
#' 											once, for the split that is made. Whether the value is missing is still tried as a split of its own.
#' 
#' 											  int missingDirection(Node& node, int j, double split_value)\{
#' 
#' 											    ...
#' 
#' 											    return int //-1: left, 1: right, 0: as without this function
#' 
#' 											  \}
#' 
#' @param split_priority_script				A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) for the order in which nodes are split. With it, the best split of each node is found
#' 											when the node is born, and the node whose split has the highest priority is split next (the oldest of several). Nodes with priority \code{-INFINITY} or
#' 											\code{NAN} become leaves. The default is \code{NULL}: the order does not matter, unless \code{max_leaves} is given.
#' 
#' 											  double splitPriority(Node& node, const Candidate& split)\{ //split.cost is the cost after the split, node.cost() that before it
#' 
#' 											    ...
#' 
#' 											    return double //the split with the highest number is made first
#' 
#' 											  \}
#' 
#' @param max_leaves						The largest number of leaves of a tree. The splits that lower the cost of the tree most are made first, or those with the highest priority if there is
#' 											a \code{split_priority_script}. The default is \code{NULL} for no limit.
#' @param max_depth							The largest depth of a tree. The root has depth 1, as in \code{\link{get_tree_num_nodes_leaves_max_depths}}, so \code{max_depth = 2} allows one split, and an observation passes
#' 											at most \code{max_depth - 1} splits. (The \code{max.depth} of ranger and the \code{max_depth} of scikit-learn count these splits, so theirs is one lower.) The default is \code{NULL} for no limit.
#' @param min_leaf_size						The smallest number of observations in a leaf. Splits that leave fewer on a side are not tried, custom ones neither. Like \code{nodesize}, it counts the observations of the sample of the
#' 											tree, so one that was drawn twice counts twice, and not their weights. The default is \code{NULL} for no limit, which is 1: \code{nodesize} only says which nodes are still split. A
#' 											\code{make_node_to_leaf_script} replaces \code{nodesize}, but not this and \code{max_depth}. With \code{honest = TRUE}, it counts for each half of the sample.
#' @param factors							How factors and characters are split. With \code{"dummies"}, the default, each level is a feature of its own, 0 or 1, so a node can split off only one level at a time, and a factor with many levels has
#' 											many chances to be tried. With \code{"ordered"}, a factor is one feature, and its levels are split into two groups: they are put in the order of their mean response and
#' 											split as if they were numbers. This is done once for each tree, with the observations of its sample only, so the out-of-bag errors stay honest. In this order, the first split of a tree is the best of
#' 											all groups for a regression and for two classes (Breiman et al., 1984). For more classes, the levels are ordered by the share of each class in turn. An order for each node would let factors with many
#' 											levels fit noise (Wright and Koenig, 2019). A level that a node has not seen goes by its place in the order, and one that is not in the sample of the tree, or not in the training data, goes where
#' 											most observations of the node went. With \code{split_rule = "extratrees"}, the order is split at random places, for more than two classes that by a class drawn at random.
#' 											Custom functions see the number of the level, 1, 2, ..., and \code{node.left_levels}; a \code{split_vals_script} cannot be used. Ordered
#' 											factors are always numbers.
#' @param split_rule						Which splits are tried, and which of them is the best. The default is \code{NULL} for all splits between two neighboring values, and the lowest sum of squared errors (regression) or
#' 											Gini impurity (classification). \code{"extratrees"} has the same costs, but tries only \code{num_random_splits} values of each feature, drawn uniformly between its smallest and largest
#' 											value in the node (extremely randomized trees; Geurts et al., 2006). Nothing is sorted, so this is faster for large data, and the trees are more different from each other. The split on whether
#' 											a value is missing is tried as usual, and each other split with the missing values on both sides. Geurts et al. build each tree from all observations: add
#' 											\code{replace = FALSE, sample_fraction = 1} for that, but then nothing is out of bag. Custom costs and other custom functions work with it, but not a \code{split_vals_script}.
#'
#' 											For classifications, \code{"entropy"} makes the split with the largest information gain (Quinlan, 1986; the \code{split = "information"} of rpart and the
#' 											\code{criterion = "entropy"} of scikit-learn). The cost of a node is \eqn{-\sum_k p_k \log(p_k)}{-sum(p log(p))} of the shares of its classes, with natural logarithms; scikit-learn has the binary
#' 											ones, so its costs are 1.44 times as large. The forests seldom differ much from those with Gini impurities, and take about 1.5 times as long, with weights about 6 times. Class probabilities, votes and out-of-bag errors are as usual, and it cannot be combined with custom costs or missing responses.
#'
#' 											For regressions there are other costs, of all splits: \code{"poisson"}, the Poisson deviance, for counts and rates, whose variance grows with their mean. The responses must not be negative.
#' 											\code{"absolute"}, the sum of the absolute errors, for heavy tails and outliers. Leaves then predict the median of their responses, and the forest the mean of these
#' 											medians. The median of few observations is not robust, so give a \code{min_leaf_size} of 10 or so, or a larger \code{nodesize}. For 5,000 observations, this cost took 9 to 18 times as long as the usual one, and \code{"poisson"} 5 to 6 times. \code{"rank"}, the squared errors of the
#' 											ranks of the responses in the node (Shi et al., 2026): the best split has the largest Wilcoxon rank sum statistic, and any increasing function of the responses gives the same splits.
#' 											Leaves predict means. The costs of nodes, as \code{node.cost()} and \code{max_leaves} use them, are these too, but the out-of-bag errors are the usual ones, unless you give an
#' 											\code{oob_cost_calculation_script}. Weights count in all of them. They cannot be combined with custom costs or missing responses. \code{\link{YARF_shrink}} works with \code{"poisson"} and \code{"rank"}, but not with medians, and
#' 											\code{prune = "alpha"}, which judges splits by squared errors, with none of them. With \code{"absolute"}, the average of the responses with the proximities of \code{type = "gap"} is not the prediction.
#' @param num_random_splits				Only for \code{split_rule = "extratrees"}: how many split values are drawn for each feature in each node. The default is \code{NULL} for 1.
#' @param monotone						In which columns of \code{X} the predictions may only rise (1) or only fall (-1), with all other columns as they are: numbers with the names of these columns, such as \code{c(age = 1, distance = -1)}, or a number
#' 											for each column, with 0 for no constraint. The default is \code{NULL} for none. For a classification with two classes, it is the probability of the second level of \code{y} that rises or falls, and so do the votes
#' 											for it; more classes are an error. The columns must be numbers or ordered factors.
#'
#' 											This is done as in the \code{monotonic_cst} of scikit-learn. A split of such a column is only made if the predictions of its two sides are in the right order. The middle of the two is then a bound for
#' 											all nodes below: a leaf that would predict something beyond it predicts the bound. So each tree is monotone, not only each split, and with the trees the forest: the mean, the class probabilities, and the
#' 											votes, where ties are decided in the same way for all observations. This holds up to rounding errors, for all split rules and for custom costs, and also after \code{\link{YARF_shrink}} and after both kinds of
#' 											\code{\link{prune_YARF_model}}. Out-of-bag predictions need not be monotone, as each observation has trees of its own, and neither need those of \code{\link{predict_if}}. Missing values are neither
#' 											large nor small: they go where the cost is lower. The bounds are strict: if other columns have large effects, a leaf may be cut off at a bound although its own prediction would not break the
#' 											order. So the constraint can raise the error, even if it is true, or lower it, above all if there is much noise and other columns matter less. Compare, and constrain only what must be. As leaves do not always predict the average of their responses, the average of the responses with the proximities of
#' 											\code{type = "gap"} is not the prediction. Custom functions for splits, for the predictions of leaves and for their aggregation are errors, as are missing responses. It takes about 1.5 times as long as without, and with weights 3 times.
#' @param interaction_constraints			Which columns of \code{X} may be split below one another: a list with the names (or numbers) of the columns in each group, such as \code{list(c("age", "income"), c("age", "region"))}. All splits on the way to a leaf are then on
#' 											columns of one group, so a tree never combines income and region, and the forest is a sum of functions of one group each. The default is \code{NULL} for no constraint.
#'
#' 											A column can be in several groups; after a split on \code{age}, both groups are still possible, and after one on \code{income} only the first. A column in no group may only be split below itself, as in XGBoost;
#' 											LightGBM does not use such columns at all, and scikit-learn puts all of them into one more group. So \code{list()} is an additive model. All levels of a factor belong to its column.
#' 											The \code{mtry} columns of a node are drawn from those that are allowed there, or all of them are tried if there are fewer, and \code{always_try} counts only where the column is allowed. Columns
#' 											that an \code{mtry_script} chooses and custom splits (by their \code{features}) are left out where they are not allowed.
#'
#' 											Such a constraint is for forests that must be explained, or must obey a rule. It seldom lowers the error, even if it is true: each tree knows only the group of its first splits, and the forest averages
#' 											the trees instead of adding them up, so the effects of all groups are too small. (The random forests of LightGBM are the same in this.) In boosting, where each tree goes on with the residuals of those
#' 											before it, as in the last example of \code{\link{YARF_custom_functions}}, a true constraint helps.
#' @param feature_penalty				For forests that use few columns of \code{X}: by which share the gain of a split, that is by how much it lowers the cost, counts less if its column is not used yet. With 0.2, a new column must gain
#' 											1.25 times as much as the best split of the columns in use. One number, a number for each column, or numbers with the names of some of them (the others have 0), at least 0 and below 1. The default is \code{NULL} for none. These are
#' 											the regularized random forests of Deng and Runger (2012), as in the RRF package, whose \code{coefReg} is 1 minus this. For their guided ones (2013), give each column a penalty that falls with its importance in a usual
#' 											forest: see the examples. All levels of a factor are one column.
#' 											Only the \code{mtry} features that a node draws are compared, so a new one is also split where no used one was drawn or none lowers the cost. So a larger \code{mtry} and \code{nodesize} make the
#' 											penalty stronger, and of few columns all are used in the end.
#'
#' 											Used are the columns that are split in the same tree so far, or in the trees that it knows. RRF and ranger grow one tree after the other, each of which knows all before it. Here, trees grow at the same time, and the
#' 											forest must not depend on the number of cores. So it grows in rounds that double: tree 2 knows tree 1, trees 3 and 4 know the first 2, trees 5 to 8 the first 4, and so on, so each tree
#' 											knows at least about half of those before it. \code{\link{YARF_add_trees}} gives the same forest as all trees at once; of merged models, each part knows its own trees only. The forests are
#' 											seldom better, and the trees more alike, but fewer columns need to be measured. The importance of columns that carry the same information goes to few of them. \code{fit_until_convergence} takes the trees as independent, which they are not quite.
#' 											A \code{choose_split_script} is an error.
#' @param convergence_script				A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) that decides whether there are enough trees. It is called once for each tree, in the order of their numbers, one call at a time. It needs 
#' 											\code{fit_until_convergence = TRUE} and replaces the rule described there, so \code{tolerance} is not used. It may read the trees
#' 											that have a cost, \code{yarf.trees[t]} for \code{t < oob_costs.size()}. Later ones may be completed too, but which ones depends on the number of cores.
#' 
#' 											  bool hasConverged(const VectorXd& oob_costs, Forest& yarf)\{ //the out-of-bag costs, one for each call so far
#' 
#' 											    ...
#' 
#' 											    return boolean //where true stops building trees
#' 
#' 											  \}
#' 
#' @param weights							A number for each observation of the training data: finite, not negative and not all zero. Costs, predictions of leaves (averages, or the class with the largest
#' 											total weight), and the default out-of-bag costs and errors are weighted. Trees count equally in the forest, \code{nodesize} counts observations, the
#' 											bootstrap samples do not depend on the weights, and neither does the confusion matrix. Your own functions get them from \code{node.weights()}. The default is \code{NULL} for equal weights.
#' 
#' @param class_weights						For a classification, how much each class counts when the trees are grown: positive numbers with the names of the levels, such as \code{c(sick = 5)}; levels that are left out have 1.
#' 											\code{"balanced"} gives each class the same total weight: the number of observations, divided by the number of classes and by the number in the class (with \code{weights}, their totals
#' 											instead of numbers). An observation counts with the weight of its class times its own of \code{weights}, in the costs of splits and in the votes of the leaves. The out-of-bag errors and class
#' 											probabilities do \emph{not} count the classes differently, so models with different \code{class_weights} can be compared; an \code{oob_cost_calculation_script} can. Trees that are grown
#' 											until their leaves have one class only, as with the default \code{nodesize} of 1, hardly change. A larger \code{nodesize}, such as 30, gives the weights their effect. The
#' 											default is \code{NULL} for equal weights.
#' @param feature_weights					How likely each column of \code{X} is to be among the \code{mtry} features that are tried in a node: a number of at least 0 for each column, or numbers with the names of some of the columns; the
#' 											others have 1. The features are drawn one after the other, each with a probability proportional to its weight. One with weight 0 is never tried. A factor has one weight, which each
#' 											of its levels gets, since \code{mtry} counts them as features: so equal weights are the same as none. The default is \code{NULL} for equal weights.
#' @param always_try						The names or numbers of columns of \code{X} that are tried in every node, besides the \code{mtry} others that are drawn. Of a factor, all levels are tried. The default is \code{NULL} for none.
#' @param redraw_constant					Matters for factors, 0/1 columns and other features with few values. The \code{mtry} features that are drawn in a node may all be constant in it. By default (\code{FALSE}) the node
#' 											is a leaf then, whatever its size and although other features could divide it, as in the packages randomForest and ranger. If \code{TRUE}, features are drawn until one varies, as in
#' 											scikit-learn. This can help a forest that is not tuned, if \code{mtry} is small and the response follows from the features with little noise. With noisy responses and a small
#' 											\code{nodesize} it does harm, as the trees become larger. Tuning \code{mtry} and \code{nodesize} with \code{\link{YARF_tune}} usually gains much more and makes it unnecessary, as such nodes are
#' 											rare with a larger \code{mtry}. It has no effect if all features are tried, and forests on continuous features are the same. The default is \code{FALSE}.
#' @param draws_by_node						If \code{TRUE}, the random numbers of a node, such as which features are tried in it, depend only on the \code{seed}, the tree and where the node is in it. If \code{FALSE}, all nodes
#' 											of a tree take theirs from one sequence, so that a change in one node gives all nodes after it others. The forests are as good either way, but not the same ones. With
#' 											\code{poisson_bootstrap = TRUE}, how often an observation is in the sample of a tree depends only on the \code{seed}, the tree and the number of the observation too, which it keeps if
#' 											\code{\link{YARF_update}} takes out others. With both, many regressions can be updated without building all trees again. So the default is
#' 											\code{TRUE} with \code{poisson_bootstrap = TRUE}, and otherwise \code{FALSE}.
#' @param stream_max_memory_cache			How much memory a model may keep to be updated faster, in gigabytes (10^9 bytes). It has no effect on the forest, its predictions or how long \code{YARF} takes, only on the time of
#' 											\code{\link{YARF_update}}. Only models that it can update tree by tree keep anything (see there; they need \code{poisson_bootstrap = TRUE}); all others keep nothing. They keep the order of the values
#' 											of each feature, the leaf of each out-of-bag observation in each tree and, after an update, bounds on how good other splits of the large nodes could be. In our tests that was less than 0.1 gigabytes for
#' 											100 trees on 16,000 observations, and 1 gigabyte for 500 trees on 64,000. If there is no room for all, the model keeps this for some trees only. \code{YARF_update} then takes longer for the
#' 											others, but it still reuses what has not changed in them, and its result is the same. \code{0} keeps nothing and \code{Inf} everything. This memory is not saved with the model, and is free again
#' 											when the model is removed. The default is \code{2}.
#' 
#' @param leaf_predict_script				A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) for the prediction of an observation in its leaf, for example from a linear model that
#' 											\code{node_assign_script} has fitted there and kept in \code{node.other_info}. The default is \code{NULL} for the prediction of the leaf, whatever \code{x}.
#' 
#' 											  double predictAtLeaf(const Node& leaf, const VectorXd& x)\{ //x has the columns of model_matrix_training_data, NaN where a value is missing
#' 
#' 											    ...
#' 
#' 											    return double, or std::vector<double> or VectorXd for several numbers //the prediction of this tree for x
#' 
#' 											  \}
#' 
#' @param output_names						If the trees predict several numbers (see \code{\link{YARF_custom_functions}}): their names, for the columns of the predictions. The default is \code{NULL} for no names.
#' 
#' @param split_candidates_script			A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) that returns splits of a form of your own, such as on a sum of features or on
#' 											a group of categories. They compete with the usual splits; \code{mtry = 0} leaves only them. A \code{CustomSplit} has \code{features}, the numbers of the
#' 											columns that it uses (from 0), and \code{values}, any numbers that \code{split_direction_script} needs. The default is \code{NULL} for no such splits.
#' 
#' 											  std::vector<CustomSplit> trySplits(Node& node)\{
#' 
#' 											    ...
#' 
#' 											    return \{\{\{0, 1\}, \{0.5\}\}\} //one split on the columns 0 and 1 with the value 0.5
#' 
#' 											  \}
#' 
#' @param split_direction_script				A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) that says to which side an observation goes, in training and prediction. It is needed
#' 											together with \code{split_candidates_script}.
#' 
#' 											  bool goesRight(const VectorXd& x, const CustomSplit& split)\{ //x has the columns of model_matrix_training_data, NaN where a value is missing
#' 
#' 											    ...
#' 
#' 											    return boolean //where true means right
#' 
#' 											  \}
#' 
#' @param prepare_tree_script				A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) that is called for each tree before it is built and may set its responses (\code{tree.y}), weights 
#' 											(\code{tree.weights}), observations (\code{tree.bootstrap_indices}) and other observations (\code{tree.other_indices}). It can use the trees of the rounds before,
#' 											which makes boosting and adaptive sampling possible. The default is \code{NULL}: the trees do not depend on each other.
#' 
#' 											  void prepareTree(Tree& tree, Forest& yarf)\{ //yarf.fitted(t) has the predictions of tree t for the training data
#' 
#' 											    ...
#' 
#' 											  \}
#' 
#' @param trees_per_round					Only with a \code{prepare_tree_script}: how many trees are prepared together, when all trees before them are completed. They are built at the same time, on
#' 											several cores, and cannot use each other. The default is \code{NULL} for 1. If the trees do not use earlier ones, \code{num_trees} is fastest.
#' 
#' @param shared_scripts					C++ code, as a string or a file (see \code{\link{YARF_custom_functions}}), that all your custom functions can use, e.g. helper functions. 
#' 											The default is \code{NULL} for no shared scripts. 
#' @param use_missing_data					Use the "missingness incorporated in attributes" strategy to fit data with missingness (see below). The 
#' 											default is \code{TRUE}. With \code{FALSE}, missing values are an error, unless they are replaced.
#' @param replace_missing_data_with_x_j_bar Replace missing values before fitting: numbers by the mean of their column in the training data, and factors
#' 											by their most frequent level. Characters are left as they are. In a column with both \code{-Inf} and \code{Inf}, which has no mean, it is that of the finite numbers, or 0 without any. Columns without any value are left out. Default is \code{FALSE}.
#' @param no_missing_data_split_rule  What rule should be used for missing data seen in testing for nodes that did not 
#'                                      see missing data in training? Choices: \code{"RANDOM"} and \code{"CONDITIONAL_ON_QUANTILE"}.
#'                                      \code{"RANDOM"} will assign a split rule for missing data at such nodes purely arbitrarily
#'                                      and with equal probability, i.e. 50% for either left or right. \code{"CONDITIONAL_ON_QUANTILE"}
#'                                      will condition this probability on the quantile of the split value amongst the observed
#'                                      (non-missing) data. For example, if the split value lies at the 75th percentile, then
#'                                      with probability .75, this node's rule for missing data will be to go left, and with
#'                                      probability .25 to go right. Note that for either of these options, the randomization
#'                                      happens at training time and thus during prediction the rule will be deterministic. The
#'                                      default is \code{"RANDOM"}.
#' @param serialize 						Should the model be made ready for \code{save()} and \code{saveRDS()} (see \code{\link{YARF_serialize}})? The default is \code{FALSE} as this is costly in processing
#' 											time and memory. This can only be set to \code{TRUE} if \code{wait = TRUE}. If \code{TRUE},
#' 											we will automatically serialize after other operations that add data (such as the OOB evaluation).
#' @param seed								Set a random seed for reproducibility. Every tree gets random numbers of its own from it, for its
#' 											bootstrap sample too, and the permutation tests and the validation part of the model come from it as well. By default, R's random numbers give the seed, so \code{set.seed()} works as well.
#' @param wait								Should R wait until the model is completed? The default is \code{TRUE}. With \code{FALSE}, it is built in the background (see below).
#' @param calculate_oob_error				Should we also calculate the OOB error? Default is \code{TRUE}. Automatically is turned off if
#' 											\code{wait} is \code{FALSE}, also by \code{fit_until_convergence}.
#' @param fit_until_convergence				Default is \code{FALSE}. If \code{TRUE}, then the \code{wait} parameter is set to \code{FALSE}
#' 											regardless of the user-specified value. Then, the Random Forest model is fit until "convergence"
#' 											as defined below:  
#' 
#' 											The error of a forest falls towards that of a forest of infinitely many trees on the same data. The forest has converged
#' 											once its distance from that limit, the gap, is estimated to be at most \code{tolerance}. At least 30 trees are built.
#' 
#' 											For a regression, trees are independent draws given the data, so the expected squared error of the average of B
#' 											trees is that of infinitely many plus V / B. Here V is the variance between the predictions of the trees for the same
#' 											observation, averaged over the observations and estimated out of bag. The gap is V / B in units of the variance of
#' 											the response: infinitely many trees would raise R^2 for new data by about this much. The out-of-bag error is farther from
#' 											its limit, about 2.7 times, as only 37\% of the trees predict each observation out of bag.
#' 
#' 											For a classification, and with an \code{oob_cost_calculation_script} or a custom aggregation, there is no such formula. There
#' 											the trees are resampled 50 times (a bootstrap of the trees, not of the observations), and the gap is the typical (root mean square)
#' 											difference between the out-of-bag error of the resampled forests and that of the forest. It is computed again whenever there are
#' 											10\% more trees (Lopes, 2019). For large data, a random sample of at least 20,000 observations stands for all.
#' 
#' 											This is only about the number of trees. The uncertainty that comes from having n observations remains, however many trees there are.
#' 											Upon convergence, no more trees are built. The forest does not depend on the number of cores: trees beyond the last one needed, which other cores have built
#' 											in the meantime, are left out. \code{\link{YARF_progress}} tells the gap and how many trees are needed.
#' 
#' 											A \code{convergence_script} replaces this rule by your own.
#' 
#' 											It is strongly recommended to set the \code{num_trees} parameter large, otherwise the model can halt before
#' 											it has converged since \code{num_trees} represents an upper limit. If left unspecified, \code{num_trees}
#' 											is set to 10,000 when \code{fit_until_convergence} set to \code{TRUE}.
#' 
#' 											If the user wishes to view the convergence in real time, we recommend the \code{\link{YARF_progress}} 
#' 											function. However, this function will lock the console.
#' 
#' @param oob_cost_calculation_script		This parameter will determine the out-of-bag cost of the RF forest model. Default is \code{NULL}. If
#' 											it is \code{NULL}, then the cost will be 1-R^2 for regression models and misclassification error for classification 
#' 											models.
#' 
#' 											If non-null, an optional custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) which calculates the cost of a prediction given the true
#' 											value of the prediction (see below; predictions with several numbers need another signature, see \code{\link{YARF_custom_functions}}). It is likely similar to \code{cost_single_node_calc_script}. It
#' 											is recommended to share code between them by writing a function included in the \code{shared_scripts} argument  
#' 											which can be referenced when calculating OOB results.
#' 
#' 											  double oobCost(double y_hat, double y)\{ //y_hat is the predicted value and y is the true value (both are of type double)
#' 
#' 											    ...
#' 
#' 											    return double //where a larger number indicates a higher cost to the error between y and y_hat.
#' 
#' 											  \}
#' 
#' 											If this script is specified (i.e. the argument is non-\code{NULL}), this will also affect the output of the 
#' 											\code{\link{YARF_update_with_oob_results}} function. This script can be reset after the model is built if necessary.
#' 
#' @param tolerance							The gap at which a forest with \code{fit_until_convergence} has converged (ignored otherwise). It is in units of R^2 for a
#' 											regression, of the misclassification rate for a classification, and of the average cost of an observation with an
#' 											\code{oob_cost_calculation_script}. The default is 0.001 for a regression and 0.005 for a classification. There is none for a custom cost.
#' 
#' @param verbose 							Should we print out messages verbosely during construction? Default is \code{TRUE}.
#' @param debug_log							Should we print out debug messages? Ignored since version 2.0: there is no log any more.
#' 
#' @return				A list of class \code{YARF}. It has the arguments above under their names, and among others
#'   \itemize{
#'     \item \code{pred_type}: \code{"regression"} or \code{"classification"}, by the class of \code{y};
#'     \item \code{y_levels}: the classes, \code{NULL} for a regression. \code{y} holds their numbers;
#'     \item \code{model_matrix_training_data}: the matrix that the trees are built from, where a factor has a column of 0 and 1 for each level;
#'     \item \code{training_data_features}: the names of its columns; \code{n} and \code{p}: its dimensions;
#'     \item \code{predictors_which_are_factors}: the names of the columns of \code{X} that are factors;
#'     \item \code{forest}: the trees, which are kept in C++ and shared by all copies of the model;
#'     \item if they were calculated, the out-of-bag results: see \code{\link{YARF_update_with_oob_results}}.
#'   }
#'
#' @seealso \code{\link{predict.YARF}}, \code{\link{summary.YARF}}, \code{\link{YARFBAG}} and \code{\link{YARFCART}} for special cases, \code{\link{query_variable_counts}},
#'   \code{\link{cov_importance_test}}, \code{\link{illustrate_trees}}, \code{\link{YARF_export}}
#' @references Breiman, L. (2001). Random forests. Machine Learning 45(1), 5-32, \doi{10.1023/A:1010933404324}.
#'
#'   Chetverikov, D., Shaikh, A. and Wilhelm, D. (2026). Inconsistency of deep random forests. arXiv:2612.06569, \url{https://arxiv.org/abs/2612.06569}.
#'
#'   Breiman, L., Friedman, J. H., Olshen, R. A. and Stone, C. J. (1984). Classification and Regression Trees. Wadsworth,
#'   \doi{10.1201/9781315139470}.
#'
#'   Chen, C., Liaw, A. and Breiman, L. (2004). Using random forest to learn imbalanced data. Technical report 666, Department of Statistics,
#'   University of California, Berkeley.
#'
#'   Deng, H. and Runger, G. (2012). Feature selection via regularized trees. The 2012 International Joint Conference on Neural Networks,
#'   \doi{10.1109/IJCNN.2012.6252640}.
#'
#'   Deng, H. and Runger, G. (2013). Gene selection with guided regularized random forest. Pattern Recognition 46(12), 3483-3489,
#'   \doi{10.1016/j.patcog.2013.05.018}.
#'
#'   Geurts, P., Ernst, D. and Wehenkel, L. (2006). Extremely randomized trees. Machine Learning 63(1), 3-42, \doi{10.1007/s10994-006-6226-1}.
#'
#'   Goehry, B. (2020). Random forests for time-dependent processes. ESAIM: Probability and Statistics 24, 801-826, \doi{10.1051/ps/2020015}.
#'
#'   Goehry, B., Yan, H., Goude, Y., Massart, P. and Poggi, J.-M. (2023). Random forests for time series. REVSTAT-Statistical Journal 21(2), 283-302,
#'   \url{https://www.ine.pt/revstat/pdf/Randomforestsfortimeseries.pdf}.
#'
#'   Kapelner, A. and Bleich, J. (2015). Prediction with missing data via Bayesian additive regression trees. Canadian Journal of
#'   Statistics 43(2), 224-239, \doi{10.1002/cjs.11248}.
#'
#'   Lopes, M. E. (2019). Estimating the algorithmic variance of randomized ensembles via the bootstrap. The Annals of Statistics
#'   47(2), 1088-1112, \doi{10.1214/18-AOS1707}.
#'
#'   Oza, N. C. and Russell, S. (2001). Online bagging and boosting. Proceedings of the Eighth International Workshop on Artificial
#'   Intelligence and Statistics, PMLR R3, 229-236, \url{https://proceedings.mlr.press/r3/oza01a.html}.
#'
#'   Probst, P., Wright, M. N. and Boulesteix, A.-L. (2019). Hyperparameters and tuning strategies for random forest. WIREs Data Mining
#'   and Knowledge Discovery 9(3), e1301, \doi{10.1002/widm.1301}.
#'
#'   Quinlan, J. R. (1986). Induction of decision trees. Machine Learning 1(1), 81-106, \doi{10.1007/BF00116251}.
#'
#'   Shi, D., Shepherd, B. E. and Li, C. (2026). Wilcoxon random forests for robust distributional prediction. Preprint,
#'   \url{https://arxiv.org/abs/2609.31931}.
#'
#'   Twala, B. E. T. H., Jones, M. C. and Hand, D. J. (2008). Good methods for coping with missing data in decision trees. Pattern
#'   Recognition Letters 29(7), 950-956, \doi{10.1016/j.patrec.2008.01.010}.
#'
#'   Wager, S. and Athey, S. (2018). Estimation and inference of heterogeneous treatment effects using random forests. Journal of the
#'   American Statistical Association 113(523), 1228-1242, \doi{10.1080/01621459.2017.1319839}.
#'
#'   Wright, M. N. and Koenig, I. R. (2019). Splitting on categorical predictors in random forests. PeerJ 7, e6339, \doi{10.7717/peerj.6339}.
#'
#' @examples
#' # regression
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' fit
#' predict(fit, iris[1:5, 2:4])
#'
#' # the same with a formula, and with other features
#' fit = YARF(Sepal.Length ~ . - Species, data = iris, num_trees = 50, seed = 1, verbose = FALSE)
#' predict(fit, iris[1:5, ])
#' fit = YARF(log(Sepal.Length) ~ Species + I(Petal.Length * Petal.Width), data = iris,
#'   num_trees = 50, seed = 1, verbose = FALSE)
#' exp(predict(fit, iris[1:5, ]))
#'
#' # classification
#' fit = YARF(iris[, 1:4], iris$Species, num_trees = 50, seed = 1, verbose = FALSE)
#' fit$confusion_matrix
#'
#' # each tree gets half of the flowers, none of them twice
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, replace = FALSE, sample_fraction = 0.5, num_trees = 50,
#'   seed = 1, verbose = FALSE)
#' fit$rmse_oob
#'
#' # as many flowers of the rare kind as of the others
#' few = iris[c(1:50, 51:60, 101:150), ]
#' fit = YARF(few[, 1:4], few$Species, sample_sizes = "balanced", num_trees = 50, seed = 1,
#'   verbose = FALSE)
#' table(few$Species[fit$bootstrap_indices[[1]]])
#'
#' # extremely randomized trees, with the best of 3 random splits of each feature
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, split_rule = "extratrees", num_random_splits = 3,
#'   num_trees = 50, seed = 1, verbose = FALSE)
#' fit$rmse_oob
#'
#' # predictions that only rise with the width of the petal,
#' # and no split of the species below one of the sepal
#' fit = YARF(iris[, 2:5], iris$Sepal.Length, monotone = c(Petal.Width = 1),
#'   interaction_constraints = list(c("Sepal.Width", "Petal.Length", "Petal.Width"),
#'     c("Petal.Length", "Petal.Width", "Species")), num_trees = 50, seed = 1, verbose = FALSE)
#' fit$rmse_oob
#'
#' # few features: those that matter less in a usual forest must gain more
#' usual = YARF(mtcars[, -1], mtcars$mpg, num_trees = 50, seed = 1, verbose = FALSE)
#' importance = YARF_importance(usual, num_subsamples = 0)$table
#' relative = setNames(pmax(0, importance$importance) / max(importance$importance),
#'   importance[[1]])
#' fit = YARF(mtcars[, -1], mtcars$mpg, feature_penalty = 0.1 + 0.5 * (1 - relative),
#'   num_trees = 50, seed = 1, verbose = FALSE)
#' query_variable_counts(fit)
#'
#' # counts, by their Poisson deviance
#' fit = YARF(warpbreaks[, 2:3], warpbreaks$breaks, split_rule = "poisson", factors = "ordered",
#'   num_trees = 50, seed = 1, verbose = FALSE)
#' fit$rmse_oob
#'
#' # the measurements of a tree of the forest are in or out of bag together
#' fit = YARF(data.frame(age = Orange$age), Orange$circumference, clusters = Orange$Tree,
#'   num_trees = 50, seed = 1, verbose = FALSE)
#' fit$rmse_oob
#'
#' # a time series: blocks of 12 months, and an error that comes from trees without the 11 months
#' # before and after
#' months = data.frame(month = as.vector(cycle(nottem)), last_year = c(rep(NA, 12), head(nottem, -12)))
#' fit = YARF(months, as.vector(nottem), blocks = 12, times = as.vector(time(nottem)),
#'   num_trees = 200, seed = 1, verbose = FALSE)
#' fit$rmse_oob
#'
#' # missing values and factors
#' data(automobile)
#' sum(is.na(automobile))
#' fit = YARF(Xy = automobile, num_trees = 50, seed = 1, verbose = FALSE)
#' fit$pseudo_rsq_oob
#'
#' # as many trees as are needed, built in the background
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, fit_until_convergence = TRUE, tolerance = 0.01,
#'   verbose = FALSE)
#' Sys.sleep(1)
#' YARF_progress(fit)
#' YARF_stop(fit) # in case it is not converged yet
#'
#' # as many trees as are possible in half a second, and the same forest again
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 1e5, max_seconds = 0.5, seed = 1,
#'   verbose = FALSE)
#' again = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = fit$num_trees_completed, seed = 1,
#'   verbose = FALSE)
#' identical(fit$y_oob, again$y_oob)
#'
#' # absolute errors and medians. JavaScript needs no compiler
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 10, seed = 1, verbose = FALSE,
#'   cost_single_node_calc_script = js("
#'     function nodeCost(node) {
#'       const ys = node.node_ys(), m = median(ys);
#'       return ys.reduce((sum, y) => sum + Math.abs(y - m), 0);
#'     }"),
#'   node_assign_script = js("function assignYhatToNode(node) { return median(node.node_ys()); }"))
#' fit$mae_oob
#'
#' \dontrun{
#' # the same in C++, which is faster but needs a compiler
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 10, seed = 1, verbose = FALSE,
#'   cost_single_node_calc_script = "
#'     double nodeCost(Node& node) {
#'       VectorXd ys = node.node_ys();
#'       return (ys.array() - median(ys)).abs().sum();
#'     }",
#'   node_assign_script = "double assignYhatToNode(Node& node) { return median(node.node_ys()); }")
#'
#' # honest trees: outliers that no feature explains move the predictions of ordinary trees
#' set.seed(1)
#' noise = data.frame(matrix(runif(500 * 4), 500))
#' y = 2 * (runif(500) < 0.05) # its mean is 0.1 everywhere
#' honest = YARF(noise, y, honest = TRUE, mtry = "all", num_trees = 1000, seed = 1,
#'   verbose = FALSE)
#' ordinary = YARF(noise, y, mtry = "all", num_trees = 1000, seed = 1, verbose = FALSE)
#' places = data.frame(matrix(runif(1000 * 4), 1000))
#' # 0 would be right
#' c(honest = sd(predict(honest, places)), ordinary = sd(predict(ordinary, places)))
#' predict(honest, places[1:3, ], se = TRUE)
#' }
#' 
#' @author Adam Kapelner
#' @export
YARF = function(
		#data arguments
		X = NULL, y = NULL, Xy = NULL, Xother = NULL, data = NULL,
		allow_missingness_in_y = FALSE,
		#pick the trees		
		num_trees = NULL,
		max_seconds = NULL,
		#customizable bootstrap
		bootstrap_indices = NULL, #if you want to specify data indices for the trees
		n_max_per_tree = NULL,
		replace = !honest,
		sample_fraction = NULL,
		strata = NULL,
		sample_sizes = NULL,
		clusters = NULL,
		blocks = NULL, #for observations in the order of time: samples of blocks of so many that follow each other
		circular_blocks = FALSE,
		oob_gap = if (is.null(blocks)) 0 else blocks - 1,
		times = NULL,
		poisson_bootstrap = FALSE,
		other_indices = NULL, #other indices you pass to the tree which will NOT be included in the OOB
		honest = FALSE, #one half of the sample of a tree chooses the splits, the other one estimates the leaves
		mtry = NULL,
		nodesize = NULL,
		#all custom scripts/functions
		mtry_script = NULL,
		split_vals_script = NULL,
		make_node_to_leaf_script = NULL,
		cost_single_node_calc_script = NULL,		
		cost_both_children_calc_script = NULL,
		node_assign_script = NULL,
		after_node_birth_function_script = NULL,
		leaf_predict_script = NULL,
		output_names = NULL,
		split_candidates_script = NULL,
		split_direction_script = NULL,
		choose_split_script = NULL,
		split_priority_script = NULL,
		max_leaves = NULL,
		max_depth = NULL,
		min_leaf_size = NULL,
		factors = "dummies",
		split_rule = NULL,
		num_random_splits = NULL,
		monotone = NULL,
		interaction_constraints = NULL,
		feature_penalty = NULL,
		weights = NULL,
		class_weights = NULL,
		feature_weights = NULL,
		always_try = NULL,
		redraw_constant = FALSE,
		draws_by_node = poisson_bootstrap,
		stream_max_memory_cache = 2,
		prepare_tree_script = NULL,
		trees_per_round = NULL,
		convergence_script = NULL,
		missing_direction_script = NULL,
		aggregation_script = NULL,
		shared_scripts = NULL, 
		#everything that has to do with possible missing values (MIA stuff)
		use_missing_data = TRUE,
		replace_missing_data_with_x_j_bar = FALSE,
		no_missing_data_split_rule = "RANDOM",
		#other arguments
		serialize = FALSE,
		seed = NULL,
		wait = TRUE,
		calculate_oob_error = TRUE,
		fit_until_convergence = FALSE,
		oob_cost_calculation_script = NULL,
		tolerance = NULL,
		verbose = TRUE,
		debug_log = FALSE
	) fit_yarf("fit", given())

#' Set the number of cores
#'
#' Sets how many cores YARF uses for everything that can run in parallel, such as building models and predicting, until the end of the session. The results do not depend on it, except for models that
#' are stopped while they are built.
#'
#' When the package is attached, the number is set to all cores but one if the environment variable \code{NUMBER_OF_PROCESSORS} has their number, as on Windows. Otherwise it is 1.
#'
#' @param num_cores 	The number of cores to use
#' @return 			\code{NULL}, invisibly. The number is printed.
#'
#' @examples
#' set_YARF_num_cores(2)
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' set_YARF_num_cores(1)
#'
#' @author Adam Kapelner
#' @export
set_YARF_num_cores = function(num_cores){
	if (!is.numeric(num_cores) || length(num_cores) != 1 || is.na(num_cores) || num_cores < 1 || num_cores != floor(num_cores)){
		stop("'num_cores' must be a whole number, at least 1.")
	}
	
	assign("YARF_NUM_CORES", num_cores, YARF_globals)
	if (num_cores == 1){
		cat("YARF is now making use of one core. Are you sure?\n")
	} else {
		cat("YARF can now make use of", num_cores, "cores.\n")
	}
	
}

#' Make a model ready for save() and saveRDS()
#'
#' The trees are kept in C++, where R cannot save them. This function puts a copy of them into the model, so that \code{save()}, \code{saveRDS()} and \code{save.image()} write them too. With
#' \code{serialize = TRUE}, \code{\link{YARF}} does it itself. Without either, a model that is loaded in another session has no trees.
#'
#' @param yarf_mod 	The YARF model object, or one from \code{\link{YARF_boost_once}}. It is changed itself, so there is nothing to assign.
#' @return 			\code{NULL}, invisibly
#'
#' @seealso \code{\link{YARF_export}} writes a file that depends neither on R nor on this function.
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' YARF_serialize(fit)
#' file = tempfile(fileext = ".rds")
#' saveRDS(fit, file)
#' again = readRDS(file)
#' identical(predict(again, iris[1:5, 2:4]), predict(fit, iris[1:5, 2:4]))
#' unlink(file)
#'
#' @author Adam Kapelner
#' @export
YARF_serialize = function(yarf_mod){
	if (inherits(yarf_mod, "YARF_boosted_once")){
		return(invisible(lapply(yarf_mod$forests, YARF_serialize)))
	}
	cat("serializing so that the YARF model could potentially be saved and transported to future R sessions...")
	yarf_mod$forest$bytes = cpp_export_model(forest_pointer(yarf_mod), corrections_of(yarf_mod), character())
	cat("done\n")
}

