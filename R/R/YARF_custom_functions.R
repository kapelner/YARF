#' Custom functions in C++
#'
#' Many steps of the forest algorithm can be replaced by your own C++ functions: which variables and split values are tried,
#' the cost of a node, its prediction, the aggregation of the trees and more. You give the code of the function and YARF
#' compiles it with \code{\link[Rcpp]{sourceCpp}}, so that it runs at the speed of the built-in steps, on all cores. This
#' needs a C++ compiler (or JavaScript, see below): Rtools on Windows, the Xcode command line tools on macOS, \code{r-base-dev} or similar on Linux.
#'
#' @section Code or a file:
#' Every argument that ends in \code{_script}, and \code{shared_scripts}, takes either the code itself or the path to a text file
#' with the code, e.g. \code{cost_single_node_calc_script = "my_custom_cost.cpp"}. A single line that ends in \code{.cpp},
#' \code{.cc}, \code{.cxx}, \code{.h} or \code{.hpp} is taken as a path. The model keeps the code that it read, so it does not need the
#' file any more. One file can hold several of the functions; give its path to each of the arguments.
#'
#' @section The functions:
#' \tabular{ll}{
#'   \strong{argument} \tab \strong{function} \cr
#'   \code{prepare_tree_script} \tab \code{void prepareTree(Tree& tree, Forest& yarf)} \cr
#'   \code{mtry_script} \tab \code{std::vector<int> tryVars(Node& node)} \cr
#'   \code{split_vals_script} \tab \code{std::vector<double> tryVals(Node& node, int j)} \cr
#'   \code{split_candidates_script} \tab \code{std::vector<CustomSplit> trySplits(Node& node)} \cr
#'   \code{split_direction_script} \tab \code{bool goesRight(const VectorXd& x, const CustomSplit& split)} \cr
#'   \code{missing_direction_script} \tab \code{int missingDirection(Node& node, int j, double split_value)} \cr
#'   \code{make_node_to_leaf_script} \tab \code{bool makeNodeIntoLeaf(Node& node)} \cr
#'   \code{cost_single_node_calc_script} \tab \code{double nodeCost(Node& node)} \cr
#'   \code{cost_both_children_calc_script} \tab \code{double totalChildrenCost(Node& leftNode, Node& rightNode)} \cr
#'   \code{choose_split_script} \tab \code{int chooseSplit(Node& node, const Candidates& candidates)} \cr
#'   \code{split_priority_script} \tab \code{double splitPriority(Node& node, const Candidate& split)} \cr
#'   \code{after_node_birth_function_script} \tab \code{void nodeAfterNodeBirth(Node& node)} \cr
#'   \code{node_assign_script} \tab \code{R assignYhatToNode(Node& node)} \cr
#'   \code{leaf_predict_script} \tab \code{R predictAtLeaf(const Node& leaf, const VectorXd& x)} \cr
#'   \code{aggregation_script} \tab \code{R aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf)} \cr
#'   \tab or \code{R aggregateYhatsIntoOneYhat(MatrixXd& y_hats, const Query& query, Forest& yarf)} \cr
#'   \code{oob_cost_calculation_script} \tab \code{double oobCost(double y_hat, double y)} \cr
#'   \tab or \code{double oobCost(const VectorXd& y_hat, double y)} \cr
#'   \tab or \code{double oobCost(const VectorXd& y_hat, int row, const TrainingData& data)} \cr
#'   \code{convergence_script} \tab \code{bool hasConverged(const VectorXd& oob_costs, Forest& yarf)} \cr
#'   \code{prune_if_script} \tab \code{bool pruneIf(Node& node)} \cr
#'   \code{prox_single_node_calc_script} \tab \code{double proxNodeCost(Node& node)} \cr
#'   \code{print_at_split_node_script} \tab \code{std::string printAtSplitNode(Node& node)} \cr
#'   \code{print_at_leaf_script} \tab \code{std::string printAtLeaf(Node& node)} \cr
#'   \code{predict_if_script} \tab \code{bool predictIf(Node& leaf)}
#' }
#' \code{R} is \code{double}, \code{std::vector<double>} or \code{VectorXd}. Functions that return a vector may also return an Eigen vector.
#' 
#' Most are arguments of \code{\link{YARF}} and \code{\link{YARFBAG}}, and all of these that make sense for a single tree also of 
#' \code{\link{YARFCART}}. The others belong to the functions that
#' use them: \code{prune_if_script} to
#' \code{\link{prune_YARF_model}}, \code{predict_if_script} to \code{\link{predict_if}}, \code{prox_single_node_calc_script} to \code{\link{proximity_info}} and the two
#' \code{print_at_} scripts to \code{\link{illustrate_trees}}. \code{\link{YARF_update_with_oob_results}} takes an
#' \code{oob_cost_calculation_script} too, and \code{\link{YARF_set_aggregation_method}} an \code{aggregation_script}.
#'
#' The code in \code{shared_scripts} can be used by all of them.
#'
#' @section What a node offers:
#' \tabular{ll}{
#'   \code{node.node_ys()} \tab the responses in the node, an \code{Eigen::VectorXd} (a class is 1, 2, ...) \cr
#'   \code{node.weights()} \tab the weights of the observations, times the \code{class_weights} if there are any, in the same order; 1 if there are none \cr
#'   \code{node.node_Xs_by_feature(j)} \tab feature \code{j} (counted from 0) in the node, a \code{VectorXd}; missing values are NaN \cr
#'   \code{node.node_Xs()}, \code{node.node_X_others()} \tab \code{X} and \code{Xother} in the node, an \code{Eigen::MatrixXd} with a row per observation \cr
#'   \code{node.uniqueXvals(j)} \tab the sorted distinct values of feature \code{j} in the node \cr
#'   \code{node.y_mean()}, \code{node.y_quantile(p)} \tab the mean and the percentile \code{p} (in (0, 100]) of the responses, without weights \cr
#'   \code{node.nodeSize()}, \code{node.indices()} \tab the number of observations, and their rows (from 0) \cr
#'   \code{node.otherSize()}, \code{node.other_node_indices()} \tab the same for the \code{other_indices} of the tree that belong in this node; there may be none \cr
#'   \code{node.other_ys()}, \code{node.other_Xs()}, \code{node.other_X_others()} \tab their responses, \code{X} and \code{Xother} \cr
#'   \code{node.cost()}, \code{node.parentCost()} \tab the costs of the node and of its parent \cr
#'   \code{node.y_pred} \tab the prediction, which a cost function may set already \cr
#'   \code{node.y_preds} \tab all numbers that \code{assignYhatToNode()} returned for the leaf; \code{node.y_pred} is the first \cr
#'   \code{node.depth}, \code{node.is_leaf}, \code{node.stringLocation()} \tab the place in the tree; the root has depth 1 and location \code{"P"} \cr
#'   \code{node.parent}, \code{node.left}, \code{node.right} \tab pointers to other nodes, \code{nullptr} if there is none \cr
#'   \code{node.split_attribute}, \code{node.split_value} \tab the rule of a split node: at most this value goes left \cr
#'   \code{node.split_on_missing}, \code{node.send_missing_data_right} \tab is the rule whether the value is missing; do missing values go right \cr
#'   \code{node.left_levels} \tab with \code{factors = "ordered"}, the levels that go left in a split of a factor: \code{node.left_levels.levels()}, numbers from 1; \code{node.left_levels} is a list of them in JavaScript. There is no \code{split_value} then \cr
#'   \code{node.custom_split} \tab a pointer to the split of your own that the node has instead (\code{split_attribute} is -1 then), otherwise \code{nullptr} \cr
#'   \code{node.other_info["name"]} \tab a \code{std::vector<double>} of your own, kept with the node; \code{leaf.other_info.at("name")} where the node is \code{const} \cr
#'   \code{node.data()} \tab all training data: \code{n}, \code{p}, \code{X}, \code{y}, \code{Xother}, \code{weights} (may be empty), \code{feature_names}, \code{other_data_names}, 
#'     and for each column of the original \code{X} its columns in the matrix (\code{feature_groups}) and its name (\code{feature_group_names}) \cr
#'   \code{node.tree->tree_num}, \code{node.tree->num_leaves} \tab the number of the tree (from 0), and its leaves so far, with the nodes that are not split yet \cr
#'   \code{node.tree->other_indices} \tab the \code{other_indices} of this tree (from 0); with \code{honest = TRUE}, the observations that estimate its leaves \cr
#'   \code{node.tree->splits_on(j)} \tab does the tree of this node split on feature \code{j} (from 0) anywhere? While the tree grows, the splits so far count \cr
#'   \code{node.rng()} \tab the random numbers of the tree: \code{rand()}, \code{rand_int(bound)} and \code{shuffle(vector)}
#' }
#' The functions \code{percentile(vector, p)}, \code{median(vector)} and \code{is_missing(x)} are available too, and all of the C++
#' standard library and Eigen after an \code{#include}. The first two need a vector without missing values: leave out the NaN of \code{node.node_Xs_by_feature(j)} first. All of this is in the file
#' \code{system.file("include", "YARF.h", package = "YARF")}.
#'
#' @section Honest trees:
#' With \code{honest = TRUE} (see \code{\link{YARF}}), all custom functions work, and none needs to be written anew. Which observations \code{node.node_ys()} and \code{node.other_ys()} are, with all their relatives (\code{node.indices()}, \code{node.nodeSize()},
#' \code{node.weights()}, \code{node.other_Xs()}, ...), depends on when the function is called:
#' \tabular{lll}{
#'   \tab \code{node.node_ys()} \tab \code{node.other_ys()} \cr
#'   \emph{while the tree grows}: functions for splits, costs, features, stopping, missing values, priorities and new nodes \tab the half that chooses the splits \tab the half that estimates the leaves \cr
#'   \emph{when it is grown}: \code{assignYhatToNode()}, \code{predictAtLeaf()}, \code{pruneIf()}, the functions of \code{\link{predict_if}}, for proximities and for drawings \tab the half that estimates \tab the same half \cr
#' }
#' \code{query.weights()} and \code{query.other_weights()} are both those of the estimating half. So a function for leaves that was written for ordinary trees becomes honest, and one that was written for \code{other_indices} stays it.
#'
#' For this, \code{assignYhatToNode()} is only called when the tree is grown and its leaves without estimating observations are removed. Right before, \code{nodeCost()} is called again for every node that is left, with the estimating half as both, so a \code{node.y_pred} that it sets
#' is honest too. A cost function that throws an error for few observations should know that a node can have a single one. While the tree grows, a function that looks at \code{node.other_ys()} can make the tree dishonest:
#' the features of these observations may help to choose splits, but not their responses. The same is true for what your functions keep in \code{node.other_info} for the leaves, and for a \code{prepareTree()} that takes responses from the trees before, as in boosting.
#' \code{prepareTree()} finds the halves in \code{tree.bootstrap_indices} (choosing) and \code{tree.other_indices} (estimating), and may change them, but they must have nothing in common.
#'
#' @section Choosing splits:
#' \code{candidates[k]} for \code{k} = 0, ..., \code{candidates.size() - 1} is a \code{Candidate}: \code{feature} (from 0), \code{value}, \code{on_missing} (is the rule whether the
#' value is missing), \code{missing_right}, \code{custom} (a pointer to a \code{CustomSplit}, \code{nullptr} for the usual ones; then \code{feature} is -1), \code{cost}, \code{left_cost}, \code{right_cost},
#' \code{num_left} and \code{num_right}. Splits that do not lower the cost are among them. \code{candidates.left_indices(k)} and \code{candidates.right_indices(k)} are the rows on each side, made when asked for, and
#' \code{candidates.left_other_indices(k)} and \code{candidates.right_other_indices(k)} those of the \code{other_indices}. The function is not called for a node without candidates.
#'
#' A \code{CustomSplit} has \code{features} (a \code{std::vector<int>} from 0, for counts and drawings) and \code{values} (a \code{std::vector<double>} with whatever 
#' \code{goesRight()} needs). \code{goesRight()} gets the observation in the columns of \code{model_matrix_training_data}, where a factor is one column of 0 and 1 for each level, and decides about missing values too.
#' With \code{const Eigen::Ref<const VectorXd>& x} instead of \code{const VectorXd& x}, the numbers are not copied.
#'
#' @section Predictions with several numbers:
#' If \code{assignYhatToNode()} or \code{predictAtLeaf()} returns several numbers, such as class probabilities, a curve or several outcomes, there must be the same number of them for all leaves.
#' Then \code{predict()} gives a matrix with a column for each, for classification too, \code{y_oob} is a matrix, and \code{\link{YARF_predict_all_trees}} gives an array of observations x trees x numbers.
#' \code{output_names} names them. By default, the forest predicts the mean of each number. An aggregation may return another number of values.
#' There is no default out-of-bag cost: \code{y_oob_costs} is \code{NA} without an \code{oobCost()} that takes a vector. With \code{row} and \code{data}, it can read further outcomes from \code{data.Xother}.
#' \code{\link{cov_importance_test}} and \code{\link{YARFROC}} need one prediction for each observation.
#'
#' @section Aggregation with the observation:
#' With a \code{Query}, \code{y_hats} has a row for each tree that is used and a column for each number.
#' \tabular{ll}{
#'   \code{query.x} \tab the observation in the columns of \code{model_matrix_training_data} \cr
#'   \code{query.row} \tab its row in the training data (from 0) for an out-of-bag prediction, -1 for new data \cr
#'   \code{query.trees}, \code{query.leaves} \tab the trees (from 0) and the leaves (\code{const Node*}) that belong to the rows of \code{y_hats} \cr
#'   \code{query.n} \tab the number of training observations \cr
#'   \code{query.weights()} \tab the weight of each training observation for this prediction: the mean over the trees of its share of the leaf. The weights of the observations 
#'     (argument \code{weights}) are not in it. \cr
#'   \code{query.other_weights()} \tab the same with the \code{other_indices} in the leaves; the mean is over the leaves that have some, and all are 0 if none has
#' }
#' \code{yarf.data} is the training data as in \code{node.data()}, and \code{yarf.trees[t]} a pointer to tree \code{t}; use it only if \code{yarf.trees[t]->completed}.
#'
#' @section Trees that depend on earlier ones:
#' \code{prepareTree()} is called for each tree before it is built. The trees are built in rounds of \code{trees_per_round}: when all trees of a round are completed, those of the next one are prepared, one after the other. So the
#' result does not depend on the number of cores. It may set, for this tree only,
#' \tabular{ll}{
#'   \code{tree.y} \tab the responses, a \code{std::vector<double>} with a number for every row of the training data \cr
#'   \code{tree.is_a_regression} \tab whether they are numbers and not classes 1, 2, ... \cr
#'   \code{tree.weights} \tab the weights of all rows, instead of the argument \code{weights}. If the model has \code{class_weights}, they are multiplied by them after your function \cr
#'   \code{tree.bootstrap_indices}, \code{tree.other_indices} \tab the observations (from 0). Rows in neither are out of bag.
#' }
#' \code{yarf.fitted(t)} (or \code{yarf.fitted(t, k)} for the k-th of several numbers, from 0) gives the predictions of a completed tree \code{t} for all training observations. The out-of-bag costs and 
#' errors compare with the responses of the training data, not with \code{tree.y}.
#'
#' @section Rules:
#' The functions run on several threads at the same time. They must not call R, so no \code{Rcpp::} types, \code{Rprintf()} or
#' \code{R::runif()}, and must not change global variables. To report a problem, \code{throw std::runtime_error("message")}: the model
#' stops with that message. An index that is out of bounds can crash R, as always in C++.
#'
#' The same function gives the same numbers on every computer, whatever flags your compiler is set to: YARF turns off fused multiply-adds and the vectorization of Eigen for it. Only functions
#' of the system's library, such as \code{std::log()}, \code{std::exp()} and \code{std::pow()}, and \code{Math.log()} etc. in JavaScript, may differ in the last digit between systems.
#'
#' The first use of a function takes some seconds to compile, with a message. The compiled function is kept under a hash of its code, so the same code is
#' not compiled again, in this session or a later one, until YARF, R or the settings of the compiler change. A file that the code includes is not part of the hash:
#' change the code too, say a comment, if that file changes. The directory is \code{tools::R_user_dir("YARF", "cache")}, or \code{options(YARF.cache.dir = "a/directory")}.
#' Functions that were not used for half a year are deleted from it, and you can delete all of it at any time.
#'
#' @section JavaScript:
#' With \code{\link{js}}, a function can be written in JavaScript instead: \code{node_assign_script = js("function assignYhatToNode(node) { return node.y_mean(); }")}. It needs no
#' compiler, but is slower: most of all for costs of nodes, which are needed for every candidate split. A model can have functions in both languages; \code{shared_scripts} is
#' only for those in its own. All functions, arguments and members above have the same names, with these differences:
#' \itemize{
#'   \item Vectors are arrays (\code{Float64Array} or \code{Int32Array}) with a \code{length}, and matrices are arrays of rows: \code{node.node_Xs()[i][j]}. They are copies. A missing number is \code{NaN}.
#'   \item \code{data.X}, \code{data.y} and \code{data.Xother} copy everything. For one number use \code{data.X_at(i, j)}, \code{data.y_at(i)} and \code{data.Xother_at(i, j)}.
#'   \item \code{candidates.get(k)} instead of \code{candidates[k]}, and \code{node.get_other_info("name")} and \code{node.set_other_info("name", values)} instead of \code{node.other_info["name"]}.
#'   \item \code{trySplits()} returns an array of objects such as \code{\{features: [0, 1], values: [0.5]\}}.
#'   \item \code{aggregateYhatsIntoOneYhat()} gets the query if it has three parameters, and \code{oobCost()} the row and the data if it has three. With two, \code{y_hat} of \code{oobCost()} is a number unless
#'     predictions have several.
#'   \item \code{Math.random()} is \code{node.rng().rand()}. Both work only while the tree is built, and only then can \code{node.y_pred} and the tree be changed.
#'   \item Nodes, trees etc. can be used only during the call that they were given to. Do not keep numbers in global variables: every thread has its own.
#' }
#'
#' @seealso \code{\link{js}}, and the vignette \code{vignette("YARF", package = "YARF")} for an example of every function in C++ and JavaScript, and
#'   \code{vignette("custom-functions", package = "YARF")} for a comparison of each with the default
#' @references Athey, S., Tibshirani, J. and Wager, S. (2019). Generalized random forests. The Annals of Statistics 47(2), 1148-1178,
#'   \doi{10.1214/18-AOS1709}. (Forest weights, as \code{query.weights()} and \code{query.other_weights()}.)
#'
#'   Friedman, J. H. (2001). Greedy function approximation: a gradient boosting machine. The Annals of Statistics 29(5), 1189-1232,
#'   \doi{10.1214/aos/1013203451}. (The example of boosting.)
#'
#'   Meinshausen, N. (2006). Quantile regression forests. Journal of Machine Learning Research 7(35), 983-999,
#'   \url{https://www.jmlr.org/papers/v7/meinshausen06a.html}. (The example of quantiles.)
#'
#'   Wager, S. and Athey, S. (2018). Estimation and inference of heterogeneous treatment effects using random forests. Journal of the
#'   American Statistical Association 113(523), 1228-1242, \doi{10.1080/01621459.2017.1319839}. (Honest trees, with \code{other_indices}.)
#'
#' @name YARF_custom_functions
#' @examples
#' # JavaScript needs no compiler: the 10\%, 50\% and 90\% quantiles, from the weights of the training
#' # observations for each prediction
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, nodesize = 20, seed = 1,
#'   verbose = FALSE)
#' YARF_set_aggregation_method(fit, js("
#'   function aggregateYhatsIntoOneYhat(y_hats, query, yarf) {
#'     const w = query.weights(), y = yarf.data.y;
#'     const order = Array.from(y.keys()).sort((i, j) => y[i] - y[j]);
#'     return [0.1, 0.5, 0.9].map(p => {
#'       let sum = 0;
#'       for (const i of order) {
#'         sum += w[i];
#'         if (sum >= p - 1e-9) return y[i];
#'       }
#'       return y[order[order.length - 1]];
#'     });
#'   }"))
#' predict(fit, iris[c(1, 51, 101), 2:4])
#'
#' \dontrun{
#' # all of the following is in C++, which needs a compiler
#' X = iris[, 2:4]
#' y = iris$Sepal.Length
#'
#' # the sum of absolute errors as the cost, and medians as predictions
#' cost = "
#' double nodeCost(Node& node) {
#'   VectorXd ys = node.node_ys();
#'   node.y_pred = median(ys);
#'   return (ys.array() - node.y_pred).abs().sum();
#' }"
#' assign = "double assignYhatToNode(Node& node) { return node.y_pred; }"
#' YARF(X, y, cost_single_node_calc_script = cost, node_assign_script = assign)
#'
#' # the same from a text file
#' file = tempfile(fileext = ".cpp")
#' writeLines(cost, file)
#' YARF(X, y, cost_single_node_calc_script = file, node_assign_script = assign)
#'
#' # gradient boosting for regression: each tree is fitted to the residuals of those before it
#' YARF(X, y, num_trees = 100, max_leaves = 8,
#'   bootstrap_indices = rep(list(1 : nrow(X)), 100),
#'   prepare_tree_script = "
#'     void prepareTree(Tree& tree, Forest& yarf) {
#'       VectorXd r = yarf.data.y;
#'       for (int t = 0; t < tree.tree_num; t++) r -= 0.1 * yarf.fitted(t);
#'       tree.y.assign(r.data(), r.data() + r.size());
#'     }",
#'   aggregation_script = "
#'     double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) {
#'       return 0.1 * y_hats.sum();
#'     }")
#' }
NULL

#' Custom functions in JavaScript
#'
#' Marks the code of a custom function as JavaScript instead of C++. It needs no compiler, and can only reach what YARF gives it, so not your
#' files. But it is slower: hardly for a function that is called once for each node, as \code{node_assign_script}, and about 20 times for one
#' that does the work of every candidate split, as \code{cost_single_node_calc_script}. See \code{\link{YARF_custom_functions}}.
#'
#' @param code 		JavaScript, or the path of a file with it that ends in \code{.js} or \code{.mjs}
#' @return 			The code with a first line that says that it is JavaScript, for any argument that ends in \code{_script}, or \code{shared_scripts}
#' @seealso \code{\link{YARF_custom_functions}}
#' @references The engine is QuickJS-ng, \url{https://github.com/quickjs-ng/quickjs}.
#' @examples
#' medians = js("function assignYhatToNode(node) { return median(node.node_ys()); }")
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 20, node_assign_script = medians, seed = 1,
#'   verbose = FALSE)
#' fit$mae_oob
#'
#' # from a file
#' file = tempfile(fileext = ".js")
#' writeLines("function assignYhatToNode(node) { return median(node.node_ys()); }", file)
#' identical(js(file), js(paste(readLines(file), collapse = "\n")))
#' unlink(file)
#' @author Adam Kapelner
#' @export
js = function(code){
	assertString(code)
	if (!grepl("[\r\n{;]", code) && grepl("\\.m?js\\s*$", code, ignore.case = TRUE)){
		path = trimws(code)
		if (!file.exists(path)){
			stop("there is no file \"", path, "\" (the working directory is \"", getwd(), "\")", call. = FALSE)
		}
		code = paste(readLines(path, warn = FALSE), collapse = "\n")
	}
	mark = "// language: JavaScript" #as in src/yarf_javascript.cpp
	if (startsWith(code, mark)) code else paste0(mark, "\n", code)
}

##private: for each custom function the argument that gives it, its name, and the code that connects it to the engine
##(see src/yarf_custom_functions.h)
custom_function_specs = function() cpp_custom_function_specs()

##private: the code of a script argument, which is either the code itself or the path of a file with it. NULL stays NULL.
##`fun` is the function that must be in there.
read_custom_function = function(script, arg, fun = NULL){
	if (is.null(script)){
		return(NULL)
	}
	if (!is.character(script) || length(script) != 1 || is.na(script)){
		stop("'", arg, "' must be one character string: C++ code, the path to a file with it, or js(...)", call. = FALSE)
	}
	if (!grepl("[\r\n{;]", script) && grepl("\\.(cpp|cc|cxx|h|hpp)\\s*$", script, ignore.case = TRUE)){
		path = trimws(script)
		if (!file.exists(path)){
			stop("'", arg, "': there is no file \"", path, "\" (the working directory is \"", getwd(), "\")", call. = FALSE)
		}
		lines = readLines(path, warn = FALSE)
		#files that are included with quotes are looked for next to this one
		quoted = regmatches(lines, regexec('^\\s*#\\s*include\\s*"([^"]+)"', lines))
		for (i in which(lengths(quoted) == 2)){
			neighbor = file.path(dirname(path), quoted[[i]][2])
			if (file.exists(neighbor)){
				lines[i] = paste0('#include "', normalizePath(neighbor, winslash = "/"), '"')
			}
		}
		script = paste(lines, collapse = "\n")
	}
	script = gsub("\r\n?", "\n", script)
	tryCatch(
		cpp_check_script(script, arg, fun),
		error = function(e) stop(conditionMessage(e), ": see ?YARF_custom_functions", call. = FALSE)
	)
	script
}

##private: like read_custom_function() for a named list with the names of custom_function_specs
read_custom_functions = function(scripts){
	specs = custom_function_specs()
	for (hook in names(scripts)){
		spec = specs[[hook]]
		scripts[hook] = list(read_custom_function(scripts[[hook]], spec$arg, spec$fun))
	}
	scripts
}

##private: what compiled custom functions depend on besides their code and YARF.h
custom_functions_depends = function(){
	settings = c(file.path(paste0(R.home("etc"), .Platform$r_arch), "Makeconf"), Sys.getenv("R_MAKEVARS_USER"), Sys.glob("~/.R/Makevars*"))
	settings = settings[file.exists(settings)]
	c(R.version.string, R.version$platform, as.character(packageVersion("Rcpp")), as.character(packageVersion("RcppEigen")),
		vapply(settings, function(file) paste(readLines(file, warn = FALSE), collapse = "\n"), character(1), USE.NAMES = FALSE),
		Sys.getenv(c("PKG_CPPFLAGS", "PKG_CXXFLAGS", "PKG_LIBS"), names = FALSE))
}

##private: the command that compiles custom functions: another R with sourceCpp(), which knows R's compiler, its flags and the attributes of
#Rcpp in the code, as // [[Rcpp::depends(BH)]]. It gets the paths of the source and of the compiled file.
custom_functions_compiler = function(){
	job = file.path(tempdir(), "yarf-compile.R")
	writeLines(c(
		paste0(".libPaths(", paste(deparse(.libPaths()), collapse = ""), ")"),
		"options(rcpp.warnNoExports = FALSE)",
		"paths = commandArgs(TRUE)",
		"code = c(\"// [[Rcpp::depends(YARF, RcppEigen)]]\", \"// [[Rcpp::plugins(cpp17)]]\", readLines(paths[1], warn = FALSE))",
		"writeLines(code, paths[1])",
		"dir = file.path(dirname(paths[1]), \"sourceCpp\")",
		"dir.create(dir)",
		"Rcpp::sourceCpp(paths[1], env = new.env(), cacheDir = dir, embeddedR = FALSE)",
		"built = list.files(dir, pattern = paste0(\"\\\\\", .Platform$dynlib.ext, \"$\"), recursive = TRUE, full.names = TRUE)",
		"stopifnot(length(built) == 1, file.copy(built, paths[2]))"
	), job)
	paste(shQuote(file.path(R.home("bin"), "Rscript")), "--vanilla", shQuote(job))
}

##private: can a line be written again and again?
can_spin = function() getOption("YARF.spinner", isatty(stderr()) || (interactive() && .Platform$GUI == "RStudio"))

##private: compiles custom functions, a named list of code, to a pointer to all of them, or NULL if there are none. The engine keeps what it has compiled, in memory and
#in a file, under a hash of the code: see src/yarf_toolchain.h.
compile_custom_functions = function(scripts, shared_scripts = NULL){
	scripts = Filter(Negate(is.null), scripts)
	if (length(scripts) == 0){
		return(NULL)
	}
	tryCatch(
		cpp_compile_custom_functions(names(scripts), as.character(scripts), if (is.null(shared_scripts)) "" else shared_scripts,
			compiler = custom_functions_compiler(), depends = custom_functions_depends(), header_dir = system.file("include", package = "YARF"),
			cache_dir = path.expand(getOption("YARF.cache.dir", tools::R_user_dir("YARF", "cache"))), temp_dir = tempdir(),
			show = function(text) message(text, appendLF = FALSE), animate = can_spin()),
		error = function(e){
			hint = if (grepl("could not be compiled", conditionMessage(e), fixed = TRUE)) ".\nIf there is no compiler, see ?YARF_custom_functions."
			stop(conditionMessage(e), hint, call. = FALSE)
		}
	)
}

##private: sets (or with NULL, removes) custom functions of a model that exists. `scripts` is named as custom_function_specs.
set_custom_functions = function(yarf_mod, scripts){
	forest = yarf_mod$forest
	pointer = forest_pointer(yarf_mod)
	scripts = read_custom_functions(scripts)
	compiled = compile_custom_functions(scripts, yarf_mod$shared_scripts)
	cpp_forest_set_hooks(pointer, as.character(names(scripts)), compiled)
	for (hook in names(scripts)){
		forest$scripts[hook] = list(scripts[[hook]])
	}
	invisible(yarf_mod)
}

##private: makes the forest of a model in memory, without trees
new_forest_pointer = function(yarf_mod){
	settings = yarf_mod$forest$settings
	Xother = if (is.null(yarf_mod$Xother)) matrix(0, yarf_mod$n, 0) else data.matrix(yarf_mod$Xother)
	X = yarf_mod$model_matrix_training_data
	#not if it is one already: R then makes a wrapper that is copied as soon as C++ looks at the numbers
	if (!is.double(X)){
		storage.mode(X) = "double"
	}
	if (!is.double(Xother)){
		storage.mode(Xother) = "double"
	}
	training = training_columns(yarf_mod)
	pointer = cpp_forest_new(
		X = X, y = as.numeric(yarf_mod$y), Xother = Xother,
		feature_names = as.character(yarf_mod$training_data_features), other_data_names = as.character(colnames(Xother)),
		feature_columns = cpp_feature_columns(training), feature_group_names = vapply(training, `[[`, character(1), "name"),
		bootstrap_indices = if (samples_are_drawn(yarf_mod)) list() else yarf_mod$bootstrap_indices[1 : yarf_mod$num_trees],
		other_indices = if (is.null(yarf_mod$other_indices)) list() else yarf_mod$other_indices[1 : yarf_mod$num_trees],
		tree_seeds = settings$tree_seeds, seed = settings$seed,
		is_a_regression = yarf_mod$pred_type == "regression", mtry = settings$mtry, nodesize = settings$nodesize,
		stop_at_convergence = yarf_mod$fit_until_convergence, tolerance = yarf_mod$tolerance,
		missing_by_quantile = yarf_mod$no_missing_data_split_rule == "CONDITIONAL_ON_QUANTILE",
		max_leaves = if (is.null(yarf_mod$max_leaves)) 0L else yarf_mod$max_leaves,
		trees_per_round = if (is.null(yarf_mod$trees_per_round)) 1L else yarf_mod$trees_per_round,
		weights = as.numeric(yarf_mod$weights),
		sample_size = if (samples_are_drawn(yarf_mod)) settings$sample_size else 0L,
		sampling = sampling_of(yarf_mod),
		max_seconds = if (is.null(yarf_mod$max_seconds)) 0 else yarf_mod$max_seconds,
		trim_alpha = or_zero(settings$trim_alpha), shrink_lambda = or_zero(settings$shrink_lambda),
		max_depth = if (is.null(yarf_mod$max_depth)) 0L else yarf_mod$max_depth,
		min_leaf_size = if (is.null(yarf_mod$min_leaf_size)) 1L else yarf_mod$min_leaf_size,
		class_weights = as.numeric(settings$class_weights), feature_weights = as.numeric(settings$feature_weights), always_try = as.integer(settings$always_try),
		splitting = splitting_of(yarf_mod),
		feature_levels = if (any(vapply(training, function(column) isTRUE(column$grouped), logical(1))))
			lapply(training[cpp_feature_columns(training)], function(column) if (isTRUE(column$grouped)) column$levels else character()) else list()
	)
	scripts = Filter(Negate(is.null), yarf_mod$forest$scripts)
	cpp_forest_set_hooks(pointer, as.character(names(scripts)), compile_custom_functions(scripts, yarf_mod$shared_scripts))
	pointer
}

##private: the forest of a model. If the model comes from a file, its forest is put into memory again.
forest_pointer = function(yarf_mod){
	forest = yarf_mod$forest
	if (!is.environment(forest)){
		stop("This model was built by YARF 1.x, whose Java objects cannot be read any more. Please build it again.", call. = FALSE)
	}
	if (cpp_forest_is_dead(forest$pointer)){
		if (is.null(forest$bytes)){
			stop("This YARF object was loaded from an R image but was not serialized.\n  Please build YARF using the option \"serialize = TRUE\" next time.\n")
		}
		pointer = new_forest_pointer(yarf_mod)
		cpp_forest_deserialize(pointer, forest$bytes)
		forest$pointer = pointer
	}
	forest$pointer
}
