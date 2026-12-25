#' Custom functions in C++
#'
#' Many steps of the forest algorithm can be replaced by your own C++ functions: which variables and split values are tried,
#' the cost of a node, its prediction, the aggregation of the trees and more. You give the code of the function and YARF
#' compiles it with \code{\link[Rcpp]{sourceCpp}}, so that it runs at the speed of the built-in steps, on all cores. This
#' needs a C++ compiler: Rtools on Windows, the Xcode command line tools on macOS, \code{r-base-dev} or similar on Linux.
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
#'   \code{node.weights()} \tab the weights of the observations, in the same order; 1 if there are none \cr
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
#'   \code{node.custom_split} \tab a pointer to the split of your own that the node has instead (\code{split_attribute} is -1 then), otherwise \code{nullptr} \cr
#'   \code{node.other_info["name"]} \tab a \code{std::vector<double>} of your own, kept with the node; \code{leaf.other_info.at("name")} where the node is \code{const} \cr
#'   \code{node.data()} \tab all training data: \code{n}, \code{p}, \code{X}, \code{y}, \code{Xother}, \code{weights} (may be empty), \code{feature_names}, \code{other_data_names}, 
#'     and for each column of the original \code{X} its columns in the matrix (\code{feature_groups}) and its name (\code{feature_group_names}) \cr
#'   \code{node.tree->tree_num}, \code{node.tree->num_leaves} \tab the number of the tree (from 0), and its leaves so far, with the nodes that are not split yet \cr
#'   \code{node.tree->other_indices} \tab the \code{other_indices} of this tree (from 0) \cr
#'   \code{node.tree->splits_on(j)} \tab does the tree of this node split on feature \code{j} (from 0) anywhere \cr
#'   \code{node.rng()} \tab the random numbers of the tree: \code{rand()}, \code{rand_int(bound)} and \code{shuffle(vector)}
#' }
#' The functions \code{percentile(vector, p)}, \code{median(vector)} and \code{is_missing(x)} are available too, and all of the C++
#' standard library and Eigen after an \code{#include}. All of this is in the file
#' \code{system.file("include", "YARF.h", package = "YARF")}.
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
#'   \code{tree.weights} \tab the weights of all rows, instead of the argument \code{weights} \cr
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
#' The first use of a function takes some seconds to compile; after that it is remembered for the R session. To remember compiled
#' functions between sessions, set \code{options(rcpp.cache.dir = "a/directory")}.
#'
#' Up to version 1.2 these functions were written in JavaScript. Most need only new types: \code{var ys = node.node_ys()} becomes
#' \code{VectorXd ys = node.node_ys()} and \code{ys.length} becomes \code{ys.size()}.
#'
#' @name YARF_custom_functions
#' @examples
#' \dontrun{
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
#' YARF(X, y, cost_single_node_calc_script = "my_custom_cost.cpp", node_assign_script = assign)
#'
#' # gradient boosting for regression: each tree is fitted to the residuals of the sum of those before it
#' YARF(X, y, num_trees = 100, max_leaves = 8,
#'   bootstrap_indices = rep(list(1 : nrow(X)), 100),
#'   prepare_tree_script = "
#'     void prepareTree(Tree& tree, Forest& yarf) {
#'       VectorXd r = yarf.data.y;
#'       for (int t = 0; t < tree.tree_num; t++) r -= 0.1 * yarf.fitted(t);
#'       tree.y.assign(r.data(), r.data() + r.size());
#'     }",
#'   aggregation_script = "
#'     double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { return 0.1 * y_hats.sum(); }")
#' }
NULL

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
		stop("'", arg, "' must be one character string: C++ code or the path to a file with C++ code", call. = FALSE)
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

##private: the C++ source for a named list of scripts: the engine writes the hooks, and this adds what sourceCpp() needs
custom_functions_source = function(scripts, shared_scripts){
	headers = list.files(system.file("include", package = "YARF"), full.names = TRUE)
	source = cpp_custom_functions_source(names(scripts), as.character(scripts), if (is.null(shared_scripts)) "" else shared_scripts, 
		paste(tools::md5sum(headers), collapse = ""))
	pointers = sprintf(paste0("  { yarf::Hooks hooks; hooks.%1$s = &yarf_hook_%1$s; pointers[\"%1$s\"] = ",
		"R_MakeExternalPtrFn(reinterpret_cast<DL_FUNC>(hooks.%1$s), R_NilValue, R_NilValue); }"), names(scripts))
	paste(c(
		"// [[Rcpp::depends(YARF, RcppEigen)]]",
		"// [[Rcpp::plugins(cpp17)]]",
		sub("\n$", "", source),
		"#include <Rcpp.h>",
		"// [[Rcpp::export(rng = false)]]",
		"Rcpp::List yarf_custom_function_pointers() {",
		"  Rcpp::List pointers;",
		pointers,
		"  return pointers;",
		"}", ""), collapse = "\n")
}

##private: compiles custom functions, a named list of code, to a named list of pointers. The same code is compiled once a session.
compile_custom_functions = function(scripts, shared_scripts = NULL){
	scripts = Filter(Negate(is.null), scripts)
	if (length(scripts) == 0){
		return(list())
	}
	code = custom_functions_source(scripts, shared_scripts)
	compiled = get("COMPILED_FUNCTIONS", YARF_globals)
	pointers = compiled[[code]]
	if (is.null(pointers)){
		env = new.env()
		tryCatch(
			sourceCpp(code = code, env = env),
			error = function(e){
				args = vapply(names(scripts), function(hook) custom_function_specs()[[hook]]$arg, character(1))
				stop("The custom function(s) of ", paste(args, collapse = ", "), " could not be compiled: ", conditionMessage(e),
					"\nThe messages of the compiler are above. If there is no compiler, see ?YARF_custom_functions.", call. = FALSE)
			}
		)
		pointers = env$yarf_custom_function_pointers()
		compiled[[code]] = pointers
		assign("COMPILED_FUNCTIONS", compiled, YARF_globals)
	}
	pointers
}

##private: sets (or with NULL, removes) custom functions of a model that exists. `scripts` is named as custom_function_specs.
set_custom_functions = function(yarf_mod, scripts){
	forest = yarf_mod$forest
	pointer = forest_pointer(yarf_mod)
	scripts = read_custom_functions(scripts)
	pointers = compile_custom_functions(scripts, yarf_mod$shared_scripts)
	for (hook in names(scripts)){
		cpp_forest_set_hooks(pointer, stats::setNames(list(pointers[[hook]]), hook))
		forest$scripts[hook] = list(scripts[[hook]])
	}
	invisible(yarf_mod)
}

##private: makes the forest of a model in memory, without trees
new_forest_pointer = function(yarf_mod){
	settings = yarf_mod$forest$settings
	Xother = if (is.null(yarf_mod$Xother)) matrix(0, yarf_mod$n, 0) else data.matrix(yarf_mod$Xother)
	X = yarf_mod$model_matrix_training_data
	storage.mode(X) = storage.mode(Xother) = "double"
	training = training_columns(yarf_mod)
	pointer = cpp_forest_new(
		X = X, y = as.numeric(yarf_mod$y), Xother = Xother,
		feature_names = as.character(yarf_mod$training_data_features), other_data_names = as.character(colnames(Xother)),
		feature_columns = cpp_feature_columns(training), feature_group_names = vapply(training, `[[`, character(1), "name"),
		bootstrap_indices = yarf_mod$bootstrap_indices[1 : yarf_mod$num_trees],
		other_indices = if (is.null(yarf_mod$other_indices)) list() else yarf_mod$other_indices[1 : yarf_mod$num_trees],
		tree_seeds = settings$tree_seeds, seed = settings$seed,
		is_a_regression = yarf_mod$pred_type == "regression", mtry = settings$mtry, nodesize = settings$nodesize,
		stop_at_convergence = yarf_mod$fit_until_convergence, tolerance = yarf_mod$tolerance,
		missing_by_quantile = yarf_mod$no_missing_data_split_rule == "CONDITIONAL_ON_QUANTILE",
		max_leaves = if (is.null(yarf_mod$max_leaves)) 0L else yarf_mod$max_leaves,
		trees_per_round = if (is.null(yarf_mod$trees_per_round)) 1L else yarf_mod$trees_per_round,
		weights = as.numeric(yarf_mod$weights)
	)
	cpp_forest_set_hooks(pointer, compile_custom_functions(yarf_mod$forest$scripts, yarf_mod$shared_scripts))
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
