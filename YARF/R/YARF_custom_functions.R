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
#'   \code{mtry_script} \tab \code{std::vector<int> tryVars(Node& node)} \cr
#'   \code{split_vals_script} \tab \code{std::vector<double> tryVals(Node& node, int j)} \cr
#'   \code{make_node_to_leaf_script} \tab \code{bool makeNodeIntoLeaf(Node& node)} \cr
#'   \code{cost_single_node_calc_script} \tab \code{double nodeCost(Node& node)} \cr
#'   \code{cost_both_children_calc_script} \tab \code{double totalChildrenCost(Node& leftNode, Node& rightNode)} \cr
#'   \code{node_assign_script} \tab \code{double assignYhatToNode(Node& node)} \cr
#'   \code{after_node_birth_function_script} \tab \code{void nodeAfterNodeBirth(Node& node)} \cr
#'   \code{oob_cost_calculation_script} \tab \code{double oobCost(double y_hat, double y)} \cr
#'   \code{aggregation_script} \tab \code{double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf)} \cr
#'   \code{prune_if_script} \tab \code{bool pruneIf(Node& node)} \cr
#'   \code{prox_single_node_calc_script} \tab \code{double proxNodeCost(Node& node)} \cr
#'   \code{print_at_split_node_script} \tab \code{std::string printAtSplitNode(Node& node)} \cr
#'   \code{print_at_leaf_script} \tab \code{std::string printAtLeaf(Node& node)}
#' }
#' Most are arguments of \code{\link{YARF}}, \code{\link{YARFBAG}} and \code{\link{YARFCART}}. The others belong to the functions that
#' use them: \code{aggregation_script} to \code{\link{YARF_set_aggregation_method}}, \code{prune_if_script} to
#' \code{\link{prune_YARF_model}}, \code{prox_single_node_calc_script} to \code{\link{proximity_info}} and the two
#' \code{print_at_} scripts to \code{\link{illustrate_trees}}. \code{\link{YARF_update_with_oob_results}} takes an
#' \code{oob_cost_calculation_script} too.
#'
#' Functions that return a vector may also return an Eigen vector. The code in \code{shared_scripts} can be used by all of them.
#'
#' @section What a node offers:
#' \tabular{ll}{
#'   \code{node.node_ys()} \tab the responses in the node, an \code{Eigen::VectorXd} (a class is 1, 2, ...) \cr
#'   \code{node.node_Xs_by_feature(j)} \tab feature \code{j} (counted from 0) in the node, a \code{VectorXd}; missing values are NaN \cr
#'   \code{node.node_Xs()}, \code{node.node_X_others()} \tab \code{X} and \code{Xother} in the node, an \code{Eigen::MatrixXd} with a row per observation \cr
#'   \code{node.uniqueXvals(j)} \tab the sorted distinct values of feature \code{j} in the node \cr
#'   \code{node.y_mean()}, \code{node.y_quantile(p)} \tab the mean and the percentile \code{p} (in (0, 100]) of the responses \cr
#'   \code{node.nodeSize()}, \code{node.indices()} \tab the number of observations, and their rows (from 0) \cr
#'   \code{node.cost()}, \code{node.parentCost()} \tab the costs of the node and of its parent \cr
#'   \code{node.y_pred} \tab the prediction, which a cost function may set already \cr
#'   \code{node.depth}, \code{node.is_leaf}, \code{node.stringLocation()} \tab the place in the tree; the root has depth 1 and location \code{"P"} \cr
#'   \code{node.parent}, \code{node.left}, \code{node.right} \tab pointers to other nodes, \code{nullptr} if there is none \cr
#'   \code{node.split_attribute}, \code{node.split_value} \tab the rule of a split node: at most this value goes left \cr
#'   \code{node.split_on_missing}, \code{node.send_missing_data_right} \tab is the rule whether the value is missing; do missing values go right \cr
#'   \code{node.other_info["name"]} \tab a \code{std::vector<double>} of your own, kept with the node \cr
#'   \code{node.data()} \tab all training data: \code{n}, \code{p}, \code{X}, \code{y}, \code{Xother}, \code{feature_names}, \code{other_data_names} \cr
#'   \code{node.tree->other_indices} \tab the \code{other_indices} of this tree (from 0) \cr
#'   \code{node.rng()} \tab the random numbers of the tree: \code{rand()}, \code{rand_int(bound)} and \code{shuffle(vector)}
#' }
#' The functions \code{percentile(vector, p)}, \code{median(vector)} and \code{is_missing(x)} are available too, and all of the C++
#' standard library and Eigen after an \code{#include}. All of this is in the file
#' \code{system.file("include", "YARF.h", package = "YARF")}.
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
#' }
NULL

##private: for each custom function the argument that gives it, its name, and the code that connects it to the engine
##(see the Hooks in inst/include/YARF.h). %s is the namespace of the user's code.
custom_function_specs = list(
	mtry = list(arg = "mtry_script", fun = "tryVars",
		params = "yarf::Node& node, std::vector<int>& result", call = "yarf::copy_result(%s::tryVars(node), result);"),
	split_vals = list(arg = "split_vals_script", fun = "tryVals",
		params = "yarf::Node& node, int j, std::vector<double>& result", call = "yarf::copy_result(%s::tryVals(node, j), result);"),
	make_node_to_leaf = list(arg = "make_node_to_leaf_script", fun = "makeNodeIntoLeaf",
		params = "yarf::Node& node, bool& result", call = "result = %s::makeNodeIntoLeaf(node);"),
	cost_single_node = list(arg = "cost_single_node_calc_script", fun = "nodeCost",
		params = "yarf::Node& node, double& result", call = "result = %s::nodeCost(node);"),
	cost_both_children = list(arg = "cost_both_children_calc_script", fun = "totalChildrenCost",
		params = "yarf::Node& left, yarf::Node& right, double& result", call = "result = %s::totalChildrenCost(left, right);"),
	node_assign = list(arg = "node_assign_script", fun = "assignYhatToNode",
		params = "yarf::Node& node, double& result", call = "result = %s::assignYhatToNode(node);"),
	after_node_birth = list(arg = "after_node_birth_function_script", fun = "nodeAfterNodeBirth",
		params = "yarf::Node& node", call = "%s::nodeAfterNodeBirth(node);"),
	aggregation = list(arg = "aggregation_script", fun = "aggregateYhatsIntoOneYhat",
		params = "const double* y_hats, int n, yarf::Forest& forest, double& result",
		call = "Eigen::VectorXd values = Eigen::Map<const Eigen::VectorXd>(y_hats, n); result = %s::aggregateYhatsIntoOneYhat(values, forest);"),
	oob_cost = list(arg = "oob_cost_calculation_script", fun = "oobCost",
		params = "double y_hat, double y, double& result", call = "result = %s::oobCost(y_hat, y);"),
	prune_if = list(arg = "prune_if_script", fun = "pruneIf",
		params = "yarf::Node& node, bool& result", call = "result = %s::pruneIf(node);"),
	prox_single_node = list(arg = "prox_single_node_calc_script", fun = "proxNodeCost",
		params = "yarf::Node& node, double& result", call = "result = %s::proxNodeCost(node);"),
	print_at_split_node = list(arg = "print_at_split_node_script", fun = "printAtSplitNode",
		params = "yarf::Node& node, std::string& result", call = "result = %s::printAtSplitNode(node);"),
	print_at_leaf = list(arg = "print_at_leaf_script", fun = "printAtLeaf",
		params = "yarf::Node& node, std::string& result", call = "result = %s::printAtLeaf(node);")
)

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
	if (grepl("(^|\n)\\s*function\\s+\\w+\\s*\\(", script)){
		stop("'", arg, "' looks like JavaScript. Since YARF 2.0 custom functions are written in C++: see ?YARF_custom_functions", call. = FALSE)
	}
	if (!is.null(fun) && !grepl(paste0("\\b", fun, "\\s*\\("), script)){
		stop("'", arg, "' must contain the C++ function ", fun, "(): see ?YARF_custom_functions", call. = FALSE)
	}
	script
}

##private: like read_custom_function() for a named list with the names of custom_function_specs
read_custom_functions = function(scripts){
	for (hook in names(scripts)){
		spec = custom_function_specs[[hook]]
		scripts[hook] = list(read_custom_function(scripts[[hook]], spec$arg, spec$fun))
	}
	scripts
}

##private: one C++ source for some custom functions. Each script gets a namespace of its own, so that helpers with the same
##name in two scripts do not clash. Lines with #include and [[Rcpp::]] attributes must be outside of it.
custom_functions_source = function(scripts, shared_scripts){
	outside = character()
	take_out = function(script){
		lines = strsplit(script, "\n", fixed = TRUE)[[1]]
		moved = grepl("^\\s*(#\\s*include\\b|//\\s*\\[\\[Rcpp::(depends|plugins))", lines)
		outside <<- c(outside, lines[moved])
		lines[moved] = "" #keeps the line numbers in the messages of the compiler
		paste(lines, collapse = "\n")
	}
	shared = if (!is.null(shared_scripts)) c('#line 1 "shared_scripts"', take_out(shared_scripts))
	bodies = hooks = pointers = character()
	for (hook in names(scripts)){
		spec = custom_function_specs[[hook]]
		space = paste0("yarf_", hook)
		bodies = c(bodies, paste0("namespace ", space, " {"), paste0('#line 1 "', spec$arg, '"'), take_out(scripts[[hook]]), "}")
		hooks = c(hooks, paste0(
			"static void yarf_hook_", hook, "(", spec$params, ", std::string& error) noexcept {\n",
			"  yarf::guard(error, [&] { ", sprintf(spec$call, space), " });\n}"))
		pointers = c(pointers, paste0(
			"  { yarf::Hooks hooks; hooks.", hook, " = &yarf_hook_", hook, "; pointers[\"", hook,
			"\"] = R_MakeExternalPtrFn(reinterpret_cast<DL_FUNC>(hooks.", hook, "), R_NilValue, R_NilValue); }"))
	}
	paste(c(
		"// [[Rcpp::depends(YARF, RcppEigen)]]",
		"// [[Rcpp::plugins(cpp17)]]",
		"#include <YARF.h>",
		unique(outside),
		"using Eigen::MatrixXd; using Eigen::VectorXd;",
		"using yarf::Forest; using yarf::Node; using yarf::is_missing; using yarf::median; using yarf::percentile;",
		shared,
		bodies,
		'#line 1 "YARF"',
		"#include <Rcpp.h>",
		hooks,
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
				args = vapply(names(scripts), function(hook) custom_function_specs[[hook]]$arg, character(1))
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
	pointer = cpp_forest_new(
		X = X, y = as.numeric(yarf_mod$y), Xother = Xother,
		feature_names = as.character(yarf_mod$training_data_features), other_data_names = as.character(colnames(Xother)),
		bootstrap_indices = yarf_mod$bootstrap_indices[1 : yarf_mod$num_trees],
		other_indices = if (is.null(yarf_mod$other_indices)) list() else yarf_mod$other_indices[1 : yarf_mod$num_trees],
		tree_seeds = settings$tree_seeds, seed = settings$seed,
		is_a_regression = yarf_mod$pred_type == "regression", mtry = settings$mtry, nodesize = settings$nodesize,
		stop_at_convergence = yarf_mod$fit_until_convergence, tolerance = yarf_mod$tolerance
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
