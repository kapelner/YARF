#one core and no messages unless a test wants something else
use_cores = function(num_cores) assign("YARF_NUM_CORES", num_cores, envir = YARF:::YARF_globals)
use_cores(1)
#compiled custom functions do not go to the directory of the user
if (is.null(getOption("YARF.cache.dir"))) options(YARF.cache.dir = file.path(tempdir(), "yarf-functions-cache"))
quiet = function(expr){
	utils::capture.output(result <- expr)
	result
}
with_cores = function(num_cores, expr){
	old = get("YARF_NUM_CORES", envir = YARF:::YARF_globals)
	on.exit(use_cores(old))
	use_cores(num_cores)
	expr
}
fit = function(..., num_trees = 20, seed = 1) quiet(YARF(..., num_trees = num_trees, seed = seed, verbose = FALSE))
tree_table = function(mod, t = 1) cpp_tree_nodes(YARF:::forest_pointer(mod), t - 1L)
all_trees = function(mod) lapply(1 : mod$num_trees, function(t) tree_table(mod, t))

set.seed(1)
n = 150
X_reg = data.frame(a = round(rnorm(n), 3), b = round(runif(n), 3), c = sample(1 : 4, n, TRUE))
y_reg = round(2 * X_reg$a + 3 * (X_reg$b > 0.5) + rnorm(n, sd = 0.3), 3)
X_miss = X_reg
X_miss$a[1 : 30] = NA
X_miss$c[20 : 50] = NA
y_cls = factor(ifelse(y_reg > 2, "high", ifelse(y_reg > 0, "mid", "low")))
#the model after it was written to a file and read
round_trip = function(mod, ...){
	file = tempfile(fileext = ".yarf")
	expect_silent(YARF_export(mod, file))
	YARF_import(file, ...)
}
#custom functions need a compiler, and some seconds for each new one
skip_if_no_compiler = function(){
	testthat::skip_on_cran()
	testthat::skip_if_not(has_compiler(), "no C++ compiler")
}
has_compiler = function() nzchar(Sys.which("make")) && nzchar(Sys.which(strsplit(system2(file.path(R.home("bin"), "R"), c("CMD", "config", "CXX17"), stdout = TRUE), " ")[[1]][1]))

#---- for the custom functions ----

same_rows = function(num_trees = 5) rep(list(1 : n), num_trees)

sse_cost = "double nodeCost(Node& node) {
	VectorXd ys = node.node_ys();
	double sum = 0, sse = 0;
	for (int i = 0; i < ys.size(); i++) sum += ys[i];
	const double mean = sum / ys.size();
	for (int i = 0; i < ys.size(); i++) sse += (ys[i] - mean) * (ys[i] - mean);
	return sse;
}"

#the first of the splits with the lowest cost, if it beats the parent: what YARF does
first_lowest = "int chooseSplit(Node& node, const Candidates& c) {
	int best = -1; double cost = node.cost();
	for (int k = 0; k < c.size(); k++) if (c[k].cost < cost) { cost = c[k].cost; best = k; }
	return best;
}"

sse = function(y) sum((y - mean(y))^2)
gini = function(y) 1 - sum((table(y) / length(y))^2)
split_costs = list(
	reg = function(l, r) sse(l) + sse(r),
	cls = function(l, r) (length(l) * gini(l) + length(r) * gini(r)) / (length(l) + length(r))
)
#the lowest cost of all splits of a node, by brute force
lowest_split_cost = function(M, y, cost){
	lowest = Inf
	for (j in 1 : ncol(M)){
		x = M[, j]
		values = sort(unique(x))
		lefts = lapply(head(values, -1), function(v) x <= v)
		lefts = c(lapply(lefts, function(l) l & !is.na(x)), lapply(lefts, function(l) l | is.na(x)), list(!is.na(x)))
		for (left in lefts){
			if (any(left) && !all(left)) lowest = min(lowest, cost(y[left], y[!left]))
		}
	}
	lowest
}
#the rows (from 1) in node `id` of tree t
node_rows = function(mod, t, id) cpp_node_indices(YARF:::forest_pointer(mod), t - 1L, id)
#f(row of the table of nodes, its rows of the data) for all nodes, or those of one kind
for_nodes = function(mod, f, leaves = NA, trees = 1 : mod$num_trees){
	for (t in trees){
		tab = tree_table(mod, t)
		for (r in seq_len(nrow(tab))) if (is.na(leaves) || tab$is_leaf[r] == leaves) f(tab[r, ], node_rows(mod, t, tab$id[r]), t)
	}
}

X_split = data.frame(X_miss, f = factor(c("u", "v", "w"))[1 + X_reg$c %% 3])
y_count = pmax(0, round(y_reg + 2))
#what every way to split must do with all the rest. arguments: those that choose the way. shrinks, trims: do the leaves predict averages, and are they chosen by squared errors? chooses: may a script choose the splits?
expect_works_together = function(y, arguments, shrinks = TRUE, trims = TRUE, X = X_split, chooses = TRUE){
	make = function(X, ...) do.call(fit, utils::modifyList(c(list(X, y), arguments), list(...)))
	classes = is.factor(y)
	same = function(a, b) expect_identical(predict(a, X, type = if (classes) "prob" else "response"), predict(b, X, type = if (classes) "prob" else "response"))
	mod = make(X = X)
	expect_false(identical(mod$y_oob, fit(X, y)$y_oob))
	settings = list(X = X, max_depth = 5, min_leaf_size = 4, feature_weights = c(a = 3), always_try = "c", max_leaves = 9, weights = rep(c(0, 1, 2.5), 50), clusters = rep(1 : 50, 3))
	if (classes) settings$class_weights = "balanced"
	all = do.call(make, settings)
	for (tab in all_trees(all)){
		expect_lte(max(tab$depth), 5)
		expect_gte(min(tab$size), 4)
		expect_lte(sum(tab$is_leaf), 9)
	}
	for (m in list(mod, all)){
		copy = quiet(yarf_duplicate(m))
		same(copy, m)
		expect_identical(copy$y_oob, m$y_oob)
		expect_identical(copy[names(arguments)], m[names(arguments)])
		back = round_trip(m)
		same(back, m)
		expect_identical(back[names(arguments)], m[names(arguments)])
		same(quiet(yarf_duplicate(back)), m)
		shap = predict(m, X[1 : 20, ], type = "shap")
		if (classes){
			expect_equal(apply(shap, c(1, 3), sum) + rep(attr(shap, "baseline"), each = 20), predict(m, X[1 : 20, ], type = "prob"), ignore_attr = TRUE)
		} else {
			expect_equal(attr(shap, "baseline") + rowSums(shap), predict(m, X[1 : 20, ]))
		}
		importance = YARF_importance(m, num_subsamples = 5)$table
		expect_true(all(is.finite(importance$standard_error)))
		expect_equal(as.character(importance[which.max(importance$importance), 1]) %in% c("a", "b", "c", "f"), TRUE)
	}
	expect_identical(with_cores(3, do.call(make, settings))$y_oob, all$y_oob)
	same(quiet(YARF_add_trees(mod, 5)), make(X = X, num_trees = 25))
	merged = quiet(YARF_merge(mod, make(X = X, seed = 2)))
	expect_equal(merged$num_trees, 40)
	expect_error(YARF_merge(mod, fit(X, y, seed = 2)), names(arguments)[1])
	tuned = quiet(do.call(YARF_tune, c(list(X, y, tune = "mtry", mtry = 1 : 2, num_trees = 30, seed = 1, verbose = FALSE), arguments)))
	same(tuned$model, make(X = X, mtry = tuned$best$mtry, num_trees = 30))
	if (!classes){
		if (shrinks){
			shrunk = YARF_shrink(make(X = X), 5)
			same(quiet(yarf_duplicate(shrunk)), shrunk)
		} else expect_error(YARF_shrink(make(X = X), 5), "split_rule")
		if (trims) expect_error(prune_YARF_model(make(X = X), prune = "alpha", alpha = 1), NA) else expect_error(prune_YARF_model(make(X = X), prune = "alpha"), "split_rule")
	}
	#custom functions
	quiet(prune_YARF_model(copy, js("function pruneIf(node) { return node.depth >= 3; }")))
	if (!chooses) return(invisible(mod))
	listed = make(X = X, choose_split_script = js("function chooseSplit(node, c) { let best = -1, cost = node.cost(); for (let k = 0; k < c.size(); k++) if (c.get(k).cost < cost - 1e-9) { best = k; cost = c.get(k).cost; } return best; }"))
	#nearly the same forest. Equally good splits, of which counts and classes have many, are decided in another way; cpp_tests/test_split_rules.cpp compares the splits
	if (classes) expect_gt(mean(predict(listed, X) == predict(mod, X)), 0.8) else expect_gt(cor(predict(listed, X), predict(mod, X)), 0.97)
	invisible(mod)
}

#---- for the plots ----

drawn_by = function(expr){
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
	quiet(expr)
}
layers_of = function(picture) ggplot2::ggplot_build(picture)$data

#---- what the tests look at inside of a forest, through the interface to the engine. pointer: of the forest; t: trees from 0 ----

of_forest = function(what, pointer, ...) YARF:::cpp_of_model(what, pointer, NULL, list(...), YARF:::caller_for(list()))
forest_status = function(mod) YARF:::engine("status", mod)
cpp_forest_status = function(pointer) of_forest("status", pointer)
cpp_forest_wait = function(pointer) invisible(of_forest("wait", pointer))
cpp_forest_oob_costs_by_iteration = function(pointer) of_forest("convergence", pointer)$oob_cost_by_iteration
cpp_tree_nodes = function(pointer, t){
	columns = of_forest("tree_nodes", pointer, tree = t + 1)
	for (name in c("custom_features", "custom_values", "left_levels")) columns[[name]] = I(columns[[name]])
	YARF:::as_table(columns)
}
cpp_node_indices = function(pointer, t, id) of_forest("node_rows", pointer, tree = t + 1, node = id)$rows
cpp_node_other_indices = function(pointer, t, id) of_forest("node_rows", pointer, tree = t + 1, node = id)$other_rows
cpp_tree_node_texts = function(pointer, t, ids) vapply(ids, function(id) of_forest("node_rows", pointer, tree = t + 1, node = id)$text, character(1))
cpp_samples_of_tree = function(pointer, t) of_forest("tree_samples", pointer, tree = t + 1)
cpp_forest_is_oob = function(pointer, t) cpp_samples_of_tree(pointer, t)$is_oob
#new data as the trees see them, which remember what they were
pre_process_new_data = function(new_data, mod){
	new_data = YARF:::features_from_formula(as.data.frame(new_data), mod)
	structure(YARF:::engine("new_features", mod, list(new_data = new_data)), table = new_data)
}
prepare_new_data = function(mod, new_data) pre_process_new_data(new_data, mod)
#X: such a matrix, or that of the training data, or of data without factors
by_tree = function(what, pointer, X, only_oob){
	n = nrow(of_forest("features", pointer))
	if (!is.null(attr(X, "table"))) of_forest(what, pointer, new_data = attr(X, "table"), only_oob = only_oob) else if (nrow(X) == n) of_forest(what, pointer, only_oob = only_oob) else 
		of_forest(what, pointer, new_data = as.data.frame(X), only_oob = only_oob)
}
cpp_forest_node_ids = function(pointer, X, only_oob, num_cores) by_tree("node_ids", pointer, X, only_oob)
cpp_forest_predict_all_trees = function(pointer, X, only_oob, num_cores){
	y_hats = by_tree("predict_all_trees", pointer, X, only_oob)
	if (is.factor(y_hats)) array(as.numeric(y_hats), dim(y_hats)) else y_hats
}
#the column of X of each feature
feature_columns_of = function(mod) YARF:::engine("feature_columns", mod)
importance_types = function() c("permutation", "impurity", "impurity_oob", "sobol", "conditional", "mdi_plus")
threshold_shares = function(mod) unname(YARF:::engine("corrections", mod)$shares)
#compiles without a model. scripts: named by their arguments
compile_custom_functions = function(scripts, shared = NULL, compile = TRUE) YARF:::engine_function("compile_custom_functions", c(scripts, list(shared_scripts = shared, compile = compile)))
picture_tables = function(what, mod, ...) YARF:::for_drawing(YARF:::engine(what, mod, list(...)))
