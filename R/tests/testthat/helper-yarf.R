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
tree_table = function(mod, t = 1) as.data.frame(YARF:::cpp_tree_nodes(YARF:::forest_pointer(mod), t - 1L))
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
node_rows = function(mod, t, id) YARF:::cpp_node_indices(YARF:::forest_pointer(mod), t - 1L, id)
#f(row of the table of nodes, its rows of the data) for all nodes, or those of one kind
for_nodes = function(mod, f, leaves = NA, trees = 1 : mod$num_trees){
	for (t in trees){
		tab = tree_table(mod, t)
		for (r in seq_len(nrow(tab))) if (is.na(leaves) || tab$is_leaf[r] == leaves) f(tab[r, ], node_rows(mod, t, tab$id[r]), t)
	}
}
