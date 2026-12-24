#one core and no messages unless a test wants something else
use_cores = function(num_cores) assign("YARF_NUM_CORES", num_cores, envir = YARF:::YARF_globals)
use_cores(1)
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
#custom functions need a compiler, and some seconds for each new one
skip_if_no_compiler = function(){
	testthat::skip_on_cran()
	testthat::skip_if_not(has_compiler(), "no C++ compiler")
}
has_compiler = function() nzchar(Sys.which("make")) && nzchar(Sys.which(strsplit(system2(file.path(R.home("bin"), "R"), c("CMD", "config", "CXX17"), stdout = TRUE), " ")[[1]][1]))
