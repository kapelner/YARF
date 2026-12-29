# The settings that compare.R measures, one row for each. To add one, add an entry:
#   what      what it is, for the report
#   fit       makes the forest from X, y and a seed; `yarf(...)` below is YARF() with these three and without messages
#   needs     the arguments and functions of YARF that it uses, "argument" of YARF() or "function()". A version of YARF without them skips it, and the report says so.
#   tasks     "regression", "classification" or both
#   against   the forest that it is compared with: "default", or another entry that differs from this one in only one thing
#   baseline  TRUE if it is there only for others to be compared with it. It is compared with the default too.
#
# The values were fixed before any result on these data sets was seen: they are defaults of YARF, or from the papers and help pages named here. Do not change one because
# another does better here: then the benchmark would no longer say what to expect for other data.
both = c("regression", "classification")
settings = list(
	without_replacement = list(what = "samples of 63.2% of the rows without replacement", needs = "replace", tasks = both, fit = function(yarf) yarf(replace = FALSE)),
	poisson = list(what = "`poisson_bootstrap = TRUE`", needs = "poisson_bootstrap", tasks = both, fit = function(yarf) yarf(poisson_bootstrap = TRUE)),
	tuned_fraction = list(what = "`sample_fraction` tuned by `YARF_tune()`", needs = "YARF_tune()", tasks = both,
		fit = function(yarf) yarf(tune = "sample_fraction", with = "YARF_tune")$model),
	# the root has depth 1, so at most 9 splits on a way
	max_depth = list(what = "`max_depth = 10`", needs = "max_depth", tasks = both, fit = function(yarf) yarf(max_depth = 10)),
	# the default nodesize only says which nodes are split, so leaves can be smaller, for a regression too
	min_leaf_size = list(what = "`min_leaf_size = 5`", needs = "min_leaf_size", tasks = both, fit = function(yarf) yarf(min_leaf_size = 5)),
	# lambda is chosen out of bag
	shrinkage = list(what = "hierarchical shrinkage, `YARF_shrink()`", needs = "YARF_shrink()", tasks = "regression", fit = function(yarf) YARF_shrink(yarf())),
	# alpha is chosen out of bag. The authors grow the trees with a nodesize of 3, so this is measured too, against forests with that nodesize
	trimming = list(what = "alpha-trimming", needs = "YARF_shrink()", tasks = "regression", fit = function(yarf) prune_YARF_model(yarf(), prune = "alpha")),
	nodesize_3 = list(what = "`nodesize = 3`", needs = character(), tasks = "regression", baseline = TRUE, fit = function(yarf) yarf(nodesize = 3)),
	trimming_nodesize_3 = list(what = "alpha-trimming with `nodesize = 3`", needs = "YARF_shrink()", tasks = "regression", against = "nodesize_3",
		fit = function(yarf) prune_YARF_model(yarf(nodesize = 3), prune = "alpha")),
	balanced_samples = list(what = "`sample_sizes = \"balanced\"`", needs = "sample_sizes", tasks = "classification", fit = function(yarf) yarf(sample_sizes = "balanced")),
	# Trees with pure leaves have no use for class weights, so alone they should change next to nothing. With larger leaves they can, against forests with leaves of that size
	class_weights = list(what = "`class_weights = \"balanced\"`", needs = "class_weights", tasks = "classification", fit = function(yarf) yarf(class_weights = "balanced")),
	class_weights_large_leaves = list(what = "`class_weights = \"balanced\"` with `min_leaf_size = 5`", needs = c("class_weights", "min_leaf_size"), tasks = "classification",
		against = "min_leaf_size", fit = function(yarf) yarf(class_weights = "balanced", min_leaf_size = 5))
)
settings = lapply(settings, function(s) utils::modifyList(list(against = "default", baseline = FALSE), s))

# does the installed YARF have all that a setting needs?
is_there = function(setting) all(vapply(setting$needs, function(need) if (endsWith(need, "()")) sub("()", "", need, fixed = TRUE) %in% getNamespaceExports("YARF") else
	need %in% names(formals(YARF::YARF)), logical(1)))
