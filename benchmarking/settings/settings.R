# The settings that compare.R measures, one row for each. To add one, add an entry:
#   what      what it is, for the report
#   fit       makes the forest from X, y and a seed; `yarf(...)` below is YARF() with these three and without messages
#   needs     the arguments and functions of YARF that it uses, "argument" of YARF() or "function()". A version of YARF without them skips it, and the report says so.
#   tasks     "regression", "classification" or both
#   against   the forest that it is compared with: "default", or another entry that differs from this one in only one thing
#   applies   a function of X and y: can the setting do anything for these training data? Left out: always. A data set is used if it does for all repetitions.
#   aimed_at  names of `special_data` below, for settings that are made for data of a kind that ../data_sets.R does not have. These have a table of their own in the report.
#   baseline  TRUE if it is there only for others to be compared with it. It is compared with the default too.
#
# The values were fixed before any result on these data sets was seen: they are defaults of YARF, or from the papers and help pages named here. Do not change one because
# another does better here: then the benchmark would no longer say what to expect for other data.
both = c("regression", "classification")
has_groups = function(X, y) any(vapply(X, nlevels, 1L) > 2)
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
		against = "min_leaf_size", fit = function(yarf) yarf(class_weights = "balanced", min_leaf_size = 5)),
	extratrees = list(what = "extremely randomized trees, `split_rule = \"extratrees\"`", needs = "split_rule", tasks = both, aimed_at = c("counts", "outliers"),
		fit = function(yarf) yarf(split_rule = "extratrees")),
	entropy = list(what = "`split_rule = \"entropy\"`", needs = "split_rule", tasks = "classification", fit = function(yarf) yarf(split_rule = "entropy")),
	# only for responses that are never negative
	poisson_splits = list(what = "`split_rule = \"poisson\"`", needs = "split_rule", tasks = "regression", applies = function(X, y) all(y >= 0), aimed_at = "counts",
		fit = function(yarf) yarf(split_rule = "poisson")),
	# ?YARF: medians of few observations are not robust, "so give a min_leaf_size of 10 or so"
	min_leaf_10 = list(what = "`min_leaf_size = 10`", needs = "min_leaf_size", tasks = "regression", baseline = TRUE, aimed_at = "outliers", fit = function(yarf) yarf(min_leaf_size = 10)),
	absolute = list(what = "`split_rule = \"absolute\"` with `min_leaf_size = 10`", needs = c("split_rule", "min_leaf_size"), tasks = "regression", against = "min_leaf_10", aimed_at = "outliers",
		fit = function(yarf) yarf(split_rule = "absolute", min_leaf_size = 10)),
	ranks = list(what = "`split_rule = \"rank\"`", needs = "split_rule", tasks = "regression", aimed_at = "outliers", fit = function(yarf) yarf(split_rule = "rank")),
	# a factor with two levels is one split either way
	ordered_factors = list(what = "`factors = \"ordered\"`, for data with factors of more than two levels", needs = "factors", tasks = both, applies = has_groups,
		fit = function(yarf) yarf(factors = "ordered")),
	# changes the probabilities only, not the classes
	calibration = list(what = "`YARF_calibrate()`, logistic", needs = "YARF_calibrate()", tasks = "classification", fit = function(yarf) YARF_calibrate(yarf()))
)
settings = lapply(settings, function(s) utils::modifyList(list(against = "default", baseline = FALSE, applies = function(X, y) TRUE, aimed_at = character()), s))

# Data of the kinds that some settings are made for. The test responses are the true means, without noise: with outliers, the noise of the test data would hide all differences.
special_data = list(
	# Poisson counts, most of them between 0 and 10, whose logarithm has a mean like that of the Friedman data
	counts = function(){
		draw_n = function(n) {X = as.data.frame(matrix(runif(n * 10), n)); list(X = X, mean = exp((friedman_mean(X) - 14.4) / 5))}
		train = draw_n(500); test = draw_n(5000)
		list(X = train$X, y = as.numeric(stats::rpois(500, train$mean)), X_test = test$X, y_test = test$mean)
	},
	# the Friedman data with noise from a t distribution with 2 degrees of freedom, whose variance is infinite
	outliers = function(){
		draw_n = function(n) {X = as.data.frame(matrix(runif(n * 10), n)); list(X = X, mean = friedman_mean(X))}
		train = draw_n(500); test = draw_n(5000)
		list(X = train$X, y = train$mean + 3 * stats::rt(500, 2), X_test = test$X, y_test = test$mean)
	}
)
friedman_mean = function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]

# does the installed YARF have all that a setting needs?
is_there = function(setting) all(vapply(setting$needs, function(need) if (endsWith(need, "()")) sub("()", "", need, fixed = TRUE) %in% getNamespaceExports("YARF") else
	need %in% names(formals(YARF::YARF)), logical(1)))
