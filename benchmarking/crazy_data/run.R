# Fits forests to crazy data with random settings, uses nearly everything that a model can do, and records what each call does.
# See README.md. From the root of the repository, with YARF installed:
#   Rscript benchmarking/crazy_data/run.R [options]
#     --kind core|random|both  the fixed cases, those drawn at random, or both (default)
#     --random N               number of random cases (default 200)
#     --seed S                 the random cases are random-S, random-(S + 1), ... (default 1)
#     --case a,b               only these cases, such as "random-17": this is how to reproduce a failure
#     --shard i/k              the cases i, i + k, ...
#     --cores N                cases at the same time (default 1)
#     --timeout SECS           limit for each case (default 120)
#     --process fork|new       how the process of a case starts: as a copy of this one, or as a new Rscript, which is slower and the only way on Windows (the default there)
#     --out FILE               results, a CSV file with a row for each call (default crazy_data.csv)
suppressPackageStartupMessages(library(YARF))
#R deletes its temporary directory when it crashes, also in a forked process, which has that of its parent. So each case makes one of its own in `work`, and here there is none: see guarded()
work = tempfile("crazy-data-", dirname(tempdir()))
options(YARF.cache.dir = Sys.getenv("CRAZY_DATA_CACHE", file.path(work, "yarf-functions-cache")), warn = 1) #a new process has the one of run.R that started it
given = sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
benchmarking = dirname(dirname(normalizePath(given)))
source(file.path(benchmarking, "crazy_data", "data.R"))

options_from = function(args){
	opt = list(kind = "both", random = "200", seed = "1", case = NULL, shard = "1/1", cores = "1", timeout = "120", process = if (.Platform$OS.type == "windows") "new" else "fork", out = "crazy_data.csv", child = NULL)
	if (length(args) %% 2 == 1) stop("Each option needs a value.")
	for (i in seq_len(length(args) / 2)){
		key = sub("^--", "", args[2 * i - 1])
		if (!key %in% c(names(opt), "case", "child")) stop("There is no option --", key)
		opt[[key]] = args[2 * i]
	}
	opt
}

# ---- the cases ----

is_random = function(case) grepl("^random-[0-9]+$", case)

core_cases = function(){
	both = c("numbers", "two_classes")
	c(
		paste("X", rep(names(shapes_of_X), each = 2), both, 60, sep = ":"),
		paste("X", "plain", setdiff(names(shapes_of_y), both), 60, sep = ":"),
		paste("X", "plain", rep(both, each = 5), c(1, 2, 3, 5, 10), sep = ":"),
		paste("real", real_names, sep = ":")
	)
}

#the same data and settings for the same name, whatever ran before. The number of a random case is its seed: a sum over the characters, as for the others, is the same for most cases of two runs
seed_of = function(case) if (is_random(case)) as.integer(sub("random-", "", case, fixed = TRUE)) else sum(utf8ToInt(case) * (31 ^ (seq_len(nchar(case)) %% 5))) %% 2^31

make_case = function(case){
	set.seed(seed_of(case), kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
	parts = strsplit(case, ":", fixed = TRUE)[[1]]
	if (parts[1] == "X") return(c(generated(parts[2], parts[3], as.integer(parts[4])), list(settings = list())))
	if (parts[1] == "real") return(c(from_real(parts[2]), list(settings = list())))
	if (!is_random(case)) stop("There is no case \"", case, "\".")
	data = if (runif(1) < 0.3) from_real(sample(real_names, 1)) else {
		generated(sample(names(shapes_of_X), sample(1 : 2, 1)), sample(names(shapes_of_y), 1), sample(c(4, 10, 30, 80, 150), 1))
	}
	c(data, list(settings = random_settings(data$X, data$y)))
}
generated = function(shapes, shape_of_y, n){
	draw_X = function(){
		drawn = lapply(shapes, function(shape) shapes_of_X[[shape]](n))
		X = drawn[[1]]
		for (more in drawn[-1]) for (name in names(more)) X[[if (name %in% names(X)) paste0(name, ".2") else name]] = more[[name]]
		X
	}
	X = draw_X()
	list(X = X, y = shapes_of_y[[shape_of_y]](n, signal_of(X)), new = draw_X(), what = paste0("X: ", paste(shapes, collapse = " + "), "; y: ", shape_of_y, "; n = ", n))
}
from_real = function(name){
	data = real_data(name)
	rows = sample(length(data$y), min(length(data$y), 150))
	X = data$X[rows, , drop = FALSE]
	y = data$y[rows]
	list(X = X, y = if (is.factor(y)) factor(y) else y, new = data$X[sample(nrow(data$X), min(nrow(data$X), 50)), , drop = FALSE], what = paste0("real: ", name))
}

#arguments of YARF() that go together, each with some probability
random_settings = function(X, y){
	n = nrow(X)
	classes = is.factor(y)
	often = function(p) runif(1) < p
	one = function(...) sample(list(...), 1)[[1]]
	column = function() sample(names(X), 1)
	s = list()
	s$honest = if (often(0.2)) TRUE
	s$mtry = if (often(0.3)) one("all", 1)
	s$nodesize = if (often(0.3)) min(one(1, 10, 30), max(1, n - 1))
	s$max_leaves = if (often(0.15)) one(1, 2, 5)
	s$max_depth = if (often(0.15)) one(1, 3)
	s$min_leaf_size = if (often(0.15)) one(2, 5)
	s$factors = if (often(0.4)) "ordered"
	s$split_rule = if (often(0.4)) if (classes) one("extratrees", "entropy") else one("extratrees", "absolute", "rank", if (!anyNA(y) && all(y >= 0)) "poisson" else "extratrees")
	s$num_random_splits = if (identical(s$split_rule, "extratrees") && often(0.5)) 3
	s$redraw_constant = if (often(0.2)) TRUE
	s$no_missing_data_split_rule = if (often(0.2)) "CONDITIONAL_ON_QUANTILE"
	s$replace_missing_data_with_x_j_bar = if (often(0.1)) TRUE
	s$weights = if (often(0.2)) one(rep(1, n), sample(c(0, 1, 2.5), n, TRUE), 10^runif(n, -8, 8), rep(c(1, rep(0, 9)), length.out = n))
	s$class_weights = if (classes && often(0.2)) "balanced"
	s$feature_weights = if (often(0.15)) stats::setNames(runif(ncol(X)) * sample(0 : 1, ncol(X), TRUE, c(0.2, 0.8)), names(X))
	s$always_try = if (often(0.1)) column()
	s$interaction_constraints = if (ncol(X) > 1 && often(0.1)) list(sample(names(X), 2))
	s$feature_penalty = if (is.null(s$honest) && often(0.1)) 0.3
	numbers = names(X)[vapply(X, function(x) is.numeric(x) && !is.matrix(x), logical(1))]
	s$monotone = if (length(numbers) > 0 && !anyNA(y) && (!classes || nlevels(y) == 2) && often(0.15)) stats::setNames(one(1, -1), sample(numbers, 1))
	samples = sample(c("usual", "fraction", "no_replacement", "clusters", "strata", "balanced", "poisson"), 1, prob = c(4, 1, 1, 1, 1, 1, 1))
	if (samples == "fraction") s$sample_fraction = one(0.05, 0.5, if (is.null(s$honest)) 2 else 0.9)
	if (samples == "no_replacement" && is.null(s$honest)) s$replace = FALSE
	if (samples == "clusters") s$clusters = sample(one(2, 5, n), n, TRUE)
	if (samples == "strata") s$strata = sample(one(2, 5), n, TRUE)
	if (samples == "balanced" && classes && !anyNA(y)) s$sample_sizes = "balanced"
	if (samples == "poisson" && is.null(s$honest)) s$poisson_bootstrap = TRUE
	s
}

# ---- one call: what does it do? ----

#errors that come from R or C++ themselves, and not from a check of the arguments
internal = paste(c("subscript out of bounds", "missing value where TRUE/FALSE needed", "argument is of length zero", "argument is not interpretable", "condition has length", "non-conformable", "object '.*' not found",
	"undefined columns", "differing number of rows", "replacement has", "number of items to replace", "invalid '", "invalid (first|type|argument)", "unused argument", "could not find function", "non-numeric", "incorrect number of dimensions",
	"length of 'dimnames'", "attempt to", "cannot allocate", "bad_alloc", "std::", "vector::", "basic_string", "map::at", "unordered_map", "NA/NaN/Inf", "must have (the same|positive) length", "not (compatible|a matrix)", "Not compatible",
	"must be unique|duplicate", "names.* must be the same length", "c\\+\\+ exception", "infinite or missing values", "need finite", "protect\\(\\)", "stack", "wrong (type|sign)", "extent", "is not TRUE", "incorrect length", "zero-length"), collapse = "|")

stop_broken = function(...) stop(structure(class = c("broken", "error", "condition"), list(message = paste0(...), call = NULL)))
must = function(holds, ...) if (!isTRUE(holds)) stop_broken(...)

clean = function(text) substr(gsub("\\s+", " ", trimws(text)), 1, 300)

run_call = function(call, fun){
	warnings = character()
	start = proc.time()[["elapsed"]]
	status = "ok"
	message = ""
	tryCatch(
		withCallingHandlers(utils::capture.output(fun()), warning = function(w){
			warnings <<- c(warnings, conditionMessage(w))
			invokeRestart("muffleWarning")
		}),
		broken = function(e){
			status <<- "broken"
			message <<- conditionMessage(e)
		},
		error = function(e){
			message <<- conditionMessage(e)
			status <<- if (grepl(internal, message) && !grepl("^Assertion on", message)) "internal_error" else "refused"
		}
	)
	#a warning about missing predictions is what a user needs to know
	if (status == "broken" && grepl("without a warning", message) && any(grepl("no (out-of-bag )?prediction|no known response|not (all )?trees|missing|are NA|is NA", warnings))) status = "explained"
	#warnings of R itself, from arithmetic that went wrong
	odd = grep("NaNs produced|NAs introduced|no non-missing arguments|longer (object|argument)|not a multiple|coercing|number of items", warnings, value = TRUE)
	if (status == "ok" && length(odd) > 0){
		status = "internal_warning"
		message = odd[1]
	}
	data.frame(call = call, status = status, message = clean(message), warnings = clean(paste(unique(warnings), collapse = " | ")), seconds = round(proc.time()[["elapsed"]] - start, 2))
}

# ---- all calls of a case ----

run_case = function(case, record){
	data = make_case(case)
	X = data$X; y = data$y; new = data$new; settings = data$settings
	classes = is.factor(y)
	known = y[!is.na(y)]
	if (anyNA(y)) settings$allow_missingness_in_y = TRUE
	fit = function(..., num_trees = 15, seed = 1) do.call(YARF, utils::modifyList(c(list(X = X, y = y, num_trees = num_trees, seed = seed, verbose = FALSE), settings), list(...)))
	try_call = function(name, fun) record(name, fun)
	set_YARF_num_cores(1)

	mod = NULL
	try_call("fit", function() mod <<- fit())
	if (is.null(mod)) return(invisible())
	#only columns without any value may be left out, if missing values are imputed
	try_call("columns", function(){
		known_columns = names(X)[!vapply(X, function(x) all(is.na(if (is.factor(x)) as.character(x) else x)), logical(1))] #a level NA is a missing value
		must(all(known_columns %in% names(mod$X)), "the model has left out ", sum(!(known_columns %in% names(mod$X))), " columns that have values")
	})

	response = function(m, data = X) predict(m, data)
	values = function(m, data = X) if (classes) predict(m, data, type = "prob") else predict(m, data)
	size = if (classes) 1 else max(abs(known), 0)
	near = function(a, b, tolerance = 1e-8) if (is.factor(a) || is.factor(b)) identical(as.character(a), as.character(b)) else length(a) == length(b) && identical(is.na(as.vector(a)), is.na(as.vector(b))) && all(as.vector(a) == as.vector(b) | abs(as.vector(a) - as.vector(b)) <= tolerance * size, na.rm = TRUE)
	in_range = function(x, what){
		must(!anyNA(x), what, ": ", sum(is.na(x)), " of ", length(x), " are missing, without a warning")
		must(all(x >= min(known) - 1e-9 * size & x <= max(known) + 1e-9 * size), what, " are outside the range of y")
	}
	probabilities = function(p, what){
		must(!anyNA(p), what, ": ", sum(is.na(p)), " of ", length(p), " are missing, without a warning")
		must(all(p >= 0 & p <= 1 + 1e-9), what, " are not between 0 and 1")
		must(all(abs(rowSums(p) - 1) < 1e-8), what, " do not add up to 1")
	}
	#if some responses are missing, leaves may know none
	check_predictions = function(data, what){
		p = response(mod, data)
		must(length(p) == nrow(data), what, ": ", length(p), " predictions for ", nrow(data), " rows")
		if (anyNA(y)) p = p[!is.na(p)]
		if (classes){
			must(is.factor(p) && identical(levels(p), levels(y)) && !anyNA(p), what, ": the classes are not those of y, or missing")
			q = values(mod, data)
			if (anyNA(y)) q = q[stats::complete.cases(q), , drop = FALSE]
			probabilities(q, paste("probabilities for", what))
		} else if (length(p) > 0) in_range(p, what)
	}
	no_rows = nrow(new) == 0

	# --- predictions ---
	try_call("predict", function() check_predictions(X, "predictions for the training data"))
	try_call("predict new", function() check_predictions(new, "predictions for new data"))
	try_call("predict odd rows", function(){
		all_missing = new
		all_missing[] = lapply(new, function(x) replace(x, TRUE, NA))
		check_predictions(all_missing, "predictions for missing data")
		extreme = new
		for (j in seq_along(new)) if (is.double(new[[j]]) && is.null(attributes(new[[j]]))) extreme[[j]] = rep_len(c(Inf, -Inf, 1e308, -0, NaN), nrow(new))
		check_predictions(extreme, "predictions for extreme data")
	})
	try_call("predict in another order", function(){
		all = values(mod)
		order = sample(nrow(X))
		must(near(values(mod, X[order, , drop = FALSE]), if (classes) all[order, , drop = FALSE] else all[order], 0), "the predictions depend on the order of the rows")
		one = values(mod, X[1, , drop = FALSE])
		must(near(one, if (classes) all[1, ] else all[1], 0), "the prediction for a row depends on the other rows")
	})
	try_call("predict with more columns", function(){
		more = cbind(data.frame(not.in.the.model = seq_len(nrow(X))), X)
		names(more) = c("not.in.the.model", names(X))
		must(near(values(mod, more), values(mod), 0), "another column in new data changes the predictions")
	})
	try_call("out-of-bag", function(){
		oob = mod$y_oob
		must(length(oob) == nrow(X), "there are ", length(oob), " out-of-bag predictions for ", nrow(X), " rows")
		oob = oob[!is.na(oob)]
		if (!classes && length(oob) > 0) in_range(oob, "out-of-bag predictions")
		if (!classes && any(!is.na(mod$y_oob) & !is.na(y) & (if (is.null(settings$weights)) 1 else settings$weights) > 0) && all(is.finite(known)) && size < 1e150) must(is.finite(mod$rmse_oob), "the out-of-bag RMSE is ", format(mod$rmse_oob))
	})
	#the leaves of honest trees may have no observation in the half that estimates them
	if (is.null(settings$honest)) try_call("nodes", function() for (t in seq_len(mod$num_trees)){
		sizes = YARF:::engine("tree_nodes", mod, list(tree = t))$size
		must(all(sizes > 0), "a tree has ", sum(sizes == 0), " nodes without observations")
	})
	try_call("print, summary, plot", function(){
		grDevices::pdf(NULL)
		on.exit(grDevices::dev.off())
		print(mod); print(summary(mod)); plot(mod)
	})

	# --- the same model in another way ---
	same = function(other, what) must(near(values(other), values(mod), 0), what, " predicts something else")
	try_call("same seed", function() same(fit(), "a model with the same seed"))
	try_call("three threads", function(){
		on.exit(set_YARF_num_cores(1))
		set_YARF_num_cores(3)
		other = fit()
		same(other, "a model made by three threads")
		must(near(other$y_oob, mod$y_oob, 0), "out-of-bag predictions depend on the number of threads")
	})
	try_call("export and import", function(){
		file = tempfile(fileext = ".yarf")
		on.exit(unlink(file))
		YARF_export(mod, file)
		back = YARF_import(file)
		same(back, "the model from a file")
		must(near(back$y_oob, mod$y_oob, 0), "the model from a file has other out-of-bag predictions")
		if (!no_rows) must(near(values(back, new), values(mod, new), 0), "the model from a file predicts something else for new data")
	})
	try_call("serialize", function(){
		file = tempfile(fileext = ".rds")
		on.exit(unlink(file))
		other = fit()
		YARF_serialize(other)
		saveRDS(other, file)
		same(readRDS(file), "the model from an RDS file")
	})
	try_call("duplicate", function() same(yarf_duplicate(mod), "a duplicate"))
	try_call("add trees", function() if (is.null(settings$feature_penalty)) same(YARF_add_trees(fit(num_trees = 10), 5), "a model of 10 + 5 trees"))
	try_call("merge", function(){
		merged = YARF_merge(mod, fit(seed = 2))
		must(merged$num_trees == 30, "a merged model has ", merged$num_trees, " trees and not 30")
		p = values(merged)
		if (!anyNA(y)) if (classes) probabilities(p, "probabilities of a merged model") else in_range(p, "predictions of a merged model")
	})
	#twice the feature is exact in floating point, unless it is very large or small
	try_call("scaled features", function(){
		numbers = vapply(X, function(x) is.double(x) && is.null(attributes(x)) && all(abs(x[is.finite(x) & x != 0]) < 1e300) && all(abs(x[is.finite(x) & x != 0]) > 1e-290), logical(1))
		if (!any(numbers)) return()
		X2 = X
		X2[numbers] = lapply(X[numbers], function(x) 2 * x)
		must(near(values(fit(X = X2), X2), values(mod), 0), "the predictions change if features are multiplied by 2")
	})

	#and so are responses times a power of 2. If their squares are too large or small, YARF must say so
	if (!classes) try_call("scaled responses", function() for (k in c(-600, 500, 600)){
		if (is.null(settings$split_rule) && is.null(settings$weights) && all(known == 0 | abs(known) > 1e-100 & abs(known) < 1e100)){
			scaled = tryCatch(predict(fit(y = y * 2^k), X), error = function(e) if (grepl("too (large|close)", conditionMessage(e))) NULL else stop(e))
			if (!is.null(scaled)) must(near(scaled / 2^k, values(mod), 1e-7), "the predictions change if responses are multiplied by 2^", k)
		}
	})

	# --- more about predictions ---
	try_call("SHAP", function(){
		shap = predict(mod, X, type = "shap")
		total = if (classes) apply(shap, c(1, 3), sum) + rep(attr(shap, "baseline"), each = nrow(X)) else attr(shap, "baseline") + rowSums(shap)
		p = values(mod)
		if (anyNA(y)) return()
		must(!anyNA(shap), "some SHAP values are missing, without a warning")
		must(near(total, p, 1e-7), "SHAP values do not add up to the predictions")
	})
	try_call("Local MDI+", function() predict(mod, X, type = "mdi_plus"))
	try_call("standard errors", function(){
		se = suppressWarnings(if (classes) predict(mod, X, type = "prob", se = TRUE) else predict(mod, X, se = TRUE))$se.fit
		must(all(se >= 0, na.rm = TRUE), "some standard errors are negative")
		must(!any(is.infinite(se)) || size > 1e150, "some standard errors are infinite")
	})
	try_call("conformal", function(){
		found = predict(mod, X, interval = "conformal", level = 0.8)
		if (!classes) must(all(found[, "lwr"] <= found[, "upr"], na.rm = TRUE), "conformal intervals: a lower limit is above the upper one")
	})
	if (!classes){
		try_call("quantiles", function(){
			q = predict(mod, X, type = "quantiles", quantiles = c(0, 0.1, 0.5, 0.9, 1))
			if (anyNA(y)) q = q[stats::complete.cases(q), , drop = FALSE]
			must(!anyNA(q), "some quantiles are missing, without a warning")
			if (nrow(q) > 0){
				must(all(q[, -1] >= q[, -5]), "quantiles are not in order")
				in_range(q, "quantiles")
			}
		})
		try_call("out-of-bag intervals", function(){
			found = predict(mod, X, interval = "oob", level = 0.8)
			must(all(found[, "lwr"] <= found[, "upr"], na.rm = TRUE), "out-of-bag intervals: a lower limit is above the upper one")
		})
	}

	# --- what matters ---
	for (type in c("permutation", "conditional", "sobol", "impurity", "impurity_oob", "mdi_plus")) try_call(paste("importance", type), function(){
		table = (if (type %in% c("permutation", "conditional")) YARF_importance(mod, type = type, seed = 1) else YARF_importance(mod, type = type))$table
		must(nrow(table) == ncol(mod$X), "the table has ", nrow(table), " rows for ", ncol(mod$X), " columns")
		must(!any(is.infinite(table$importance)) || size > 1e150, "an importance is infinite")
	})
	try_call("interactions", function() YARF_interactions(mod, num_iterations = 2, num_bootstraps = 3, num_intersections = 50, seed = 1))
	try_call("select", function() YARF_select(mod, max_rounds = 5, seed = 1))
	try_call("variable counts", function(){
		must(all(query_variable_counts(mod) >= 0), "a count is negative")
		query_variable_proportions_across_trees(mod)
	})
	try_call("proximity", function(){
		leaf = YARF_proximity(mod)
		must(!anyNA(leaf) && all(leaf >= 0 & leaf <= 1 + 1e-9), "proximities are not between 0 and 1")
		must(isTRUE(all.equal(leaf, t(leaf), check.attributes = FALSE)) && all(abs(diag(leaf) - 1) < 1e-9), "proximities are not symmetric with 1 in the diagonal")
		YARF_proximity(mod, type = "oob")
		YARF_proximity(mod, type = "gap")
	})
	try_call("outliers", function() YARF_outliers(mod))
	if (nrow(X) > 3) try_call("map", function() YARF_map(mod))
	try_call("rules", function() if (!classes || nlevels(y) == 2) predict(YARF_rules(mod, num_trees = 30, num_folds = 3, seed = 1), X))
	try_call("tune", function() YARF_tune(X, y, num_trees = 20, seed = 1, verbose = FALSE, allow_missingness_in_y = anyNA(y)))

	# --- changed models. They share trees with the copy that they are made from, so each has its own ---
	if (classes){
		try_call("calibrate", function() probabilities_of(YARF_calibrate(fit()), X, y, probabilities))
		try_call("threshold", function(){
			p = predict(YARF_threshold(fit()), X)
			must(identical(levels(p), levels(y)), "the classes with a threshold are not those of y")
		})
		if (nlevels(y) == 2) try_call("ROC", function() YARFROC(X, y, num_trees = 15, seed = 1, verbose = FALSE, plot = FALSE))
	} else {
		try_call("shrink", function() if (!anyNA(y)) in_range(predict(YARF_shrink(fit()), X), "predictions of a shrunk forest"))
		try_call("trim", function() if (!anyNA(y)) in_range(predict(prune_YARF_model(fit(), prune = "alpha"), X), "predictions of a trimmed forest"))
		others = function(m, predictions, what){
			p = predictions(m)
			must(length(p) == nrow(X), what, ": ", length(p), " predictions for ", nrow(X), " rows")
			must(all(is.finite(p)), what, ": ", sum(!is.finite(p)), " predictions are missing or infinite, without a warning")
		}
		try_call("boost once", function() others(YARF_boost_once(X, y, num_trees = 15, seed = 1, verbose = FALSE, allow_missingness_in_y = anyNA(y)), function(m) predict(m, X), "boosting"))
		try_call("offset", function(){
			warned = FALSE
			mod = withCallingHandlers(YARF_offset(X, y, num_trees = 15, penalty_trees = 5, seed = 1, verbose = FALSE, allow_missingness_in_y = anyNA(y)),
				warning = function(w) if (grepl("The forest has no prediction for", conditionMessage(w))) warned <<- TRUE)
			if (!warned) others(mod, function(m) predict(m, X), "offset")
		})
		clusters = rep(1 : max(2, nrow(X) %/% 5), length.out = nrow(X))
		try_call("mixed", function() others(YARF_mixed(X, y, clusters, max_iterations = 8, num_folds = 0, num_trees = 15, seed = 1), function(m) predict(m, X, clusters), "mixed effects"))
	}
	invisible()
}
probabilities_of = function(mod, X, y, check){
	p = predict(mod, X, type = "prob")
	if (!anyNA(y)) check(p, "corrected probabilities")
}

# ---- each case in a process of its own, which may crash or hang ----

# `base` is the beginning of the names of its files: .rows, .now (the call that runs), .pid and .done, which is there if it came to its end
run_recorded = function(case, base){
	cat(Sys.getpid(), file = paste0(base, ".pid"))
	record = function(call, fun){
		cat(call, file = paste0(base, ".now"))
		row = run_call(call, fun)
		utils::write.table(row, paste0(base, ".rows"), append = TRUE, sep = ",", col.names = FALSE, row.names = FALSE, qmethod = "double", fileEncoding = "UTF-8")
	}
	setup = tryCatch({run_case(case, record); ""}, error = conditionMessage)
	writeLines(setup, paste0(base, ".done"))
}

#both return whether the time was over, and the seconds
in_fork = function(case, base, timeout){
	started = proc.time()[["elapsed"]]
	job = parallel::mcparallel({
		own = tempdir(check = TRUE) #a new one, as there is none
		stopifnot(dirname(own) == normalizePath(work))
		run_recorded(case, base)
		unlink(own, recursive = TRUE)
		TRUE
	}, silent = FALSE)
	result = NULL
	repeat {
		left = timeout - (proc.time()[["elapsed"]] - started)
		if (left <= 0) break
		result = parallel::mccollect(job, wait = FALSE, timeout = min(left, 5))
		if (!is.null(result)) break
	}
	if (is.null(result)) tools::pskill(job$pid, tools::SIGKILL)
	if (is.null(result) || !isTRUE(result[[1]])) suppressWarnings(parallel::mccollect(job))
	list(late = is.null(result), seconds = proc.time()[["elapsed"]] - started)
}
#runs in the workers of a cluster, which have nothing of this file
in_new_process = function(k, cases, bases, timeout, script){
	started = proc.time()[["elapsed"]]
	log = paste0(bases[k], ".log")
	status = suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c(shQuote(script), "--case", shQuote(cases[k]), "--child", shQuote(bases[k])), stdout = log, stderr = log, timeout = timeout))
	list(late = status == 124, seconds = proc.time()[["elapsed"]] - started, status = status)
}
environment(in_new_process) = globalenv()

rows_of = function(case, base, timeout, ended){
	force(ended) #the case runs here, if it is forked, and writes the files
	file = paste0(base, ".rows")
	now = paste0(base, ".now")
	done = paste0(base, ".done")
	columns = c("call", "status", "message", "warnings", "seconds")
	rows = if (file.exists(file)) utils::read.csv(file, header = FALSE, col.names = columns, colClasses = c(rep("character", 4), "numeric"), na.strings = character(), fileEncoding = "UTF-8")
	last = if (file.exists(now)) readLines(now, warn = FALSE) else "data"
	bad = function(status, message) data.frame(call = last, status = status, message = message, warnings = "", seconds = round(ended$seconds, 2))
	if (file.exists(done)){
		setup = paste(readLines(done, warn = FALSE), collapse = " ")
		if (nzchar(setup)) rows = rbind(rows, transform(bad("harness_error", clean(setup)), call = "harness"))
	} else if (ended$late){
		rows = rbind(rows, bad("timeout", paste("no result after", timeout, "seconds for the case")))
	} else {
		if (!is.null(ended$status)){ #what it said before it ended is in no other log
			cat("---", case, "ended with status", ended$status, "\n")
			if (file.exists(paste0(base, ".log"))) cat(utils::tail(readLines(paste0(base, ".log"), warn = FALSE), 20), sep = "\n")
		}
		rows = rbind(rows, bad("crash", "the process ended"))
	}
	#what the sanitizers wrote about this process, if YARF was built with them
	log = paste0(Sys.getenv("CRAZY_DATA_SANITIZER_LOG", "no-log"), ".", if (file.exists(paste0(base, ".pid"))) readLines(paste0(base, ".pid"), warn = FALSE) else "no-pid")
	if (file.exists(log)){
		found = unique(grep("runtime error:|ERROR: AddressSanitizer", readLines(log, warn = FALSE), value = TRUE))
		for (text in utils::head(sub("^=+[0-9]+=+", "", found), 20)) rows = rbind(rows, transform(bad("sanitizer", clean(gsub("0x[0-9a-f]+", "0x..", text))), call = "sanitizer"))
	}
	described = tryCatch(make_case(case), error = function(e) list(what = "?", settings = list()))
	show = function(x) if (length(x) > 3) paste0("<", length(x), " values>") else paste(deparse(x, width.cutoff = 200), collapse = "")
	settings = paste(names(described$settings), vapply(described$settings, show, ""), sep = " = ", collapse = ", ")
	unlink(paste0(base, c(".rows", ".now", ".pid", ".done", ".log")))
	cbind(case = case, data = described$what, settings = if (length(described$settings) > 0) settings else "", rows)
}

if (sys.nframe() == 0){
	opt = options_from(commandArgs(TRUE))
	if (!is.null(opt$child)){ #this is the new process of a case
		run_recorded(opt$case, opt$child)
		quit(status = 0)
	}
	stopifnot(opt$process %in% c("fork", "new"))
	cases = if (!is.null(opt$case)) strsplit(opt$case, ",", fixed = TRUE)[[1]] else c(
		if (opt$kind %in% c("core", "both")) core_cases(),
		if (opt$kind %in% c("random", "both")) sprintf("random-%d", as.integer(opt$seed) - 1L + seq_len(as.integer(opt$random)))
	)
	shard = as.integer(strsplit(opt$shard, "/", fixed = TRUE)[[1]])
	cases = cases[seq_along(cases) %% shard[2] == shard[1] %% shard[2]]
	cat(length(cases), "cases\n")
	dir.create(work)
	Sys.setenv(TMPDIR = normalizePath(work))
	timeout = as.numeric(opt$timeout)
	bases = file.path(normalizePath(work, "/"), paste0("case-", seq_along(cases)))
	if (opt$process == "fork"){
		unlink(tempdir(), recursive = TRUE)
		results = parallel::mclapply(seq_along(cases), function(k) rows_of(cases[k], bases[k], timeout, in_fork(cases[k], bases[k], timeout)), mc.cores = as.integer(opt$cores), mc.preschedule = FALSE)
	} else {
		Sys.setenv(CRAZY_DATA_CACHE = getOption("YARF.cache.dir"))
		cluster = parallel::makePSOCKcluster(as.integer(opt$cores))
		ended = parallel::clusterApplyLB(cluster, seq_along(cases), in_new_process, cases, bases, timeout, normalizePath(given, "/"))
		parallel::stopCluster(cluster)
		results = lapply(seq_along(cases), function(k) tryCatch(rows_of(cases[k], bases[k], timeout, ended[[k]]), error = conditionMessage))
	}
	lost = !vapply(results, is.data.frame, logical(1))
	results[lost] = lapply(which(lost), function(i) data.frame(case = cases[i], data = "?", settings = "", call = "harness", status = "harness_error", message = clean(paste(as.character(results[[i]]), collapse = " ")), warnings = "", seconds = 0))
	results = do.call(rbind, results)
	results$system = c(Darwin = "macOS", Linux = "Linux", Windows = "Windows")[[Sys.info()[["sysname"]]]]
	unlink(work, recursive = TRUE)
	utils::write.csv(results, opt$out, row.names = FALSE, fileEncoding = "UTF-8")
	print(table(results$status))
}
