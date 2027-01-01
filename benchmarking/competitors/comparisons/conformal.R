# predict(interval = "conformal") against coverforest, a Python package: the coverage of intervals and of sets of classes of level 90% for new observations, and how wide or large they are. The data are those of ../conformal without missing values and factors,
# which coverforest does not take.
LEVEL = 0.9
# sets: a logical matrix with a column for each class, in the order of the levels
judge_sets = function(y, sets){
	size = rowSums(sets)
	c(coverage = mean(sets[cbind(seq_along(y), as.integer(y))]), size = mean(size), one_class = mean(size == 1), empty = mean(size == 0))
}
judge = function(time, d, found) fitted_by(time, if (is.factor(d$y)) judge_sets(d$y_test, found) else judge_intervals(d$y_test, found[, 1], found[, 2], LEVEL))
of_yarf = function(d, rep){
	time = timed(predict(YARF(d$X, d$y, seed = rep, verbose = FALSE), d$X_test, interval = "conformal", level = LEVEL))
	judge(time, d, if (is.factor(d$y)) time$result[, levels(d$y)] else time$result[, c("lwr", "upr")])
}
of_coverforest = function(d, rep, arguments){
	folder = tempfile("coverforest")
	dir.create(folder)
	classes = is.factor(d$y)
	numbers = function(data, file) utils::write.table(format(as.matrix(data), digits = 17, trim = TRUE), file.path(folder, file), sep = ",", row.names = FALSE, col.names = FALSE, quote = FALSE)
	numbers(cbind(d$X, if (classes) as.integer(d$y) - 1 else d$y), "train.csv")
	numbers(d$X_test, "test.csv")
	# JSON without another package. The arguments are numbers, words, TRUE or FALSE
	json = function(x) paste0("{", paste0("\"", names(x), "\": ", vapply(x, function(value) if (is.character(value)) paste0("\"", value, "\"") else if (is.logical(value)) tolower(value) else as.character(value), ""), collapse = ", "), "}")
	writeLines(paste0("{\"task\": \"", if (classes) "classes" else "regression", "\", \"level\": ", LEVEL, ", \"seed\": ", rep, ", \"arguments\": ", if (length(arguments) == 0) "{}" else json(arguments), "}"), file.path(folder, "settings.json"))
	said = suppressWarnings(system2(python(), c("-I", shQuote(file.path(here, "conformal.py")), shQuote(folder)), stdout = TRUE, stderr = TRUE))
	if (!is.null(attr(said, "status"))) stop(paste(utils::tail(said, 2), collapse = " "))
	found = as.matrix(utils::read.csv(file.path(folder, "result.csv"), header = FALSE))
	stopifnot(nrow(found) == length(d$y_test))
	spent = readLines(file.path(folder, "time.json"), warn = FALSE)
	number = function(name) as.numeric(sub(paste0(".*\"", name, "\": ([0-9.e+-]+).*"), "\\1", spent))
	judge(list(seconds = number("seconds"), elapsed = number("elapsed")), d, if (classes) found > 0.5 else found)
}
# Only data with numbers and without missing values
numeric_data = function(name) function(){
	data = draw(name)
	stopifnot(vapply(data$X, is.numeric, NA), !anyNA(data$X), !anyNA(data$X_test))
	data
}
comparison = list(
	title = "`predict(interval = \"conformal\")` and coverforest", reps = 30, limit = 900, level = LEVEL,
	data = c(
		lapply(stats::setNames(nm = c("Friedman", "Friedman, noisy", "linear, 50 features", "red wine")), numeric_data),
		list(
			"small n (30)" = with_noise(function(X) rnorm(nrow(X)), n = 30),
			"heavy tails" = with_noise(function(X) 3 * stats::rt(nrow(X), 2)),
			"heteroscedastic" = with_noise(function(X) rnorm(nrow(X), sd = 0.5 + 4.5 * X[, 2]), mean_of = function(X) 10 * X[, 1] + 5 * X[, 3])
		),
		lapply(stats::setNames(nm = c("Friedman, 2 classes", "Friedman, 4 classes", "sonar", "ionosphere", "parkinsons", "transfusion")), numeric_data)
	),
	methods = list(
		"YARF" = list(package = "YARF", fit = of_yarf),
		# CV+ with 5 folds and 5 trees for each, and for classes a random score with a penalty that it chooses
		"coverforest" = list(package = "coverforest", fit = function(d, rep) of_coverforest(d, rep, list())),
		# the method of YARF, jackknife+-after-bootstrap, with as many trees, the same mtry and size of nodes. Its score for classes stays as it is, with the random part, as without it nearly all sets have all classes: see ../conformal
		"coverforest, settings of YARF" = list(package = "coverforest", fit = function(d, rep) of_coverforest(d, rep, c(
			list(n_estimators = 500, method = "bootstrap", resample_n_estimators = FALSE, max_features = usual_mtry(d$X, d$y)),
			if (!is.factor(d$y)) list(min_samples_split = 5))))
	),
	pairs = list(c("YARF", "coverforest"), c("YARF", "coverforest, settings of YARF")),
	measures = list(
		coverage = list(label = "coverage, %", better = "level", scale = "points"),
		width = list(label = "width of the intervals", better = "neither", scale = "percent"),
		interval_score = list(label = "interval score", better = "lower", scale = "percent"),
		size = list(label = "classes in a set", better = "neither", scale = "plain"),
		one_class = list(label = "sets with one class, %", better = "neither", scale = "points"),
		empty = list(label = "empty sets, %", better = "neither", scale = "points")
	)
)
