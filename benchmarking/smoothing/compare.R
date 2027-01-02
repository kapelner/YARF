# Is a smoothed forest better than the forest, than a line through its out-of-bag predictions, and than local linear forests? Two ways to smooth: see prototypes.R.
#
#   Rscript compare.R --reps 20 --cores 2 --out smoothing.csv [--data "steps;automobile"] [--shard 1/4]
#
# Each repetition of a data set has one thread and a process of its own. --cores of them run at the same time. Linux or macOS. summarize.R makes the report.
# YARF_local_linear() is compared only if the installed YARF has it.
suppressPackageStartupMessages(library(YARF))

args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
reps = as.integer(arg("reps", 20))
cores = as.integer(arg("cores", 2))
out = arg("out", "smoothing.csv")
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
benchmarking = file.path(here, "..")
source(file.path(benchmarking, "data_sets.R"))
source(file.path(here, "prototypes.R"))

NUM_TREES = 500
NUM_TESTS = 1000 #observations, or all that there are
LEAVES = c(5, 10, 20, 40) #nodesize; 5 is the default

# --- the data. All of it was fixed before any result was seen ---
simulation = function(f, p = 10, n = 500, sd = 0.5, low = 0) list(f = f, p = p, n = n, sd = sd, low = low)
waves = function(X) 5 * sin(6 * X$V1) * X$V2 + 3 * cos(6 * X$V3)
simulations = list(
	"one peak, 100 rows" = simulation(function(X) 5 + 2 * X$V1 + 12 * exp(-(X$V1 / 0.1)^2), 1, 100, 1, low = -1), #like figure 1 of Liu et al.: smooth here, steep there
	"waves" = simulation(waves), #smooth, without a line for all of the data
	"waves, 100 rows" = simulation(waves, n = 100),
	# here smoothing should not help
	"steps" = simulation(function(X) 3 * ((X$V1 > 0.5) == (X$V2 > 0.5)) + 2 * (X$V3 > 0.3)),
	"noise" = simulation(function(X) 0 * X$V1)
)
regressions = c("Friedman", "Friedman, noisy", "Friedman, 20% missing", "linear, 50 features", "automobile", "triazine", "red wine") #the same data as in ../settings
# fewer rows of these, and more features without an effect, for which RanBu is meant
variants = list("Friedman, 100 rows" = list(of = "Friedman", rows = 100), "red wine, 100 rows" = list(of = "red wine", rows = 100), "Friedman, 100 more features" = list(of = "Friedman", more = 100))

draw_smooth = function(name, rep){
	if (name %in% names(simulations)){
		s = simulations[[name]]
		set.seed(1e6 + 1000 * rep + 700 + match(name, names(simulations)))
		sample_of = function(n){
			X = as.data.frame(matrix(runif(n * s$p, s$low, 1), n))
			list(X = X, y = s$f(X) + rnorm(n, sd = s$sd))
		}
		train = sample_of(s$n)
		test = sample_of(NUM_TESTS)
		return(list(X = train$X, y = train$y, X_test = test$X, y_test = test$y))
	}
	variant = variants[[name]]
	of = if (is.null(variant)) name else variant$of
	set.seed(1e6 + 1000 * rep + number_of_data(of))
	data = draw(of)
	rows = seq_len(min(NUM_TESTS, length(data$y_test)))
	data$X_test = data$X_test[rows, , drop = FALSE]
	data$y_test = data$y_test[rows]
	if (!is.null(variant$rows)){
		fewer = if (of %in% names(real)) sample(length(data$y), variant$rows) else seq_len(variant$rows) #real data are in the order of their file
		data$X = data$X[fewer, , drop = FALSE]
		data$y = data$y[fewer]
	}
	if (!is.null(variant$more)){
		add = function(X){
			more = as.data.frame(matrix(runif(nrow(X) * variant$more), nrow(X)))
			names(more) = paste0("more", seq_len(variant$more))
			cbind(X, more)
		}
		data$X = add(data$X)
		data$X_test = add(data$X_test)
	}
	data
}

fit_once = function(name, rep){
	data = draw_smooth(name, rep)
	result = NULL
	# seconds of the processor, not of the clock, as other fits run at the same time
	timed = function(f){
		seconds = sum(system.time(utils::capture.output(model <- suppressMessages(f())))[c("user.self", "sys.self")])
		list(model = model, seconds = seconds)
	}
	# before: the seconds of what it needs
	add = function(method, fit, predictions, y_oob, setting = NA, before = 0){
		new = timed(function() as.numeric(predictions(data$X_test)))
		result <<- rbind(result, data.frame(data = name, repetition = rep, method = method, rmse = sqrt(mean((data$y_test - new$model)^2)), rmse_oob = sqrt(mean((data$y - y_oob)^2, na.rm = TRUE)), setting = setting,
			seconds = fit$seconds + before, seconds_predict = 1000 * new$seconds / length(data$y_test), n = length(data$y), version = as.character(utils::packageVersion("YARF"))))
	}
	new_forest = function(...) timed(function() YARF(data$X, data$y, seed = rep, verbose = FALSE, ...))
	add_forest = function(method, forest, ...) add(method, forest, function(X) predict(forest$model, X), forest$model$y_oob, ...)
	add_smooth = function(method, forest, f){
		smooth = timed(f)
		add(method, smooth, smooth$model$predict, smooth$model$y_oob, smooth$model$setting, forest$seconds)
		smooth
	}

	forest = new_forest(num_trees = NUM_TREES)
	add_forest("forest", forest)
	line = line_through(data$y, forest$model$y_oob)
	add("line", forest, function(X) on_line(line, predict(forest$model, X)), line_oob(data$y, forest$model$y_oob), line[2])
	forests = c(list(forest), lapply(LEAVES[-1], function(nodesize) new_forest(num_trees = NUM_TREES, nodesize = nodesize)))
	best = which.min(vapply(forests, function(fit) fit$model$rmse_oob, 1))
	add_forest("leaves", forests[[best]], LEAVES[best], sum(vapply(forests[-best], function(fit) fit$seconds, 1)))

	trees = timed(function() trees_of(forest$model))
	with_trees = list(seconds = forest$seconds + trees$seconds)
	kernel = add_smooth("kernel", with_trees, function() smoothing_kernel(forest$model, trees = trees$model))
	# these need the same errors for their widths, so their times are too long rather than too short
	with_errors = list(seconds = with_trees$seconds + kernel$seconds)
	add_smooth("kernel_no_line", with_errors, function() smoothing_kernel(forest$model, line = FALSE, trees = trees$model, errors = kernel$model$errors))
	add_smooth("kernel_features", with_errors, function() smoothing_kernel(forest$model, "features", trees = trees$model, errors = kernel$model$errors))
	add_smooth("ranbu_forest", forest, function() smoothing_ranbu(forest$model))
	add_smooth("ranbu_forest_line", forest, function() smoothing_ranbu(forest$model, line = TRUE))

	# as in the papers: 10 trees with a width for each tree and feature, and 50 trees with at most 5 splits on the way to a leaf
	ten = new_forest(num_trees = 10)
	add_forest("ten_trees", ten)
	add_smooth("ten_trees_kernel", ten, function() smoothing_kernel(ten$model, "trees"))
	bushes = new_forest(num_trees = 50, max_depth = 6) #the root has depth 1
	add_forest("bushes", bushes)
	add_smooth("ranbu", bushes, function() smoothing_ranbu(bushes$model, h = 0.2))
	add_smooth("ranbu_chosen", bushes, function() smoothing_ranbu(bushes$model))

	offset = timed(function() YARF_offset(data$X, data$y, num_trees = NUM_TREES, seed = rep, verbose = FALSE))
	add("offset", offset, function(X) predict(offset$model, X), offset$model$y_oob, offset$model$penalty)
	if ("YARF_local_linear" %in% getNamespaceExports("YARF")){
		local = timed(function() getExportedValue("YARF", "YARF_local_linear")(forest$model))
		add("local", local, function(X) predict(local$model, X), local$model$y_oob, local$model$penalty, forest$seconds)
	}
	result
}

names_of_data = c(names(simulations), regressions, names(variants))
chosen = arg("data", NA)
if (!is.na(chosen)){
	chosen = strsplit(chosen, ";", fixed = TRUE)[[1]]
	stopifnot(chosen %in% names_of_data)
	names_of_data = chosen
}
invisible(utils::capture.output(set_YARF_num_cores(1)))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) #of the repetitions
jobs = expand.grid(data = names_of_data, rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), stringsAsFactors = FALSE)
# f(i) for each i, each in a new process. mclapply() makes none for one core. This process must never do any matrix algebra, not even in draw(): some libraries for it start threads,
# and in a copy of a process that has them they hang.
apart = function(is, f, cores){
	if (cores > 1) parallel::mclapply(is, f, mc.cores = cores, mc.preschedule = FALSE) else lapply(is, function(i) parallel::mccollect(parallel::mcparallel(f(i)))[[1]])
}
results = apart(seq_len(nrow(jobs)), function(i) fit_once(jobs$data[i], jobs$rep[i]), cores)
failed = !vapply(results, is.data.frame, logical(1))
if (any(failed)){
	first = which(failed)[1]
	stop(sum(failed), " of ", length(failed), " fits failed, first ", jobs$data[first], ": ", results[[first]])
}
utils::write.csv(do.call(rbind, results), out, row.names = FALSE)
