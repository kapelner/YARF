# Factors with many levels and 0/1 columns: is it better to draw features again until one varies in the node, redraw_constant = TRUE? Fits four forests to the same training data and measures their errors on test data.
#
#   Rscript compare.R --reps 20 --cores 4 --out fits.csv --cache data [--data "adult;nursery"] [--rows 2000,8000] [--shard 1/4]
#
# Every fit has one thread; --cores of them run at the same time. The data are downloaded to --cache (data.R). summarize.R makes the report.
suppressPackageStartupMessages(library(YARF))

args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
reps = as.integer(arg("reps", 20))
cores = as.integer(arg("cores", 4))
out = arg("out", "fits.csv")
cache = arg("cache", "data")
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
source(file.path(here, "data.R"))

NUM_TREES = 200
MAX_TEST = 5000
# The large samples take most of the time, so they get fewer repetitions
rows = as.integer(strsplit(arg("rows", "2000,8000"), ",", fixed = TRUE)[[1]])
reps_of = function(n) if (n > 2000) max(2, ceiling(reps / 4)) else reps
forests = list(
	default = function(yarf) yarf("YARF"),
	redraw = function(yarf) yarf("YARF", redraw_constant = TRUE),
	tuned = function(yarf) yarf("YARF_tune", tune = c("mtry", "nodesize"))$model,
	tuned_redraw = function(yarf) yarf("YARF_tune", tune = c("mtry", "nodesize", "redraw_constant"))$model
)

chosen = arg("data", NA)
chosen = if (is.na(chosen)) names(factor_data) else strsplit(chosen, ";", fixed = TRUE)[[1]]
stopifnot(chosen %in% names(factor_data))
data_sets = stats::setNames(lapply(chosen, load_data, folder = cache), chosen)
invisible(utils::capture.output(set_YARF_num_cores(1)))

fit_once = function(name, n, rep, forest){
	data = data_sets[[name]]
	all = length(data$y)
	n_used = min(n, floor(3 / 4 * all))
	set.seed(1e6 + 1000 * rep + match(name, names(factor_data))) #the same rows for all forests, and those of the small sample are among those of the large one
	order = sample(all)
	train = order[seq_len(n_used)]
	test = utils::tail(order, min(MAX_TEST, all - n_used))
	yarf = function(with, ...) getExportedValue("YARF", with)(X = data$X[train, ], y = data$y[train], ..., num_trees = NUM_TREES, seed = rep, verbose = FALSE)
	seconds = system.time(utils::capture.output(mod <- forests[[forest]](yarf)))
	y = data$y[test]
	regression = is.numeric(y)
	y_hat = predict(mod, data$X[test, ])
	brier = NA
	if (!regression){
		probabilities = predict(mod, data$X[test, ], type = "prob")
		brier = mean(rowSums((probabilities - outer(as.character(y), colnames(probabilities), "=="))^2))
	}
	data.frame(data = name, task = if (regression) "regression" else "classification", n = n_used, rows = n, rep = rep, forest = forest, error = if (regression) sqrt(mean((y_hat - y)^2)) else mean(as.character(y_hat) != as.character(y)),
		brier = brier, seconds = sum(seconds[c("user.self", "sys.self")]), leaves = mean(get_tree_num_nodes_leaves_max_depths(mod)$num_leaves), mtry = mod$forest$settings$mtry, nodesize = mod$forest$settings$nodesize,
		redraw_constant = isTRUE(mod$redraw_constant), version = as.character(utils::packageVersion("YARF")))
}

shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) #of the repetitions
jobs = expand.grid(forest = names(forests), name = chosen, n = sort(rows, decreasing = TRUE), rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), stringsAsFactors = FALSE)
sizes = vapply(data_sets, function(data) length(data$y), integer(1))
fits_in = function(name, n) n <= 3 / 4 * sizes[[name]] || n == min(rows) #a small data set is used once, with three quarters of its rows
jobs = jobs[mapply(function(name, n, rep) rep <= reps_of(n) && fits_in(name, n), jobs$name, jobs$n, jobs$rep), ]
results = parallel::mclapply(seq_len(nrow(jobs)), function(i) fit_once(jobs$name[i], jobs$n[i], jobs$rep[i], jobs$forest[i]), mc.cores = cores, mc.preschedule = FALSE)
failed = !vapply(results, is.data.frame, logical(1))
if (any(failed)){
	first = which(failed)[1]
	stop(sum(failed), " of ", length(failed), " fits failed, first ", jobs$name[first], ", ", jobs$forest[first], ": ", results[[first]])
}
utils::write.csv(do.call(rbind, results), out, row.names = FALSE)
