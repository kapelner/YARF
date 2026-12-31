# Fits forests to data with rare classes in several ways, and measures what they get right and wrong on test data, and their time.
#
#   Rscript compare.R --reps 40 --cores 4 --out rare.csv [--data "1% rare;haberman"] [--shard 1/4]
#
# Every fit has one thread, and every repetition of a data set a process of its own. --cores of them run at the same time. summarize.R makes the report.
# The csv has a row for each data set, repetition, method and class.
suppressPackageStartupMessages(library(YARF))

args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
reps = as.integer(arg("reps", 40))
cores = as.integer(arg("cores", 4))
out = arg("out", "rare.csv")
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
benchmarking = file.path(here, "..")
source(file.path(benchmarking, "data_sets.R"))
source(file.path(here, "data.R"))

# the area under the ROC curve: how often an observation of the class has a higher probability than one of another class. Ties count a half
auc = function(p, is_class){
	n = sum(is_class)
	(sum(rank(p)[is_class]) - n * (n + 1) / 2) / (n * sum(!is_class))
}
scores = function(y_hat, p, y){
	do.call(rbind, lapply(levels(y), function(k) data.frame(class = k, recall = mean(y_hat[y == k] == k), precision = if (any(y_hat == k)) mean(y[y_hat == k] == k) else NA, auc = auc(p[, k], y == k),
		test = sum(y == k), error = mean(y_hat != y))))
}
timed = function(f){
	utils::capture.output(seconds <- system.time(result <- suppressWarnings(f()))[["elapsed"]])
	list(model = result, seconds = seconds)
}

# The values were fixed before any result was seen: as in ../settings/settings.R. A threshold uses the forest of another method, whose time counts too.
one_repetition = function(name, rep){
	set.seed(1e6 + 1000 * rep + 700 + match(name, rare_names))
	data = draw_rare(name)
	yarf = function(...) timed(function() YARF(X = data$X, y = data$y, ..., seed = rep, verbose = FALSE))
	then = function(fit, change) {new = timed(function() change(fit$model)); new$seconds = new$seconds + fit$seconds; new}
	fits = list(default = yarf(), balanced = yarf(sample_sizes = "balanced"), class_weights = yarf(class_weights = "balanced"), leaves = yarf(min_leaf_size = 5),
		leaves_class_weights = yarf(min_leaf_size = 5, class_weights = "balanced"))
	fits$threshold = then(fits$default, YARF_threshold)
	fits$balanced_threshold = then(fits$balanced, YARF_threshold)
	fits$leaves_threshold = then(fits$leaves, YARF_threshold)
	fits$calibrated_threshold = then(then(fits$default, YARF_calibrate), YARF_threshold)
	results = lapply(names(fits), function(method) cbind(method = method, seconds = fits[[method]]$seconds,
		scores(predict(fits[[method]]$model, data$X_test), predict(fits[[method]]$model, data$X_test, type = "prob"), data$y_test)))
	# what no forest can beat: the same rule with the true probabilities, and the most likely class
	if (!is.null(data$truth)){
		as_class = function(p) factor(colnames(p)[max.col(p, "first")], levels(data$y))
		results$truth = cbind(method = "truth", seconds = NA, scores(as_class(data$truth), data$truth, data$y_test))
		results$truth_threshold = cbind(method = "truth_threshold", seconds = NA, scores(as_class(sweep(data$truth, 2, colMeans(data$truth), "/")), data$truth, data$y_test))
	}
	result = do.call(rbind, results)
	stopifnot(identical(result$auc[result$method == "threshold"], result$auc[result$method == "default"])) # the threshold cannot change the order of the observations
	cbind(data = name, kind = if (name %in% names(rare_simulated)) "simulated" else "real", n = length(data$y), p = ncol(data$X), repetition = rep, result,
		train = as.vector(table(data$y)[result$class]), version = as.character(utils::packageVersion("YARF")), row.names = NULL)
}

chosen = arg("data", NA)
chosen = if (is.na(chosen)) rare_names else strsplit(chosen, ";", fixed = TRUE)[[1]]
stopifnot(chosen %in% rare_names)
invisible(utils::capture.output(set_YARF_num_cores(1)))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) # of the repetitions
jobs = expand.grid(name = chosen, rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), stringsAsFactors = FALSE)
# This process must never fit a forest or do matrix algebra: threads that were started in it hang in its copies
results = parallel::mclapply(seq_len(nrow(jobs)), function(i) one_repetition(jobs$name[i], jobs$rep[i]), mc.cores = max(2, cores), mc.preschedule = FALSE)
failed = !vapply(results, is.data.frame, logical(1))
if (any(failed)) stop(sum(failed), " of ", length(failed), " repetitions failed, first ", jobs$name[which(failed)[1]], ": ", results[[which(failed)[1]]])
utils::write.csv(do.call(rbind, results), out, row.names = FALSE)
