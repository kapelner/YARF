# Fits one R package once, for run.py. Only the calls of the package are timed.
job <- jsonlite::fromJSON(commandArgs(trailingOnly = TRUE)[1])
suppressPackageStartupMessages(library(job$package, character.only = TRUE))

read_data <- function(part, n) {
	X <- matrix(readBin(file.path(job$data, paste0("X_", part, ".bin")), "double", n * job$p), n)
	colnames(X) <- paste0("x", seq_len(job$p))
	list(X = as.data.frame(X), y = readBin(file.path(job$data, paste0("y_", part, ".bin")), "double", n))
}
status_mb <- function(field) {
	line <- grep(paste0("^", field, ":"), readLines("/proc/self/status"), value = TRUE)
	as.numeric(gsub("[^0-9]", "", line)) / 1024
}
seconds <- function(expr) system.time(expr)[["elapsed"]]

train <- read_data("train", job$n)
test <- read_data("test", job$n_test)
classification <- job$task == "classification"
y <- if (classification) factor(train$y) else train$y
set.seed(job$seed)

# Every package splits a node with at least min_split observations, whatever the size of the daughters
if (job$package == "YARF") {
	invisible(capture.output(set_YARF_num_cores(job$threads)))
	fit_model <- function() YARF(train$X, y, num_trees = job$num_trees, mtry = job$mtry, nodesize = job$min_split,
		seed = job$seed, calculate_oob_error = FALSE, verbose = FALSE)
	predict_model <- function(m) predict(m, test$X)
	# the share of the votes for class 1
	prob <- function(m) rowMeans(matrix(as.character(YARF_predict_all_trees(m, test$X)) == "1", job$n_test))
	leaves <- function(m) mean(get_tree_num_nodes_leaves_max_depths(m)$num_leaves)
} else if (job$package == "ranger") {
	fit_model <- function() ranger(x = train$X, y = y, num.trees = job$num_trees, mtry = job$mtry, min.node.size = job$min_split - 1,
		num.threads = job$threads, seed = job$seed, oob.error = FALSE, verbose = FALSE)
	predict_model <- function(m) predict(m, test$X, num.threads = job$threads)$predictions
	prob <- function(m) {
		votes <- predict(m, test$X, predict.all = TRUE, num.threads = job$threads)$predictions
		rowMeans(votes == which(m$forest$levels == "1"))
	}
	leaves <- function(m) mean(vapply(m$forest$child.nodeIDs, function(child) sum(child[[1]] == 0), 0))
} else if (job$package == "randomForestSRC") {
	options(rf.cores = job$threads, mc.cores = 1)
	train_frame <- cbind(y = y, train$X)
	# it splits nodes with at least 2 * nodesize observations; the defaults are random split points and no replacement
	fit_model <- function() rfsrc(y ~ ., train_frame, ntree = job$num_trees, mtry = job$mtry, nodesize = job$min_split / 2, nsplit = 0,
		samptype = "swr", bootstrap = "by.root", perf.type = "none", importance = "none", seed = -job$seed)
	predict_model <- function(m) {
		p <- predict(m, test$X, perf.type = "none")
		if (classification) p$class else p$predicted
	}
	prob <- function(m) predict(m, test$X, perf.type = "none")$predicted[, "1"]
	leaves <- function(m) mean(m$leaf.count)
}

invisible(gc())
baseline_mb <- status_mb("VmRSS")
try(cat("5", file = "/proc/self/clear_refs"), silent = TRUE) # restarts the peak
fit_s <- seconds(model <- fit_model())
peak_mb <- status_mb("VmHWM")
predict_s <- seconds(y_hat <- predict_model(model))

out <- list(fit_s = fit_s, predict_s = predict_s, baseline_mb = baseline_mb, peak_mb = peak_mb,
	version = as.character(packageVersion(job$package)))
if (classification) {
	out$metric <- mean(as.character(y_hat) != as.character(test$y))
	eps <- 0.5 / job$num_trees
	p1 <- pmin(pmax(prob(model), eps), 1 - eps)
	out$log_loss <- -mean(ifelse(test$y == 1, log(p1), log(1 - p1)))
} else {
	out$metric <- sqrt(mean((y_hat - test$y)^2))
}
if (job$n <= 10000) out$leaves <- leaves(model)
stopifnot(is.finite(out$metric))
jsonlite::write_json(out, job$out, auto_unbox = TRUE, digits = NA)
