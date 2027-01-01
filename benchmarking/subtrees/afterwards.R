# Three questions that came up after the results of compare.R were seen, so these numbers are not a part of that comparison:
# Would values of eta beyond the largest one that is tried help? And does the average rank the observations of two classes better (the area under the ROC curve, which the paper reports)? And does it
# help forests with few trees (the paper has 10)?
#
#   Rscript afterwards.R [repetitions, 10]
suppressPackageStartupMessages(library(YARF))
reps = as.integer(c(commandArgs(trailingOnly = TRUE), 10)[1])
invisible(utils::capture.output(set_YARF_num_cores(1)))
benchmarking = file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1]))), "..")
source(file.path(benchmarking, "data_sets.R"))
auc = function(score, second) (sum(rank(score)[second]) - sum(second) * (sum(second) + 1) / 2) / (sum(second) * sum(!second))
of_data = function(name, etas) vapply(seq_len(reps), function(rep){
	set.seed(2e6 + 1000 * rep + number_of_data(name))
	data = draw(name)
	mod = YARF(data$X, data$y, num_trees = 500, seed = rep, verbose = FALSE)
	if (is.factor(data$y)){
		second = as.integer(data$y_test) == 2
		area = function(model) 100 * auc(predict(model, data$X_test, type = "prob")[, 2], second)
		return(vapply(etas, function(eta) area(YARF_aggregate_subtrees(mod, eta)), 0) - area(mod))
	}
	rmse = function(model) sqrt(mean((data$y_test - predict(model, data$X_test))^2))
	100 * (vapply(etas, function(eta) rmse(YARF_aggregate_subtrees(mod, eta)), 0) / rmse(mod) - 1)
}, numeric(length(etas)))
show = function(names, etas) for (name in names){
	changes = of_data(name, etas)
	cat("|", name, "|", paste(sprintf("%+.1f (%.1f)", rowMeans(changes), apply(changes, 1, stats::sd) / sqrt(reps)), collapse = " | "), "|\n")
}
cat("Change of the RMSE in %, for eta = 1e3, 1e4, 1e5 and 1e6\n")
show(c("Friedman", "Friedman, noisy", "linear, 50 features", "automobile", "red wine"), 10^(3 : 6))
cat("Change of 100 times the area under the ROC curve, above 0 is better, for eta = 1, 10, 100 and 1000\n")
show(c("Friedman, 2 classes", "german credit", "haberman", "ionosphere", "transfusion"), 10^(0 : 3))
cat("Few trees: the change of the RMSE or of the log score in %, for 1, 10, 50 and 500 trees, with eta chosen out of bag\n")
for (name in c("Friedman", "Friedman, noisy", "red wine", "Friedman, 2 classes", "german credit", "transfusion")){
	changes = vapply(seq_len(reps), function(rep) vapply(c(1, 10, 50, 500), function(num_trees){
		set.seed(3e6 + 1000 * rep + number_of_data(name))
		data = draw(name)
		mod = YARF(data$X, data$y, num_trees = num_trees, seed = rep, verbose = FALSE)
		error = function(model) if (is.factor(data$y)) mean(-log(pmax(predict(model, data$X_test, type = "prob")[cbind(seq_along(data$y_test), as.integer(data$y_test))], 2^-52))) else sqrt(mean((data$y_test - predict(model, data$X_test))^2))
		100 * (error(YARF_aggregate_subtrees(mod)) / error(mod) - 1)
	}, 0), numeric(4))
	cat("|", name, "|", paste(sprintf("%+.1f (%.1f)", rowMeans(changes), apply(changes, 1, stats::sd) / sqrt(reps)), collapse = " | "), "|\n")
}
