# The report of predictions.R
#
#   Rscript summarize_predictions.R --out report fits-1-predictions.csv fits-2-predictions.csv ...
#
# Writes summary.md and summary.csv to the folder --out.
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1]))), "common.R"))
out = option("out", "report")
stopifnot(length(args) > 0)
fits = unique(do.call(rbind, lapply(args, utils::read.csv)))
dir.create(out, showWarnings = FALSE, recursive = TRUE)

groups = split(fits, list(fits$kind, fits$trees, factor(fits$setting, unique(fits$setting))), drop = TRUE)
summary = do.call(rbind, lapply(groups, function(d){
	by_row = do.call(rbind, lapply(split(d, d$row), function(r){
		known = !is.na(r$standard_error)
		within = function(center) mean((abs(r$prediction - center) <= stats::qnorm(0.975) * r$standard_error)[known])
		data.frame(spread = stats::sd(r$prediction), standard_error = mean(r$standard_error[known]), unknown = mean(!known), of_mean = within(mean(r$prediction)), of_truth = within(r$truth[1]),
			around = sqrt(mean((r$standard_error[known] - stats::sd(r$prediction))^2)))
	}))
	means = colMeans(by_row, na.rm = TRUE)
	data.frame(d[1, c("setting", "trees", "kind")], repetitions = length(unique(d$rep)), spread = means[["spread"]], standard_error = means[["standard_error"]], ratio = means[["standard_error"]] / means[["spread"]],
		error = means[["around"]] / means[["spread"]], unknown = means[["unknown"]], coverage_of_mean = means[["of_mean"]], coverage_of_truth = means[["of_truth"]])
}))
utils::write.csv(summary, file.path(out, "summary.csv"), row.names = FALSE)
percent = function(x) sprintf("%.1f%%", 100 * x)
page = c("# Are the standard errors of predict(se = TRUE) right?", "",
	paste0(max(summary$repetitions), " training sets for each setting, and 100 new observations, over which all numbers are averaged. The *spread* is the standard deviation of the prediction over the training sets, which is what the *standard error* of a single forest ",
		"should say. *Typical error*: the root mean squared difference between the two, as a share of the spread. *Coverage*: how often the prediction plus or minus 1.96 standard errors has the mean prediction in it, which should be 95%, and how often the truth."), "",
	table_of(c("setting", "trees / n", "kind", "spread", "standard error", "ratio", "typical error", "NA", "coverage of the mean", "coverage of the truth"), with(summary, cbind(setting, trees, kind, signif(spread, 3), signif(standard_error, 3), 
		sprintf("%.2f", ratio), percent(error), percent(unknown), percent(coverage_of_mean), percent(coverage_of_truth)))))
writeLines(page, file.path(out, "summary.md"))
cat(page, sep = "\n")
