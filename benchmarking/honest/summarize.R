# The report of compare.R: what honest trees cost in accuracy, and what they give in bias and coverage
#
#   Rscript summarize.R --out report accuracy-1.csv truth-1.csv ...
#
# Writes summary.md, accuracy.csv and truth.csv to the folder --out. That honest forests are worse is a result, not an error.
args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
if (!is.na(at)) args = args[-c(at, at + 1)]
stopifnot(length(args) > 0)
files = lapply(args, utils::read.csv)
bind = function(has) unique(do.call(rbind, Filter(function(d) has %in% names(d), files)))
dir.create(out, showWarnings = FALSE, recursive = TRUE)
error_of = function(x) stats::sd(x) / sqrt(length(x))
table_of = function(rows) c(paste0("| ", paste(colnames(rows), collapse = " | "), " |"), paste0("|", strrep("---|", ncol(rows))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
change = function(mean, error) sprintf("%+.1f (%.1f)", mean, error)
page = "# Honest forests"

accuracy = bind("misclassified")
if (!is.null(accuracy)){
	#the log ratio of the errors to those of `half`, for the same data and repetition, and the same for the other comparisons
	against = function(method, other, value = "error"){
		m = merge(accuracy[accuracy$method == method, ], accuracy[accuracy$method == other, ], by = c("data", "repetition"))
		if (nrow(m) == 0) return(NULL)
		m$change = 100 * log(m[[paste0(value, ".x")]] / m[[paste0(value, ".y")]])
		do.call(rbind, lapply(split(m, factor(m$data, unique(accuracy$data))), function(d) data.frame(data = d$data[1], kind = d$kind.x[1], n = stats::median(d$n.x), method = method, other = other,
			change = mean(d$change), error = error_of(d$change), p = if (nrow(d) > 1 && stats::sd(d$change) > 0) stats::t.test(d$change)$p.value else NA)))
	}
	comparisons = rbind(against("honest", "half"), against("honest", "default"), against("honest_80", "default"), against("honest_mtry", "default"), against("grf", "honest_mtry"), against("grf_keep", "grf"))
	comparisons$name = factor(paste(comparisons$method, "/", comparisons$other), unique(paste(comparisons$method, "/", comparisons$other)))
	comparisons$p = stats::p.adjust(comparisons$p, "holm")
	comparisons$clear = !is.na(comparisons$p) & comparisons$p < 0.05
	utils::write.csv(comparisons, file.path(out, "accuracy.csv"), row.names = FALSE)
	cells = function(d) paste0(change(d$change, d$error), ifelse(d$clear, "*", ""))
	wide = do.call(cbind, lapply(split(comparisons, comparisons$name), function(d) cells(d[match(unique(accuracy$data), d$data), ])))
	first = comparisons[match(unique(accuracy$data), comparisons$data), ]
	single = cbind(data = first$data, n = round(first$n), wide)
	#the data sets are a sample too: the mean over them, with its standard error
	overall = do.call(rbind, lapply(c("regression", "classification"), function(kind){
		of = comparisons[comparisons$kind == kind, ]
		values = vapply(split(of, of$name), function(d) change(mean(d$change), error_of(d$change)), "")
		c(data = paste0("**mean, ", kind, "s**"), n = "", values)
	}))
	missed = stats::aggregate(misclassified ~ method, accuracy[accuracy$kind == "classification", ], function(x) sprintf("%.1f", 100 * mean(x)))
	time = stats::aggregate(cbind(fit = seconds, predict = predict_seconds) ~ method, accuracy, function(x) signif(mean(x), 3))
	page = c(page, "", "## Accuracy", "",
		paste0(length(unique(accuracy$repetition)), " repetitions with YARF ", accuracy$version[1], ". 100 times the logarithm of the ratio of the errors for test data, so about the difference in %: the root mean squared error of regressions, the Brier score of classifications. Above 0, the first of the two is worse. In brackets: standard errors, over the repetitions or, in the last rows, over the data sets. *: clear after Holm's correction for all ",
			sum(!is.na(comparisons$p)), " comparisons (5%)."), "", table_of(rbind(single, overall)),
		"", "Misclassified test observations in %, and seconds for a fit and for the predictions with one thread, means over all data sets:", "", table_of(as.matrix(merge(missed, time, by = "method"))))
}

truth = bind("truth")
if (!is.null(truth)){
	z = stats::qnorm(0.975)
	key = c("data", "n", "method")
	parts = split(truth, do.call(paste, c(lapply(truth[c("data", "n", "method")], function(x) sprintf("%06d", match(x, unique(x)))))))
	summary = do.call(rbind, lapply(parts, function(d){
		R = length(unique(d$repetition))
		by_point = split(d, d$point)
		#of each point: its bias, the spread of the fit over the repetitions, and the mean standard error
		points = do.call(rbind, lapply(by_point, function(p) data.frame(bias = mean(p$fit) - p$truth[1], noise = stats::var(p$fit) / R, sd = stats::sd(p$fit), se = sqrt(mean(p$se^2, na.rm = TRUE)), corner = p$point[1] <= 4)))
		mean_fit = vapply(by_point, function(p) mean(p$fit), 1)[as.character(d$point)]
		inside = function(center) ifelse(is.na(d$se), NA, abs(d$fit - center) <= z * d$se)
		of_repetitions = function(x, which = TRUE) tapply(x[which], d$repetition[which], mean, na.rm = TRUE)
		covered = of_repetitions(inside(d$truth))
		data.frame(d[1, key], repetitions = R, rmse = sqrt(mean((d$fit - d$truth)^2)), 
			bias = sqrt(max(0, mean(points$bias^2 - points$noise))), #the root mean squared bias, less what chance adds to it
			sd = sqrt(mean(points$sd^2)), se = sqrt(mean(points$se^2)), coverage = 100 * mean(covered), coverage_error = 100 * error_of(covered), 
			coverage_corners = 100 * mean(of_repetitions(inside(d$truth), d$point <= 4), na.rm = TRUE), coverage_of_mean = 100 * mean(of_repetitions(inside(mean_fit))), unknown = 100 * mean(is.na(d$se)),
			trees = d$num_trees[1], seconds = mean(d$seconds), predict_seconds = mean(d$predict_seconds))
	}))
	utils::write.csv(summary, file.path(out, "truth.csv"), row.names = FALSE)
	page = c(page, "", "## Simulations with a known mean", "",
		paste0(max(summary$repetitions), " repetitions with YARF ", truth$version[1], ", each with new training data, predictions at ", length(unique(truth$point)), " fixed points, and at least twice as many trees as observations. *bias*: the root mean square over the points of the mean prediction minus the truth. ",
			"*sd*: how much the prediction varies over the training data; *se*: the standard error that the forest tells. *coverage*: how often the prediction plus or minus 1.96 standard errors has the truth in it (with the standard error over the repetitions), at the four corners of the first two features, ",
			"and the same for the mean prediction. Should be 95. *no se*: how often there is no standard error, as its variance is estimated to be negative. These are left out of the columns before, so they look a little better than they are."))
	for (name in unique(summary$data)){
		d = summary[summary$data == name, ]
		page = c(page, "", paste("###", name), "", table_of(cbind(n = d$n, method = d$method, rmse = sprintf("%.3f", d$rmse), bias = sprintf("%.3f", d$bias), sd = sprintf("%.3f", d$sd), se = sprintf("%.3f", d$se),
			"coverage, %" = sprintf("%.0f (%.0f)", d$coverage, d$coverage_error), "at corners" = sprintf("%.0f", d$coverage_corners), "of the mean" = sprintf("%.0f", d$coverage_of_mean), "no se, %" = sprintf("%.0f", d$unknown), "seconds" = sprintf("%.1f", d$seconds))))
	}
}
writeLines(page, file.path(out, "summary.md"))
cat(page, sep = "\n")
