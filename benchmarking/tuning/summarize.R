# The report of compare.R, and the check that tuned forests are not worse than the default forest.
#
#   Rscript summarize.R --out report fits-1.csv fits-2.csv ...
#
# Writes summary.md, summary.csv and tuning.png to the folder --out. The exit code is 1 if the check fails (see README.md).
suppressPackageStartupMessages(library(ggplot2))

args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
if (!is.na(at)) args = args[-c(at, at + 1)]
stopifnot(length(args) > 0)
fits = unique(do.call(rbind, lapply(args, utils::read.csv)))
dir.create(out, showWarnings = FALSE, recursive = TRUE)

# How much worse than the default tuned forests may be on average over the data sets of a kind: 1% of the RMSE, or 0.005 of the misclassification rate
MARGIN = c(regression = 1, classification = 0.5)
tasks = intersect(names(MARGIN), fits$task)
unit = c(regression = "RMSE", classification = "misclassification rate")
change_in = c(regression = "% of the RMSE", classification = "percentage points")

wide = stats::reshape(fits, direction = "wide", timevar = "forest", idvar = c("data", "source", "task", "n", "p", "rep"))
stopifnot(!anyNA(wide$error.default), !anyNA(wide$error.tuned))
# in the units of MARGIN; below 0 is better. The changes of an RMSE are multiplied over the data sets, so that their scales do not matter
wide$change = ifelse(wide$task == "regression", 100 * log(wide$error.tuned / wide$error.default), 100 * (wide$error.tuned - wide$error.default))

interval = function(x, level = 0.95){ #two-sided, of the mean
	half = if (length(x) > 1) stats::qt((1 + level) / 2, length(x) - 1) * stats::sd(x) / sqrt(length(x)) else Inf
	c(mean = mean(x), low = mean(x) - half, high = mean(x) + half)
}
signed = function(x, digits = 1) sprintf(paste0("%+.", digits, "f"), round(x, digits) + 0) #+ 0: no "-0"
between = function(i, digits = 1) paste0(signed(i[["mean"]], digits), " (", signed(i[["low"]], digits), " to ", signed(i[["high"]], digits), ")")
geometric = function(x) exp(mean(log(x)))

# --- all data sets of a kind: the repetitions are independent, the data sets are given ---
pooled = do.call(rbind, lapply(tasks, function(task){
	rows = wide[wide$task == task, ]
	by_rep = tapply(rows$change, rows$rep, mean)
	worse = interval(by_rep, 0.98)[["low"]] > MARGIN[[task]] #one-sided, 1%
	data.frame(task = task, change = between(interval(by_rep), 2), unit = change_in[[task]], better = sum(tapply(rows$change, rows$data, function(x) interval(x)[["high"]] < 0)),
		worse = sum(tapply(rows$change, rows$data, function(x) interval(x)[["low"]] > 0)), data_sets = length(unique(rows$data)), seconds = geometric(rows$seconds.tuned / rows$seconds.default),
		mb = if (anyNA(rows$mb.tuned)) NA else stats::median(rows$mb.tuned / rows$mb.default), check = if (worse) "FAIL: worse" else "ok")
}))

# --- each data set ---
by_data = do.call(rbind, lapply(split(wide, wide$data), function(rows){
	i = interval(rows$change)
	data.frame(rows[1, c("data", "source", "task", "n", "p")], repetitions = nrow(rows), default = mean(rows$error.default), tuned = mean(rows$error.tuned), change = i[["mean"]],
		low = i[["low"]], high = i[["high"]], seconds_default = mean(rows$seconds.default), seconds_tuned = mean(rows$seconds.tuned), mb_default = stats::median(rows$mb.default),
		mb_tuned = stats::median(rows$mb.tuned), mtry_default = rows$mtry.default[1], mtry = stats::median(rows$mtry.tuned), nodesize = stats::median(rows$nodesize.tuned),
		trees = stats::median(rows$trees.tuned))
}))
by_data = by_data[order(match(by_data$task, tasks), by_data$source, by_data$data), ]
utils::write.csv(by_data, file.path(out, "summary.csv"), row.names = FALSE)

# --- calibration: is the error that the forest reports that on test data? ---
calibration = do.call(rbind, lapply(tasks, function(task){
	rows = wide[wide$task == task, ]
	off = function(reported, test) interval(tapply(if (task == "regression") 100 * log(reported / test) else 100 * (reported - test), rows$rep, mean))
	data.frame(task = task, unit = change_in[[task]], default = between(off(rows$oob.default, rows$error.default), 2), tuned = between(off(rows$oob.tuned, rows$error.tuned), 2),
		corrected = between(off(rows$corrected.tuned, rows$error.tuned), 2))
}))

# --- the page ---
failed = any(pooled$check != "ok")
table_of = function(header, rows) c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
data_table = function(task){
	d = by_data[by_data$task == task, ]
	digits = if (task == "regression") 3 else 4
	table_of(c("data", "source", "n", "p", paste(unit[[task]], c("default", "tuned")), paste0("change, ", change_in[[task]], " (95% interval)"), "seconds default", "seconds tuned", "MB default", "MB tuned",
		"mtry (default)", "nodesize", "trees"),
		cbind(d$data, d$source, d$n, d$p, signif(d$default, 4), signif(d$tuned, 4), paste0(signed(d$change), " (", signed(d$low), " to ", signed(d$high), ")"),
			sprintf("%.2f", d$seconds_default), sprintf("%.2f", d$seconds_tuned), round(d$mb_default), round(d$mb_tuned), paste0(d$mtry, " (", d$mtry_default, ")"), d$nodesize, round(d$trees)))
}
page = c(
	paste0("# ", if (failed) "FAILED: " else "", "`YARF_tune()` against the default forest"),
	"",
	paste0(length(unique(wide$rep)), " repetitions, each with new training and test data. *Default* is `YARF(X, y)`, with ", stats::median(wide$trees.default),
		" trees. *Tuned* is `YARF_tune(X, y, tune = c(\"mtry\", \"nodesize\", \"num_trees\"))`. All errors are on test data that no fit has seen; below 0 the tuned forest is better."),
	"",
	"## All data sets together",
	"",
	table_of(c("task", "change of the error (95% interval)", "in", "data sets better / worse / all", "time, x default", "memory, x default", "check"),
		cbind(pooled$task, pooled$change, pooled$unit, paste(pooled$better, pooled$worse, pooled$data_sets, sep = " / "), sprintf("%.1f", pooled$seconds), sprintf("%.1f", pooled$mb), pooled$check)),
	"",
	unlist(lapply(tasks, function(task) c(paste0("## ", tools::toTitleCase(task)), "", data_table(task), ""))),
	"## Calibration: the reported error minus that on test data",
	"",
	"Below 0, a forest promises more than it keeps. *Corrected* is `corrected_error` of `YARF_tune()`, which takes into account that the best of many settings was chosen by the same error.",
	"",
	table_of(c("task", "in", "default, out of bag", "tuned, out of bag", "tuned, corrected"), as.matrix(calibration[, c("task", "unit", "default", "tuned", "corrected")])),
	"",
	"One thread for each fit. The memory is the peak during the fit, on top of what R and the data take. mtry, nodesize and trees are medians. Better and worse: the 95% interval is on one side of 0."
)
writeLines(page, file.path(out, "summary.md"))

long = do.call(rbind, lapply(list(list("error", "error: change against the default (%, or points)"), list("seconds", "time, x default"), list("mb", "memory, x default")), function(what) data.frame(
	by_data[, c("data", "task")], what = what[[2]],
	value = if (what[[1]] == "error") by_data$change else by_data[[paste0(what[[1]], "_tuned")]] / by_data[[paste0(what[[1]], "_default")]],
	low = if (what[[1]] == "error") by_data$low else NA, high = if (what[[1]] == "error") by_data$high else NA)))
long$what = factor(long$what, unique(long$what))
ggsave(file.path(out, "tuning.png"), width = 11, height = 6, dpi = 130, plot =
	ggplot(long[!is.na(long$value), ], aes(x = value, y = data)) +
		geom_vline(data = data.frame(what = factor(levels(long$what), levels(long$what)), x = c(0, 1, 1)), aes(xintercept = x), color = "#9c9c9c") +
		geom_linerange(aes(xmin = low, xmax = high), color = "#257de0", na.rm = TRUE) +
		geom_point(size = 2, color = "#257de0") +
		facet_grid(task ~ what, scales = "free", space = "free_y") +
		labs(x = NULL, y = NULL) + theme_minimal())

cat(page, sep = "\n")
if (failed) quit(status = 1)
