# The report of compare.R, and the check that tuned forests, with either number of settings, are not worse than the default forest.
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
stopifnot(!anyNA(wide$error.default), !anyNA(wide$error.two), !anyNA(wide$error.three))
extra = intersect(c("fraction", "leaves", "five", "depth", "leaf_size"), fits$forest) #only if they were asked for: see compare.R
stopifnot(!anyNA(wide[paste0("error.", extra, recycle0 = TRUE)]))
# The change of the error from one forest to another, in the units of MARGIN; below 0 is better. The changes of an RMSE are multiplied over the data sets, so that their scales do
# not matter.
change = function(rows, to, from) if (rows$task[1] == "regression") 100 * log(rows[[paste0("error.", to)]] / rows[[paste0("error.", from)]]) else
	100 * (rows[[paste0("error.", to)]] - rows[[paste0("error.", from)]])
# what is compared; the last one is what tuning the number of trees adds
comparisons = data.frame(to = c("two", "three", "three"), from = c("default", "default", "two"), checked = c(TRUE, TRUE, FALSE),
	name = c("mtry and nodesize, against the default", "all three, against the default", "all three, against mtry and nodesize"))
names_of_extra = c(fraction = "all three and sample_fraction", leaves = "all three and max_leaves", five = "all five", depth = "all three and max_depth", leaf_size = "all three and min_leaf_size")
for (forest in extra){
	comparisons = rbind(comparisons, data.frame(to = forest, from = c("default", "three"), checked = FALSE, name = paste0(names_of_extra[[forest]], ", against ", c("the default", "all three"))))
}

interval = function(x, level = 0.95){ #two-sided, of the mean
	half = if (length(x) > 1) stats::qt((1 + level) / 2, length(x) - 1) * stats::sd(x) / sqrt(length(x)) else Inf
	c(mean = mean(x), low = mean(x) - half, high = mean(x) + half)
}
signed = function(x, digits = 1) sprintf(paste0("%+.", digits, "f"), round(x, digits) + 0) #+ 0: no "-0"
between = function(i, digits = 1) paste0(signed(i[["mean"]], digits), " (", signed(i[["low"]], digits), " to ", signed(i[["high"]], digits), ")")
geometric = function(x) exp(mean(log(x)))

# --- all data sets of a kind: the repetitions are independent, the data sets are given ---
pooled = do.call(rbind, lapply(tasks, function(task) do.call(rbind, lapply(seq_len(nrow(comparisons)), function(k){
	rows = wide[wide$task == task, ]
	to = comparisons$to[k]; from = comparisons$from[k]
	changes = change(rows, to, from)
	by_rep = tapply(changes, rows$rep, mean)
	worse = interval(by_rep, 0.98)[["low"]] > MARGIN[[task]] #one-sided, 1%
	ratio = function(what) rows[[paste0(what, ".", to)]] / rows[[paste0(what, ".", from)]]
	data.frame(task = task, tuned = comparisons$name[k], change = between(interval(by_rep), 2), unit = change_in[[task]], better = sum(tapply(changes, rows$data, function(x) interval(x)[["high"]] < 0)),
		worse = sum(tapply(changes, rows$data, function(x) interval(x)[["low"]] > 0)), data_sets = length(unique(rows$data)), seconds = geometric(ratio("seconds")),
		mb = if (anyNA(ratio("mb"))) NA else stats::median(ratio("mb")), check = if (!comparisons$checked[k]) "-" else if (worse) "FAIL: worse" else "ok")
}))))

# --- each data set ---
by_data = do.call(rbind, lapply(split(wide, wide$data), function(rows){
	changes = lapply(seq_len(nrow(comparisons)), function(k) interval(change(rows, comparisons$to[k], comparisons$from[k])))
	names(changes) = c("two", "three", "trees", paste0(rep(extra, each = 2), c("", "_against_three"), recycle0 = TRUE))
	mean_of = function(what, forest) mean(rows[[paste0(what, ".", forest)]])
	median_of = function(what, forest) stats::median(rows[[paste0(what, ".", forest)]])
	result = data.frame(rows[1, c("data", "source", "task", "n", "p")], repetitions = nrow(rows))
	for (forest in c("default", "two", "three", extra)){
		result[[paste0("error_", forest)]] = mean_of("error", forest)
		result[[paste0("seconds_", forest)]] = mean_of("seconds", forest)
		for (what in c("mb", "mtry", "nodesize", "trees", if (forest %in% extra) c("sample_fraction", "max_leaves", "max_depth", "min_leaf_size"))) result[[paste0(what, "_", forest)]] = median_of(what, forest)
	}
	for (name in names(changes)) result[paste0(c("change_", "low_", "high_"), name)] = as.list(changes[[name]])
	result
}))
by_data = by_data[order(match(by_data$task, tasks), by_data$source, by_data$data), ]
utils::write.csv(by_data, file.path(out, "summary.csv"), row.names = FALSE)

# --- calibration: is the error that the forest reports that on test data? ---
calibration = do.call(rbind, lapply(tasks, function(task){
	rows = wide[wide$task == task, ]
	off = function(reported, test) interval(tapply(if (task == "regression") 100 * log(reported / test) else 100 * (reported - test), rows$rep, mean))
	data.frame(task = task, unit = change_in[[task]], default = between(off(rows$oob.default, rows$error.default), 2), two = between(off(rows$oob.two, rows$error.two), 2),
		two_corrected = between(off(rows$corrected.two, rows$error.two), 2), three = between(off(rows$oob.three, rows$error.three), 2),
		three_corrected = between(off(rows$corrected.three, rows$error.three), 2))
}))

# --- the page ---
failed = any(startsWith(pooled$check, "FAIL"))
table_of = function(header, rows) c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
data_table = function(task){
	d = by_data[by_data$task == task, ]
	changed = function(name) paste0(signed(d[[paste0("change_", name)]]), " (", signed(d[[paste0("low_", name)]]), " to ", signed(d[[paste0("high_", name)]]), ")")
	table_of(c("data", "source", "n", "p", paste(unit[[task]], "default"), "change, two settings", "change, all three", "of which the number of trees", "seconds default", "two", "three",
		"MB default", "two", "three", "mtry (default)", "nodesize", "trees, if tuned"),
		cbind(d$data, d$source, d$n, d$p, signif(d$error_default, 4), changed("two"), changed("three"), changed("trees"), sprintf("%.2f", d$seconds_default), sprintf("%.2f", d$seconds_two),
			sprintf("%.2f", d$seconds_three), round(d$mb_default), round(d$mb_two), round(d$mb_three), paste0(d$mtry_two, " (", d$mtry_default, ")"), d$nodesize_two, round(d$trees_three)))
}
#only for forests that were asked for
extra_section = function(forest) c(
	paste0("## With more settings: ", names_of_extra[[forest]]), "",
	unlist(lapply(tasks, function(task){
		d = by_data[by_data$task == task, ]
		changed = function(name) paste0(signed(d[[paste0("change_", name)]]), " (", signed(d[[paste0("low_", name)]]), " to ", signed(d[[paste0("high_", name)]]), ")")
		rows = wide[wide$task == task, ]
		off = function(reported) between(interval(tapply(if (task == "regression") 100 * log(reported / rows[[paste0("error.", forest)]]) else 100 * (reported - rows[[paste0("error.", forest)]]), rows$rep, mean)), 2)
		c(paste0("Changes in ", change_in[[task]], ". The reported error minus that on test data: ", off(rows[[paste0("oob.", forest)]]), ", corrected ", off(rows[[paste0("corrected.", forest)]]), "."), "",
			table_of(c("data", paste(unit[[task]], "default"), "change against the default", "change against all three", "seconds", "three", "MB", "three", "mtry", "nodesize", "sample_fraction", "max_leaves", "max_depth", "min_leaf_size", "trees"),
				cbind(d$data, signif(d$error_default, 4), changed(forest), changed(paste0(forest, "_against_three")), sprintf("%.2f", d[[paste0("seconds_", forest)]]), sprintf("%.2f", d$seconds_three),
					round(d[[paste0("mb_", forest)]]), round(d$mb_three), d[[paste0("mtry_", forest)]], d[[paste0("nodesize_", forest)]], signif(d[[paste0("sample_fraction_", forest)]], 2),
					d[[paste0("max_leaves_", forest)]], d[[paste0("max_depth_", forest)]], d[[paste0("min_leaf_size_", forest)]], round(d[[paste0("trees_", forest)]]))), "")
	})))
page = c(
	paste0("# ", if (failed) "FAILED: " else "", "`YARF_tune()` against the default forest"),
	"",
	paste0(length(unique(wide$rep)), " repetitions, each with new training and test data. *Default* is `YARF(X, y)`, with ", stats::median(wide$trees.default),
		" trees. *Two settings* is `YARF_tune(X, y)`, which tunes `mtry` and `nodesize` and has as many trees. *All three* is `YARF_tune(X, y, tune = c(\"mtry\", \"nodesize\", \"num_trees\"))`. ",
		"All errors are on test data that no fit has seen; below 0 the error is lower."),
	"",
	"## All data sets together",
	"",
	table_of(c("task", "tuned", "change of the error (95% interval)", "in", "data sets better / worse / all", "time, x", "memory, x", "check"),
		cbind(pooled$task, pooled$tuned, pooled$change, pooled$unit, paste(pooled$better, pooled$worse, pooled$data_sets, sep = " / "), sprintf("%.1f", pooled$seconds), sprintf("%.1f", pooled$mb), pooled$check)),
	"",
	unlist(lapply(tasks, function(task) c(paste0("## ", tools::toTitleCase(task)), "", paste0("Changes in ", change_in[[task]], ", with 95% intervals."), "", data_table(task), ""))),
	unlist(lapply(extra, extra_section)),
	"## Calibration: the reported error minus that on test data",
	"",
	"Below 0, a forest promises more than it keeps. *Corrected* is `corrected_error` of `YARF_tune()`, which takes into account that the best of many settings was chosen by the same error.",
	"",
	table_of(c("task", "in", "default, out of bag", "two settings, out of bag", "two settings, corrected", "all three, out of bag", "all three, corrected"),
		as.matrix(calibration[, c("task", "unit", "default", "two", "two_corrected", "three", "three_corrected")])),
	"",
	"One thread for each fit. The memory is the peak during the fit, on top of what R and the data take. mtry, nodesize and trees are medians. Better and worse: the 95% interval is on one side of 0."
)
writeLines(page, file.path(out, "summary.md"))

long = do.call(rbind, lapply(c("two", "three"), function(forest) do.call(rbind, lapply(list(list("error", "error: change against the default (%, or points)"),
		list("seconds", "time, x default"), list("mb", "memory, x default")), function(what) data.frame(by_data[, c("data", "task")], what = what[[2]],
	tuned = c(two = "mtry and nodesize", three = "also the number of trees")[[forest]],
	value = if (what[[1]] == "error") by_data[[paste0("change_", forest)]] else by_data[[paste0(what[[1]], "_", forest)]] / by_data[[paste0(what[[1]], "_default")]],
	low = if (what[[1]] == "error") by_data[[paste0("low_", forest)]] else NA, high = if (what[[1]] == "error") by_data[[paste0("high_", forest)]] else NA)))))
long$what = factor(long$what, unique(long$what))
long$tuned = factor(long$tuned, unique(long$tuned))
side_by_side = position_dodge(width = 0.6)
ggsave(file.path(out, "tuning.png"), width = 11, height = 7, dpi = 130, plot =
	ggplot(long[!is.na(long$value), ], aes(x = value, y = data, color = tuned)) +
		geom_vline(data = data.frame(what = factor(levels(long$what), levels(long$what)), x = c(0, 1, 1)), aes(xintercept = x), color = "#9c9c9c") +
		geom_linerange(aes(xmin = low, xmax = high), position = side_by_side, na.rm = TRUE) +
		geom_point(size = 2, position = side_by_side) +
		scale_color_manual(values = c("#e07b25", "#257de0")) +
		facet_grid(task ~ what, scales = "free", space = "free_y") +
		labs(x = NULL, y = NULL, color = "tuned") + theme_minimal() + theme(legend.position = "bottom"))

cat(page, sep = "\n")
if (failed) quit(status = 1)
