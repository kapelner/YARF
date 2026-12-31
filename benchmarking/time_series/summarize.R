# The report of compare.R: the errors for the future of forests with samples of blocks, and what their out-of-bag errors say about them
#
#   Rscript summarize.R --out report time_series-1.csv time_series-2.csv ...
#
# Writes summary.md, accuracy.csv and estimates.csv to the folder --out. That blocks do not help is a result, not an error.
args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
if (!is.na(at)) args = args[-c(at, at + 1)]
stopifnot(length(args) > 0)
results = unique(do.call(rbind, lapply(args, utils::read.csv)))
dir.create(out, showWarnings = FALSE, recursive = TRUE)
error_of = function(x) stats::sd(x) / sqrt(length(x))
table_of = function(rows) c(paste0("| ", paste(colnames(rows), collapse = " | "), " |"), paste0("|", strrep("---|", ncol(rows))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
show = function(mean, error) sprintf("%+.1f (%.1f)", mean, error)
data_sets = unique(results$data)
of = function(name, method) {
	rows = results[results$data == name & results$method == method, ]
	rows[order(rows$repetition), ]
}
change = function(name, new, old) { # of two vectors for the same repetitions, 100 times the mean logarithm of their ratio
	d = 100 * log(new / old)
	d = d[is.finite(d)]
	if (length(d) < 2) return(NULL)
	data.frame(data = name, change = mean(d), error = error_of(d), p = if (stats::sd(d) > 0) stats::t.test(d)$p.value else 1)
}

# 1. the error for the future, against that of the plain forest
others = c("small", "moving", "circular", "clusters", "moving_3")
accuracy = do.call(rbind, lapply(others, function(method) do.call(rbind, lapply(data_sets, function(name) cbind(method = method, change(name, of(name, method)$future, of(name, "plain")$future))))))
accuracy$p = stats::p.adjust(accuracy$p, "holm")
utils::write.csv(accuracy, file.path(out, "accuracy.csv"), row.names = FALSE)
cells = function(rows, starred = TRUE) paste0(show(rows$change, rows$error), if (starred) ifelse(rows$p < 0.05, "*", ""))
wide = vapply(others, function(method) cells(accuracy[accuracy$method == method, ][match(data_sets, accuracy$data[accuracy$method == method]), ]), character(length(data_sets)))
overall = vapply(others, function(method) { x = accuracy$change[accuracy$method == method]; show(mean(x), error_of(x)) }, "")
page = c("# Samples of blocks for time series", "", paste0(max(table(results$data, results$method)), " repetitions with YARF ", results$version[1], ". 100 times the logarithm of a ratio of root mean squared errors, so about the difference in %, with the standard error over the repetitions, or in the last row over the series."),
	"", "## The error for the future, against the plain forest", "", paste0("Below 0 is better than the plain forest. *: clear after Holm's correction for all ", nrow(accuracy), " comparisons (5%)."), "", table_of(rbind(cbind(series = data_sets, wide), c("**mean**", overall))))

# 2. what the out-of-bag error says about the true one: far away in the simulations, for the future in the others
truth = function(name, method){
	rows = of(name, method)
	if (all(is.na(rows$far))) rows$future else rows$far
}
kinds = list(
	"plain, oob" = function(name) list(of(name, "plain")$oob, truth(name, "plain")),
	"plain, last quarter" = function(name) list(of(name, "last_quarter")$estimate, truth(name, "plain")),
	"blocks, no gap" = function(name) list(of(name, "moving")$oob, truth(name, "moving")),
	"blocks, gap" = function(name) list(of(name, "moving")$oob_gap, truth(name, "moving")),
	"blocks, gap, 2000 trees" = function(name) list(of(name, "moving_2000")$oob_gap, truth(name, "moving_2000")),
	"3 x as long, gap" = function(name) list(of(name, "moving_3")$oob_gap, truth(name, "moving_3")),
	"circular, gap" = function(name) list(of(name, "circular")$oob_gap, truth(name, "circular")),
	"clusters, no gap" = function(name) list(of(name, "clusters")$oob, truth(name, "clusters")),
	"clusters, gap" = function(name) list(of(name, "clusters")$oob_gap, truth(name, "clusters"))
)
estimates = do.call(rbind, lapply(names(kinds), function(kind) do.call(rbind, lapply(data_sets, function(name) { both = kinds[[kind]](name); cbind(estimate = kind, change(name, both[[1]], both[[2]])) }))))
utils::write.csv(estimates, file.path(out, "estimates.csv"), row.names = FALSE)
wide = vapply(names(kinds), function(kind) cells(estimates[estimates$estimate == kind, ][match(data_sets, estimates$data[estimates$estimate == kind]), ], FALSE), character(length(data_sets)))
overall = vapply(names(kinds), function(kind) { x = estimates$change[estimates$estimate == kind]; show(mean(x), error_of(x)) }, "")
distance = vapply(names(kinds), function(kind) sprintf("%.1f", mean(abs(estimates$change[estimates$estimate == kind]))), "")
page = c(page, "", "## What the errors without new data say", "", "The estimate against the true error of the same forest: that for another long series of the same kind in the simulations (all but the trend), and for the future of the others. Below 0, the estimate is too good.",
	"", table_of(rbind(cbind(series = data_sets, wide), c("**mean**", overall), c("**mean distance from 0**", distance))))

# 3. how many observations have no estimate, and the time
missing = stats::aggregate(100 * oob_missing ~ method, results, function(x) sprintf("%.1f", max(x)))
time = stats::aggregate(seconds ~ method, results, function(x) sprintf("%.2f", mean(x)))
names(missing)[2] = "most observations that are never out of bag with the gap, in one fit, %"
page = c(page, "", "## Missing errors and time", "", table_of(as.matrix(merge(time, missing, all = TRUE))))
writeLines(page, file.path(out, "summary.md"))
cat(page, sep = "\n")
