# The report of compare.R: does the average over all prunings make the errors smaller, and are the errors that YARF_aggregate_subtrees() reports the true ones?
#
#   Rscript summarize.R --out report fits-1.csv fits-2.csv ...
#
# It writes summary.md and changes.csv to the folder --out. That the average does not help is a result, not an error.
args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
if (!is.na(at)) args = args[-c(at, at + 1)]
stopifnot(length(args) > 0)
fits = unique(do.call(rbind, lapply(args, utils::read.csv)))
dir.create(out, showWarnings = FALSE, recursive = TRUE)

error_of = function(x) stats::sd(x) / sqrt(length(x))
table_of = function(header, rows) c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
of = function(name, method, what = "error") {d = fits[fits$data == name & fits$method == method, ]; d[[what]][order(d$repetition)]}
classes = unique(fits$data[!is.na(fits$brier)])
regressions = setdiff(unique(fits$data), classes)

# --- on the same data: changes in %, and of the share of wrong classes in percentage points ---
change_of = function(name, pair, what) if (what == "error" && name %in% classes) 100 * (of(name, pair[1]) - of(name, pair[2])) else 100 * log(of(name, pair[1], what) / of(name, pair[2], what))
compare = function(names, pairs, what = "error") do.call(rbind, lapply(pairs, function(pair) do.call(rbind, lapply(names, function(name){
	change = change_of(name, pair, what)
	data.frame(data = name, method = pair[1], against = pair[2], what = what, change = mean(change), se = error_of(change), p = if (stats::sd(change) == 0) 1 else stats::t.test(change)$p.value)
}))))
of_regressions = c(lapply(c("average", "average, eta = 1", "nodesize tuned", "shrunk", "trimmed", "line", "average and line"), c, "forest"), lapply(c("nodesize tuned", "shrunk", "trimmed", "line"), function(other) c("average", other)), list(c("average and line", "line")))
of_classes = c(lapply(c("average", "average, eta = 1", "nodesize tuned", "calibrated"), c, "forest"), lapply(c("nodesize tuned", "calibrated"), function(other) c("average", other)))
measures = c(log_score = "log score", brier = "Brier score", error = "share of wrong classes")
changes = rbind(if (length(regressions) > 0) compare(regressions, of_regressions), if (length(classes) > 0) do.call(rbind, lapply(names(measures), function(what) compare(classes, of_classes, what))))
changes$p = stats::p.adjust(changes$p, "holm") # many are looked at
changes$verdict = ifelse(changes$p >= 0.05, "", ifelse(changes$change < 0, " better", " **worse**"))
utils::write.csv(changes, file.path(out, "changes.csv"), row.names = FALSE)
cells = function(names, pair, what = "error") vapply(names, function(name) {d = changes[changes$data == name & changes$method == pair[1] & changes$against == pair[2] & changes$what == what, ]; sprintf("%+.1f (%.1f)%s", d$change, d$se, d$verdict)}, "")
header = function(pair) paste(pair, collapse = " against ")
counts = function(names, pairs, what = "error") do.call(rbind, lapply(pairs, function(pair) {d = changes[changes$method == pair[1] & changes$against == pair[2] & changes$data %in% names & changes$what == what, ]; data.frame(header(pair), sum(d$verdict == " better"), sum(d$verdict == " **worse**"), sprintf("%+.1f", mean(d$change)))}))
with_error = function(x, digits = 1) sprintf(paste0("%+.", digits, "f (%.", digits, "f)"), mean(x), error_of(x))
median_of = function(name, method) format(stats::median(of(name, method, "chosen")))

page = c("# Does the average over all prunings of each tree make a forest better?", "",
	paste0(length(unique(fits$repetition)), " repetitions with YARF ", paste(unique(fits$version), collapse = ", "), ", each with new training data. In brackets: standard errors over the repetitions."),
	paste0("`better` and `worse` are for p < 0.05 after Holm's correction for all ", nrow(changes), " comparisons."))
if (length(regressions) > 0){
	truth = Filter(function(name) !anyNA(of(name, "forest", "of_truth")), regressions)
	page = c(page, "", "## Regressions", "", "Change of the RMSE for new responses in %; below 0, the first one is better.", "",
		table_of(c("data", "n", "RMSE of the forest", vapply(of_regressions, header, "")), cbind(regressions, vapply(regressions, function(name) of(name, "forest", "n")[1], 0), vapply(regressions, function(name) signif(mean(of(name, "forest")), 3), 0), do.call(cbind, lapply(of_regressions, function(pair) cells(regressions, pair))))),
		"", table_of(c("comparison", "better", "worse", "mean change, %"), counts(regressions, of_regressions)),
		if (length(truth) > 0) c("", "### Against the true mean", "", "Where it is known: the change of the RMSE around the mean of the response, without the noise of the new responses, in % against the forest.", "",
			table_of(c("data", "RMSE of the forest", vapply(of_regressions[1 : 7], `[`, "", 1)), cbind(truth, vapply(truth, function(name) signif(mean(of(name, "forest", "of_truth")), 3), 0), do.call(cbind, lapply(of_regressions[1 : 7], function(pair) vapply(truth, function(name) with_error(change_of(name, pair, "of_truth")), "")))))),
		"", "### What was chosen", "", "Medians of what was chosen out of bag.", "",
		table_of(c("data", "eta", "eta at the end of the values, % of the repetitions", "nodesize", "lambda, shrunk", "alpha, trimmed"), cbind(regressions, vapply(regressions, median_of, "", "average"), vapply(regressions, function(name) sprintf("%.0f", 100 * mean(of(name, "average", "chosen") %in% c(1, 1000))), ""), vapply(regressions, median_of, "", "nodesize tuned"), vapply(regressions, median_of, "", "shrunk"), vapply(regressions, median_of, "", "trimmed"))),
		"", "### Is the reported error the true one?", "", "How much larger, in %, the reported RMSE is than that for new data, for the average and for the usual forest. Then the share of new responses in the intervals of level 90%, and in how many % of the repetitions the comparison that `print()` shows tells rightly whether the average is better.", "",
		table_of(c("data", "average", "forest", "coverage, %", "right, %"), t(vapply(regressions, function(name) c(name, with_error(100 * log(of(name, "average", "reported") / of(name, "average"))), with_error(100 * log(of(name, "forest", "reported") / of(name, "forest"))), sprintf("%.1f (%.1f)", 100 * mean(of(name, "average", "coverage")), 100 * error_of(of(name, "average", "coverage"))),
			sprintf("%.0f", 100 * mean((of(name, "average", "reported") < of(name, "forest", "reported")) == (of(name, "average") < of(name, "forest"))))), character(5)))))
}
if (length(classes) > 0){
	page = c(page, "", "## Classifications", "", "Changes of the log score and the Brier score in %, and of the share of wrong classes in percentage points; below 0, the first one is better.")
	for (what in names(measures)) page = c(page, "", paste0("### The ", measures[[what]]), "",
		table_of(c("data", "n", paste0("of the forest", if (what == "error") ", %"), vapply(of_classes, header, "")), cbind(classes, vapply(classes, function(name) of(name, "forest", "n")[1], 0), vapply(classes, function(name) signif((if (what == "error") 100 else 1) * mean(of(name, "forest", what)), 3), 0), do.call(cbind, lapply(of_classes, function(pair) cells(classes, pair, what))))),
		"", table_of(c("comparison", "better", "worse", "mean change"), counts(classes, of_classes, what)))
	page = c(page, "", "### What was chosen, and is the reported log score the true one?", "", "How much larger, in %, the reported log score is than that for new data.", "",
		table_of(c("data", "eta, median", "eta = 10, % of the repetitions", "nodesize, median", "average", "forest"), t(vapply(classes, function(name) c(name, median_of(name, "average"), sprintf("%.0f", 100 * mean(of(name, "average", "chosen") == 10)), median_of(name, "nodesize tuned"), with_error(100 * log(of(name, "average", "reported") / of(name, "average", "log_score"))), with_error(100 * log(of(name, "forest", "reported") / of(name, "forest", "log_score")))), character(6)))))
}
seconds = function(method) {names = unique(fits$data[fits$method == method]); mean(vapply(names, function(name) mean(of(name, method, "seconds")) / mean(of(name, "forest", "seconds")), 0))}
page = c(page, "", "## Time", "", "Times the time of a forest with 500 trees, its own fit included, one thread for each.", "", table_of(c("method", "time"), t(vapply(unique(fits$method), function(method) c(method, sprintf("%.1f", seconds(method))), character(2)))))
writeLines(page, file.path(out, "summary.md"))
cat(page, sep = "\n")
