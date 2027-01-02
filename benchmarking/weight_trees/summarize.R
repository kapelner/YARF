# The report of compare.R: do weights for the trees make the errors smaller, and are the errors that YARF_weight_trees() reports the true ones?
#
#   Rscript summarize.R --out report fits-1.csv fits-2.csv ...
#
# It writes summary.md and changes.csv to the folder --out. That weights do not help is a result, not an error.
args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
if (!is.na(at)) args = args[-c(at, at + 1)]
stopifnot(length(args) > 0)
fits = unique(do.call(rbind, lapply(args, utils::read.csv)))
dir.create(out, showWarnings = FALSE, recursive = TRUE)

error_of = function(x) stats::sd(x) / sqrt(length(x))
with_error = function(x, digits = 1) sprintf(paste0("%+.", digits, "f (%.", digits, "f)"), mean(x), error_of(x))
table_of = function(header, rows) c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
of = function(name, method, what = "error") {d = fits[fits$data == name & fits$method == method, ]; d[[what]][order(d$repetition)]}
classes = unique(fits$data[!is.na(fits$brier)])
regressions = setdiff(unique(fits$data), classes)

# --- the errors, on the same data: in % for a regression, in percentage points of the share of wrong classes, and in % of the Brier score, for a classification ---
change_of = function(name, method, against, what) if (what == "error" && name %in% classes) 100 * (of(name, method) - of(name, against)) else 100 * log(of(name, method, what) / of(name, against, what))
compare = function(names, pairs, what = "error") do.call(rbind, lapply(pairs, function(pair) do.call(rbind, lapply(names, function(name){
	change = change_of(name, pair[1], pair[2], what)
	data.frame(data = name, method = pair[1], against = pair[2], what = what, change = mean(change), se = error_of(change), p = if (stats::sd(change) == 0) 1 else stats::t.test(change)$p.value)
}))))
methods = c("adaptive_lasso", "lasso", "mallows", "oob_error")
pairs = c(lapply(methods, c, "forest"), list(c("adaptive_lasso", "forest, 3000 trees"), c("adaptive_lasso", "line"), c("adaptive_lasso", "two halves"), c("adaptive_lasso", "boosted once"), c("line", "forest"), c("adaptive_lasso, 100 trees", "forest, 100 trees")))
of_classes = list(c("oob_error", "forest"), c("oob_error", "forest, 3000 trees"))
changes = rbind(if (length(regressions) > 0) compare(regressions, pairs), if (length(classes) > 0) rbind(compare(classes, of_classes), compare(classes, of_classes, "brier")))
changes$p = stats::p.adjust(changes$p, "holm") # many are looked at
changes$verdict = ifelse(changes$p >= 0.05, "", ifelse(changes$change < 0, " better", " **worse**"))
utils::write.csv(changes, file.path(out, "changes.csv"), row.names = FALSE)
cells = function(names, pair, what = "error") vapply(names, function(name) {d = changes[changes$data == name & changes$method == pair[1] & changes$against == pair[2] & changes$what == what, ]; sprintf("%+.1f (%.1f)%s", d$change, d$se, d$verdict)}, "")
header = function(pair) paste(pair, collapse = " against ")

page = c("# Do weights for the trees make a forest better?", "",
	paste0(length(unique(fits$repetition)), " repetitions with YARF ", paste(unique(fits$version), collapse = ", "), ", each with new training data. In brackets: standard errors over the repetitions."),
	paste0("`better` and `worse` are for p < 0.05 after Holm's correction for all ", nrow(changes), " comparisons."))
if (length(regressions) > 0){
	count = do.call(rbind, lapply(pairs, function(pair) {d = changes[changes$method == pair[1] & changes$against == pair[2] & changes$data %in% regressions, ]; data.frame(header(pair), sum(d$verdict == " better"), sum(d$verdict == " **worse**"), sprintf("%+.1f", mean(d$change)))}))
	reported = do.call(rbind, lapply(c("adaptive_lasso", "oob_error"), function(method) do.call(rbind, lapply(regressions, function(name){
		ratio = function(what, method) with_error(100 * log(of(name, method, what) / of(name, method)))
		c(name, method, ratio("reported", method), ratio("chosen_by", method), ratio("reported", "forest"), sprintf("%.1f (%.1f)", 100 * mean(of(name, method, "coverage")), 100 * error_of(of(name, method, "coverage"))),
			sprintf("%.0f", 100 * mean((of(name, method, "reported") < of(name, method, "reported_equal")) == (of(name, method) < of(name, "forest")))))
	}))))
	page = c(page, "", "## Regressions", "", "Change of the RMSE for new responses in %; below 0, the first one is better.", "",
		table_of(c("data", "n", "RMSE of the forest", vapply(pairs, header, "")), cbind(regressions, vapply(regressions, function(name) of(name, "forest", "n")[1], 0), vapply(regressions, function(name) signif(mean(of(name, "forest")), 3), 0), do.call(cbind, lapply(pairs, function(pair) cells(regressions, pair))))),
		"", table_of(c("comparison", "better", "worse", "mean change, %"), count),
		"", "### What was chosen", "", table_of(c("data", "mean theta", "theta = 0, % of the repetitions", "trees with a weight: lasso", "mallows"), t(vapply(regressions, function(name) c(name, sprintf("%.2f", mean(of(name, "adaptive_lasso", "theta"))), sprintf("%.0f", 100 * mean(of(name, "adaptive_lasso", "theta") == 0)), sprintf("%.0f", mean(of(name, "lasso", "trees_used"))), sprintf("%.0f", mean(of(name, "mallows", "trees_used")))), character(5)))),
		"", "### Is the reported error the true one?", "",
		"How much larger, in %, is the reported RMSE than that for new data? `reported`: `rmse_oob`, from fits without a part of the data. `choice`: the lowest error of the cross-validation by which the weights are chosen. `forest`: the same for the out-of-bag error of the forest with equal weights. Then the",
		"share of new responses in the intervals of level 90%, and in how many % of the repetitions the comparison that `print()` shows tells rightly whether the weights are better.", "",
		table_of(c("data", "method", "reported", "choice", "forest", "coverage, %", "right, %"), reported))
}
if (length(classes) > 0){
	page = c(page, "", "## Classifications", "", "Change of the share of wrong classes in percentage points, and of the Brier score in %.", "",
		table_of(c("data", "wrong classes, %, of the forest", vapply(of_classes, header, ""), paste("Brier score:", vapply(of_classes, header, ""))), cbind(classes, vapply(classes, function(name) sprintf("%.1f", 100 * mean(of(name, "forest"))), ""), do.call(cbind, lapply(of_classes, function(pair) cells(classes, pair))),
			do.call(cbind, lapply(of_classes, function(pair) cells(classes, pair, "brier"))))))
}
seconds = function(method, what = "seconds") {names = unique(fits$data[fits$method == method & !is.na(fits[[what]])]); if (length(names) == 0) NA else mean(vapply(names, function(name) mean(of(name, method, what)) / mean(of(name, "forest", "seconds")), 0))}
page = c(page, "", "## Time", "", "Times the time of a forest with 500 trees, its own fit included, one thread for each.", "",
	table_of(c("method", "time", "with honest errors"), t(vapply(unique(fits$method), function(method) c(method, sprintf("%.1f", seconds(method)), {s = seconds(method, "seconds_with_errors"); if (is.na(s)) "" else sprintf("%.1f", s)}), character(3)))))
writeLines(page, file.path(out, "summary.md"))
cat(page, sep = "\n")
