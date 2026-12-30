# The report of compare.R
#
#   Rscript summarize.R --out report fits-1.csv fits-2.csv ...
#
# Writes summary.md and comparisons.csv to the folder --out. It fails only if fits are missing: that a method is worse is a result, not an error.
args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
if (!is.na(at)) args = args[-c(at, at + 1)]
stopifnot(length(args) > 0)
fits = unique(do.call(rbind, lapply(args, utils::read.csv, check.names = FALSE)))
dir.create(out, showWarnings = FALSE, recursive = TRUE)

pinballs = grep("^pinball_", names(fits), value = TRUE)
distances = grep("^distance_", names(fits), value = TRUE)
later = c("quantiles_10_sqrt", "ranger_10_third") #see compare.R: they have a table of their own
fits$pinball = rowMeans(fits[pinballs])
fits$distance = rowMeans(fits[distances])
methods = setdiff(unique(fits$method), later)
later = intersect(later, fits$method)
data_sets = unique(fits$data)
num_reps = length(unique(fits$repetition))
labels = c(oob_residuals = "out-of-bag errors around the prediction", quantiles = "`type = \"quantiles\"`, default forest (`nodesize = 5`)", quantiles_1 = "the same, `nodesize = 1`", quantiles_10 = "the same, `nodesize = 10`",
	quantiles_20 = "the same, `nodesize = 20`", quantiles_50 = "the same, `nodesize = 50`", all_observations_10 = "`nodesize = 10`, all training observations in the leaves", ranger_10 = "ranger, `min.node.size = 10`",
	quantregForest_10 = "quantregForest, `nodesize = 10`", quantiles_10_sqrt = "`type = \"quantiles\"`, `nodesize = 10`, `mtry` = sqrt(p) as in ranger", ranger_10_third = "ranger, `min.node.size = 10`, `mtry` = p / 3 as in YARF")

# The change of a measure in % between two methods, for each data set and repetition. Changes are multiplied over the data sets, so that their scales do not matter
changes = function(method, against, what){
	new = fits[fits$method == method, ]
	old = fits[fits$method == against, ]
	old = old[match(paste(new$data, new$repetition), paste(old$data, old$repetition)), ]
	keep = !is.na(new[[what]]) & !is.na(old[[what]])
	data.frame(data = new$data, repetition = new$repetition, change = 100 * log(new[[what]] / old[[what]]))[keep, ]
}
p_value = function(x) if (length(x) < 2 || stats::sd(x) == 0) NA else stats::t.test(x)$p.value
se = function(x) stats::sd(x) / sqrt(length(x))
# the repetitions are independent, the data sets are given
pooled = function(method, against, what){
	d = changes(method, against, what)
	by_rep = tapply(d$change, d$repetition, mean)
	each = split(d$change, d$data)
	data.frame(method = method, against = against, what = what, change = mean(by_rep), se = se(by_rep), p = p_value(by_rep), data_sets = length(each),
		better = sum(vapply(each, function(x) mean(x) < -2 * se(x), NA), na.rm = TRUE), worse = sum(vapply(each, function(x) mean(x) > 2 * se(x), NA), na.rm = TRUE))
}
others = setdiff(methods, "oob_residuals")
comparisons = do.call(rbind, c(
	lapply(others, pooled, "oob_residuals", "interval_score"),
	lapply(others, pooled, "oob_residuals", "pinball"),
	lapply(intersect(c("quantiles_1", "quantiles_10", "quantiles_20", "quantiles_50"), methods), pooled, "quantiles", "pinball"),
	lapply(intersect(c("all_observations_10", "ranger_10", "quantregForest_10"), methods), pooled, "quantiles_10", "pinball")))
comparisons$p_holm = stats::p.adjust(comparisons$p, "holm") #over all of them
comparisons$verdict = ifelse(is.na(comparisons$p_holm) | comparisons$p_holm >= 0.05, "no difference seen", ifelse(comparisons$change < 0, "**better**", "worse"))
utils::write.csv(comparisons, file.path(out, "comparisons.csv"), row.names = FALSE)

number = function(x, digits = 2) sprintf(paste0("%.", digits, "f"), x)
with_se = function(x, digits = 2) if (all(is.na(x))) "" else paste0(number(mean(x), digits), " (", number(se(x), digits), ")")
table_of = function(header, rows) c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
table_for = function(against, what){
	d = comparisons[comparisons$against == against & comparisons$what == what, ]
	table_of(c("method", "change in % (standard error)", "verdict", "data sets better / worse / all"), cbind(labels[d$method], sprintf("%+.1f (%.1f)", d$change, d$se), d$verdict, paste(d$better, d$worse, d$data_sets, sep = " / ")))
}
cells = function(what, rows, digits = 2) t(vapply(rows, function(data) vapply(methods, function(method) with_se(fits[[what]][fits$data == data & fits$method == method], digits), ""), character(length(methods))))
by_data = function(what, rows = data_sets, digits = 2) table_of(c("data", methods), cbind(rows, cells(what, rows, digits)))
known = data_sets[vapply(data_sets, function(data) any(!is.na(fits$distance[fits$data == data])), NA)]
two_kinds = data_sets[vapply(data_sets, function(data) any(!is.na(fits$coverage_low_noise[fits$data == data])), NA)]
# without a verdict, as they were added after the results were seen
extra = do.call(rbind, lapply(c("ranger_10", later), pooled, "quantiles_10", "pinball"))
of_noise = function(method){
	d = changes(method, "quantiles_10", "pinball")
	vapply(two_kinds, function(data) sprintf("%+.1f (%.1f)", mean(d$change[d$data == data]), se(d$change[d$data == data])), "")
}
overall = do.call(rbind, lapply(methods, function(method){
	d = fits[fits$method == method, ]
	base = fits[fits$method == "oob_residuals", ]
	base = base[match(paste(d$data, d$repetition), paste(base$data, base$repetition)), ]
	c(labels[[method]], with_se(tapply(100 * d$coverage, d$repetition, mean), 1), paste(range(round(100 * tapply(d$coverage, d$data, mean))), collapse = " to "), number(exp(mean(log(d$width / base$width)))),
		number(exp(mean(log(d$interval_score / base$interval_score)))), number(exp(mean(log(d$seconds / base$seconds))), 1), if (anyNA(d$memory_mb)) "" else number(stats::median(d$memory_mb), 0))
}))
each_alpha = do.call(rbind, lapply(others, function(method) c(labels[[method]], vapply(pinballs, function(what){
	x = pooled(method, "oob_residuals", what)
	sprintf("%+.1f (%.1f)", x$change, x$se)
}, ""))))
page = c(
	"# Quantile regression forests",
	"",
	paste0(num_reps, " repetitions with YARF ", paste(unique(fits$version), collapse = ", "), ", each with new training and test data. In brackets: standard errors over the repetitions. The verdicts take into account that there are ",
		nrow(comparisons), " comparisons (Holm's correction, 5%)."),
	"", "## Prediction intervals for 90%, from the quantiles for 0.05 and 0.95", "",
	table_of(c("method", "coverage, %", "lowest to highest data set", "width / that of the first", "interval score / that of the first", "time / that of the first", "memory, MB"), overall),
	"", "Change of the interval score against the out-of-bag errors. Below 0 is better.", "", table_for("oob_residuals", "interval_score"),
	"", "Coverage", "", by_data("coverage", digits = 3), "", "Width", "", by_data("width"), "", "Interval score", "", by_data("interval_score"),
	if (length(two_kinds)) c("", "## Coverage where there is little and where there is much noise", "", "In the third of the test data with the least noise", "", by_data("coverage_low_noise", two_kinds, 3), "", "and in that with the most",
		"", by_data("coverage_high_noise", two_kinds, 3)),
	"", "## Pinball loss", "", "The average over the quantiles for 0.05, 0.1, 0.25, 0.5, 0.75, 0.9 and 0.95, against the out-of-bag errors", "", table_for("oob_residuals", "pinball"),
	"", "The effect of nodesize, against the default forest", "", table_for("quantiles", "pinball"),
	"", "Other definitions and packages, against `nodesize = 10`", "", table_for("quantiles_10", "pinball"),
	if (length(later)) c("", "Is it the definition or `mtry`? Against `nodesize = 10` with `mtry` = p / 3. Added after the results above were seen, so without a verdict.", "",
		table_of(c("method", "all data sets", two_kinds), cbind(labels[extra$method], sprintf("%+.1f (%.1f)", extra$change, extra$se), t(vapply(extra$method, of_noise, character(length(two_kinds))))))),
	"", "Each quantile: change in % against the out-of-bag errors", "", table_of(c("method", sub("pinball_", "", pinballs)), each_alpha),
	"", "By data set", "", by_data("pinball", digits = 3),
	if (length(known)) c("", "## Distance from the true quantiles", "", "Mean absolute distance, over all seven quantiles", "", by_data("distance", known, 3), "", "for 0.05", "", by_data(distances[1], known, 3),
		"", "for 0.5", "", by_data("distance_0.5", known, 3), "", "and for 0.95", "", by_data(distances[length(distances)], known, 3)),
	"", "Time is that of the fit and the quantiles for the test data together, with one thread. The memory is its peak, on top of what R and the data take."
)
writeLines(page, file.path(out, "summary.md"))
cat(page, sep = "\n")
