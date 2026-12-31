# The report of compare.R: are intervals, biases and squared errors from similar observations better than what is the same for all?
#
#   Rscript summarize.R --out report intervals-1.csv ... predictions-1.csv ...
#
# Writes summary.md and summary.csv to the folder --out. That the method is worse is a result, not an error.
args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
if (!is.na(at)) args = args[-c(at, at + 1)]
stopifnot(length(args) > 0)
files = lapply(args, utils::read.csv)
has_scores = vapply(files, function(file) "interval_score" %in% names(file), TRUE)
fits = unique(do.call(rbind, files[has_scores]))
predictions = unique(do.call(rbind, files[!has_scores]))
dir.create(out, showWarnings = FALSE, recursive = TRUE)

error_of = function(x) stats::sd(x) / sqrt(length(x))
with_error = function(x, digits = 1) sprintf(paste0("%.", digits, "f (%.", digits, "f)"), mean(x), error_of(x))
signed = function(x) sprintf("%+.1f (%.1f)", mean(x), error_of(x))
table_of = function(header, rows) c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
by = function(rows, columns) split(rows, do.call(paste, c(lapply(rows[columns], function(x) sprintf("%06s", match(x, unique(x)))))))
p_value = function(x) if (length(x) < 2 || anyNA(x)) NA else if (stats::sd(x) == 0) as.numeric(all(x == 0)) else stats::t.test(x)$p.value
# the values of a column for one method, in the order of the repetitions
column_of = function(rows, method, column) {d = rows[rows$method == method, ]; d[[column]][order(d$repetition)]}
# Changes in % of `column` from one method to another on the same data, for each data set, with the p-values of Holm for all rows of the result
changes = function(rows, column, pairs, columns = "data"){
	result = do.call(rbind, lapply(by(rows, columns), function(d) do.call(rbind, lapply(pairs, function(pair){
		change = 100 * log(column_of(d, pair[1], column) / column_of(d, pair[2], column))
		data.frame(d[1, c("data", "design", "n", "nodesize")], method = pair[1], against = pair[2], change = mean(change), error = error_of(change), p = p_value(change))
	}))))
	result$p = stats::p.adjust(result$p, "holm")
	result$verdict = ifelse(is.na(result$p) | result$p >= 0.05, "", ifelse(result$change < 0, "better", "**worse**"))
	result
}
cells = function(table, against) {d = table[table$against == against, ]; sprintf("%+.1f (%.1f) %s", d$change, d$error, d$verdict)}

main = fits[fits$design != "grid", ]
others = c("oob", "quantiles", "conformal")
scores = changes(main, "interval_score", lapply(others, function(other) c("local", other)))
coverage = do.call(rbind, lapply(by(main, "data"), function(d) c(d$data[1], round(stats::median(d$n)), vapply(c("local", others), function(m) with_error(100 * column_of(d, m, "coverage")), ""))))

# over the data sets: the mean over their means, and its standard error over the repetitions
common = fits[fits$design == "common", ]
overall = do.call(rbind, lapply(c("oob", "conformal", "quantiles", "local", "baseline"), function(m){
	of_data = lapply(by(common, "data"), function(d) list(coverage = 100 * column_of(d, m, "coverage"), width = 100 * log(column_of(d, m, "width") / column_of(d, "oob", "width")),
		score = 100 * log(column_of(d, m, "interval_score") / column_of(d, "oob", "interval_score"))))
	mean_of = function(what) rowMeans(do.call(cbind, lapply(of_data, `[[`, what)))
	range = range(vapply(of_data, function(d) mean(d$coverage), 1))
	c(m, with_error(mean_of("coverage")), sprintf("%.0f to %.0f", range[1], range[2]), signed(mean_of("width")), signed(mean_of("score")))
}))

regions = do.call(rbind, lapply(by(fits[fits$design != "common", ], c("design", "data", "n", "nodesize")), function(d) c(d$data[1], d$n[1], if (is.na(d$nodesize[1])) "default" else d$nodesize[1],
	unlist(lapply(c("local", "oob", "quantiles"), function(m) sprintf("%.0f / %.0f", 100 * mean(column_of(d, m, "coverage_low")), 100 * mean(column_of(d, m, "coverage_high"))))),
	signed(100 * log(column_of(d, "local", "interval_score") / column_of(d, "oob", "interval_score"))))))

main_predictions = predictions[predictions$design != "grid", ]
corrected = changes(main_predictions, "mse", list(c("corrected", "forest"), c("boosted_once", "forest")))
to_mean = do.call(rbind, lapply(by(main_predictions[main_predictions$design == "known", ], "data"), function(d) c(d$data[1], vapply(c("forest", "corrected", "boosted_once"), function(m) sprintf("%.3g", mean(column_of(d, m, "mse_to_mean"))), ""))))
sizes = do.call(rbind, lapply(by(main_predictions[main_predictions$method == "forest", ], "data"), function(d){
	change = d$size_score_local - d$size_score_same
	data.frame(data = d$data[1], change = mean(change), error = error_of(change), p = p_value(change), ratio = with_error(d$size_ratio, 2))
}))
sizes$p = stats::p.adjust(sizes$p, "holm")
sizes$verdict = ifelse(is.na(sizes$p) | sizes$p >= 0.05, "", ifelse(sizes$change < 0, "better", "**worse**"))

summary = do.call(rbind, lapply(by(fits, c("design", "data", "n", "nodesize", "method")), function(d) data.frame(d[1, c("design", "data", "method", "nodesize")], n = stats::median(d$n), repetitions = nrow(d),
	coverage = mean(d$coverage), coverage_se = error_of(d$coverage), width = mean(d$width), interval_score = mean(d$interval_score), interval_score_se = error_of(d$interval_score), coverage_low = mean(d$coverage_low),
	coverage_high = mean(d$coverage_high), seconds = mean(d$seconds), interval_seconds = mean(d$interval_seconds), memory_mb = mean(d$memory_mb))))
utils::write.csv(summary, file.path(out, "summary.csv"), row.names = FALSE)

page = c(
	"# Errors of similar observations", "",
	paste0(length(unique(fits$repetition)), " repetitions with YARF ", paste(unique(fits$version), collapse = ", "), ", level ", fits$level[1], ". In brackets: standard errors over the repetitions. Changes are in %, and below 0 is better. \"better\" and \"worse\" take into account how many are looked at in a table (Holm's correction, 5%)."),
	"", "## The seven data sets of all benchmarks of intervals", "", "Changes against `oob`.", "", table_of(c("intervals", "coverage, %", "of a data set", "width", "interval score"), overall),
	"", "## Coverage, %", "", table_of(c("data", "n", "local", others), coverage),
	"", "## Change of the interval score by local", "", table_of(c("data", paste("against", others)), do.call(cbind, c(list(scores$data[scores$against == "oob"]), lapply(others, function(o) cells(scores, o))))),
	"", "## Where the feature that matters is below and above 0.5, coverage in %", "", table_of(c("data", "n", "nodesize", "local", "oob", "quantiles", "interval score of local against oob"), regions),
	"", "## The mean squared error of predictions, against the forest", "", table_of(c("data", "without the bias", "YARF_boost_once()"),
		cbind(corrected$data[corrected$method == "corrected"], cells(corrected[corrected$method == "corrected", ], "forest"), cells(corrected[corrected$method == "boosted_once", ], "forest"))),
	"", "The mean squared distance to the true mean:", "", table_of(c("data", "forest", "without the bias", "YARF_boost_once()"), to_mean),
	"", "## The size of the errors", "", "The score log(s) + e^2 / s of the estimates s of the mean squared error, less that of one number for all rows, and the mean estimate divided by the mean squared error.", "",
	table_of(c("data", "score", "", "estimate / actual"), cbind(sizes$data, sprintf("%+.3f (%.3f)", sizes$change, sizes$error), sizes$verdict, sizes$ratio)),
	"", "## Time", "", table_of(c("data", "n", "fit, s", paste(c("local", others), "s")), do.call(rbind, lapply(by(fits[fits$design != "common" & (is.na(fits$nodesize) | fits$nodesize == 5), ], c("data", "n")), function(d)
		c(d$data[1], d$n[1], sprintf("%.1f", mean(d$seconds - d$interval_seconds)), vapply(c("local", others), function(m) if (m %in% d$method) sprintf("%.1f", mean(column_of(d, m, "interval_seconds"))) else "", "")))))
)
writeLines(page, file.path(out, "summary.md"))
cat(page, sep = "\n")
