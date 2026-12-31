# The report of compare.R: how often is a new response in the intervals from out-of-bag errors, and how wide are they?
#
#   Rscript summarize.R --out report intervals-1.csv intervals-2.csv ...
#
# Writes summary.md and summary.csv to the folder --out. That intervals cover too little is a result, not an error.
args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
if (!is.na(at)) args = args[-c(at, at + 1)]
stopifnot(length(args) > 0)
fits = unique(do.call(rbind, lapply(args, utils::read.csv)))
dir.create(out, showWarnings = FALSE, recursive = TRUE)
ALPHA = 1 - fits$level[1]

error_of = function(x) stats::sd(x) / sqrt(length(x))
percent = function(x, digits = 1) sprintf(paste0("%.", digits, "f"), 100 * mean(x))
with_error = function(x, digits = 1) sprintf(paste0("%.", digits, "f (%.", digits, "f)"), 100 * mean(x), 100 * error_of(x))
table_of = function(header, rows) c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
by = function(rows, columns) split(rows, do.call(paste, c(lapply(rows[columns], function(x) sprintf("%06s", match(x, unique(x)))))))
methods = unique(fits$method)
p_value = function(x) if (length(x) < 2) NA else if (stats::sd(x) == 0) as.numeric(all(x == 0)) else stats::t.test(x)$p.value

# --- coverage of predict(interval = "oob"), and the other ways next to it ---
main = fits[fits$design != "grid", ]
rows_of = function(design) do.call(rbind, lapply(by(main[main$design == design, ], "data"), function(rows){
	cells = vapply(methods, function(method) with_error(rows$coverage[rows$method == method]), "")
	oob = rows[rows$method == "oob", ]
	c(oob$data[1], round(stats::median(oob$n)), cells, signif(mean(oob$width), 3), sprintf("%.1f / %.1f", 100 * mean(oob$below), 100 * mean(oob$above)), percent(oob$coverage < 1 - ALPHA - 0.05, 0))
}))
header = c("data", "n", paste(methods, "%"), "width of oob", "oob: below / above, %", "forests with oob coverage under 85%, %")

# --- interval scores against oob, on the same forests ---
scores = do.call(rbind, lapply(by(main, "data"), function(rows) do.call(rbind, lapply(setdiff(methods, "oob"), function(method){
	of = function(m) {d = rows[rows$method == m, ]; d$interval_score[order(d$repetition)]}
	change = 100 * log(of(method) / of("oob"))
	data.frame(data = rows$data[1], method = method, change = mean(change), error = error_of(change), p = p_value(change))
}))))
scores$p = stats::p.adjust(scores$p, "holm")
scores$verdict = ifelse(is.na(scores$p) | scores$p >= 0.05, "no difference seen", ifelse(scores$change < 0, "better than oob", "worse than oob"))

# --- by region ---
regions = fits[fits$design != "common" & fits$method == "oob", ]
region_rows = function(rows) do.call(rbind, lapply(by(rows, c("data", "n", "nodesize")), function(d)
	c(d$data[1], d$n[1], if (is.na(d$nodesize[1])) "default" else d$nodesize[1], with_error(d$coverage), with_error(d$coverage_low), with_error(d$coverage_high), signif(mean(d$width), 3), sprintf("%.1f", 100 * stats::sd(d$coverage)))))
region_header = c("data", "n", "nodesize", "all, %", "x_6 below 0.5, %", "x_6 above 0.5, %", "width", "sd between forests, points")

summary = do.call(rbind, lapply(by(fits, c("design", "data", "n", "nodesize", "method")), function(d) data.frame(d[1, c("design", "data", "method", "nodesize")], n = stats::median(d$n), repetitions = nrow(d),
	coverage = mean(d$coverage), coverage_se = error_of(d$coverage), width = mean(d$width), interval_score = mean(d$interval_score), interval_score_se = error_of(d$interval_score), coverage_low = mean(d$coverage_low),
	coverage_high = mean(d$coverage_high), seconds = mean(d$seconds), interval_seconds = mean(d$interval_seconds), memory_mb = mean(d$memory_mb))))
utils::write.csv(summary, file.path(out, "summary.csv"), row.names = FALSE)

oob = fits[fits$method == "oob", ]
page = c(
	"# Prediction intervals from out-of-bag errors",
	"",
	paste0(length(unique(fits$repetition)), " repetitions with YARF ", paste(unique(fits$version), collapse = ", "), ", each with new training and test data, level ", fits$level[1], ". In brackets: standard errors over the repetitions."),
	"", "## Data sets of all benchmarks of intervals", "", table_of(header, rows_of("common")),
	"", "## Simulations with known noise", "", table_of(header, rows_of("known")),
	"", "## Interval scores against predict(interval = \"oob\")", "",
	"Change of the mean interval score in %, on the same forests; below 0 is better. The verdict takes into account how many are looked at (Holm's correction, 5%).", "",
	table_of(c("data", "method", "change (standard error)", "verdict"), cbind(scores$data, scores$method, sprintf("%+.2f (%.2f)", scores$change, scores$error), scores$verdict)),
	"", "## Where there is little and much noise", "",
	"The noise of `two sizes of noise` has a standard deviation of 1 where x_6 is below 0.5 and of 5 elsewhere, that of `growing noise` one of 6 x_6.", "", table_of(region_header, region_rows(regions[regions$design == "known", ])),
	"", "## Sizes of the data and of the nodes", "", table_of(region_header, region_rows(regions[regions$design == "grid", ])),
	"",
	sprintf("The intervals for the test data took %.0f%% of the time of the fit on average. One thread for each fit.", 100 * mean(oob$interval_seconds / (oob$seconds - oob$interval_seconds)))
)
writeLines(page, file.path(out, "summary.md"))
cat(page, sep = "\n")
