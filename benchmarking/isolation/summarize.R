# The report of compare.R: does an isolation forest find outliers better than simple distances do?
#
#   Rscript summarize.R --out report scores-1.csv scores-2.csv ...
#
# It writes summary.md and the comparisons as a csv file to the folder --out. That an isolation forest is not better is a result, not an error.
args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
files = if (is.na(at)) args else args[-c(at, at + 1)]
stopifnot(length(files) > 0)
scores = unique(do.call(rbind, lapply(files, utils::read.csv)))
dir.create(out, showWarnings = FALSE, recursive = TRUE)

error_of = function(x) stats::sd(x) / sqrt(length(x))
table_of = function(header, rows) c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
methods = unique(scores$method)
data_sets = unique(scores$data)
of = function(name, method, what) {d = scores[scores$data == name & scores$method == method, ]; d[[what]][order(d$repetition)]}

changes = do.call(rbind, lapply(c("auc", "average_precision"), function(what) do.call(rbind, lapply(setdiff(methods, "isolation"), function(method) do.call(rbind, lapply(data_sets, function(name){
	change = of(name, "isolation", what) - of(name, method, what)
	data.frame(measure = what, data = name, against = method, change = mean(change), se = error_of(change), p = if (stats::sd(change) == 0) 1 else stats::t.test(change)$p.value)
}))))))
changes$p = stats::p.adjust(changes$p, "holm") # many are looked at
changes$verdict = ifelse(changes$p >= 0.05, "", ifelse(changes$change > 0, "better", "worse"))
utils::write.csv(changes, file.path(out, "changes.csv"), row.names = FALSE)

# the mean of each method; for the others also whether the isolation forest differs from it
means = function(what) t(vapply(data_sets, function(name) c(name, vapply(methods, function(method){
	x = of(name, method, what)
	verdict = changes$verdict[changes$measure == what & changes$data == name & changes$against == method]
	paste0(sprintf("%.3f (%.3f)", mean(x), error_of(x)), if (identical(verdict, "better")) " +" else if (identical(verdict, "worse")) " **-**")
}, "")), character(length(methods) + 1)))
shares = t(vapply(data_sets, function(name) {d = scores[scores$data == name & scores$method == "isolation", ]; c(name, d$n[1], d$outliers[1])}, character(3)))
counts = t(vapply(setdiff(methods, "isolation"), function(method) c(method, unlist(lapply(c("auc", "average_precision"), function(what) {
	v = changes$verdict[changes$measure == what & changes$against == method & changes$data != "no outliers"]
	c(sum(v == "better"), sum(v == "worse"), sum(v == ""))
}))), character(7)))
page = c(
	"# Does an isolation forest find outliers better than simple distances do?", "",
	paste0(length(unique(scores$repetition)), " repetitions with YARF ", paste(unique(scores$version), collapse = ", "), ". In brackets: standard errors over the repetitions."),
	paste0("`+`: the isolation forest (first column) is better than this method, `**-**`: it is worse, both for p < 0.05 after Holm's correction for all ", nrow(changes), " comparisons."),
	"", "## Area under the ROC curve", "", "0.5 is guessing.", "", table_of(c("data", methods), means("auc")),
	"", "## Average precision", "", "Guessing has the share of outliers.", "", table_of(c("data", methods), means("average_precision")),
	"", "## On how many data sets is the isolation forest better or worse?", "", table_of(c("against", "AUC: better", "worse", "no difference seen", "precision: better", "worse", "no difference seen"), counts),
	"", "## Data", "", table_of(c("data", "observations", "outliers"), shares),
	"", "## Seconds", "", table_of(c("method", "mean"), cbind(methods, vapply(methods, function(method) sprintf("%.3f", mean(scores$seconds[scores$method == method])), "")))
)
writeLines(page, file.path(out, "summary.md"))
cat(page, sep = "\n")
