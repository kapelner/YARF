# The report of compare.R: are two forests better than one for counts with many zeros, in the mean, the probability of zero and the whole distribution? Is the error that they report the true one?
#
#   Rscript summarize.R --out report fits-1.csv fits-2.csv ...
#
# It writes summary.md and the tables as csv files to the folder --out. That two forests do not help is a result, not an error.
args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
if (!is.na(at)) args = args[-c(at, at + 1)]
stopifnot(length(args) > 0)
fits = unique(do.call(rbind, lapply(args, utils::read.csv)))
dir.create(out, showWarnings = FALSE, recursive = TRUE)

error_of = function(x) stats::sd(x) / sqrt(length(x))
table_of = function(header, rows) c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
data_sets = unique(fits$data)
of = function(name, method, what) {d = fits[fits$data == name & fits$method == method, ]; stats::setNames(d[[what]], d$repetition)}
# on the same data, for the repetitions that both have
paired = function(name, pair, what, f){
	a = of(name, pair[1], what)
	b = of(name, pair[2], what)
	same = intersect(names(a), names(b))
	x = f(a[same], b[same])
	x[!is.na(x)]
}
in_percent = function(a, b) 100 * (a / b - 1)
difference = function(a, b) a - b

two = "two forests"
one = "Poisson forest"
larger = function(method) paste0(method, ", larger leaves")
# what is compared, and how: a log score can be near 0 or below it, so its differences are taken as they are
comparisons = function(what, f, pairs) do.call(rbind, lapply(pairs, function(pair) do.call(rbind, lapply(data_sets, function(name){
	x = paired(name, pair, what, f)
	if (length(x) < 2) return(NULL)
	data.frame(what = what, data = name, method = pair[1], against = pair[2], change = mean(x), se = error_of(x), p = if (stats::sd(x) > 0) stats::t.test(x)$p.value else 1, num = length(x))
}))))
of_forests = list(c(two, one), c(larger(two), larger(one)), c(larger(two), one), c(two, "ordinary forest"), c(two, "hurdle regression"), c(larger(two), "hurdle regression"))
of_truth = list(c(two, one), c(larger(two), larger(one)), c(larger(two), "hurdle regression"))
of_paper = list(c("splits of the paper", larger(two)), c("as in the paper", larger(two)))
changes = rbind(comparisons("deviance", in_percent, of_forests), comparisons("log_score", difference, of_forests), comparisons("rmse", in_percent, of_forests),
	comparisons("error_of_mean", in_percent, of_truth), comparisons("error_of_zero", in_percent, of_truth), comparisons("error_of_rate", in_percent, of_truth),
	comparisons("deviance", in_percent, of_paper), comparisons("log_score", difference, of_paper), comparisons("error_of_rate", in_percent, of_paper),
	comparisons("log_score", difference, list(c("rates of the forest", two))), comparisons("error_of_rate", in_percent, list(c("rates of the forest", two))), comparisons("deviance", in_percent, list(c("rates of the forest", two))))
changes$p = stats::p.adjust(changes$p, "holm") # of all cells of all tables
changes$verdict = ifelse(changes$p >= 0.05, "", ifelse(changes$change < 0, " better", " **worse**"))
utils::write.csv(changes, file.path(out, "changes.csv"), row.names = FALSE)

cells = function(what, pair, digits) vapply(data_sets, function(name){
	d = changes[changes$what == what & changes$data == name & changes$method == pair[1] & changes$against == pair[2], ]
	if (nrow(d) == 0) "" else sprintf(paste0("%+.", digits, "f (%.", digits, "f)%s"), d$change, d$se, d$verdict)
}, "")
table_for = function(what, pairs, digits, level = NULL){
	body = vapply(pairs, function(pair) cells(what, pair, digits), character(length(data_sets)))
	keep = rowSums(body != "") > 0
	first = if (!is.null(level)) vapply(data_sets, function(name) signif(mean(of(name, level, what)), 3), 0)
	table_of(c("data", if (!is.null(level)) level, vapply(pairs, paste, "", collapse = " against ")), cbind(data_sets, first, body)[keep, , drop = FALSE])
}

honest = do.call(rbind, lapply(c(two, one, larger(two), larger(one)), function(method) do.call(rbind, lapply(data_sets, function(name){
	d = fits[fits$data == name & fits$method == method, ]
	ratio = in_percent(d$reported_deviance, d$deviance)
	score = d$reported_log_score - d$log_score
	c(name, method, sprintf("%+.1f (%.1f)", mean(ratio), error_of(ratio)), sprintf("%+.3f (%.3f)", mean(score), error_of(score)))
}))))
# does the log score that both models report tell which one has the lower one for new data?
right = vapply(data_sets, function(name) mean(sign(paired(name, c(two, one), "reported_log_score", difference)) == sign(paired(name, c(two, one), "log_score", difference))), 0)

seconds = vapply(unique(fits$method), function(method) mean(vapply(unique(fits$data[fits$method == method]), function(name) mean(of(name, method, "seconds")) / mean(of(name, one, "seconds")), 0)), 0)
page = c(
	"# Two forests or one for counts with many zeros?", "",
	paste0(length(unique(fits$repetition)), " repetitions with YARF ", paste(unique(fits$version), collapse = ", "), ", each with new training data. Mean changes on the same data, in brackets their standard errors over the repetitions; below 0 is better. `better` and `worse` are for p < 0.05 after Holm's ",
		"correction for all ", nrow(changes), " cells of all tables."),
	"", "## The predicted mean: change of the Poisson deviance for new data, in %", "",
	table_of(c("data", "zeros, %", "explained by one forest, %"), cbind(data_sets, vapply(data_sets, function(name) round(100 * mean(of(name, one, "zeros"))), 0), vapply(data_sets, function(name) round(100 * mean(1 - of(name, one, "deviance") / of(name, one, "null_deviance")), 1), 0))), "",
	table_for("deviance", of_forests, 1, one),
	"", "RMSE, in %", "", table_for("rmse", of_forests, 1, one),
	"", "## The whole distribution: change of the log score", "",
	"The mean of -log(the probability of the count). A single forest and the ordinary one are taken for Poisson distributions with their mean.", "", table_for("log_score", of_forests, 3, one),
	"", "## Against the truth of the simulations: change of the mean absolute error, in %", "", "Of the mean", "", table_for("error_of_mean", of_truth, 1, one), "", "Of the probability of zero", "", table_for("error_of_zero", of_truth, 1, one),
	"", "Of lambda", "", table_for("error_of_rate", of_truth, 1, one),
	"", "## Splits and rates as in the paper, against those of YARF_counts()", "", "`splits of the paper`: by the likelihood without zeros. `as in the paper`: also the mean of the lambdas of the trees. All with larger leaves.", "",
	"Deviance, in %", "", table_for("deviance", of_paper, 1), "", "Log score", "", table_for("log_score", of_paper, 4), "", "Mean absolute error of lambda, in %", "", table_for("error_of_rate", of_paper, 1),
	"", "## Exposures: the rates of the second forest as they are, against those with the likelihood without zeros", "",
	table_of(c("data", "deviance, %", "log score", "error of lambda, %"), {
		pair = c("rates of the forest", two)
		body = cbind(data_sets, cells("deviance", pair, 1), cells("log_score", pair, 3), cells("error_of_rate", pair, 1))
		body[body[, 2] != "", , drop = FALSE]
	}),
	"", "## Is the reported error the true one?", "", "How much larger is the out-of-bag error than that for new data? The deviance in %, the log score as a difference.", "", table_of(c("data", "method", "deviance", "log score"), honest),
	"", "In how many % of the repetitions do the out-of-bag log scores of two forests and one tell which of them is better for new data?", "", table_of(c("data", "right, %"), cbind(data_sets, round(100 * right))),
	"", "Predictions that said that a count of the test data cannot be, on average for each fit:", "",
	table_of(c("data", unique(fits$method)), cbind(data_sets, vapply(unique(fits$method), function(method) vapply(data_sets, function(name) {x = of(name, method, "impossible"); if (length(x) == 0) "" else sprintf("%.2f", mean(x))}, ""), character(length(data_sets))))),
	"", "## Time", "", "Against a single Poisson forest, with the out-of-bag errors, one thread for each:", "", paste0("* ", names(seconds), ": ", signif(seconds, 2)),
	"", paste0("The hurdle regression gave no result in ", sum(vapply(data_sets, function(name) length(of(name, one, "deviance")) - length(of(name, "hurdle regression", "deviance")), 0)), " of ", sum(fits$method == one), " fits.")
)
writeLines(page, file.path(out, "summary.md"))
cat(page, sep = "\n")
