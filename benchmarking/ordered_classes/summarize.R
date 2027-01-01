# The report of compare.R: which way to a class is the best for which measure, and are the out-of-bag errors those for new data?
#
#   Rscript summarize.R --out report ordinal-1.csv ordinal-2.csv ...
#
# Writes summary.md and summary.csv to the folder --out. That the method does worse is a result, not an error.
args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
if (!is.na(at)) args = args[-c(at, at + 1)]
stopifnot(length(args) > 0)
fits = unique(do.call(rbind, lapply(args, utils::read.csv)))
dir.create(out, showWarnings = FALSE, recursive = TRUE)

error_of = function(x) stats::sd(x) / sqrt(length(x))
p_value = function(x) if (length(x) < 2) NA else if (stats::sd(x) == 0) as.numeric(all(x == 0)) else stats::t.test(x)$p.value
table_of = function(header, rows) c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
data_sets = unique(fits$data)
methods = unique(fits$method)
of = function(name, method, column){
	d = fits[fits$data == name & fits$method == method, ]
	d[[column]][order(d$repetition)]
}
lower = c("mae", "rps")
labels = c(kappa_quadratic = "Weighted kappa, quadratic", kappa_linear = "Weighted kappa, linear", mae = "Mean distance in classes", accuracy = "Share of right classes", youden = "Mean of Youden's indices", rps = "Ranked probability score")

# --- means ---
means = function(measure){
	#all ways from the scores 1, 2, 3, ... to a class have the same probabilities
	shown = if (measure == "rps") c("classification", "ranks, median") else methods
	rows = t(vapply(data_sets, function(name) c(name, sprintf("%.3f", vapply(shown, function(method) mean(of(name, method, measure)), 0))), character(length(shown) + 1)))
	table_of(c("data", shown), rows)
}

# --- comparisons, all named before the results were seen: a method, another one and the measure that the first was made for ---
pairs = list(
	#do cuts help?
	c("ranks, cuts for kappa", "ranks, middle", "kappa_quadratic"),
	c("ranks, cuts for kappa", "ranks, line", "kappa_quadratic"),
	c("ranks, median", "ranks, middle", "mae"),
	c("ranks, median", "ranks, cuts for MAE", "mae"),
	#does the order help?
	c("ranks, cuts for kappa", "classification", "kappa_quadratic"),
	c("ranks, median", "classification", "mae"),
	c("ranks, median", "classification", "accuracy"),
	c("ranks, median", "classification", "rps")
)
compared = do.call(rbind, lapply(pairs, function(pair) do.call(rbind, lapply(data_sets, function(name){
	difference = of(name, pair[1], pair[3]) - of(name, pair[2], pair[3])
	data.frame(method = pair[1], other = pair[2], measure = pair[3], data = name, difference = mean(difference), error = error_of(difference), p = p_value(difference))
}))))
compared$p = stats::p.adjust(compared$p, "holm")
clear = !is.na(compared$p) & compared$p < 0.05
compared$cell = sprintf("%s%+.3f (%.3f)%s", ifelse(clear, "**", ""), compared$difference, compared$error, ifelse(clear, "**", ""))
better = ifelse(compared$measure %in% lower, -1, 1) * compared$difference > 0
verdicts = do.call(rbind, lapply(pairs, function(pair){
	rows = compared$method == pair[1] & compared$other == pair[2] & compared$measure == pair[3]
	c(pair[1], pair[2], labels[[pair[3]]], sum(rows & clear & better), sum(rows & clear & !better), sum(rows & !clear))
}))
difference_rows = t(vapply(data_sets, function(name) c(name, vapply(pairs, function(pair) compared$cell[compared$method == pair[1] & compared$other == pair[2] & compared$measure == pair[3] & compared$data == name], "")), character(length(pairs) + 1)))
half = ceiling(length(pairs) / 2)
pair_names = vapply(pairs, function(pair) paste0(pair[1], " - ", pair[2], ": ", pair[3]), "")

# --- out of bag ---
oob_cell = function(name, method, measure, kind){
	x = of(name, method, paste0(kind, ".", measure)) - of(name, method, measure)
	sprintf("%+.3f (%.3f)", mean(x), error_of(x))
}
oob_rows = t(vapply(data_sets, function(name) c(name,
	oob_cell(name, "ranks, cuts for kappa", "kappa_quadratic", "oob"), oob_cell(name, "ranks, cuts for kappa", "kappa_quadratic", "uncorrected"),
	oob_cell(name, "ranks, median", "mae", "oob"), oob_cell(name, "ranks, median", "rps", "oob")), character(5)))
seconds = t(vapply(data_sets, function(name) c(name, stats::median(of(name, methods[1], "n")), sprintf("%.1f", vapply(c("classification", "ranks, median", "ranks, cuts for kappa"), function(method) mean(of(name, method, "seconds")), 0))), character(5)))

summary = do.call(rbind, lapply(split(fits, paste(fits$data, fits$method)), function(d) data.frame(d[1, c("data", "method")], repetitions = nrow(d), t(colMeans(d[names(labels)])), se = t(vapply(d[names(labels)], error_of, 0)), seconds = mean(d$seconds))))
utils::write.csv(summary, file.path(out, "summary.csv"), row.names = FALSE)
utils::write.csv(compared[names(compared) != "cell"], file.path(out, "comparisons.csv"), row.names = FALSE)

page = c(
	"# Ordered classes",
	"",
	paste0(length(unique(fits$repetition)), " repetitions with YARF ", paste(unique(fits$version), collapse = ", "), ", each with new training and test data. In brackets: standard errors over the repetitions."),
	"", "## Comparisons", "",
	paste0("On how many of the ", length(data_sets), " data sets the first method was better or worse than the second one, after Holm's correction for all ", nrow(compared), " comparisons (5%)."), "",
	table_of(c("method", "compared with", "measure", "better", "worse", "no clear difference"), verdicts),
	"", "The mean differences. Bold: clear ones.", "",
	table_of(c("data", pair_names[1 : half]), difference_rows[, 1 : (half + 1)]), "",
	table_of(c("data", pair_names[-(1 : half)]), difference_rows[, c(1, (half + 2) : ncol(difference_rows))]),
	"", "## Means for new data", "",
	unlist(lapply(names(labels), function(measure) c(paste0("### ", labels[[measure]], if (measure %in% lower) " (lower is better)"), "", means(measure), ""))),
	"## Out-of-bag errors", "",
	"The measure out of bag minus that for new data. `honest`: what was chosen for an observation did not see it. `same`: with what was chosen for all observations.", "",
	table_of(c("data", "ranks, cuts: kappa, honest", "same", "ranks, median: mean distance", "ranks, median: RPS"), oob_rows),
	"", "## Time", "", "Seconds of one processor.", "",
	table_of(c("data", "n", "classification", "ranks, median", "ranks, cuts"), seconds)
)
writeLines(page, file.path(out, "summary.md"))
cat(page, sep = "\n")
