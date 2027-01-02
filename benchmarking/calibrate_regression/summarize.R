# The report of compare.R, trees.R and honesty.R.
#
#   Rscript summarize.R --out report compare-1.csv compare-2.csv ... trees-1.csv ... honesty-1.csv ...
#
# It tells the three kinds of files apart by their names, and writes summary.md and the tables as csv files to the folder --out. That the line does not help is a result, not an error.
args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
if (!is.na(at)) args = args[-c(at, at + 1)]
read = function(kind) do.call(rbind, lapply(args[startsWith(basename(args), kind)], utils::read.csv))
fits = read("compare")
trees = read("trees")
honesty = read("honesty")
stopifnot(!is.null(fits))
dir.create(out, showWarnings = FALSE, recursive = TRUE)

error_of = function(x) stats::sd(x) / sqrt(length(x))
table_of = function(header, rows) c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
plain = function(x, digits = 3) format(signif(x, digits), trim = TRUE, scientific = FALSE, drop0trailing = TRUE)
p_of = function(x) if (stats::sd(x) == 0) 1 else stats::t.test(x)$p.value

# --- the errors for new data, on the same data and with the same forest ---
fits = fits[order(fits$repetition), ]
data_sets = unique(fits$data)
of = function(name, method, what) fits[[what]][fits$data == name & fits$method == method]
against = list(c("line", "forest"), c("any slope", "line"), c("slope of at least 1", "line"), c("only if clearly better", "line"), c("slope of at least 1", "forest"), c("only if clearly better", "forest"),
	c("line", "YARF_boost_once()"), c("line", "YARF_offset()"))
changes = do.call(rbind, lapply(against, function(pair) do.call(rbind, lapply(data_sets, function(name){
	change = 100 * log(of(name, pair[1], "rmse") / of(name, pair[2], "rmse"))
	data.frame(data = name, method = pair[1], against = pair[2], change = mean(change), se = error_of(change), p = p_of(change), worst = max(change))
}))))
changes$p = stats::p.adjust(changes$p, "holm") # many are looked at
changes$verdict = ifelse(changes$p >= 0.05, "", ifelse(changes$change < 0, "better", "worse"))
utils::write.csv(changes, file.path(out, "changes.csv"), row.names = FALSE)
rows_of = function(pair) changes[changes$method == pair[1] & changes$against == pair[2], ]
counts = t(vapply(against, function(pair) {d = rows_of(pair); c(paste(pair, collapse = " / "), sum(d$verdict == "better"), sum(d$verdict == "worse"), sprintf("%+.1f", mean(d$change)), sprintf("%+.1f", max(d$change)))}, character(5)))
cells = function(pair) {d = rows_of(pair); sprintf("%s%+.1f (%.1f)%s", ifelse(d$verdict == "", "", "**"), d$change, d$se, ifelse(d$verdict == "", "", "**"))}
mean_of = function(method, what) vapply(data_sets, function(name) mean(of(name, method, what)), 0)
ratio = function(method) vapply(data_sets, function(name) {x = 100 * log(of(name, method, "reported") / of(name, method, "rmse")); sprintf("%+.1f (%.1f)", mean(x), error_of(x))}, "")
slopes = vapply(data_sets, function(name) {x = of(name, "any slope", "slope"); sprintf("%.2f (%.2f to %.2f)", stats::median(x), min(x), max(x))}, "")
share = function(x) ifelse(is.na(x), "", paste0(plain(100 * x, 2), "%"))

page = c(
	"# Is a regression forest better on a line?", "",
	paste0(length(unique(fits$repetition)), " repetitions, each with new data. In brackets: standard errors over the repetitions. Clearly better or worse, and bold: p < 0.05 after Holm's correction for all ", nrow(changes), " cells."),
	"", "## On how many data sets", "",
	"The RMSE of the first one against that of the second one for new data; below 0, the first one is better.", "",
	table_of(c("comparison", "clearly better", "clearly worse", "mean change, %", "largest mean loss, %"), counts),
	"", "## For each data set", "", "The change of the RMSE in %.", "",
	table_of(c("data", "n", "RMSE of the forest", vapply(against, paste, "", collapse = " / ")), cbind(data_sets, round(mean_of("forest", "n")), plain(mean_of("forest", "rmse")), vapply(against, cells, character(length(data_sets))))),
	"", "## The slope, the reported errors, and predictions outside of the range", "",
	"The slope: median, smallest and largest of `lm(y ~ y_oob)`. Then by how many % the reported RMSE is above that for new data, and the shares of the new predictions that are outside of the range of the training responses, and below 0 if no response is.", "",
	table_of(c("data", "slope", "reported: forest", "line", "YARF_offset()", "outside: forest", "line", "below 0: line"),
		cbind(data_sets, slopes, ratio("forest"), ratio("line"), ratio("YARF_offset()"), share(mean_of("forest", "outside")), share(mean_of("line", "outside")), share(mean_of("line", "negative")))),
	"", "## Time", "",
	paste0("Seconds, mean over the data sets: forest ", plain(mean(mean_of("forest", "seconds")), 2), ", the line for it ", plain(mean(mean_of("line", "seconds")), 2), ", `YARF_boost_once()` ", plain(mean(mean_of("YARF_boost_once()", "seconds")), 2),
		" without its errors, `YARF_offset()` ", plain(mean(mean_of("YARF_offset()", "seconds")), 2), ".")
)

# --- few trees ---
if (!is.null(trees)){
	trees = trees[order(trees$repetition), ]
	parts = expand.grid(num_trees = unique(trees$num_trees), data = unique(trees$data), stringsAsFactors = FALSE)
	pick = function(k, method, what) trees[[what]][trees$data == parts$data[k] & trees$num_trees == parts$num_trees[k] & trees$method == method]
	change = function(method, than) vapply(seq_len(nrow(parts)), function(k) {x = 100 * log(pick(k, method, "rmse") / pick(k, than, "rmse")); sprintf("%+.2f (%.2f)", mean(x), error_of(x))}, "")
	slope = function(method) vapply(seq_len(nrow(parts)), function(k) sprintf("%.2f", mean(pick(k, method, "slope"))), "")
	page = c(page, "", "## Few trees", "", "The mean slope of `YARF_calibrate()`, of the same without the noise of the missing trees, and of the best line for the true means of new data. Then the change of the RMSE in %.", "",
		table_of(c("data", "trees", "slope", "without the noise", "best", "line / forest", "without the noise / line", "best / line"),
			cbind(parts$data, parts$num_trees, slope("line"), slope("without the noise"), slope("best"), change("line", "forest"), change("without the noise", "line"), change("best", "line"))))
}

# --- are the errors honest? ---
if (!is.null(honesty)){
	honesty$above = 100 * log(honesty$reported / honesty$true)
	methods = unique(honesty$method)
	parts = unique(honesty[, c("data", "leaves")])
	parts = parts[order(match(parts$data, unique(honesty$data))), ]
	pick = function(k, method, what) honesty[[what]][honesty$data == parts$data[k] & honesty$leaves == parts$leaves[k] & honesty$method == method]
	show = function(method, what, format) vapply(seq_len(nrow(parts)), function(k) {x = pick(k, method, what); if (length(x) == 0) "" else sprintf(format, mean(x), error_of(x))}, "")
	page = c(page, "", "## Are the errors after the correction honest?", "", "By how many % the reported RMSE is above that for new data, for three sizes of the leaves (`nodesize`), and the out-of-bag R^2 of the line, which should not be above 0 for noise.", "",
		table_of(c("data", "leaves", methods, "R^2, line", "R^2, any slope"), cbind(parts$data, parts$leaves, vapply(methods, show, character(nrow(parts)), "above", "%+.1f (%.1f)"), show("line", "r_squared", "%.3f (%.3f)"), show("any slope", "r_squared", "%.3f (%.3f)"))))
}
writeLines(page, file.path(out, "summary.md"))
cat(page, sep = "\n")
