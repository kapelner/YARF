# The report of compare.R
#
#   Rscript summarize.R --out report fits-1.csv fits-2.csv ...
#
# Writes summary.md and comparisons.csv to the folder --out. That a method is worse is a result, not an error.
args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
if (!is.na(at)) args = args[-c(at, at + 1)]
stopifnot(length(args) > 0)
fits = unique(do.call(rbind, lapply(args, utils::read.csv, check.names = FALSE)))
dir.create(out, showWarnings = FALSE, recursive = TRUE)

levels_of_tail = c("0.99", "0.995", "0.999")
data_sets = unique(fits$data)
simulated = data_sets[vapply(data_sets, function(data) !anyNA(fits$rmse_0.99[fits$data == data]), NA)]
real = setdiff(data_sets, simulated)
methods = unique(fits$method)
methods = c(methods[!startsWith(methods, "later")], methods[startsWith(methods, "later")]) #see compare.R
se = function(x) stats::sd(x) / sqrt(length(x))
# 100 log(error of `method` / error of `against`) for each repetition, in their order
changes = function(data, method, against, what){
	of = function(m){
		d = fits[fits$data == data & fits$method == m, ]
		d[[what]][order(d$repetition)]
	}
	100 * log(of(method) / of(against))
}
in_percent = function(change) 100 * (exp(change / 100) - 1)
# the comparisons that were planned: each forest against its own quantiles and against the errors
pairs = list(c("extreme", "quantiles"), c("extreme", "errors"), c("extreme_40", "quantiles_40"), c("extreme_40", "errors"), c("honest_40", "honest_quantiles_40"), c("honest_40", "errors"))
comparisons = do.call(rbind, lapply(pairs, function(pair) do.call(rbind, lapply(simulated, function(data) do.call(rbind, lapply(levels_of_tail, function(level){
	x = changes(data, pair[1], pair[2], paste0("rmse_", level))
	data.frame(data = data, method = pair[1], against = pair[2], level = level, change = mean(x), se = se(x), p = stats::t.test(x)$p.value)
}))))))
comparisons$p_holm = stats::p.adjust(comparisons$p, "holm")
comparisons$verdict = ifelse(comparisons$p_holm >= 0.05, "", ifelse(comparisons$change < 0, "better", "worse"))
utils::write.csv(comparisons, file.path(out, "comparisons.csv"), row.names = FALSE)

number = function(x, digits = 2) formatC(x, digits = digits, format = "f")
table_of = function(header, rows) c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
# a change with its standard error, both in %. **better**, *worse*
cell = function(change, se, verdict = ""){
	mark = switch(verdict, better = "**", worse = "*", "")
	paste0(mark, sprintf("%+.0f", in_percent(change)), mark, " (", number(se * exp(change / 100), 0), ")")
}
planned = function(pair) table_of(c("data", levels_of_tail), t(vapply(simulated, function(data) c(data, vapply(levels_of_tail, function(level){
	d = comparisons[comparisons$data == data & comparisons$method == pair[1] & comparisons$against == pair[2] & comparisons$level == level, ]
	cell(d$change, d$se, d$verdict)
}, "")), character(4))))
means = function(what, digits = 2, of = simulated, times = 1) table_of(c("data", methods), t(vapply(of, function(data) c(data, vapply(methods, function(method) number(times * mean(fits[[what]][fits$data == data & fits$method == method]), digits), "")), character(length(methods) + 1))))
# without a verdict: the average over the simulations of the change against `against`, with its standard error over the repetitions
overall = function(some, against) table_of(c("method", levels_of_tail), t(vapply(some, function(method) c(method, vapply(levels_of_tail, function(level){
	x = rowMeans(vapply(simulated, function(data) changes(data, method, against, paste0("rmse_", level)), numeric(length(unique(fits$repetition)))))
	cell(mean(x), se(x))
}, "")), character(4))))
counted = function(pair, level) table(factor(comparisons$verdict[comparisons$method == pair[1] & comparisons$against == pair[2] & comparisons$level == level], c("better", "worse", "")))
page = c(
	"# Extreme quantiles",
	"",
	paste0(length(unique(fits$repetition)), " repetitions with YARF ", paste(unique(fits$version), collapse = ", "), ". The error is the root mean squared difference from the true quantile over the test observations. Changes of it are in %, with standard errors over the repetitions. **better** and *worse* take into account all ",
		nrow(comparisons), " planned comparisons (Holm's correction, 5%)."),
	"", "Of the simulations, better / worse / no difference seen:", "",
	table_of(c("method", "against", levels_of_tail), t(vapply(pairs, function(pair) c(pair, vapply(levels_of_tail, function(level) paste(counted(pair, level), collapse = " / "), "")), character(5)))),
	unlist(lapply(pairs, function(pair) c("", paste0("## `", pair[1], "` against `", pair[2], "`"), "", planned(pair)))),
	"", "## The penalty, average over the simulations", "", "nodesize 5, against the penalty 1", "", overall(c("extreme_0.01", "extreme_Inf"), "extreme"),
	"", "nodesize 40, against the penalty 1", "", overall(c("extreme_40_0", "extreme_40_0.01", "extreme_40_Inf"), "extreme_40"),
	"", "honest, nodesize 40, against the penalty 1", "", overall("honest_40_0.01", "honest_40"),
	"", "## All against `extreme_40`, average over the simulations", "", overall(setdiff(methods, "extreme_40"), "extreme_40"),
	unlist(lapply(c("0.8", levels_of_tail), function(level) c("", paste0("## Errors for ", level), "", means(paste0("rmse_", level))))),
	unlist(lapply(c("0.8", levels_of_tail), function(level) c("", paste0("## Mean difference from the truth for ", level), "", means(paste0("bias_", level))))),
	if (length(real)) unlist(lapply(levels_of_tail, function(level) c("", paste0("## Real data, ", level, ": quantile loss, and responses above in %"), "", means(paste0("loss_", level), 4, real), "",
		means(paste0("above_", level), 1, real, 100)))),
	"", "## Rows without an extreme quantile, largest share in %", "", table_of(methods, matrix(vapply(methods, function(method) number(100 * max(fits$unknown[fits$method == method]), 1), ""), 1)),
	"", "## Seconds for 500 rows, without the fit of the forest", "", means("seconds", 2, data_sets)
)
writeLines(page, file.path(out, "summary.md"))
cat(page, sep = "\n")
