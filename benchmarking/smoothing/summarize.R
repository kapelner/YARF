# The report of compare.R: is a smoothed forest better, and than what?
#
#   Rscript summarize.R --out report smoothing-1.csv smoothing-2.csv ...
#
# Writes summary.md and summary.csv to the folder --out. That a method does worse is a result, not an error.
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
rows_of = function(xs, f) do.call(rbind, lapply(xs, f))
data_sets = unique(fits$data)
methods = unique(fits$method)
of = function(name, method, column = "rmse"){
	d = fits[fits$data == name & fits$method == method, ]
	d[[column]][order(d$repetition)]
}

# --- changes of the error, paired. All of these were chosen before any result was seen, and share one correction ---
pairs = list(
	kernel = list(c("kernel", "forest"), c("kernel", "line"), c("kernel", "leaves"), c("kernel", "offset"), c("kernel", "local"), c("kernel_features", "line"), c("kernel_features", "local")),
	ranbu = list(c("ranbu", "forest"), c("ranbu_chosen", "forest"), c("ranbu_forest", "forest"), c("ranbu_forest_line", "line"), c("ranbu_forest_line", "local"), c("ranbu_forest_line", "kernel")),
	papers = list(c("line", "forest"), c("ten_trees_kernel", "ten_trees"), c("ten_trees_kernel", "forest"), c("ranbu", "bushes"))
)
pairs = lapply(pairs, function(of_group) Filter(function(pair) all(pair %in% methods), of_group))
changes = rows_of(unlist(pairs, recursive = FALSE), function(pair) rows_of(data_sets, function(name){
	ratio = log(of(name, pair[1]) / of(name, pair[2]))
	data.frame(data = name, pair = paste(pair, collapse = " / "), log_ratio = mean(ratio), change = 100 * (exp(mean(ratio)) - 1), error = 100 * exp(mean(ratio)) * error_of(ratio), p = p_value(ratio))
}))
changes$p = stats::p.adjust(changes$p, "holm")
clear = !is.na(changes$p) & changes$p < 0.05
changes$clear = ifelse(clear, sign(changes$change), 0)
changes$cell = sprintf("%s%+.1f (%.1f)%s", ifelse(clear, "**", ""), changes$change, changes$error, ifelse(clear, "**", ""))
change_table = function(group){
	names = vapply(group, paste, "", collapse = " / ")
	table_of(c("data", names), rows_of(data_sets, function(name) c(name, changes$cell[match(paste(name, names), paste(changes$data, changes$pair))])))
}
overview = rows_of(unique(changes$pair), function(pair){
	d = changes[changes$pair == pair, ]
	c(pair, sum(d$clear < 0), sum(d$clear > 0), sprintf("%+.1f", 100 * (exp(mean(d$log_ratio)) - 1)))
})

errors = rows_of(data_sets, function(name) c(name, stats::median(of(name, "forest", "n")), vapply(methods, function(method) sprintf("%.3f", mean(of(name, method))), "")))
honest = c("forest", "line", "kernel", "kernel_features", "ranbu_forest", "ranbu_forest_line", "ranbu_chosen", "ten_trees_kernel")
oob = rows_of(data_sets, function(name) c(name, vapply(honest, function(method){
	ratio = log(of(name, method, "rmse_oob") / of(name, method))
	sprintf("%+.1f (%.1f)", 100 * (exp(mean(ratio)) - 1), 100 * exp(mean(ratio)) * error_of(ratio))
}, "")))
with_setting = c("line", "leaves", "kernel", "kernel_features", "ranbu_forest", "ranbu_chosen", "ten_trees_kernel")
settings = rows_of(data_sets, function(name) c(name, vapply(with_setting, function(method) format(stats::median(of(name, method, "setting")), digits = 2), "")))
times = rows_of(methods, function(method){
	relative = function(column) exp(mean(log(vapply(data_sets, function(name) sum(of(name, method, column)) / sum(of(name, "forest", column)), 1))))
	c(method, sprintf("%.1f", relative("seconds")), sprintf("%.1f", relative("seconds_predict")), sprintf("%.2f", mean(vapply(data_sets, function(name) mean(of(name, method, "seconds_predict")), 1))))
})

summary = rows_of(split(fits, paste(fits$data, fits$method)), function(d) data.frame(d[1, c("data", "method")], repetitions = nrow(d), rmse = mean(d$rmse), rmse_se = error_of(d$rmse), rmse_oob = mean(d$rmse_oob), setting = stats::median(d$setting),
	seconds = mean(d$seconds), seconds_predict_1000 = mean(d$seconds_predict)))
utils::write.csv(summary, file.path(out, "summary.csv"), row.names = FALSE)

page = c(
	"# Smoothing",
	"",
	paste0(length(unique(fits$repetition)), " repetitions with YARF ", paste(unique(fits$version), collapse = ", "), ", each with new training and test data. In brackets: standard errors over the repetitions."),
	"", "## Overview", "", "On how many data sets the first one is clearly better or worse, and the mean change of the RMSE in %, below 0: the first one is better.", "", table_of(c("comparison", "better", "worse", "mean change, %"), overview),
	"", "## Changes", "", paste0("Change of the RMSE for new data in %. Bold: a difference after Holm's correction for all ", nrow(changes), " (5%)."),
	"", "Kernel smoothing:", "", change_table(pairs$kernel), "", "RanBu:", "", change_table(pairs$ranbu), "", "The line, and the settings of the papers:", "", change_table(pairs$papers),
	"", "## Mean RMSE", "", table_of(c("data", "n", methods), errors),
	"", "## Out-of-bag errors", "", "By how many % the out-of-bag RMSE is above that for new data.", "", table_of(c("data", honest), oob),
	"", "## Settings", "", "Medians: the slope of the line, nodesize, widths in standard deviations of the features, h of RanBu.", "", table_of(c("data", with_setting), settings),
	"", "## Time", "", "Times that of the forest, for the fit with all that it needs and for predictions, and seconds of one processor for 1000 predictions.", "", table_of(c("method", "fit", "predict", "1000 predictions"), times)
)
writeLines(page, file.path(out, "summary.md"))
cat(page, sep = "\n")
