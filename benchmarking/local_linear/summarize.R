# The report of compare.R: are local linear regressions better than the forest, where, and are their out-of-bag errors those for new data?
#
#   Rscript summarize.R --out report local-1.csv local-2.csv ...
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
simulated = data_sets[data_sets %in% fits$data[fits$where == "edge"]]
methods = unique(fits$method)
of = function(name, where, method, column = "rmse"){
	d = fits[fits$data == name & fits$where == where & fits$method == method, ]
	d[[column]][order(d$repetition)]
}
errors = function(where, names, column = "rmse") t(vapply(names, function(name) c(name, vapply(methods, function(method) sprintf("%.3f", mean(of(name, where, method, column))), "")), character(length(methods) + 1)))

# --- changes of the error, paired. All of these were chosen before any result was seen, and share one correction ---
pairs = list(c("local", "forest"), c("local", "forest_same_time"), c("local", "offset"), c("local_stepwise", "local"), c("honest_local", "honest"), c("local", "grf_local"))
pairs = Filter(function(pair) all(pair %in% methods), pairs)
changes = do.call(rbind, lapply(c("all", "edge", "outside"), function(where) do.call(rbind, lapply(if (where == "all") data_sets else simulated, function(name) do.call(rbind, lapply(pairs, function(pair){
	ratio = log(of(name, where, pair[1]) / of(name, where, pair[2]))
	data.frame(data = name, where = where, pair = paste(pair, collapse = " / "), change = 100 * (exp(mean(ratio)) - 1), error = 100 * exp(mean(ratio)) * error_of(ratio), p = p_value(ratio))
}))))))
changes$p = stats::p.adjust(changes$p, "holm")
clear = !is.na(changes$p) & changes$p < 0.05
changes$cell = sprintf("%s%+.1f (%.1f)%s", ifelse(clear, "**", ""), changes$change, changes$error, ifelse(clear, "**", ""))
change_table = function(where){
	d = changes[changes$where == where, ]
	table_of(c("data", unique(d$pair)), t(vapply(unique(d$data), function(name) c(name, d$cell[d$data == name]), character(length(pairs) + 1))))
}

# --- is the out-of-bag error that for new data, and do the intervals hold? ---
ratio = function(name, method, column = "rmse_oob"){
	ratios = log(of(name, "all", method, column) / of(name, "all", method))
	sprintf("%+.1f (%.1f)", 100 * (exp(mean(ratios)) - 1), 100 * exp(mean(ratios)) * error_of(ratios))
}
coverage = function(name, where, method) if (where != "all" && !(name %in% simulated)) "" else {
	x = 100 * of(name, where, method, "coverage")
	sprintf("%.1f (%.1f)", mean(x), error_of(x))
}
oob_rows = t(vapply(data_sets, function(name) c(name, stats::median(of(name, "all", "local", "n")), ratio(name, "local"), ratio(name, "local", "rmse_oob_corrected"), ratio(name, "local_stepwise"), ratio(name, "forest"),
	unlist(lapply(c("all", "edge", "outside"), function(where) c(coverage(name, where, "local"), coverage(name, where, "forest"))))), character(12)))
settings = t(vapply(data_sets, function(name) c(name, format(stats::quantile(of(name, "all", "local", "penalty"), c(0.25, 0.5, 0.75), type = 1), digits = 2, drop0trailing = TRUE, trim = TRUE),
	sprintf("%.0f%%", 100 * mean(is.infinite(of(name, "all", "local", "penalty")))), sprintf("%.1f of %d", mean(of(name, "all", "local_stepwise", "num_features")), max(of(name, "all", "local", "num_features"))),
	round(stats::median(of(name, "all", "forest_same_time", "num_trees"))), sprintf("%.2f", vapply(c("forest", "local", "local_stepwise", "offset"), function(method) mean(of(name, "all", method, "seconds")), 1)),
	sprintf("%.2f", vapply(c("forest", "local", "local_stepwise"), function(method) mean(of(name, "all", method, "seconds_predict")), 1))), character(14)))

summary = do.call(rbind, lapply(split(fits, paste(fits$data, fits$where, fits$method)), function(d) data.frame(d[1, c("data", "where", "method")], repetitions = nrow(d), rmse = mean(d$rmse), rmse_se = error_of(d$rmse),
	rmse_truth = mean(d$rmse_truth), rmse_oob = mean(d$rmse_oob), coverage = mean(d$coverage), width = mean(d$width), seconds = mean(d$seconds), seconds_predict_1000 = mean(d$seconds_predict))))
utils::write.csv(summary, file.path(out, "summary.csv"), row.names = FALSE)

page = c(
	"# Local linear forests",
	"",
	paste0(length(unique(fits$repetition)), " repetitions with YARF ", paste(unique(fits$version), collapse = ", "), ", each with new training and test data. In brackets: standard errors over the repetitions."),
	"", "## Mean RMSE for new data like the training data", "", table_of(c("data", methods), errors("all", data_sets)),
	"", "## Mean RMSE at the edges", "", table_of(c("data", methods), errors("edge", simulated)),
	"", "## Mean RMSE outside of the training data", "", table_of(c("data", methods), errors("outside", simulated)),
	"", "## Mean RMSE against the truth, without the noise, for new data like the training data", "", table_of(c("data", methods), errors("all", simulated, "rmse_truth")),
	"", "## Changes", "",
	paste0("Change of the RMSE in %, a geometric mean over the repetitions; below 0: the first one is better. Bold: a difference after Holm's correction for all ", nrow(changes), " (5%)."), "",
	"New data like the training data:", "", change_table("all"), "", "At the edges:", "", change_table("edge"), "", "Outside:", "", change_table("outside"),
	"", "## Out-of-bag errors and intervals of level 0.9", "",
	"By how many % the out-of-bag RMSE is above that for new data, and the share of new responses in the intervals from out-of-bag errors, in %.", "",
	table_of(c("data", "n", "local", "local, corrected", "local_stepwise", "forest", "intervals of local", "of forest", "local, edge", "forest, edge", "local, outside", "forest, outside"), oob_rows),
	"", "## Penalties, features and time", "",
	"The quartiles of the penalty of `local`, and how often it was infinite, so that it is the forest. Seconds of one processor to fit 500 trees and all that follows, and for the predictions of 1000 new observations.", "",
	table_of(c("data", "25%", "50%", "75%", "infinite", "features of local_stepwise", "trees of forest_same_time", "fit: forest", "local", "local_stepwise", "offset", "1000 new: forest", "local", "local_stepwise"), settings)
)
writeLines(page, file.path(out, "summary.md"))
cat(page, sep = "\n")
