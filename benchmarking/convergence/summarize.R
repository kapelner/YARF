# The report of compare.R, and the check that forests built until convergence are as accurate as the default forest.
#
#   Rscript summarize.R --out report [--require not-worse|better] fits-1.csv fits-2.csv ...
#
# Writes summary.md, summary.csv and differences.png to the folder --out. The exit code is 1 if the check fails (see README.md).
suppressPackageStartupMessages(library(ggplot2))

args = commandArgs(trailingOnly = TRUE)
option = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) return(default)
	value = args[at + 1]
	args <<- args[-c(at, at + 1)]
	value
}
out = option("out", "report")
require = match.arg(option("require", "not-worse"), c("not-worse", "better"))
stopifnot(length(args) > 0)
fits = unique(do.call(rbind, lapply(args, utils::read.csv)))
dir.create(out, showWarnings = FALSE, recursive = TRUE)

# How much worse than the default forest all data sets of a kind may be on average, as a part of the tolerance. A forest that has converged is at most
# about one tolerance from infinitely many trees, and so may be a little worse than 500 trees. That is what the tolerance means, not an error.
MARGIN = 0.25
forests = c(converged = "converged", tight = "tight")
shown = c(default = "default", forests)
tasks = intersect(c("regression", "classification"), fits$task)

# the errors of the three forests side by side, one row for each data set and repetition
wide = stats::reshape(fits[, c("data", "source", "task", "n", "p", "rep", "forest", "error", "trees", "seconds")], direction = "wide", timevar = "forest",
	idvar = c("data", "source", "task", "n", "p", "rep"))
stopifnot(!anyNA(wide))

# the mean of paired differences and its interval; `level` is that of a two-sided interval
interval = function(x, level = 0.95){
	half = if (length(x) > 1) stats::qt((1 + level) / 2, length(x) - 1) * stats::sd(x) / sqrt(length(x)) else Inf
	c(mean = mean(x), low = mean(x) - half, high = mean(x) + half)
}
verdict_of = function(i) if (i[["high"]] < 0) "more accurate" else if (i[["low"]] > 0) "less accurate" else "no difference seen"
signed = function(x, digits = 2) sprintf(paste0("%+.", digits, "f"), round(x, digits) + 0) #+ 0: no "-0"

# --- all data sets of a kind: the repetitions are independent, the data sets are given ---
pooled = do.call(rbind, lapply(tasks, function(task) do.call(rbind, lapply(names(forests), function(forest){
	rows = wide[wide$task == task, ]
	by_rep = tapply(rows[[paste0("error.", forest)]] - rows$error.default, rows$rep, mean)
	i = interval(by_rep)
	margin = MARGIN * fits$tolerance[fits$task == task & fits$forest == "converged"][1]
	worse = interval(by_rep, 0.98)[["low"]] > margin #one-sided, 1%
	data.frame(task = task, forest = forest, mean = i[["mean"]], low = i[["low"]], high = i[["high"]], margin = margin, result = verdict_of(i),
		check = if (worse) "FAIL: less accurate" else if (require == "better" && i[["high"]] >= 0) "FAIL: not more accurate" else "ok",
		trees = stats::median(rows[[paste0("trees.", forest)]]), seconds = mean(rows[[paste0("seconds.", forest)]]) / mean(rows$seconds.default))
}))))

# --- each data set ---
by_data = do.call(rbind, lapply(split(wide, wide$data), function(rows){
	converged = interval(rows$error.converged - rows$error.default)
	tight = interval(rows$error.tight - rows$error.default)
	data.frame(rows[1, c("data", "source", "task", "n", "p")], repetitions = nrow(rows),
		default = 1 - mean(rows$error.default), converged = 1 - mean(rows$error.converged), tight = 1 - mean(rows$error.tight),
		trees_default = stats::median(rows$trees.default), trees_converged = stats::median(rows$trees.converged), trees_tight = stats::median(rows$trees.tight),
		seconds_default = mean(rows$seconds.default), seconds_converged = mean(rows$seconds.converged), seconds_tight = mean(rows$seconds.tight),
		difference_converged = -converged[["mean"]], low_converged = -converged[["high"]], high_converged = -converged[["low"]],
		difference_tight = -tight[["mean"]], low_tight = -tight[["high"]], high_tight = -tight[["low"]])
}))
by_data = by_data[order(match(by_data$task, tasks), by_data$source, by_data$data), ]
utils::write.csv(by_data, file.path(out, "summary.csv"), row.names = FALSE)

# --- the page ---
failed = any(pooled$check != "ok")
table_of = function(header, rows) c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
unit = c(regression = "R²", classification = "accuracy")
data_table = function(task){
	d = by_data[by_data$task == task, ]
	table_of(c("data", "source", "n", "p", paste(rep(unit[[task]], 3), names(shown)), paste("trees", names(shown)), paste("seconds", names(shown))),
		cbind(d$data, d$source, d$n, d$p, sprintf("%.4f", d$default), sprintf("%.4f (%s)", d$converged, signed(d$difference_converged, 4)), sprintf("%.4f (%s)", d$tight, signed(d$difference_tight, 4)),
			round(d$trees_default), round(d$trees_converged), round(d$trees_tight), sprintf("%.2f", d$seconds_default), sprintf("%.2f", d$seconds_converged), sprintf("%.2f", d$seconds_tight)))
}
tolerances = vapply(tasks, function(task) format(fits$tolerance[fits$task == task & fits$forest == "converged"][1]), character(1))
page = c(
	paste0("# ", if (failed) "FAILED: " else "", "`fit_until_convergence = TRUE` against the default forest"),
	"",
	paste0(length(unique(wide$rep)), " repetitions, each with new training and test data. *Default* has ", stats::median(wide$trees.default), " trees. *Converged* stops at the default tolerance (",
		paste(tolerances, "for", tasks, collapse = ", "), "), and *tight* at half of it. All use the same seed, so only the number of trees differs."),
	"",
	"## All data sets together",
	"",
	table_of(c("task", "forest", "gain in R² or accuracy (x 1000)", "95% interval", "result", "median trees", "time / default", "check"),
		cbind(pooled$task, pooled$forest, signed(-1000 * pooled$mean), paste(signed(-1000 * pooled$high), "to", signed(-1000 * pooled$low)), pooled$result, round(pooled$trees), sprintf("%.2f", pooled$seconds), pooled$check)),
	"",
	unlist(lapply(tasks, function(task) c(paste0("## ", tools::toTitleCase(task), ": ", unit[[task]], " on test data (gain over the default)"), "", data_table(task), ""))),
	"One thread for each fit. The time of a converged forest includes drawing the samples of up to 10,000 trees, whether they are built or not."
)
writeLines(page, file.path(out, "summary.md"))

long = do.call(rbind, lapply(names(forests), function(forest) data.frame(by_data[, c("data", "task")], forest = forest, difference = by_data[[paste0("difference_", forest)]],
	low = by_data[[paste0("low_", forest)]], high = by_data[[paste0("high_", forest)]])))
ggsave(file.path(out, "differences.png"), width = 9, height = 6, dpi = 130, plot =
	ggplot(long, aes(x = 1000 * difference, y = data, color = forest, shape = forest)) +
		geom_vline(xintercept = 0, color = "#9c9c9c") +
		geom_linerange(aes(xmin = 1000 * low, xmax = 1000 * high), position = position_dodge(width = 0.6)) +
		geom_point(size = 2, position = position_dodge(width = 0.6)) +
		facet_wrap(~ task, scales = "free") +
		scale_color_manual(values = c(converged = "#257de0", tight = "#c2570c")) +
		labs(x = "gain over the default forest in R² or accuracy, x 1000 (95% interval)", y = NULL, color = NULL, shape = NULL) +
		theme_minimal() + theme(legend.position = "top"))

cat(page, sep = "\n")
if (failed) quit(status = 1)
