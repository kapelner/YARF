# The report of importance.R, and the check that the standard errors of YARF_importance() are not too small.
#
#   Rscript summarize_importance.R --out report fits-1-importance.csv fits-2-importance.csv ...
#
# Writes summary.md, summary.csv and standard_errors.png to the folder --out. The exit code is 1 if the check fails (see README.md).
suppressPackageStartupMessages(library(ggplot2))
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1]))), "common.R"))
out = option("out", "report")
stopifnot(length(args) > 0)
fits = unique(do.call(rbind, lapply(args, utils::read.csv)))
dir.create(out, showWarnings = FALSE, recursive = TRUE)

# The least that the intervals of variables that matter must cover, and the most that variables that do not matter may be called important (see README.md)
LEAST_COVERAGE = 0.85
MOST_FALSE = 0.05
LEAST_REPETITIONS = 20 #with fewer, a share can be the same in all of them, and nothing is judged
TWO_SIDED = stats::qnorm(0.975)

# What a standard error is about: how the importance varies over data sets of this size, around its mean. The mean is not the importance in a forest of infinitely much data.
fits = do.call(rbind, lapply(split(fits, list(fits$setting, fits$variable), drop = TRUE), function(d){
	d$mean = mean(d$importance)
	d$covered = abs(d$importance - d$mean) <= TWO_SIDED * d$standard_error
	d$called_important = d$importance > TWO_SIDED * d$standard_error
	d
}))
by_variable = do.call(rbind, lapply(split(fits, list(fits$setting, fits$variable), drop = TRUE), function(d) data.frame(d[1, c("setting", "variable", "matters")], repetitions = nrow(d),
	importance = d$mean[1], spread = stats::sd(d$importance), standard_error = sqrt(mean(d$standard_error^2)), ratio = sqrt(mean(d$standard_error^2)) / stats::sd(d$importance),
	coverage = mean(d$covered), called_important = mean(d$called_important))))
by_variable = by_variable[order(by_variable$setting, !by_variable$matters, -by_variable$importance), ]
utils::write.csv(by_variable, file.path(out, "summary.csv"), row.names = FALSE)

# --- the checks: the repetitions are independent, the variables of one data set are not ---
checks = do.call(rbind, lapply(unique(by_variable$setting), function(setting){
	d = fits[fits$setting == setting, ]
	covered = tapply(d$covered[d$matters], d$rep[d$matters], mean)
	wrong = tapply(d$called_important[!d$matters], d$rep[!d$matters], mean)
	coverage = interval(covered)
	false = interval(wrong)
	data.frame(setting = setting, coverage = coverage[["mean"]], coverage_low = coverage[["low"]], coverage_high = min(1, coverage[["high"]]), false = false[["mean"]], false_low = max(0, false[["low"]]), false_high = false[["high"]],
		failed = length(covered) >= LEAST_REPETITIONS && (interval(covered, 0.98)[["high"]] < LEAST_COVERAGE || interval(wrong, 0.98)[["low"]] > MOST_FALSE)) #one-sided, 1%
}))

# --- the page ---
failed = any(checks$failed)
percent = function(x) sprintf("%.1f%%", 100 * x)
page = c(
	paste0("# ", if (failed) "FAILED: " else "", "Are the standard errors of YARF_importance() right?"),
	"",
	paste0(length(unique(fits$rep)), " new data sets for each setting. The *spread* is the standard deviation of the importance over these data sets, which is what the *standard error* of a single one should say. *Coverage*: how often the ",
		"importance plus or minus 1.96 standard errors has the mean importance in it; it should be 95%. *Called important*: how often the importance is more than 1.96 standard errors above 0."),
	"",
	"## The checks",
	"",
	table_of(c("setting", paste0("coverage, variables that matter (at least ", percent(LEAST_COVERAGE), ")"), "95% interval", paste0("noise called important (at most ", percent(MOST_FALSE), ")"), "95% interval", "result"),
		cbind(checks$setting, percent(checks$coverage), paste(percent(checks$coverage_low), "to", percent(checks$coverage_high)), percent(checks$false), paste(percent(checks$false_low), "to", percent(checks$false_high)),
			ifelse(checks$failed, "FAIL", if (length(unique(fits$rep)) < LEAST_REPETITIONS) "too few repetitions" else "ok"))),
	"",
	"## Each variable or group",
	"",
	table_of(c("setting", "variable", "importance", "spread", "standard error", "ratio", "coverage", "called important"), with(by_variable, cbind(setting, ifelse(matters, variable, paste0(variable, " (noise)")),
		signif(importance, 3), signif(spread, 2), signif(standard_error, 2), sprintf("%.2f", ratio), percent(coverage), percent(called_important)))),
	""
)
writeLines(page, file.path(out, "summary.md"))

ggsave(file.path(out, "standard_errors.png"), width = 9, height = 5, dpi = 130, plot =
	ggplot(by_variable, aes(ratio, stats::reorder(variable, ratio), color = matters)) +
		geom_vline(xintercept = 1, color = "#9c9c9c") + geom_point(size = 2) + facet_wrap(~ setting, scales = "free_y") + scale_x_log10() +
		scale_color_manual(values = c("TRUE" = "#257de0", "FALSE" = "#c2570c"), labels = c("TRUE" = "matters", "FALSE" = "noise")) +
		labs(x = "standard error / spread over data sets (1 is right)", y = NULL, color = NULL) + theme_minimal() + theme(legend.position = "top"))

cat(page, sep = "\n")
if (failed) quit(status = 1)
