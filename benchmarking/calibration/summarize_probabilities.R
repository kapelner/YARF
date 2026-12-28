# The report of probabilities.R, and the check that the class probabilities of YARF come true.
#
#   Rscript summarize_probabilities.R --out report fits-1-scores.csv fits-1-bins.csv ...
#
# Writes summary.md, summary.csv and reliability.png to the folder --out. The exit code is 1 if the check fails (see README.md).
suppressPackageStartupMessages(library(ggplot2))
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1]))), "common.R"))
out = option("out", "report")
read_all = function(kind) unique(do.call(rbind, lapply(grep(paste0("-", kind, "\\.csv$"), args, value = TRUE), utils::read.csv)))
scores = read_all("scores")
bins = read_all("bins")
stopifnot(nrow(scores) > 0, nrow(bins) > 0)
dir.create(out, showWarnings = FALSE, recursive = TRUE)

# How far off YARF may be, over all data sets, before the check fails (see README.md)
MARGINS = c(out_of_bag = 0.03, brier = 0.02, calibration = 0.01, large = 0.01)

wide = stats::reshape(scores[, c("data", "source", "n", "p", "classes", "rep", "nodesize", "forest", "brier", "log", "impossible", "calibration_error", "mean_said", "mean_happened", "distance_from_truth")],
	direction = "wide", timevar = "forest", idvar = c("data", "source", "n", "p", "classes", "rep", "nodesize"))
column = function(what, forest) wide[[paste0(what, ".", forest)]]
OOB = "YARF, out of bag"

# --- the checks: means over the data sets, whose repetitions are independent ---
# Out of bag is compared with new data only where these are simulated: thousands of new draws. The test data of the real sets are what is left of a small sample.
simulated = wide$source == "simulated"
check = function(what, nodesize, of_row, margin, both_sides, among = TRUE){
	rows = wide$nodesize == nodesize & among
	if (!any(rows)) return(NULL)
	by_rep = tapply(of_row[rows], wide$rep[rows], mean)
	i = interval(by_rep)
	sure = interval(by_rep, 0.98) #one-sided, 1%
	failed = sure[["low"]] > margin || (both_sides && sure[["high"]] < -margin)
	data.frame(check = what, nodesize = nodesize, mean = i[["mean"]], low = i[["low"]], high = i[["high"]], allowed = paste0(if (both_sides) "\u00b1", margin), result = if (failed) "FAIL" else "ok", failed = failed)
}
checks = do.call(rbind, lapply(sort(unique(wide$nodesize)), function(nodesize) rbind(
	check("Brier score out of bag, relative to that for new data, minus 1 (simulated data)", nodesize, column("brier", OOB) / column("brier", "YARF") - 1, MARGINS[["out_of_bag"]], TRUE, simulated),
	check("Brier score relative to that of ranger, minus 1", nodesize, column("brier", "YARF") / column("brier", "ranger") - 1, MARGINS[["brier"]], FALSE),
	check("calibration error minus that of ranger", nodesize, column("calibration_error", "YARF") - column("calibration_error", "ranger"), MARGINS[["calibration"]], FALSE),
	check("mean probability of the last class minus its share", nodesize, column("mean_said", "YARF") - column("mean_happened", "YARF"), MARGINS[["large"]], TRUE)
)))

# --- each data set ---
means = stats::aggregate(scores[c("brier", "log", "impossible", "calibration_error", "distance_from_truth")], scores[c("data", "source", "n", "classes", "nodesize", "forest")], mean)
utils::write.csv(means, file.path(out, "summary.csv"), row.names = FALSE)
forests = c("YARF", OOB, "ranger")
data_table = function(source, nodesize){
	these = means[means$source == source & means$nodesize == nodesize, ]
	names = unique(scores$data[scores$source == source])
	cell = function(name, what, forest, digits = 3){
		value = these[[what]][these$data == name & these$forest == forest]
		if (length(value) == 0 || is.na(value)) "" else formatC(value, format = "f", digits = digits)
	}
	rows = t(vapply(names, function(name) c(name, unlist(lapply(c("brier", "log", "calibration_error"), function(what) vapply(forests, function(forest) cell(name, what, forest), ""))),
		if (source == "simulated") c(cell(name, "distance_from_truth", "YARF"), cell(name, "distance_from_truth", "ranger"))), character(if (source == "simulated") 12 else 10)))
	table_of(c("data", paste("Brier,", forests), paste("log,", forests), paste("calibration error,", forests), if (source == "simulated") paste("distance from the truth,", c("YARF", "ranger"))), rows)
}

# --- the page ---
failed = any(checks$failed)
signed = function(x) sprintf("%+.4f", x)
page = c(
	paste0("# ", if (failed) "FAILED: " else "", "Do the class probabilities come true?"),
	"",
	paste0(length(unique(scores$rep)), " repetitions of ", length(unique(scores$data)), " data sets. Lower scores are better. The *calibration error* is the mean distance between what is said and what happens, in 10 bins of the probabilities. ",
		"The *distance from the truth* is the root mean square distance from the probabilities that made the data. ranger has the same numbers of trees and features and the same `nodesize`."),
	"",
	"## The checks, over the data sets",
	"",
	table_of(c("check", "nodesize", "mean", "95% interval", "allowed", "result"), cbind(checks$check, checks$nodesize, signed(checks$mean), paste(signed(checks$low), "to", signed(checks$high)), checks$allowed, checks$result)),
	"",
	unlist(lapply(intersect(c("simulated", "real"), scores$source), function(source) lapply(sort(unique(scores$nodesize)), function(nodesize)
		c(paste0("## ", tools::toTitleCase(source), " data, nodesize = ", nodesize), "", data_table(source, nodesize), ""))))
)
writeLines(page, file.path(out, "summary.md"))

pooled = stats::aggregate(bins[c("count", "said", "happened")], bins[c("data", "source", "nodesize", "forest", "bin")], sum)
pooled = pooled[pooled$source == "simulated" & pooled$count > 0, ]
pooled$said = pooled$said / pooled$count
pooled$happened = pooled$happened / pooled$count
if (nrow(pooled) > 0){
	ggsave(file.path(out, "reliability.png"), width = 11, height = 5, dpi = 130, plot =
		ggplot(pooled, aes(said, happened, color = forest)) +
			geom_abline(color = "#9c9c9c") + geom_line(linewidth = 0.4) + geom_point(aes(size = count), alpha = 0.7) + scale_size_area(max_size = 3, guide = "none") +
			facet_grid(paste("nodesize", nodesize) ~ data) + coord_equal(xlim = 0 : 1, ylim = 0 : 1) + scale_x_continuous(breaks = c(0, 0.5, 1)) + scale_y_continuous(breaks = c(0, 0.5, 1)) +
			scale_color_manual(values = c("YARF" = "#257de0", "YARF, out of bag" = "#7fb3ee", "ranger" = "#c2570c")) +
			labs(x = "probability that the forest says", y = "how often it happens", color = NULL) + theme_minimal() + theme(legend.position = "top"))
}

cat(page, sep = "\n")
if (failed) quit(status = 1)
