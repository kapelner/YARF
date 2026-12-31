# The report of compare.R: do conformal intervals and sets have the new responses as often as they should, and how large are they?
#
#   Rscript summarize.R --out report results-1 results-2 ...
#
# The arguments are folders with intervals.csv and sets.csv. Writes summary.md, intervals.csv, sets.csv and coverage.png to the folder --out. A bad coverage is a result, not an error.
suppressPackageStartupMessages(library(ggplot2))

args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
if (!is.na(at)) args = args[-c(at, at + 1)]
stopifnot(length(args) > 0)
dir.create(out, showWarnings = FALSE, recursive = TRUE)
read_all = function(file){
	files = Filter(file.exists, file.path(args, file))
	if (length(files) > 0) do.call(rbind, lapply(files, utils::read.csv))
}
se = function(x) stats::sd(x) / sqrt(length(x))
# is the mean of x another one than mu? NA without two repetitions
p_value = function(x, mu = 0) if (length(x) < 2) NA else if (stats::sd(x) == 0) as.numeric(mean(x) == mu) else stats::t.test(x, mu = mu)$p.value
percent = function(x, digits = 1) ifelse(is.na(x), "", sprintf(paste0("%.", digits, "f"), 100 * x))
with_se = function(x, digits = 1) if (all(is.na(x))) "" else paste0(percent(mean(x, na.rm = TRUE), digits), " (", percent(se(x[!is.na(x)]), digits), ")")
lines = character()
add = function(...) lines <<- c(lines, paste0(...))
table_of = function(d){
	add("| ", paste(names(d), collapse = " | "), " |")
	add("|", strrep("---|", ncol(d)))
	for (i in seq_len(nrow(d))) add("| ", paste(unlist(lapply(d, function(column) as.character(column[i]))), collapse = " | "), " |")
	add("")
}
# one row for each group of `by`, by f(its rows)
by_group = function(d, by, f) do.call(rbind, lapply(split(d, factor(do.call(paste, c(d[by], sep = "\r")), unique(do.call(paste, c(d[by], sep = "\r"))))), function(rows) cbind(rows[1, by, drop = FALSE], f(rows))))
# How often is the coverage away from the level? Tests over the repetitions, corrected for the number of data sets
against_level = function(d) by_group(d, "method", function(rows){
	of_data = by_group(rows, "data", function(r) data.frame(coverage = mean(r$coverage), p = p_value(r$coverage, rows$level[1])))
	p = stats::p.adjust(of_data$p, "holm")
	data.frame(coverage = with_se(tapply(rows$coverage, rows$repetition, mean)), lowest = paste0(percent(min(of_data$coverage)), " (", of_data$data[which.min(of_data$coverage)], ")"),
		below = sum(p < 0.05 & of_data$coverage < rows$level[1], na.rm = TRUE), above = sum(p < 0.05 & of_data$coverage > rows$level[1], na.rm = TRUE), below_guarantee = sum(of_data$coverage < 2 * rows$level[1] - 1), data_sets = nrow(of_data))
})
names_of_check = c("method", "coverage (s.e.), %", "lowest of a data set", "data sets below the level", "above", "below the guarantee", "data sets")
# x of a method minus that of `other` on the same data: the mean over the data sets for each repetition
against = function(d, method, other, x){
	key = function(r) paste(r$data, r$repetition)
	a = d[d$method == method, ]
	b = d[d$method == other, ]
	b = b[match(key(a), key(b)), ]
	difference = x(a) - x(b)
	keep = is.finite(difference)
	by_rep = tapply(difference[keep], a$repetition[keep], mean)
	half = stats::qt(0.975, length(by_rep) - 1) * se(by_rep)
	c(mean = mean(by_rep), low = mean(by_rep) - half, high = mean(by_rep) + half)
}
between = function(i, digits = 1) sprintf(paste0("%+.", digits, "f (%+.", digits, "f to %+.", digits, "f)"), i[["mean"]], i[["low"]], i[["high"]])
pictures = list()

intervals = read_all("intervals.csv")
if (!is.null(intervals)){
	level = intervals$level[1]
	add("## Intervals, level ", percent(level, 0), "%, ", length(unique(intervals$repetition)), " repetitions")
	add("")
	add("The guarantee is ", percent(2 * level - 1, 0), "%, on average. Below and above the level: by t tests over the repetitions, corrected for the number of data sets (Holm, 5%).")
	add("")
	table_of(stats::setNames(against_level(intervals), names_of_check))
	usual = "out-of-bag errors"
	compared = do.call(rbind, lapply(setdiff(unique(intervals$method), usual), function(method) data.frame(method = method, coverage = between(100 * against(intervals, method, usual, function(d) d$coverage), 2),
		width = between(100 * against(intervals, method, usual, function(d) log(d$width))), score = between(100 * against(intervals, method, usual, function(d) log(d$interval_score))))))
	add("Against the quantiles of the out-of-bag errors on the same data, with 95% intervals over the repetitions:")
	add("")
	table_of(stats::setNames(compared, c("method", "coverage, points", "width, %", "interval score, %")))
	each = by_group(intervals, c("data", "method"), function(r) data.frame(n = round(mean(r$n)), coverage = with_se(r$coverage), low = with_se(r$coverage_low_noise), high = with_se(r$coverage_high_noise), width = signif(mean(r$width), 4),
		score = signif(mean(r$interval_score), 4), seconds = signif(mean(r$seconds), 2), mb = round(stats::median(r$memory_mb))))
	table_of(stats::setNames(each, c("data", "method", "n", "coverage (s.e.), %", "where there is little noise", "much noise", "width", "interval score", "seconds", "MB")))
	utils::write.csv(each, file.path(out, "intervals.csv"), row.names = FALSE)
	pictures$intervals = intervals
}

sets = read_all("sets.csv")
if (!is.null(sets)){
	level = sets$level[1]
	add("## Sets of classes, level ", percent(level, 0), "%, ", length(unique(sets$repetition)), " repetitions")
	add("")
	add("The rows that begin with \"score\" are not conformal sets, but sets from one limit for the out-of-bag scores, to compare the scores.")
	add("")
	for (nodesize in unique(sets$nodesize)){
		some = sets[sets$nodesize == nodesize, ]
		add("### `nodesize = ", nodesize, "`")
		add("")
		check = against_level(some)
		extra = by_group(some, "method", function(r) data.frame(size = sprintf("%.2f", mean(r$size)), single = percent(mean(r$single), 0), empty = percent(mean(r$empty), 2), all = percent(mean(r$all), 0),
			rarest = percent(mean(r$coverage_rarest, na.rm = TRUE)), commonest = percent(mean(r$coverage_commonest, na.rm = TRUE)), seconds = signif(mean(r$seconds), 2)))
		table_of(stats::setNames(cbind(check[-ncol(check)], extra[-1]), c(names_of_check[-length(names_of_check)], "mean size", "one class, %", "empty, %", "all classes, %", "coverage of the rarest class", "of the commonest", "seconds")))
	}
	each = by_group(sets, c("data", "nodesize", "method"), function(r) data.frame(n = r$n[1], classes = r$classes[1], accuracy = percent(mean(r$accuracy)), coverage = with_se(r$coverage), size = signif(mean(r$size), 3), empty = percent(mean(r$empty), 2),
		single = percent(mean(r$single)), rarest = percent(mean(r$coverage_rarest, na.rm = TRUE)), commonest = percent(mean(r$coverage_commonest, na.rm = TRUE))))
	add("### Each data set, `until the level` and `conformal`")
	add("")
	table_of(stats::setNames(each[each$method %in% c("until the level", "conformal"), ], c("data", "nodesize", "method", "n", "classes", "predictions that are right, %", "coverage (s.e.), %", "mean size", "empty, %", "one class, %", "coverage of the rarest class", "of the commonest")))
	utils::write.csv(each, file.path(out, "sets.csv"), row.names = FALSE)
	pictures$sets = sets[sets$nodesize == 1 & sets$method %in% c("until the level", "conformal"), ]
}

drawn = do.call(rbind, lapply(names(pictures), function(kind) by_group(pictures[[kind]], c("data", "method"), function(r) data.frame(kind = kind, coverage = mean(r$coverage), half = 1.96 * se(r$coverage)))))
picture = ggplot(drawn, aes(x = .data$coverage, y = .data$data, color = .data$method, shape = .data$method)) + geom_vline(xintercept = level, color = "gray50") + geom_vline(xintercept = 2 * level - 1, linetype = 2, color = "gray50") +
	geom_pointrange(aes(xmin = .data$coverage - .data$half, xmax = .data$coverage + .data$half), position = position_dodge(width = 0.6)) + facet_wrap(~kind, scales = "free_y") +
	labs(x = "share of the new responses in their intervals or sets (solid: the level, dashed: the guarantee)", y = NULL, color = NULL, shape = NULL) + theme_minimal() + theme(legend.position = "bottom")
ggsave(file.path(out, "coverage.png"), picture, width = 11, height = 6, dpi = 130)
writeLines(lines, file.path(out, "summary.md"))
