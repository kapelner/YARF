# The report of compare.R: YARF and the packages that do the same.
#
#   Rscript summarize.R --out report results
#
# The arguments are folders that have fits.csv, measures.csv, packages.csv and perhaps details.csv somewhere in them. Writes summary.md, differences.csv, the plots and the joined results to the folder --out.
# That YARF loses, or that a competitor is missing, is a result and not an error.
suppressPackageStartupMessages(library(ggplot2))

args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
if (!is.na(at)) args = args[-c(at, at + 1)]
stopifnot(length(args) > 0)
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
benchmarking = file.path(here, "..")
source(file.path(here, "packages.R"))
source(file.path(here, "common.R"))
dir.create(out, showWarnings = FALSE, recursive = TRUE)
read_all = function(name){
	files = list.files(args, paste0("^", name, "[.]csv$"), recursive = TRUE, full.names = TRUE)
	if (length(files) == 0) return(NULL)
	d = lapply(files, utils::read.csv, colClasses = c(comparison = "character"))
	columns = Reduce(union, lapply(d, names))
	unique(do.call(rbind, lapply(d, function(one) {one[setdiff(columns, names(one))] = NA; one[columns]})))
}
fits = read_all("fits")
measures = read_all("measures")
details = read_all("details")
versions = read_all("packages")
stopifnot("there are no results" = !is.null(fits))

LEVEL = 0.95
table_of = function(header, rows){
	rows = matrix(rows, ncol = length(header))
	c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
}
se = function(x) if (length(x) > 1) stats::sd(x) / sqrt(length(x)) else NA_real_
signed = function(x, digits) ifelse(is.na(x), "", sprintf(paste0("%+.", digits, "f"), round(x, digits) + 0)) # + 0: no "-0"
number = function(x) ifelse(is.na(x), "", vapply(x, function(one) format(signif(one, 3), scientific = FALSE, trim = TRUE, drop0trailing = TRUE), ""))
# shares are shown in %
scaled = function(x, measure) if (measure$scale == "points") 100 * x else x
decimals = c(points = 1, percent = 1, plain = 2)
in_units = c(points = " points", percent = "%", plain = "")

# The difference of two methods on the same data, one row for each data set: points, %, or the plain difference
paired = function(d, one, other, measure){
	a = d[d$method == one, ]
	b = d[d$method == other, ]
	b = b[match(paste(a$data, a$repetition, sep = "\r"), paste(b$data, b$repetition, sep = "\r")), ]
	value = function(x) if (measure$better == "zero") abs(x$value) else scaled(x$value, measure)
	keep = is.finite(a$value) & is.finite(b$value)
	a = a[keep, ]
	b = b[keep, ]
	do.call(rbind, lapply(unique(a$data), function(data){
		here = a$data == data
		x = value(a[here, ])
		y = value(b[here, ])
		by = if (measure$scale == "percent") mean(y) / 100 else 1
		if (by == 0) return(NULL)
		difference = (x - y) / by
		data.frame(data = data, mean = mean(difference), se = se(difference), n = length(difference))
	}))
}
p_of = function(mean, se, df, n){
	if (is.na(se) || n < 5) return(NA_real_) # too few to tell anything
	if (se == 0) return(if (mean == 0) 1 else 2 * 0.5^n) # the same difference each time: a sign test
	2 * stats::pt(-abs(mean / se), df)
}
# over the data sets, which are given: the mean of their means. The repetitions of different data sets are independent
over_data = function(each){
	if (is.null(each) || nrow(each) == 0) return(NULL)
	tested = each[!is.na(each$se), ]
	complete = nrow(tested) == nrow(each)
	error = if (complete) sqrt(sum(each$se^2)) / nrow(each) else NA
	df = if (complete && error > 0) sum(each$se^2)^2 / sum(each$se^4 / (each$n - 1)) else Inf # Satterthwaite
	half = if (complete && min(each$n) >= 5) stats::qt((1 + LEVEL) / 2, df) * error else NA
	data.frame(mean = mean(each$mean), low = mean(each$mean) - half, high = mean(each$mean) + half, p = p_of(mean(each$mean), error, df, min(each$n)), data_sets = nrow(each))
}

compared = intersect(names(packages), fits$comparison)
specification = lapply(stats::setNames(nm = compared), function(name){
	env = new.env(parent = globalenv())
	sys.source(file.path(here, "comparisons", paste0(name, ".R")), env)
	env$comparison
})
for (name in compared){
	extra = specification[[name]]$extra
	d = details[details$comparison == name, ]
	if (!is.null(extra) && !is.null(details) && nrow(d) > 0) measures = rbind(measures, extra(d))
}
# the time is a measure of all
time = list(label = "time", better = "lower", scale = "percent")

# --- all differences ---
differences = do.call(rbind, lapply(compared, function(name){
	s = specification[[name]]
	times = fits[fits$comparison == name & fits$status == "ok", ]
	do.call(rbind, lapply(s$pairs, function(pair) do.call(rbind, lapply(c(names(s$measures), "time"), function(what){
		measure = if (what == "time") time else s$measures[[what]]
		d = if (what == "time") data.frame(times[c("data", "repetition", "method")], value = times$seconds) else measures[measures$comparison == name & measures$measure == what, ]
		if (is.null(d)) return(NULL)
		each = paired(d, pair[1], pair[2], measure)
		all = over_data(each[!(each$data %in% s$aside), ])
		if (is.null(all)) return(NULL)
		ratio = if (what == "time") exp(mean(log(1 + each$mean / 100))) else NA
		rbind(data.frame(comparison = name, yarf = pair[1], other = pair[2], measure = what, better = measure$better, data = "all", all, ratio = ratio),
			data.frame(comparison = name, yarf = pair[1], other = pair[2], measure = what, better = measure$better, data = each$data, mean = each$mean, low = NA, high = NA,
				p = mapply(p_of, each$mean, each$se, each$n - 1, each$n), data_sets = 1, ratio = NA))
	}))))
}))
judged = function(d) d$better %in% c("lower", "higher", "zero")
if (!is.null(differences)){
	# Many things are compared at once, and one in 20 without any difference would seem to have one. Holm's correction: over all rows of the overview, and over all data sets for the tables of a comparison
	overview = differences$data == "all" & judged(differences) & differences$measure != "time"
	differences$p_holm = NA_real_
	differences$p_holm[overview] = stats::p.adjust(differences$p[overview], "holm")
	for (name in compared){
		some = differences$comparison == name & differences$data != "all" & judged(differences) & differences$measure != "time"
		differences$p_holm[some] = stats::p.adjust(differences$p[some], "holm")
	}
	clear = !is.na(differences$p_holm) & differences$p_holm < 1 - LEVEL
	wins = (differences$mean < 0) == (differences$better != "higher")
	differences$verdict = ifelse(!judged(differences) | differences$measure == "time", "", ifelse(is.na(differences$p_holm), "too few repetitions", ifelse(!clear, "no difference seen", ifelse(wins, "**YARF better**", "*YARF worse*"))))
	utils::write.csv(differences, file.path(out, "differences.csv"), row.names = FALSE)
}

# --- the page ---
lines = character()
add = function(...) lines <<- c(lines, ...)
add("# YARF and the packages that do the same", "",
	paste0("Every fit has one thread and a process of its own, and all packages get the same data. YARF ", paste(unique(stats::na.omit(versions$version[versions$package == "YARF"])), collapse = ", "), " and R ", paste(unique(versions$r), collapse = ", "),
		". The design, which was fixed before any result was seen: benchmarking/competitors/README.md."), "")
# what ran
groups = split(fits, factor(paste(fits$comparison, fits$method, sep = "\r"), unique(paste(fits$comparison, fits$method, sep = "\r"))))
ran = do.call(rbind, lapply(groups, function(d){
	v = versions[match(paste(d$comparison[1], d$package[1]), paste(versions$comparison, versions$package)), ]
	count = function(status) sum(d$status == status)
	bad = d[d$status %in% c("failed", "too slow"), ]
	c(d$comparison[1], d$method[1], if (d$package[1] == "YARF") "YARF" else paste(d$package[1], if (is.na(v$version)) "**not available**" else v$version), if (d$package[1] == "YARF") "" else v$source, paste(count("ok"), "of", nrow(d) - count("no time left")), count("failed"), count("too slow"),
		count("no time left"), if (nrow(bad) == 0) "" else paste0(paste(unique(bad$data), collapse = ", "), ": ", substr(bad$message[1], 1, 150)))
}))
add("## What ran", "", table_of(c("comparison", "method", "package", "from", "fits that gave a result", "failed", "too slow", "not begun, as the time was over", "where it failed, and the first message"), ran), "")
threads = fits[fits$status == "ok" & fits$elapsed > 1 & fits$seconds > 1.3 * fits$elapsed, ]
if (nrow(threads) > 0) add(paste0("**More than one thread?** The processor time was above the time that passed for ", paste(unique(paste0(threads$method, " (", threads$comparison, ")")), collapse = ", "), "."), "")

if (!is.null(differences)){
	d = differences[overview, ]
	if (nrow(d) > 0) add("## Overview", "",
		paste0("The mean over the data sets of YARF minus the other package, with its ", 100 * LEVEL, "% interval. Intervals and verdicts need 5 repetitions. The verdicts take into account how many rows this table has (Holm's correction, 5%); the intervals do not. They are about the mean over these data sets only: see the tables of each."), "",
		table_of(c("comparison", "YARF", "against", "measure", "better is", "difference", "verdict", "data sets"), cbind(d$comparison, d$yarf, d$other, mapply(function(comparison, what) specification[[comparison]]$measures[[what]]$label, d$comparison, d$measure),
			c(lower = "lower", higher = "higher", zero = "near 0 (without signs)")[d$better],
			mapply(function(comparison, what, mean, low, high){
				scale = specification[[comparison]]$measures[[what]]$scale
				digits = decimals[[scale]]
				paste0(signed(mean, digits), in_units[[scale]], if (!is.na(low)) paste0(" (", signed(low, digits), " to ", signed(high, digits), ")"))
			}, d$comparison, d$measure, d$mean, d$low, d$high), d$verdict, d$data_sets)), "")
	aside = unlist(lapply(compared, function(name) if (length(specification[[name]]$aside)) paste0(name, ": ", paste(specification[[name]]$aside, collapse = ", "))))
	if (length(aside)) add(paste0("Not in these means, but in the tables below, as the difference there is not one of the methods that are compared (see the README): ", paste(aside, collapse = "; "), "."), "")
	d = differences[differences$data == "all" & differences$measure == "time", ]
	if (nrow(d) > 0) add("Time of YARF over that of the other package, the geometric mean over the data sets (below 1: YARF is faster):", "", table_of(c("comparison", "YARF", "against", "time, x", "data sets"), cbind(d$comparison, d$yarf, d$other, number(d$ratio), d$data_sets)), "")
}

for (name in compared){
	s = specification[[name]]
	d = measures[measures$comparison == name, ]
	mine = fits[fits$comparison == name, ]
	add(paste0("## ", s$title), "", paste0("Up to ", max(mine$repetition), " repetitions, each with new data. Means with standard errors over the repetitions."), "")
	methods = intersect(names(s$methods), mine$method[mine$status == "ok"])
	data_sets = intersect(names(s$data), mine$data)
	if (length(methods) == 0) next
	# coverage: against the level, not against each other
	for (what in names(Filter(function(measure) measure$better == "level", s$measures))) add(paste0("The ", s$measures[[what]]$label, " against the level of ", 100 * s$level, ": t tests over the repetitions, corrected for the number of data sets (Holm, 5%)."), "",
		table_of(c("method", "mean over the data sets", "lowest", "data sets below the level", "above it", "data sets"), do.call(rbind, lapply(methods, function(method){
			rows = d[d$measure == what & d$method == method & is.finite(d$value), ]
			means = tapply(rows$value, rows$data, mean)
			p = stats::p.adjust(tapply(rows$value, rows$data, function(x) p_of(mean(x) - s$level, se(x), length(x) - 1, length(x))), "holm")
			c(method, sprintf("%.1f", 100 * mean(means)), sprintf("%.1f (%s)", 100 * min(means), names(means)[which.min(means)]), sum(p < 0.05 & means < s$level, na.rm = TRUE), sum(p < 0.05 & means > s$level, na.rm = TRUE), length(means))
		}))), "")
	for (what in c(names(s$measures), "time")){
		measure = if (what == "time") list(label = "time: seconds of the processor", better = "lower", scale = "plain") else s$measures[[what]]
		rows = if (what == "time") data.frame(mine[mine$status == "ok", c("data", "method")], value = mine$seconds[mine$status == "ok"]) else d[d$measure == what & is.finite(d$value), ]
		if (nrow(rows) == 0) next
		there = intersect(data_sets, rows$data)
		have = intersect(methods, rows$method)
		cells = matrix("", length(there), length(have), dimnames = list(there, have))
		for (data in there) for (method in have){
			x = scaled(rows$value[rows$data == data & rows$method == method], measure)
			if (length(x) > 0) cells[data, method] = paste0(number(mean(x)), if (length(x) > 1) paste0(" (", number(se(x)), ")"))
		}
		pairs = Filter(function(pair) all(pair %in% have), s$pairs)
		marked = if (is.null(differences) || what == "time" || !judged(data.frame(better = measure$better))) list() else lapply(pairs, function(pair){
			these = differences[differences$comparison == name & differences$measure == what & differences$yarf == pair[1] & differences$other == pair[2], ]
			these = these[match(there, these$data), ]
			text = ifelse(is.na(these$mean), "", paste0(signed(these$mean, decimals[[measure$scale]]), in_units[[measure$scale]]))
			ifelse(these$verdict %in% "**YARF better**", paste0("**", text, "**"), ifelse(these$verdict %in% "*YARF worse*", paste0("*", text, "*"), text))
		})
		headers = if (length(marked)) vapply(pairs, function(pair) paste0("`", pair[1], "` minus `", pair[2], "`"), "")
		add(paste0("**", toupper(substr(measure$label, 1, 1)), substring(measure$label, 2), "**", if (what != "time" && measure$better %in% c("lower", "higher")) paste0(" (", measure$better, " is better)"),
			if (length(marked)) ". Differences on the same data; bold: YARF better, italic: YARF worse, after Holm's correction for all data sets and measures of this comparison.", if (measure$better == "zero") " For the differences, the signs of the values are left out."), "")
		add(table_of(c("data", have, headers), do.call(cbind, c(list(there, cells), marked))), "")
	}
	mine = details[details$comparison == name, ]
	if (!is.null(s$sections) && !is.null(details) && nrow(mine) > 0){
		environment(s$sections)$table_of = table_of
		add(s$sections(mine), "")
	}
	if (!is.null(s$plot) && !is.null(details) && nrow(mine) > 0) ggsave(file.path(out, paste0(name, ".png")), s$plot(mine), width = 11, height = 7, dpi = 130)
}
add("Time is that of the processor for the fit and what is asked from it, without loading packages and data. All have one thread, so on a computer with nothing else to do it is the time that passes.")
writeLines(lines, file.path(out, "summary.md"))

# a plot of the overview, for what is measured in % or in points
if (!is.null(differences)){
	d = differences[overview, ]
	d$scale = mapply(function(comparison, what) specification[[comparison]]$measures[[what]]$scale, d$comparison, d$measure)
	d = d[d$scale != "plain" & !is.na(d$low), ]
	if (nrow(d) > 0){
		d$label = mapply(function(comparison, what) specification[[comparison]]$measures[[what]]$label, d$comparison, d$measure)
		flip = ifelse(d$better == "higher", -1, 1) # below 0 is always good for YARF
		d$row = paste0(d$comparison, ": ", d$label, ", against ", d$other)
		d$row = factor(d$row, rev(unique(d$row)))
		d$panel = ifelse(d$scale == "percent", "%", "percentage points")
		ggsave(file.path(out, "overview.png"), width = 13, height = 2 + 0.3 * nrow(d), dpi = 130, plot = ggplot(d, aes(x = flip * .data$mean, y = .data$row)) + geom_vline(xintercept = 0, color = "#9c9c9c") +
			geom_linerange(aes(xmin = flip * .data$low, xmax = flip * .data$high), color = "#257de0") + geom_point(size = 2, color = "#257de0") + facet_wrap(~panel, scales = "free_x") +
			labs(x = "difference, with the sign such that YARF is better below 0 (95% interval)", y = NULL) + theme_minimal())
	}
}
for (part in c("fits", "measures", "details", "versions")) if (!is.null(get(part))) utils::write.csv(get(part), file.path(out, paste0(part, ".csv")), row.names = FALSE)
cat(lines, sep = "\n")
