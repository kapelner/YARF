# The report of compare.R: is each setting worth it?
#
#   Rscript summarize.R --out report fits-1.csv fits-2.csv ...
#
# Writes summary.md, summary.csv and settings.png to the folder --out. It fails only if fits are missing: that a setting does not help is a result, not an error.
suppressPackageStartupMessages(library(ggplot2))

args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
if (!is.na(at)) args = args[-c(at, at + 1)]
stopifnot(length(args) > 0)
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
source(file.path(here, "settings.R"))
fits = lapply(args, utils::read.csv)
columns = Reduce(union, lapply(fits, names))
fits = unique(do.call(rbind, lapply(fits, function(d) {d[setdiff(columns, names(d))] = NA; d[columns]}))) # older ones may lack a score
if (is.null(fits$log_score)) fits$log_score = NA_real_
dir.create(out, showWarnings = FALSE, recursive = TRUE)

LEVEL = 0.95
interval = function(x){
	half = if (length(x) > 1) stats::qt((1 + LEVEL) / 2, length(x) - 1) * stats::sd(x) / sqrt(length(x)) else Inf
	c(mean = mean(x), low = mean(x) - half, high = mean(x) + half)
}
p_value = function(x) if (length(x) < 2) NA else if (stats::sd(x) == 0) as.numeric(all(x == 0)) else stats::t.test(x)$p.value
signed = function(x, digits = 2) sprintf(paste0("%+.", digits, "f"), round(x, digits) + 0) #+ 0: no "-0"
between = function(i, digits = 2) paste0(signed(i[["mean"]], digits), " (", signed(i[["low"]], digits), " to ", signed(i[["high"]], digits), ")")

# each fit next to the one that it is compared with, on the same data. Below 0 is better.
measured = intersect(names(settings), fits$forest)
key = function(d) paste(d$data, d$rep)
pairs = do.call(rbind, lapply(measured, function(name){
	new = fits[fits$forest == name, ]
	old = fits[fits$forest == settings[[name]]$against, ]
	old = old[match(key(new), key(old)), ]
	stopifnot(!anyNA(old$error), !anyNA(new$error))
	points = function(what) 100 * (new[[what]] - old[[what]])
	data.frame(new[, c("data", "source", "task", "n", "p", "rep")], setting = name,
		# in % for an RMSE, whose changes are multiplied over the data sets, so that their scales do not matter, and in percentage points for a rate
		error = ifelse(new$task == "regression", 100 * log(new$error / old$error), points("error")), balanced = points("balanced"), brier = points("brier"), log_score = points("log_score"),
		seconds = new$seconds / old$seconds, mb = new$mb / old$mb)
}))

# only data for which a setting applies in every repetition
reps_of = tapply(fits$rep, fits$data, function(rep) length(unique(rep)))
complete = stats::ave(pairs$rep, pairs$data, pairs$setting, FUN = length) >= pmin(reps_of[pairs$data], stats::ave(pairs$rep, pairs$setting, FUN = function(rep) length(unique(rep))))
special = pairs[pairs$source == "special", ]
pairs = pairs[pairs$source != "special" & complete, ]

# --- all data sets of a kind: the repetitions are independent, the data sets are given ---
pool = function(task, what) do.call(rbind, lapply(measured, function(name){
	rows = pairs[pairs$task == task & pairs$setting == name & !is.na(pairs[[what]]), ]
	if (nrow(rows) == 0) return(NULL)
	by_rep = tapply(rows[[what]], rows$rep, mean)
	i = interval(by_rep)
	each = lapply(split(rows[[what]], rows$data), interval)
	data.frame(task = task, setting = name, what = what, mean = i[["mean"]], low = i[["low"]], high = i[["high"]], p = p_value(by_rep),
		better = sum(vapply(each, function(i) i[["high"]] < 0, logical(1))), worse = sum(vapply(each, function(i) i[["low"]] > 0, logical(1))), data_sets = length(each),
		seconds = exp(mean(log(rows$seconds))), mb = stats::median(rows$mb))
}))
tasks = intersect(both, fits$task)
pooled = do.call(rbind, c(list(pool("regression", "error")), lapply(c("error", "balanced", "brier", "log_score"), function(what) pool("classification", what))))
# Many settings are looked at, and one in 20 without any effect would seem to have one. Holm's correction over those of the same task and measure
pooled$p = stats::ave(pooled$p, pooled$task, pooled$what, FUN = function(p) stats::p.adjust(p, "holm"))
pooled$verdict = ifelse(is.na(pooled$p) | pooled$p >= 1 - LEVEL, "no difference seen", ifelse(pooled$mean < 0, "**better**", "worse"))
utils::write.csv(pooled, file.path(out, "summary.csv"), row.names = FALSE)

# --- the page ---
table_of = function(header, rows) c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
label = function(name) paste0(vapply(settings[name], `[[`, "", "what"), ifelse(vapply(settings[name], `[[`, "", "against") == "default", "",
	paste0(", against ", vapply(settings[name], function(s) if (s$against == "default") "" else settings[[s$against]]$what, ""), " alone")))
table_for = function(task, what){
	d = pooled[pooled$task == task & pooled$what == what, ]
	table_of(c("setting", "change (95% interval)", "verdict", "data sets better / worse / all", "time, x", "memory, x"),
		cbind(label(d$setting), sprintf("%s (%s to %s)", signed(d$mean), signed(d$low), signed(d$high)), d$verdict, paste(d$better, d$worse, d$data_sets, sep = " / "), sprintf("%.1f", d$seconds),
			ifelse(is.na(d$mb), "", sprintf("%.1f", d$mb))))
}
by_data = function(task){
	rows = pairs[pairs$task == task, ]
	names_here = intersect(measured, rows$setting)
	cells = vapply(names_here, function(name) vapply(unique(rows$data), function(data){
		i = interval(rows$error[rows$data == data & rows$setting == name])
		if (is.nan(i[["mean"]])) return("")
		text = signed(i[["mean"]], 1)
		if (i[["high"]] < 0 || i[["low"]] > 0) paste0("**", text, "**") else text
	}, ""), character(length(unique(rows$data))))
	table_of(c("data", names_here), cbind(unique(rows$data), matrix(cells, ncol = length(names_here))))
}
missing = setdiff(names(settings), measured)
page = c(
	"# Are the new settings worth it?",
	"",
	paste0(length(unique(fits$rep)), " repetitions with YARF ", paste(unique(fits$version), collapse = ", "), ", each with new training and test data. Every forest is the default one, `YARF(X, y)`, with one other setting, ",
		"and is compared with the default forest on the same data and with the same seed, unless the row says otherwise. All errors are on test data. **Below 0 the setting is better.** ",
		"The verdict takes into account how many settings are looked at (Holm's correction, 5%); the intervals do not."),
	if (length(missing)) c("", paste0("Not measured, as this version of YARF does not have them: ", paste(label(missing), collapse = "; "), ".")),
	unlist(lapply(tasks, function(task) c("", paste0("## ", tools::toTitleCase(task)), "",
		if (task == "regression") c("Change of the RMSE in %.", "", table_for(task, "error"))
		else c("Change of the misclassification rate in percentage points.", "", table_for(task, "error"), "",
			"The same for the balanced error, the mean of the error rates of the classes. It is what balanced samples and class weights aim at.", "", table_for(task, "balanced"),
			if ("brier" %in% pooled$what) c("", "The Brier score of the class probabilities, x 100.", "", table_for(task, "brier")),
			if ("log_score" %in% pooled$what) c("", "The log score of the class probabilities, x 100. A probability below 0.001 counts as 0.001.", "", table_for(task, "log_score")))))),
	if (nrow(special)) c("", "## Data of the kind that a setting is made for", "",
		"Simulated, and not among the data sets above. Change of the root mean squared distance from the true mean, in %. *counts*: Poisson counts. *outliers*: noise with very heavy tails.", "",
		table_of(c("data", "setting", "change (95% interval)", "time, x"), do.call(rbind, lapply(split(special, paste(special$data, match(special$setting, names(settings)) + 100)), function(rows)
			c(rows$data[1], label(rows$setting[1]), between(interval(rows$error), 1), sprintf("%.1f", exp(mean(log(rows$seconds))))))))),
	"",
	"## Each data set",
	unlist(lapply(tasks, function(task) c("", paste0(tools::toTitleCase(task), ": change of the ", if (task == "regression") "RMSE in %" else "misclassification rate in percentage points",
		". Bold: the 95% interval is on one side of 0; one in 20 is by chance alone."), "", by_data(task)))),
	"",
	"One thread for each fit. Time and memory are those of the setting over those of what it is compared with; the choice of a penalty and tuning count. The memory is the peak during the fit, on top of what R and the data take."
)
writeLines(page, file.path(out, "summary.md"))

d = pooled
d$name = factor(d$setting, rev(measured))
d$panel = factor(ifelse(d$task == "regression", "regression: RMSE, %", c(error = "classification: error, points", balanced = "classification: balanced error, points", brier = "classification: Brier score x 100", log_score = "classification: log score x 100")[d$what]),
	c("regression: RMSE, %", "classification: error, points", "classification: balanced error, points", "classification: Brier score x 100", "classification: log score x 100"))
ggsave(file.path(out, "settings.png"), width = 11, height = 7, dpi = 130, plot =
	ggplot(d, aes(x = mean, y = name)) + geom_vline(xintercept = 0, color = "#9c9c9c") + geom_linerange(aes(xmin = low, xmax = high), color = "#257de0") +
		geom_point(size = 2, color = "#257de0") + facet_wrap(~ panel, scales = "free", ncol = 2) + labs(x = "change against the forest without the setting (95% interval); below 0 is better", y = NULL) + theme_minimal())
cat(page, sep = "\n")
