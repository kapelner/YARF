# The report of compare.R: does redraw_constant = TRUE help, alone and when it is tuned?
#
#   Rscript summarize.R --out report fits-1.csv fits-2.csv ...
#
# Writes summary.md, summary.csv and factors.png to the folder --out. It fails only if fits are missing: that the setting does not help is a result, not an error.
suppressPackageStartupMessages(library(ggplot2))

args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
if (!is.na(at)) args = args[-c(at, at + 1)]
stopifnot(length(args) > 0)
fits = unique(do.call(rbind, lapply(args, utils::read.csv)))
dir.create(out, showWarnings = FALSE, recursive = TRUE)

LEVEL = 0.95
interval = function(x){
	half = if (length(x) > 1) stats::qt((1 + LEVEL) / 2, length(x) - 1) * stats::sd(x) / sqrt(length(x)) else Inf
	c(mean = mean(x), low = mean(x) - half, high = mean(x) + half)
}
signed = function(x, digits = 1) sprintf(paste0("%+.", digits, "f"), round(x, digits) + 0) #+ 0: no "-0"
text_of = function(i){
	text = paste0(signed(i[["mean"]]), " (", signed(i[["low"]]), " to ", signed(i[["high"]]), ")")
	if (i[["high"]] < 0) paste0("**", text, "**") else if (i[["low"]] > 0) paste0("*", text, "*") else text
}

# what is compared with what, on the same rows. Below 0 the first is better.
comparisons = list(
	redraw = list(new = "redraw", old = "default", what = "`redraw_constant = TRUE` against the default forest"),
	tuning = list(new = "tuned_redraw", old = "tuned", what = "`mtry`, `nodesize` and `redraw_constant` tuned, against only `mtry` and `nodesize` tuned"),
	tuned = list(new = "tuned", old = "default", what = "`mtry` and `nodesize` tuned, against the default forest")
)
key = function(d) paste(d$data, d$n, d$rep)
pairs = do.call(rbind, lapply(names(comparisons), function(name){
	new = fits[fits$forest == comparisons[[name]]$new, ]
	old = fits[fits$forest == comparisons[[name]]$old, ]
	old = old[match(key(new), key(old)), ]
	stopifnot(nrow(new) > 0, !anyNA(old$error), !anyNA(new$error))
	regression = new$task == "regression"
	data.frame(new[, c("data", "task", "n", "rows", "rep")], comparison = name,
		#in % for the RMSE and the root of the Brier score, so that all data have the same scale
		change = 100 * (ifelse(regression, new$error / old$error, sqrt(new$brier / old$brier)) - 1), points = ifelse(regression, NA, 100 * (new$error - old$error)),
		seconds = new$seconds / old$seconds, leaves = new$leaves / old$leaves, chosen = new$redraw_constant)
}))
pairs$task = factor(pairs$task, c("regression", "classification"))
groups = split(pairs, list(pairs$n, pairs$data, pairs$task, factor(pairs$comparison, names(comparisons))), drop = TRUE)
each = do.call(rbind, lapply(groups, function(d){
	i = interval(d$change)
	data.frame(comparison = d$comparison[1], data = d$data[1], task = d$task[1], n = d$n[1], rows = d$rows[1], reps = nrow(d), change = i[["mean"]], low = i[["low"]], high = i[["high"]],
		points = mean(d$points), time = exp(mean(log(d$seconds))), leaves = mean(d$leaves), chosen = mean(d$chosen))
}))
utils::write.csv(each, file.path(out, "summary.csv"), row.names = FALSE)

table_of = function(header, rows) c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
table_for = function(name){
	d = each[each$comparison == name, ]
	table_of(c("data", "task", "training rows", "repetitions", "change of the error, %", "misclassification, points", "leaves, x", "time, x", if (name == "tuning") "chose `TRUE`"),
		cbind(d$data, as.character(d$task), format(d$n, big.mark = ",", trim = TRUE), d$reps, vapply(seq_len(nrow(d)), function(k) text_of(unlist(c(mean = d$change[k], low = d$low[k], high = d$high[k]))), ""),
			ifelse(is.na(d$points), "", signed(d$points, 2)), sprintf("%.1f", d$leaves), sprintf("%.1f", d$time), if (name == "tuning") paste0(round(100 * d$chosen), "%")))
}
verdict = function(name){
	d = each[each$comparison == name, ]
	paste0(sum(d$high < 0), " better, ", sum(d$low > 0), " worse, ", sum(d$high >= 0 & d$low <= 0), " without a clear difference, of ", nrow(d), " (data sets and sizes). Mean change: ", signed(mean(d$change), 2), "%.")
}
page = c("# Factors and 0/1 columns: draw features again until one varies?", "",
	paste0("YARF ", paste(unique(fits$version), collapse = ", "), ". Real data with many factors, divided at random into training and test rows in each repetition. Forests of 200 trees, the same rows and seeds for all of them. ",
		"The error is the RMSE for a regression and the root of the Brier score for a classification, on the test rows. **Bold: better**, *italic: worse*, by the 95% interval; about one in 20 is by chance alone."), "",
	"The repetitions use other rows of the *same* data, so the intervals are too narrow for new data of the same kind.",
	unlist(lapply(names(comparisons), function(name) c("", paste("##", comparisons[[name]]$what), "", verdict(name), "", table_for(name)))))
writeLines(page, file.path(out, "summary.md"))

each$label = paste0(each$data, ", n = ", format(each$n, big.mark = ",", trim = TRUE))
each$label = factor(each$label, rev(unique(each$label)))
each$panel = factor(c(redraw = "redraw_constant, not tuned", tuning = "redraw_constant, tuned too", tuned = "mtry and nodesize tuned")[each$comparison], c("redraw_constant, not tuned", "redraw_constant, tuned too", "mtry and nodesize tuned"))
ggsave(file.path(out, "factors.png"), width = 12, height = 6, dpi = 130, plot = ggplot(each, aes(x = change, y = label)) + geom_vline(xintercept = 0, color = "#9c9c9c") +
	geom_linerange(aes(xmin = low, xmax = high), color = "#257de0") + geom_point(size = 2, color = "#257de0") + facet_wrap(~ panel, scales = "free_x") +
	labs(x = "change of the error in % (95% interval); below 0 is better", y = NULL) + theme_minimal())
cat(page, sep = "\n")
