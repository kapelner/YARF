# The report of compare.R: what does each way to find more of a rare class cost?
#
#   Rscript summarize.R --out report rare-1.csv rare-2.csv ...
#
# Writes summary.md and differences.csv to the folder --out.
args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
if (!is.na(at)) args = args[-c(at, at + 1)]
stopifnot(length(args) > 0)
dir.create(out, showWarnings = FALSE, recursive = TRUE)
classes = unique(do.call(rbind, lapply(args, utils::read.csv)))

methods = c(default = "default", threshold = "`YARF_threshold()`", balanced = "`sample_sizes = \"balanced\"`", class_weights = "`class_weights = \"balanced\"`", leaves = "`min_leaf_size = 5`",
	leaves_class_weights = "`min_leaf_size = 5` and `class_weights = \"balanced\"`", leaves_threshold = "`min_leaf_size = 5` and `YARF_threshold()`", calibrated_threshold = "`YARF_calibrate()` and `YARF_threshold()`",
	balanced_threshold = "`sample_sizes = \"balanced\"` and `YARF_threshold()`", truth = "true probabilities, most likely class", truth_threshold = "true probabilities, `YARF_threshold()`")
# what differs from the first in one thing only
pairs = list(c("threshold", "default"), c("balanced", "default"), c("class_weights", "default"), c("calibrated_threshold", "default"), c("leaves_class_weights", "leaves"), c("leaves_threshold", "leaves"),
	c("balanced_threshold", "balanced"), c("threshold", "balanced"), c("threshold", "calibrated_threshold"), c("leaves_threshold", "threshold"))

# a row for each forest, in %. The rare class is the one with the fewest training observations, the common one that with the most
forests = do.call(rbind, lapply(split(classes, paste(classes$data, classes$repetition, classes$method), drop = TRUE), function(d){
	rare = which.min(d$train)
	common = which.max(d$train)
	data.frame(d[1, c("data", "kind", "repetition", "method")], g_mean = 100 * prod(d$recall)^(1 / nrow(d)), balanced_error = 100 * mean(1 - d$recall), error = 100 * d$error[1],
		recall_rare = 100 * d$recall[rare], recall_common = 100 * d$recall[common], precision_rare = 100 * d$precision[rare], precision_common = 100 * d$precision[common], auc = 100 * d$auc[rare], seconds = d$seconds[1])
}))
measures = c(g_mean = "G-mean", balanced_error = "balanced error", error = "error", recall_rare = "recall, rare", recall_common = "recall, common", precision_rare = "precision, rare",
	precision_common = "precision, common", auc = "AUC", seconds = "seconds")
data_names = unique(classes$data)
num_reps = length(unique(forests$repetition))

error_of_mean = function(x) stats::sd(x) / sqrt(length(x))
table_of = function(header, rows) c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
cell = function(x, digits) {x = x[!is.na(x)]; if (length(x) < 2) "" else sprintf(paste0("%.", digits, "f (%.", digits, "f)"), mean(x), error_of_mean(x))}
rows_for = function(d) t(vapply(intersect(names(methods), d$method), function(m) c(methods[[m]], vapply(names(measures), function(what){
	x = d[d$method == m, ]
	cell(tapply(x[[what]], x$repetition, mean, na.rm = what == "precision_rare"), if (what == "seconds") 2 else 1)
}, "")), character(1 + length(measures))))

# paired differences: the mean over the data sets of a kind in each repetition, which are independent; the data sets are given
differences = do.call(rbind, lapply(c("simulated", "real"), function(kind) do.call(rbind, lapply(pairs, function(pair){
	d = forests[forests$kind == kind, ]
	new = d[d$method == pair[1], ]
	old = d[d$method == pair[2], ]
	if (nrow(new) == 0) return(NULL)
	old = old[match(paste(new$data, new$repetition), paste(old$data, old$repetition)), ]
	do.call(rbind, lapply(c("g_mean", "balanced_error", "error", "auc"), function(what){
		x = as.vector(tapply(new[[what]] - old[[what]], new$repetition, mean))
		data.frame(kind = kind, method = pair[1], against = pair[2], measure = what, difference = mean(x), se = error_of_mean(x),
			p = if (stats::sd(x) == 0) as.numeric(all(x == 0)) else stats::t.test(x)$p.value)
	}))
}))))
differences$p = stats::p.adjust(differences$p, "holm") # over all in this table
utils::write.csv(differences, file.path(out, "differences.csv"), row.names = FALSE)
difference_rows = do.call(rbind, lapply(split(differences, factor(paste(differences$kind, differences$method, differences$against), unique(paste(differences$kind, differences$method, differences$against)))), function(d)
	c(d$kind[1], methods[[d$method[1]]], methods[[d$against[1]]], ifelse(d$difference == 0 & d$se == 0, "0", {
		shown = round(d$difference, 1) + 0 # + 0: no "-0"
		bold = ifelse(d$p < 0.05 & shown != 0, "**", "")
		sprintf("%s%+.1f (%.1f)%s", bold, shown, d$se, bold)
	}))))

page = c("# Ways to predict rare classes", "", paste0(num_reps, " repetitions, YARF ", paste(unique(classes$version), collapse = ", "), ". Means in %, with their standard errors over the repetitions in brackets."),
	"", "## Differences", "", "In percentage points. A higher G-mean and a lower error are better. **Bold**: different from 0 after Holm's correction for all numbers of this table (5%).", "",
	table_of(c("data", "forest", "against", "G-mean", "balanced error", "error", "AUC"), difference_rows),
	unlist(lapply(unique(forests$kind[order(forests$kind, decreasing = TRUE)]), function(kind) c("", paste("## Mean of the", kind, "data"), "", table_of(c("forest", measures), rows_for(forests[forests$kind == kind, ]))))),
	unlist(lapply(data_names, function(name) c("", paste("##", name), "", {
		d = classes[classes$data == name & classes$method == "default", ]
		paste0("Shares of the classes in the training data: ", paste(unique(d$class), sprintf("%.1f%%", 100 * tapply(d$train, d$class, sum)[unique(as.character(d$class))] / sum(d$train)), collapse = ", "), ".")
	}, "", table_of(c("forest", measures), rows_for(forests[forests$data == name, ]))))))
writeLines(page, file.path(out, "summary.md"))
cat(page, sep = "\n")
