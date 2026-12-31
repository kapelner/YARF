# The report of compare.R: where are mixed-effects forests better than others, and where worse?
#
#   Rscript summarize.R --out report fits-1.csv fits-2.csv ...
#
# Writes summary.md and summary.csv to the folder --out. That the method does not help is a result, not an error.
args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
if (!is.na(at)) args = args[-c(at, at + 1)]
stopifnot(length(args) > 0)
fits = unique(do.call(rbind, lapply(args, utils::read.csv)))
dir.create(out, showWarnings = FALSE, recursive = TRUE)

error_of = function(x) stats::sd(x) / sqrt(length(x))
table_of = function(header, rows) c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
p_value = function(x) if (length(x) < 2) NA else if (stats::sd(x) == 0) as.numeric(all(x == 0)) else stats::t.test(x)$p.value
data_sets = unique(fits$data)
of = function(data, method, column){
	d = fits[fits$data == data & fits$method == method, ]
	d[[column]][order(d$repetition)]
}

# --- the change of the RMSE against the plain forest, on the same data ---
against = "forest"
methods = setdiff(unique(fits$method), against)
changes = do.call(rbind, lapply(c("rmse_known", "rmse_new"), function(column) do.call(rbind, lapply(data_sets, function(data) do.call(rbind, lapply(methods, function(method){
	if (length(of(data, method, column)) == 0) return(NULL)
	change = 100 * (of(data, method, column) / of(data, against, column) - 1)
	data.frame(error = column, data = data, method = method, change = mean(change), se = error_of(change), p = p_value(change))
}))))))
changes$p = stats::p.adjust(changes$p, "holm")
cell = function(d) if (nrow(d) == 0) "" else sprintf(if (!is.na(d$p) && d$p < 0.05) "**%+.1f** (%.1f)" else "%+.1f (%.1f)", d$change, d$se)
change_table = function(column) table_of(c("data", "RMSE of the forest", methods), do.call(rbind, lapply(data_sets, function(data)
	c(data, signif(mean(of(data, against, column)), 3), vapply(methods, function(method) cell(changes[changes$error == column & changes$data == data & changes$method == method, ]), "")))))

# --- the errors that the model reports against those for new data ---
mixed_methods = grep("^mixed", unique(fits$method), value = TRUE)
rows_of = function(f) do.call(rbind, lapply(data_sets, function(data) do.call(rbind, lapply(mixed_methods, function(method){
	d = fits[fits$data == data & fits$method == method, ]
	if (nrow(d) == 0) NULL else f(d)
}))))
ratio = function(a, b) sprintf("%+.1f (%.1f)", mean(100 * (a / b - 1)), error_of(100 * (a / b - 1)))
honest = rows_of(function(d) if (all(is.na(d$oob_new))) NULL else c(d$data[1], d$method[1], ratio(d$oob_known, d$rmse_known), ratio(d$oob_new, d$rmse_new)))
plain = do.call(rbind, lapply(data_sets, function(data) c(data, ratio(of(data, "forest", "oob"), of(data, "forest", "rmse_known")), ratio(of(data, "forest", "oob"), of(data, "forest", "rmse_new")),
	ratio(of(data, "forest with clusters", "oob"), of(data, "forest with clusters", "rmse_known")), ratio(of(data, "forest with clusters", "oob"), of(data, "forest with clusters", "rmse_new")))))
estimate = function(x, truth) if (all(is.na(x))) "" else paste0(sprintf("%.2f (%.2f)", mean(x), error_of(x)), if (!is.na(truth)) paste0(" / ", truth))
variances = rows_of(function(d) c(d$data[1], d$method[1], estimate(d$intercept, d$true_intercept[1]), estimate(d$slope, d$true_slope[1]), estimate(d$error, d$true_error[1])))
time = rows_of(function(d) c(d$data[1], d$method[1], sprintf("%.0f (%d to %d)", stats::median(d$iterations), min(d$iterations), max(d$iterations)), sprintf("%.0f", 100 * mean(d$converged)),
	sprintf("%.1f", stats::median(d$seconds / of(d$data[1], against, "seconds"))), if (all(is.na(d$seconds_with_errors))) "" else sprintf("%.1f", stats::median(d$seconds_with_errors / of(d$data[1], against, "seconds"))), sprintf("%.2f", stats::median(d$seconds))))

utils::write.csv(changes, file.path(out, "summary.csv"), row.names = FALSE)
note = "Mean change in %, below 0 is better, with its standard error over the repetitions. Bold: a difference after Holm's correction for all cells of both tables (5%)."
page = c(
	"# Mixed-effects random forests",
	"",
	paste0(length(unique(fits$repetition)), " repetitions with YARF ", paste(unique(fits$version), collapse = ", "), ", ", fits$trees[fits$method == against][1], " trees in each forest, new training and test data each time."),
	"", "## RMSE for new observations of known clusters, against the plain forest", "", note, "", change_table("rmse_known"),
	"", "## RMSE for new clusters, against the plain forest", "", note, "", change_table("rmse_new"),
	"", "## Do the errors that the model reports hold for new data?", "", "How much larger `rmse_oob` is than the RMSE for new data, in %. Below 0 it is too good.", "",
	table_of(c("data", "method", "known clusters", "new clusters"), honest),
	"", "The out-of-bag error of the plain forest and of the forest with `clusters` in the same way:", "",
	table_of(c("data", "forest: known clusters", "forest: new clusters", "with clusters: known", "with clusters: new"), plain),
	"", "## Estimated and true variances", "", "The mean of the estimates (standard error) / the truth. The variance of the errors has the errors of the forest in it.", "",
	table_of(c("data", "method", "intercepts", "slopes", "errors"), variances),
	"", "## Iterations and time", "", "One thread for each fit.", "",
	table_of(c("data", "method", "iterations: median (range)", "converged, %", "time / that of one forest", "the same with num_folds = 5", "seconds"), time)
)
writeLines(page, file.path(out, "summary.md"))
cat(page, sep = "\n")
