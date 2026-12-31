# The report of compare.R: does a one-step boosted forest have smaller errors than a forest, what happens to bias and variance, and is the error that it reports the true one?
#
#   Rscript summarize.R --out report fits-1.csv fits-2.csv ...
#
# It reads fits-1-points.csv and so on too, and writes summary.md and the tables as csv files to the folder --out. That boosting does not help is a result, not an error.
args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
if (!is.na(at)) args = args[-c(at, at + 1)]
files = args[!endsWith(args, "-points.csv")]
stopifnot(length(files) > 0)
fits = unique(do.call(rbind, lapply(files, utils::read.csv)))
points = do.call(rbind, lapply(Filter(file.exists, sub("\\.csv$", "-points.csv", files)), utils::read.csv))
dir.create(out, showWarnings = FALSE, recursive = TRUE)

error_of = function(x) stats::sd(x) / sqrt(length(x))
with_error = function(x, digits = 1) sprintf(paste0("%+.", digits, "f (%.", digits, "f)"), mean(x), error_of(x))
table_of = function(header, rows) c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
data_sets = unique(fits$data)
of = function(name, method, what) {d = fits[fits$data == name & fits$method == method, ]; d[[what]][order(d$repetition)]}

# --- the errors, on the same data ---
against = list(c("boosted", "forest"), c("boosted", "forest, 2 x trees"), c("boosted", "forest, 12 x trees"), c("boosted, samples of 20%", "forest, samples of 20%"), c("boosted, samples of 20%", "forest, 2 x trees"))
changes = do.call(rbind, lapply(against, function(pair) do.call(rbind, lapply(data_sets, function(name){
	if (length(of(name, pair[2], "rmse")) == 0) return(NULL)
	change = 100 * log(of(name, pair[1], "rmse") / of(name, pair[2], "rmse"))
	data.frame(data = name, method = pair[1], against = pair[2], change = mean(change), se = error_of(change), p = stats::t.test(change)$p.value)
}))))
changes$p = stats::p.adjust(changes$p, "holm") # many are looked at
changes$verdict = ifelse(changes$p >= 0.05, "", ifelse(changes$change < 0, " better", " **worse**"))
utils::write.csv(changes, file.path(out, "changes.csv"), row.names = FALSE)
cells = function(pair) vapply(data_sets, function(name) {d = changes[changes$data == name & changes$method == pair[1] & changes$against == pair[2], ]; if (nrow(d) == 0) "" else sprintf("%+.1f (%.1f)%s", d$change, d$se, d$verdict)}, "")
rmse_table = cbind(data_sets, vapply(data_sets, function(name) signif(mean(of(name, "forest", "rmse")), 3), 0), vapply(against, cells, character(length(data_sets))))

# --- bias and variance at the fixed points, for each unit of the noise. The mean over R repetitions has the variance V / R, which is taken from its squared distance to the truth ---
parts = if (!is.null(points)) do.call(rbind, lapply(split(points, list(factor(points$method, unique(points$method)), factor(points$data, unique(points$data)))), function(d){
	at_point = split(d$y_hat, d$point)
	truth = tapply(d$truth, d$point, `[`, 1)[names(at_point)]
	variance = vapply(at_point, stats::var, 0)
	squared_bias = (vapply(at_point, mean, 0) - truth)^2 - variance / lengths(at_point)
	data.frame(data = d$data[1], method = d$method[1], squared_bias = mean(squared_bias), variance = mean(variance), mse = mean((d$y_hat - d$truth)^2))
}))
if (!is.null(parts)) utils::write.csv(parts, file.path(out, "bias_and_variance.csv"), row.names = FALSE)

# --- the error that the model reports, against that for new data ---
reported = do.call(rbind, lapply(c("boosted", "boosted, samples of 20%"), function(method) do.call(rbind, lapply(data_sets, function(name){
	true = of(name, method, "rmse")
	# the test data are few in the real data sets, so single ratios say little
	ratio = function(what) with_error(100 * log(of(name, method, what) / true))
	c(name, method, ratio("reported"), ratio("sum_of_oob"), with_error(100 * log(of(name, sub("boosted", "forest", method), "reported") / of(name, sub("boosted", "forest", method), "rmse"))),
		sprintf("%.1f (%.1f)", 100 * mean(of(name, method, "coverage")), 100 * error_of(of(name, method, "coverage"))),
		sprintf("%.0f", 100 * mean((of(name, method, "reported") < of(name, method, "reported_first")) == (true < of(name, sub("boosted", "forest", method), "rmse")))))
}))))
seconds = function(method, what = "seconds") mean(vapply(unique(fits$data[fits$method == method]), function(name) mean(of(name, method, what)) / mean(of(name, "forest, 2 x trees", "seconds")), 0))

page = c(
	"# Is a one-step boosted forest better than a forest?", "",
	paste0(length(unique(fits$repetition)), " repetitions with YARF ", paste(unique(fits$version), collapse = ", "), ", each with new training data. In brackets: standard errors over the repetitions."),
	"", "## Errors for new data", "",
	"Change of the RMSE in %; below 0, boosting is better. For the simulations, the RMSE has the noise of new responses in it. `better` and `worse` are for p < 0.05 after Holm's correction for all cells.", "",
	table_of(c("data", "RMSE of the forest", vapply(against, paste, "", collapse = " against ")), rmse_table),
	if (!is.null(parts)) c("", "## Bias and variance", "", "Means over the fixed points, without the noise. The sum of the squared bias and the variance is the mean squared error for the true mean.", "",
		table_of(c("data", "method", "squared bias", "variance", "sum"), cbind(parts$data, parts$method, signif(parts$squared_bias, 3), signif(parts$variance, 3), signif(parts$squared_bias + parts$variance, 3)))),
	"", "## Is the reported error the true one?", "",
	"How much larger, in %, is the reported RMSE than that for new data? `rmse_oob` is from fits without a part of the data, `sum` from the out-of-bag predictions of the two forests, simply added. `forest`: the same for the out-of-bag error of the first forest alone. Then the share of new",
	"responses in the intervals of level 90%, and in how many % of the repetitions `rmse_oob` and `rmse_oob_first` tell rightly whether boosting has the smaller error.", "",
	table_of(c("data", "method", "rmse_oob", "sum", "forest", "coverage, %", "right choice, %"), reported),
	"", "## Time", "",
	sprintf("Against a forest with twice the trees: boosting without errors %.1f times as long, with errors %.1f times, and the forest with 12 times the trees %.1f times. One thread for each.",
		seconds("boosted"), seconds("boosted", "seconds_with_errors"), seconds("forest, 12 x trees"))
)
writeLines(page, file.path(out, "summary.md"))
cat(page, sep = "\n")
