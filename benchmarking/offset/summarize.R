# The report of compare.R: is a forest better with a ridge regression before it, inside and outside of the training data, and are its out-of-bag errors those for new data?
#
#   Rscript summarize.R --out report offset-1.csv offset-2.csv ...
#
# Writes summary.md and summary.csv to the folder --out. That the method does worse is a result, not an error.
args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
if (!is.na(at)) args = args[-c(at, at + 1)]
stopifnot(length(args) > 0)
fits = unique(do.call(rbind, lapply(args, utils::read.csv)))
dir.create(out, showWarnings = FALSE, recursive = TRUE)

error_of = function(x) stats::sd(x) / sqrt(length(x))
p_value = function(x) if (length(x) < 2) NA else if (stats::sd(x) == 0) as.numeric(all(x == 0)) else stats::t.test(x)$p.value
table_of = function(header, rows) c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
data_sets = unique(fits$data)
of = function(name, where, method, column = "rmse"){
	d = fits[fits$data == name & fits$where == where & fits$method == method, ]
	d[[column]][order(d$repetition)]
}
methods = unique(fits$method)

# --- errors for new data ---
errors = function(where, names) t(vapply(names, function(name) c(name, vapply(methods, function(method) sprintf("%.3f", mean(of(name, where, method))), "")), character(length(methods) + 1)))
with_outside = data_sets[data_sets %in% fits$data[fits$where == "outside"]]

# --- changes against the forests, paired ---
changes = do.call(rbind, lapply(c("inside", "outside"), function(where) do.call(rbind, lapply(if (where == "inside") data_sets else with_outside, function(name)
	do.call(rbind, lapply(c("forest_same_trees", "forest_same_time", "ridge"), function(other){
		ratio = log(of(name, where, "offset") / of(name, where, other))
		data.frame(data = name, where = where, other = other, change = 100 * (exp(mean(ratio)) - 1), error = 100 * exp(mean(ratio)) * error_of(ratio), p = p_value(ratio))
	}))))))
changes$p = stats::p.adjust(changes$p, "holm")
changes$cell = sprintf("%s%+.1f (%.1f)%s", ifelse(!is.na(changes$p) & changes$p < 0.05, "**", ""), changes$change, changes$error, ifelse(!is.na(changes$p) & changes$p < 0.05, "**", ""))
change_rows = function(where){
	d = changes[changes$where == where, ]
	t(vapply(unique(d$data), function(name) c(name, d$cell[d$data == name]), character(4)))
}

# --- is the out-of-bag error that for new data, and do the intervals hold? ---
ratio = function(name, method, column = "rmse_oob"){
	ratios = log(of(name, "inside", method, column) / of(name, "inside", method))
	sprintf("%+.1f (%.1f)", 100 * (exp(mean(ratios)) - 1), 100 * exp(mean(ratios)) * error_of(ratios))
}
coverage = function(name, where, method) if (where == "outside" && !(name %in% with_outside)) "" else {
	x = 100 * of(name, where, method, "coverage")
	sprintf("%.1f (%.1f)", mean(x), error_of(x))
}
oob_rows = t(vapply(data_sets, function(name) c(name, stats::median(of(name, "inside", "offset", "n")), ratio(name, "offset"), ratio(name, "offset", "rmse_oob_corrected"), ratio(name, "offset_regression"), ratio(name, "forest"), ratio(name, "ridge"),
	coverage(name, "inside", "offset"), coverage(name, "inside", "forest"), coverage(name, "outside", "offset"), coverage(name, "outside", "forest")), character(11)))
settings = t(vapply(data_sets, function(name) c(name, format(stats::quantile(of(name, "inside", "offset", "penalty"), c(0.25, 0.5, 0.75), type = 1), digits = 2, drop0trailing = TRUE, trim = TRUE),
	sprintf("%.0f%%", 100 * mean(is.infinite(of(name, "inside", "offset", "penalty")))), round(stats::median(of(name, "inside", "forest_same_time", "num_trees"))),
	sprintf("%.1f", c(mean(of(name, "inside", "forest", "seconds")), mean(of(name, "inside", "offset", "seconds"))))), character(8)))
noise = fits[fits$data == "few rows, noise" & fits$where == "inside" & fits$method %in% c("offset", "offset_regression", "forest"), ]

summary = do.call(rbind, lapply(split(fits, paste(fits$data, fits$where, fits$method)), function(d) data.frame(d[1, c("data", "where", "method")], repetitions = nrow(d), rmse = mean(d$rmse), rmse_se = error_of(d$rmse),
	rmse_oob = mean(d$rmse_oob), coverage = mean(d$coverage), width = mean(d$width), seconds = mean(d$seconds))))
utils::write.csv(summary, file.path(out, "summary.csv"), row.names = FALSE)

page = c(
	"# A ridge regression first, and a forest for its residuals",
	"",
	paste0(length(unique(fits$repetition)), " repetitions with YARF ", paste(unique(fits$version), collapse = ", "), ", each with new training and test data. In brackets: standard errors over the repetitions."),
	"", "## Mean RMSE for new data like the training data", "", table_of(c("data", methods), errors("inside", data_sets)),
	"", "## Mean RMSE outside of the training data", "", table_of(c("data", methods), errors("outside", with_outside)),
	"", "## YARF_offset() against the others", "",
	"Change of the RMSE in %, a geometric mean over the repetitions; below 0 is better. Bold: a difference after Holm's correction for all in both tables (5%).", "",
	"Inside:", "", table_of(c("data", "against the forest with as many trees", "against the forest that takes as long", "against the ridge regression alone"), change_rows("inside")),
	"", "Outside:", "", table_of(c("data", "against the forest with as many trees", "against the forest that takes as long", "against the ridge regression alone"), change_rows("outside")),
	"", "## Out-of-bag errors and intervals of level 0.9", "",
	"By how many % the out-of-bag RMSE is above that for new data (inside), and the share of new responses in the intervals from out-of-bag errors, in %.", "",
	table_of(c("data", "n", "offset", "offset, corrected for the choice", "offset_regression", "forest", "ridge", "intervals of offset, inside", "of forest, inside", "of offset, outside", "of forest, outside"), oob_rows),
	"", if (nrow(noise) > 0) c("For the responses that are pure noise, the mean out-of-bag R^2 is:", "",
		vapply(unique(noise$method), function(method){
			d = noise[noise$method == method, ]
			r = 1 - d$rmse_oob^2 / (d$sd_train^2 * (d$n - 1) / d$n)
			sprintf("- %s: %.3f (%.3f)", method, mean(r), error_of(r))
		}, "")),
	"", "## Penalties and time", "",
	"The quartiles of the penalty that `offset` chose, and how often it was infinite, so that there is no linear part. Seconds of one processor.", "",
	table_of(c("data", "25%", "50%", "75%", "infinite", "trees of the forest that takes as long", "seconds of 500 trees", "seconds of offset"), settings)
)
writeLines(page, file.path(out, "summary.md"))
cat(page, sep = "\n")
