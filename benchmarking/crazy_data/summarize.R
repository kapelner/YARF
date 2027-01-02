# The report about the results of run.R: Rscript benchmarking/crazy_data/summarize.R --out report.md results.csv ...
# It ends with an error if anything failed. The same failure in several cases is one line, with the command for one of them.
args = commandArgs(TRUE)
out = args[2]
stopifnot(args[1] == "--out", length(args) > 2)
results = do.call(rbind, lapply(args[-(1 : 2)], utils::read.csv, colClasses = c(seconds = "numeric"), na.strings = character(), encoding = "UTF-8"))
failures = c("crash", "sanitizer", "timeout", "internal_error", "broken", "internal_warning", "harness_error")

cell = function(x) gsub("|", "\\|", gsub("[\r\n`]", " ", x), fixed = TRUE)
markdown = function(table) c(paste0("| ", paste(names(table), collapse = " | "), " |"), paste0("|", strrep("---|", ncol(table))), do.call(paste, c("|", lapply(table, cell), sep = " | ")), "")
#messages that differ only in numbers are the same
grouped = function(rows){
	rows$text = gsub("[-+]?[0-9.]+(e[-+]?[0-9]+)?", "#", rows$message)
	groups = split(rows, paste(rows$status, rows$call, rows$text, sep = "\r"))
	table = do.call(rbind, lapply(groups, function(g){
		shortest = g[order(nchar(g$settings), nchar(g$data))[1], ]
		data.frame(status = g$status[1], call = g$call[1], cases = length(unique(g$case)), systems = paste(sort(unique(g$system)), collapse = ", "), message = shortest$message, `simplest case` = shortest$case, data = shortest$data, settings = shortest$settings, check.names = FALSE)
	}))
	table[order(match(table$status, failures), -table$cases), ]
}
bad = results[results$status %in% failures, ]
text = c("# YARF on crazy data", "", paste0(length(unique(results$case)), " cases, ", nrow(results), " calls, ", length(unique(bad$case)), " cases with failures, on ", paste(sort(unique(results$system)), collapse = ", ")), "",
	markdown(as.data.frame(table(status = results$status), responseName = "calls")))
if (nrow(bad) > 0) text = c(text, "## Failures", "", "To see one again: `Rscript benchmarking/crazy_data/run.R --case \"<simplest case>\"`", "", markdown(grouped(bad)))
refused = results[results$status == "refused", ]
if (nrow(refused) > 0) text = c(text, "## Refused, with a message", "", "No failures, but is each message right for its data?", "", markdown(grouped(refused)[c("call", "cases", "systems", "message", "simplest case", "data", "settings")]))
slow = results[order(-results$seconds), c("case", "call", "seconds", "system", "data")]
text = c(text, "## Slowest calls", "", markdown(utils::head(slow, 10)))
writeLines(text, out, useBytes = TRUE)
if (nrow(bad) > 0){
	cat("There are", nrow(grouped(bad)), "different failures.\n")
	quit(status = 1)
}
