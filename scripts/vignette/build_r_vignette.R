#!/usr/bin/env Rscript
# Runs the code of one of R's vignettes (R/vignettes/NAME.Rmd.orig, which vignette_source.py makes from its master) and writes
#   R/vignettes/NAME.Rmd and figures/   the vignette with its outputs, so that building and checking the package needs neither a compiler nor time
#   bindings/vignette/r_outputs.txt     what each block printed: the numbers that the vignettes of other languages must give. For another vignette
#                                       than YARF, r_outputs_NAME.txt
#   bindings/vignette/data/             the data, for the languages that cannot draw R's random numbers
#
#   Rscript scripts/vignette/build_r_vignette.R [--vignette=NAME] [part...]     NAME is YARF (the default) or custom-functions
#
# It uses the YARF that library(YARF) finds: install the working tree first. The parts (<!-- part NAME -->) are run at the same time, each in a session
# of its own, after the code of the part `homes` (`setup` in custom-functions), which they all use, and `together`, a table of the results, at the end, 3 at once with 4 threads each (YARF_VIGNETTE_JOBS changes the 3). With names of parts, only these are run again, and the results of the
# others are taken from the last time, which are in YARF_VIGNETTE_WORK (default: a directory in TMPDIR), with the compiled custom functions.
args = commandArgs(trailingOnly = TRUE)
vignette_name = c(sub("^--vignette=", "", grep("^--vignette=", args, value = TRUE)), "YARF")[1]
stopifnot(vignette_name %in% c("YARF", "custom-functions"))
is_main = vignette_name == "YARF"
shared = if (is_main) "homes" else "setup"
args = grep("^--vignette=", args, value = TRUE, invert = TRUE)
self = normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1]))
root = normalizePath(file.path(dirname(self), "..", ".."))
work = Sys.getenv("YARF_VIGNETTE_WORK", file.path(Sys.getenv("TMPDIR", "/tmp"), "yarf-vignette"))
compiled = file.path(work, "compiled")
if (!is_main) work = file.path(work, vignette_name)

# one part: work/NAME.Rmd to work/NAME.md, work/figures and work/data
run_part = function(name){
	options(YARF.cache.dir = compiled, width = 85, digits = 5)
	set.seed(1)
	directory = tempfile("part")
	dir.create(directory)
	file.copy(list.files(file.path(root, "bindings", "vignette", "custom"), "\\.(cpp|js)$", full.names = TRUE), directory)
	knitr::opts_knit$set(root.dir = directory, base.dir = paste0(work, "/"), progress = FALSE)
	knitr::opts_chunk$set(comment = "#>", collapse = TRUE, message = FALSE, warning = FALSE, error = FALSE, fig.path = "figures/", dpi = 96, dev = "png")
	knitr::render_markdown()
	knitr::knit_hooks$set(plot = function(x, options) sprintf("\n![%s](%s)\n", options$fig.alt, x))
	suppressMessages(library(YARF))
	utils::capture.output(set_YARF_num_cores(4)) # each part starts with it, but only the first shows it
	env = new.env(parent = globalenv())
	env$export_data = function(...){ # one table with all of them, named after the first
		data_name = as.character(substitute(list(...)))[-1]
		values = list(...)
		is_table = sapply(values, is.data.frame)
		table = do.call(data.frame, c(values[is_table], stats::setNames(values[!is_table], data_name[!is_table])))
		table[] = lapply(table, function(v) if (is.double(v)) vapply(v, function(x){
			if (is.na(x)) return(NA_character_)
			for (digits in 15 : 17) if (as.numeric(text <- format(x, digits = digits)) == x) break # the shortest that is exact
			text
		}, "") else v)
		utils::write.csv(table, file.path(work, "data", paste0(data_name[1], ".csv")), row.names = FALSE, na = "", quote = which(sapply(table, is.factor)))
	}
	if (!name %in% c("introduction", shared)){ #what all sections use: the chunk of the same name of the part `shared`
		code = readLines(file.path(work, paste0(shared, ".Rmd")), encoding = "UTF-8")
		begin = which(code == paste0("```{r ", shared, "}"))
		end = begin + which(code[-seq_len(begin)] == "```")[1]
		eval(parse(text = code[(begin + 1) : (end - 1)], encoding = "UTF-8"), env)
	}
	env$data = function(..., envir = env) utils::data(..., envir = envir)
	if (name == "together") env$scoreboard = do.call(rbind, lapply(readLines(file.path(work, "parts")), function(part){ #what the others have found, in their order
		file = file.path(work, paste0(part, ".rds"))
		if (file.exists(file)) readRDS(file)
	}))
	knitr::knit(file.path(work, paste0(name, ".Rmd")), file.path(work, paste0(name, ".md")), envir = env, quiet = TRUE, encoding = "UTF-8")
	if (name != "together" && !is.null(env$scoreboard)) saveRDS(env$scoreboard, file.path(work, paste0(name, ".rds")))
	file.create(file.path(work, paste0(name, ".ok")))
	drawn = file.path(directory, list.files(directory, "_1\\.png$"))
	file.copy(drawn, file.path(work, "figures", sub("_1\\.png$", ".png", basename(drawn))), overwrite = TRUE)
}
if (identical(args[1], "--run")){
	run_part(args[2])
	quit(status = 0)
}

for (directory in c(file.path(work, c("figures", "data")), compiled)) dir.create(directory, recursive = TRUE, showWarnings = FALSE)
lines = readLines(file.path(root, "R", "vignettes", paste0(vignette_name, ".Rmd.orig")), encoding = "UTF-8")
starts = grep("^<!-- part \\w+ -->$", lines)
part = findInterval(seq_along(lines), starts)
names_of_parts = c("introduction", sub("^<!-- part (\\w+) -->$", "\\1", lines[starts]))
unknown = setdiff(args, names_of_parts)
if (length(unknown)) stop("no such part: ", paste(unknown, collapse = " "), ". The parts are ", paste(names_of_parts, collapse = " "))
to_run = names_of_parts[!file.exists(file.path(work, paste0(names_of_parts, ".ok"))) | names_of_parts %in% args | length(args) == 0]
for (k in seq_along(names_of_parts)){
	file = file.path(work, paste0(names_of_parts[k], ".Rmd"))
	text = lines[part == k - 1]
	if (names_of_parts[k] == shared && !identical(text, if (file.exists(file)) readLines(file, encoding = "UTF-8"))) to_run = names_of_parts
	if (!names_of_parts[k] %in% to_run && !identical(text, if (file.exists(file)) readLines(file, encoding = "UTF-8"))) to_run = c(to_run, names_of_parts[k])
	writeLines(text, file, useBytes = TRUE)
}
if ("together" %in% names_of_parts && length(to_run)) to_run = union(to_run, "together")
writeLines(names_of_parts, file.path(work, "parts"))
unlink(file.path(work, outer(to_run, c(".ok", ".rds"), paste0)))
to_run = to_run[order(to_run != "bakeoff")] # the longest first
run = function(names) parallel::mclapply(names, function(name) system.time(
	system2(file.path(R.home("bin"), "Rscript"), c(shQuote(self), paste0("--vignette=", vignette_name), "--run", name), stdout = file.path(work, paste0(name, ".log")), stderr = file.path(work, paste0(name, ".log")))
)[["elapsed"]], mc.cores = as.integer(Sys.getenv("YARF_VIGNETTE_JOBS", "3")), mc.preschedule = FALSE)
last = to_run == "together" # it needs the results of the others
to_run = c(to_run[!last], to_run[last])
seconds = c(run(setdiff(to_run, "together")), run(intersect(to_run, "together")))
cat(sprintf("%-15s %4.0f s\n", to_run, unlist(seconds)), sep = "")
failed = to_run[!file.exists(file.path(work, paste0(to_run, ".ok")))]
for (name in failed) cat("---", name, "\n", paste(utils::tail(readLines(file.path(work, paste0(name, ".log"))), 25), collapse = "\n"), "\n", sep = "")
if (length(failed)) stop("failed: ", paste(failed, collapse = " "))

built = unlist(lapply(names_of_parts, function(name) c(readLines(file.path(work, paste0(name, ".md")), encoding = "UTF-8"), "")))
built = built[!grepl("^<!-- part \\w+ -->$", built)]
built = built[!(built == "" & c(FALSE, utils::head(built, -1) == ""))] # one blank line is enough
built = sub(paste0("(", work, "/+)?figures/"), "figures/", built)
built = sub("^```\\s*\\{?\\.?r\\}?$", "```r", built)
vignettes = file.path(root, "R", "vignettes")
writeLines(built, file.path(vignettes, paste0(vignette_name, ".Rmd")), useBytes = TRUE)
figures_in = function(text) unique(unlist(regmatches(text, gregexpr("figures/[A-Za-z0-9_.-]+\\.png", text))))
used = figures_in(built)
dir.create(file.path(vignettes, "figures"), showWarnings = FALSE)
in_any = figures_in(unlist(lapply(list.files(vignettes, "\\.Rmd$", full.names = TRUE), readLines, encoding = "UTF-8")))
unlink(file.path(vignettes, setdiff(file.path("figures", list.files(file.path(vignettes, "figures"))), in_any))) #those of examples that are gone
stopifnot(file.copy(file.path(work, used), file.path(vignettes, "figures"), overwrite = TRUE))
data_directory = file.path(root, "bindings", "vignette", "data")
if (is_main){
	dir.create(data_directory, showWarnings = FALSE)
	unlink(list.files(data_directory, "\\.csv$", full.names = TRUE)) #those of examples that are gone
	stopifnot(file.copy(list.files(file.path(work, "data"), full.names = TRUE), data_directory, overwrite = TRUE))
}

# the code and its outputs, and the tables, without the prose
fence = cumsum(grepl("^```", built))
keep = fence %% 2 == 1 & !grepl("^```", built)
kind = character(length(built))
opening = which(grepl("^```", built) & fence %% 2 == 1)
kind[keep] = built[opening][(fence[keep] + 1) / 2]
printed = kind %in% c("```r", "```")
heading = grepl("^#+ ", built) & !keep
table_row = grepl("^(\\||Table: )", built) & fence %% 2 == 0
writeLines(built[(keep & printed) | heading | table_row], file.path(root, "bindings", "vignette", if (is_main) "r_outputs.txt" else paste0("r_outputs_", vignette_name, ".txt")), useBytes = TRUE)
cat("wrote R/vignettes/", vignette_name, ".Rmd, ", sep = "")
cat(length(used), "figures and", length(list.files(data_directory, "\\.csv$")), "data sets\n")
