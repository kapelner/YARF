#!/usr/bin/env Rscript
# Runs the code of R's vignette (R/vignettes/YARF.Rmd.orig, which vignette_source.py makes from the master) and writes
#   R/vignettes/YARF.Rmd and figures/   the vignette with its outputs, so that building and checking the package needs neither a compiler nor time
#   bindings/vignette/r_outputs.txt     what each block printed: the numbers that the vignettes of other languages must give
#   bindings/vignette/data/             the data, for the languages that cannot draw R's random numbers
#
#   Rscript scripts/vignette/build_r_vignette.R [part...]
#
# It uses the YARF that library(YARF) finds: install the working tree first. The parts (<!-- part NAME -->) are run at the same time, each in a session
# of its own, after the code of the part `homes`, whose data they all use, 3 at once with 4 threads each (YARF_VIGNETTE_JOBS changes the 3). With names of parts, only these are run again, and the results of the
# others are taken from the last time, which are in YARF_VIGNETTE_WORK (default: a directory in TMPDIR), with the compiled custom functions.
args = commandArgs(trailingOnly = TRUE)
self = normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1]))
root = normalizePath(file.path(dirname(self), "..", ".."))
work = Sys.getenv("YARF_VIGNETTE_WORK", file.path(Sys.getenv("TMPDIR", "/tmp"), "yarf-vignette"))

# one part: work/NAME.Rmd to work/NAME.md, work/figures and work/data
run_part = function(name){
	options(YARF.cache.dir = file.path(work, "compiled"), width = 85, digits = 5)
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
	if (!name %in% c("introduction", "homes")){ #the data set that all sections use: the chunk of the part `homes`
		code = readLines(file.path(work, "homes.Rmd"), encoding = "UTF-8")
		begin = which(code == "```{r homes}")
		end = begin + which(code[-seq_len(begin)] == "```")[1]
		eval(parse(text = code[(begin + 1) : (end - 1)], encoding = "UTF-8"), env)
	}
	env$data = function(..., envir = env) utils::data(..., envir = envir)
	knitr::knit(file.path(work, paste0(name, ".Rmd")), file.path(work, paste0(name, ".md")), envir = env, quiet = TRUE, encoding = "UTF-8")
	file.create(file.path(work, paste0(name, ".ok")))
	drawn = file.path(directory, list.files(directory, "_1\\.png$"))
	file.copy(drawn, file.path(work, "figures", sub("_1\\.png$", ".png", basename(drawn))), overwrite = TRUE)
}
if (identical(args[1], "--run")){
	run_part(args[2])
	quit(status = 0)
}

for (directory in c("figures", "data", "compiled")) dir.create(file.path(work, directory), recursive = TRUE, showWarnings = FALSE)
lines = readLines(file.path(root, "R", "vignettes", "YARF.Rmd.orig"), encoding = "UTF-8")
starts = grep("^<!-- part \\w+ -->$", lines)
part = findInterval(seq_along(lines), starts)
names_of_parts = c("introduction", sub("^<!-- part (\\w+) -->$", "\\1", lines[starts]))
unknown = setdiff(args, names_of_parts)
if (length(unknown)) stop("no such part: ", paste(unknown, collapse = " "), ". The parts are ", paste(names_of_parts, collapse = " "))
to_run = names_of_parts[!file.exists(file.path(work, paste0(names_of_parts, ".ok"))) | names_of_parts %in% args | length(args) == 0]
for (k in seq_along(names_of_parts)){
	file = file.path(work, paste0(names_of_parts[k], ".Rmd"))
	text = lines[part == k - 1]
	if (names_of_parts[k] == "homes" && !identical(text, if (file.exists(file)) readLines(file, encoding = "UTF-8"))) to_run = names_of_parts #the data of all
	if (!names_of_parts[k] %in% to_run && !identical(text, if (file.exists(file)) readLines(file, encoding = "UTF-8"))) to_run = c(to_run, names_of_parts[k])
	writeLines(text, file, useBytes = TRUE)
}
unlink(file.path(work, paste0(to_run, ".ok")))
to_run = to_run[order(to_run != "bakeoff")] # the longest first
seconds = parallel::mclapply(to_run, function(name) system.time(
	system2(file.path(R.home("bin"), "Rscript"), c(shQuote(self), "--run", name), stdout = file.path(work, paste0(name, ".log")), stderr = file.path(work, paste0(name, ".log")))
)[["elapsed"]], mc.cores = as.integer(Sys.getenv("YARF_VIGNETTE_JOBS", "3")), mc.preschedule = FALSE)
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
writeLines(built, file.path(vignettes, "YARF.Rmd"), useBytes = TRUE)
used = unique(unlist(regmatches(built, gregexpr("figures/[A-Za-z0-9_.-]+\\.png", built))))
unlink(file.path(vignettes, "figures"), recursive = TRUE)
dir.create(file.path(vignettes, "figures"))
stopifnot(file.copy(file.path(work, used), file.path(vignettes, "figures")))
data_directory = file.path(root, "bindings", "vignette", "data")
dir.create(data_directory, showWarnings = FALSE)
unlink(list.files(data_directory, "\\.csv$", full.names = TRUE)) #those of examples that are gone
stopifnot(file.copy(list.files(file.path(work, "data"), full.names = TRUE), data_directory, overwrite = TRUE))

# the code and its outputs, and the tables, without the prose
fence = cumsum(grepl("^```", built))
keep = fence %% 2 == 1 & !grepl("^```", built)
kind = character(length(built))
opening = which(grepl("^```", built) & fence %% 2 == 1)
kind[keep] = built[opening][(fence[keep] + 1) / 2]
printed = kind %in% c("```r", "```")
heading = grepl("^#+ ", built) & !keep
table_row = grepl("^(\\||Table: )", built) & fence %% 2 == 0
writeLines(built[(keep & printed) | heading | table_row], file.path(root, "bindings", "vignette", "r_outputs.txt"), useBytes = TRUE)
cat("wrote R/vignettes/YARF.Rmd,", length(used), "figures and", length(list.files(data_directory, "\\.csv$")), "data sets\n")
