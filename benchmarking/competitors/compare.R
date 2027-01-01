# One comparison of a function of YARF with the packages that do the same: runs all fits, each with one thread and in a process of its own.
#
#   COMPETITORS_LIB=library Rscript compare.R --comparison rules --reps 30 --cores 4 --out results [--data "Friedman;red wine"] [--shard 1/4] [--minutes 120] [--packages packages.R]
#
# Writes to the folder --out/<comparison>: fits.csv, a row for each fit with its status; measures.csv; details.csv, if there are any; packages.csv. summarize.R makes the report.
# A competitor that is not installed, fails or takes too long is a result. Only if YARF fails, this ends with an error, after everything was written. After --minutes, no new fit begins. For Linux, as it needs `timeout`.
args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
benchmarking = file.path(here, "..")
packages_file = normalizePath(arg("packages", file.path(here, "packages.R")))
source(packages_file)
source(file.path(here, "common.R")) # before `name`, which it uses too
name = arg("comparison", "")
stopifnot("no such comparison" = name %in% names(packages))
source(file.path(here, "comparisons", paste0(name, ".R")))
reps = arg("reps", "")
reps = if (reps == "") comparison$reps else as.integer(reps)
stopifnot("--reps must be a number above 0" = !is.na(reps) && reps > 0)
cores = as.integer(arg("cores", 3))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) # of the repetitions
stopifnot("--shard must be like 1/4" = length(shard) == 2 && !anyNA(shard) && shard[1] >= 1 && shard[1] <= shard[2])
minutes = as.numeric(arg("minutes", Inf))
out = file.path(arg("out", "results"), name)
dir.create(out, showWarnings = FALSE, recursive = TRUE)
chosen = arg("data", NA)
chosen = if (is.na(chosen)) names(comparison$data) else strsplit(chosen, ";", fixed = TRUE)[[1]]
stopifnot("no such data" = chosen %in% names(comparison$data))

# --- what is there ---
used = unique(vapply(comparison$methods, `[[`, "", "package"))
versions = data.frame(comparison = name, package = used, version = vapply(used, function(package) if (package == "YARF") as.character(utils::packageVersion("YARF")) else version_of(name, package, here), ""),
	source = vapply(used, function(package){
		entry = packages[[name]][[package]]
		if (package == "YARF") "measured" else paste(c(c(cran = "CRAN", archive = "archive of CRAN", url = "commit", pypi = "PyPI")[[entry$from]], entry$commit), collapse = " ")
	}, ""), licence = vapply(used, function(package) if (package == "YARF") "MIT" else packages[[name]][[package]]$licence, ""), r = as.character(getRversion()))
utils::write.csv(versions, file.path(out, "packages.csv"), row.names = FALSE)
print(versions[, 1 : 4], row.names = FALSE)

# --- the fits ---
jobs = expand.grid(method = names(comparison$methods), data = chosen, repetition = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), stringsAsFactors = FALSE) # whole repetitions first, so that all data sets have the same number if the time is over
if (nrow(jobs) == 0){ # fewer repetitions than shards
	cat("no repetitions for this shard\n")
	quit(status = 0)
}
applies = mapply(function(method, data) is.null(comparison$methods[[method]]$only) || data %in% comparison$methods[[method]]$only, jobs$method, jobs$data)
jobs = jobs[applies, ]
package_of = vapply(comparison$methods[jobs$method], `[[`, "", "package")
there = !is.na(versions$version[match(package_of, versions$package)])
folder = tempfile("fits")
dir.create(folder)
Sys.setenv(OMP_NUM_THREADS = 1, OPENBLAS_NUM_THREADS = 1, MKL_NUM_THREADS = 1, RAYON_NUM_THREADS = 1)
libraries = paste(c(normalizePath(library_of(name), mustWork = FALSE), .libPaths()), collapse = .Platform$path.sep)
begin = Sys.time()
fit = function(i){
	job = jobs[i, ]
	if (!there[i]) return(list(status = "not available", message = ""))
	if (as.numeric(difftime(Sys.time(), begin, units = "mins")) > minutes) return(list(status = "no time left", message = ""))
	file = file.path(folder, paste0(i, ".rds"))
	log = file.path(folder, paste0(i, ".log"))
	# YARF is loaded from the usual libraries, and a competitor from its own first
	started = Sys.time()
	status = suppressWarnings(system2("timeout", c("-k", "10", comparison$limit, file.path(R.home("bin"), "Rscript"), shQuote(file.path(here, "fit.R")), name, shQuote(job$data), job$repetition, shQuote(job$method), shQuote(file)),
		stdout = log, stderr = log, env = if (package_of[i] != "YARF") paste0("R_LIBS=", shQuote(libraries))))
	if (file.exists(file)) return(readRDS(file))
	if (status %in% c(124, 137) && difftime(Sys.time(), started, units = "secs") >= comparison$limit) return(list(status = "too slow", message = paste0("no result after ", comparison$limit, " seconds of time that passed")))
	list(status = "failed", message = paste0("the process ended with the code ", status, ": ", paste(utils::tail(readLines(log, warn = FALSE), 3), collapse = " ")))
}
results = parallel::mclapply(seq_len(nrow(jobs)), fit, mc.cores = cores, mc.preschedule = FALSE)
broken = !vapply(results, is.list, logical(1))
results[broken] = lapply(results[broken], function(r) list(status = "failed", message = paste(as.character(r), collapse = " ")))

or_na = function(x) if (is.null(x)) NA_real_ else x
jobs = data.frame(comparison = name, jobs, package = package_of, status = vapply(results, `[[`, "", "status"), seconds = vapply(results, function(r) or_na(r$seconds), 0), elapsed = vapply(results, function(r) or_na(r$elapsed), 0),
	message = substr(gsub("[\r\n|]+", " ", vapply(results, `[[`, "", "message")), 1, 300), row.names = NULL)
utils::write.csv(jobs, file.path(out, "fits.csv"), row.names = FALSE)
long = function(part) do.call(rbind, lapply(seq_along(results), function(i){
	found = part(results[[i]])
	if (!is.null(found)) data.frame(jobs[i, c("comparison", "data", "repetition", "method")], found, row.names = NULL)
}))
measures = long(function(r) if (r$status == "ok") data.frame(measure = names(r$measures), value = unname(r$measures)))
if (!is.null(measures)) utils::write.csv(measures, file.path(out, "measures.csv"), row.names = FALSE)
details = long(function(r) r$details)
if (!is.null(details)) utils::write.csv(details, file.path(out, "details.csv"), row.names = FALSE)
print(stats::xtabs(~ method + status, jobs))
cat(sprintf("%.1f minutes, %.1f minutes of processor time in the fits\n", as.numeric(difftime(Sys.time(), begin, units = "mins")), sum(jobs$seconds, na.rm = TRUE) / 60))
bad = jobs$package == "YARF" & jobs$status %in% c("failed", "too slow")
if (any(bad)) stop(sum(bad), " fits of YARF failed, first ", jobs$method[bad][1], ", ", jobs$data[bad][1], ", repetition ", jobs$repetition[bad][1], ": ", jobs$message[bad][1])
