# Installs the packages that YARF is compared with, those of one comparison or of several, each into a library of its own. It never fails: what cannot be installed is "not available" in the report.
#
#   COMPETITORS_LIB=library Rscript install.R --comparison "rules;sobol" [--packages packages.R]
#
# A Python package goes to the Python of COMPETITORS_PYTHON.
args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
source(arg("packages", file.path(here, "packages.R")))
chosen = strsplit(arg("comparison", paste(names(packages), collapse = ";")), ";", fixed = TRUE)[[1]]
stopifnot(chosen %in% names(packages))
options(timeout = 600)
if (identical(getOption("repos")[["CRAN"]], "@CRAN@")) options(repos = c(CRAN = "https://cloud.r-project.org"))

run = function(command, arguments){
	status = system2(command, arguments)
	if (status != 0) stop(command, " ended with the code ", status)
}
archive_of = function(package, version) paste0("https://cran.r-project.org/src/contrib/Archive/", package, "/", package, "_", version, ".tar.gz")
install_archived = function(package, version, lib){
	file = file.path(tempdir(), paste0(package, "_", version, ".tar.gz"))
	utils::download.file(archive_of(package, version), file, mode = "wb", quiet = TRUE)
	run(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", "--no-docs", paste0("--library=", shQuote(lib)), shQuote(file)))
}
# from a folder or an archive, with what it imports from CRAN if that is not there
install_source = function(path, lib, old){
	folder = tempfile("source")
	utils::untar(path, exdir = folder)
	description = list.files(folder, "^DESCRIPTION$", recursive = TRUE, full.names = TRUE)
	description = description[which.min(nchar(description))]
	fields = read.dcf(description, c("Depends", "Imports", "LinkingTo"))
	needs = trimws(sub("\\(.*", "", unlist(strsplit(gsub("\n", " ", fields[!is.na(fields)]), ","))))
	needs = setdiff(needs, c("R", "", rownames(utils::installed.packages(lib.loc = c(lib, .libPaths())))))
	if (length(needs) > 0) utils::install.packages(needs, lib = lib)
	# Since RcppEigen 0.5, Eigen needs C++14, and these packages C++11. The older one is found first as it is in this library, which the fits of YARF do not see
	if (isTRUE(old) && grepl("RcppEigen", fields[, "LinkingTo"])) install_archived("RcppEigen", "0.3.4.0.2", lib)
	build = function() run(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", "--no-docs", paste0("--library=", shQuote(lib)), shQuote(dirname(description))))
	if (!isTRUE(old)) return(build())
	if (is.null(tryCatch({build(); NULL}, error = conditionMessage))) return(invisible())
	message("again, as C++11")
	makevars = tempfile("Makevars")
	writeLines(c("CPPFLAGS += -DR_NO_REMAP", paste0(c("CXX", "CXX11", "CXX14", "CXX17", "CXX20"), "FLAGS += -std=gnu++11")), makevars)
	before = Sys.getenv("R_MAKEVARS_USER", NA)
	Sys.setenv(R_MAKEVARS_USER = makevars)
	on.exit(if (is.na(before)) Sys.unsetenv("R_MAKEVARS_USER") else Sys.setenv(R_MAKEVARS_USER = before))
	# what is left of the first time was made with other flags
	unlink(list.files(file.path(dirname(description), "src"), "[.](o|so)$", full.names = TRUE))
	build()
}
install = function(comparison, package){
	entry = packages[[comparison]][[package]]
	lib = normalizePath(library_of(comparison))
	# the packages here see the library that they are installed to
	Sys.setenv(R_LIBS = paste(c(lib, .libPaths()), collapse = .Platform$path.sep))
	if (entry$from == "pypi") return(run(python(), c("-m", "pip", "install", "--quiet", "-r", shQuote(file.path(here, "requirements.txt")))))
	if (entry$from == "cran") return(utils::install.packages(if (is.null(entry$name)) package else entry$name, lib = lib))
	url = if (entry$from == "url") entry$url else archive_of(package, entry$version)
	file = tempfile(fileext = ".tar.gz")
	utils::download.file(url, file, mode = "wb", quiet = TRUE)
	install_source(file, lib, entry$old)
}
for (comparison in chosen){
	dir.create(library_of(comparison), showWarnings = FALSE, recursive = TRUE)
	for (package in names(packages[[comparison]])){
		if (is.na(version_of(comparison, package, here))){
			message("--- ", comparison, ": ", package)
			problem = tryCatch({install(comparison, package); NULL}, error = conditionMessage)
			if (!is.null(problem)) message("could not install ", package, ": ", problem)
		}
		version = version_of(comparison, package, here)
		message(comparison, ": ", package, " ", if (is.na(version)) "is NOT AVAILABLE" else version)
		# so that it can be seen on the page of a run, which is green
		if (is.na(version) && Sys.getenv("GITHUB_ACTIONS") == "true") cat("::warning::", comparison, ": ", package, " could not be installed, so nothing is compared with it\n", sep = "")
	}
}
