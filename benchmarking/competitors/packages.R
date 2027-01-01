# The packages that YARF is compared with: where they come from, and where they are installed. To be sourced, by install.R and compare.R.
# What does not come from the current CRAN has a version or a commit. The licences are for the record: nothing here is copied from these packages, they are only installed and called.
#
# old: written for C++11, where a newer compiler or R may stop. install.R then tries again with -std=gnu++11 and -DR_NO_REMAP, without which R gives other meanings to some words of the standard library.
# Each comparison has a library of its own, as sobolMDA is a changed ranger that is also called ranger. --packages of install.R and compare.R takes another file like this one.
packages = list(
	select = list(Boruta = list(from = "cran", licence = "GPL (>= 2)")),
	rules = list(sirus = list(from = "archive", version = "0.3.3", licence = "GPL-3", old = TRUE)),
	# the package in this repository has the name ranger, as it is a copy of ranger 0.13.1 with importance = "sobolMDA"
	sobol = list(sobolMDA = list(from = "url", name = "ranger", url = "https://gitlab.com/drti/sobolmda/-/archive/bc7803a4debcd0df372fde2895ba764688936cd3/sobolmda-bc7803a4debcd0df372fde2895ba764688936cd3.tar.gz",
		commit = "bc7803a", licence = "GPL-3", old = TRUE)),
	interactions = list(iRF = list(from = "url", url = "https://github.com/karlkumbier/iRF2.0/archive/e983ca1627a40cfcf4a147278184db18411f93f6.tar.gz", commit = "e983ca1", licence = "GPL-3")),
	penalty = list(RRF = list(from = "cran", licence = "GPL (>= 2)"), ranger = list(from = "cran", licence = "GPL-3")),
	conformal = list(coverforest = list(from = "pypi", licence = "BSD-3-Clause")), # its version is in requirements.txt
	oob = list(rfinterval = list(from = "cran", licence = "GPL-3")),
	mixed = list(MixRF = list(from = "cran", licence = "GPL"))
)

library_of = function(comparison) file.path(Sys.getenv("COMPETITORS_LIB", "library"), comparison)
python = function() Sys.getenv("COMPETITORS_PYTHON", "python3")

# The version of a package that is installed for a comparison, or NA. Nothing but this library counts, so that no other copy is measured by mistake
version_of = function(comparison, package, here){
	entry = packages[[comparison]][[package]]
	if (entry$from == "pypi"){
		found = suppressWarnings(tryCatch(system2(python(), c("-I", shQuote(file.path(here, "conformal.py")), "--version"), stdout = TRUE, stderr = FALSE), error = function(e) character()))
		if (is.null(attr(found, "status")) && length(found) == 1) found else NA_character_
	} else {
		name = if (is.null(entry$name)) package else entry$name
		tryCatch(as.character(utils::packageVersion(name, lib.loc = library_of(comparison))), error = function(e) NA_character_)
	}
}
