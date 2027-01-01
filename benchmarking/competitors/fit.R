# One fit of one method, in a process of its own: called by compare.R. The result goes to a file. An error is a result too.
#
#   Rscript fit.R comparison "data set" repetition "method" result.rds
args = commandArgs(trailingOnly = TRUE)
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
benchmarking = file.path(here, "..")
comparison_name = args[1]
data_name = args[2]
repetition = as.integer(args[3])
method_name = args[4]
source(file.path(here, "packages.R"))
source(file.path(here, "common.R"))
source(file.path(here, "comparisons", paste0(comparison_name, ".R")))
method = comparison$methods[[method_name]]

result = tryCatch({
	# the packages are loaded before the time is taken. The random numbers of the data come after that, and do not depend on the package
	if (method$package == "YARF"){
		suppressPackageStartupMessages(library(YARF))
		invisible(utils::capture.output(set_YARF_num_cores(1)))
	} else if (packages[[comparison_name]][[method$package]]$from != "pypi"){
		name = packages[[comparison_name]][[method$package]]$name
		suppressPackageStartupMessages(library(if (is.null(name)) method$package else name, character.only = TRUE, lib.loc = library_of(comparison_name)))
	}
	set.seed(3e6 + 1000 * repetition + match(data_name, names(comparison$data)))
	data = comparison$data[[data_name]]()
	set.seed(repetition)
	c(method$fit(data, repetition), status = "ok", message = "")
}, error = function(e) list(status = "failed", message = conditionMessage(e)))
saveRDS(result, args[5])
