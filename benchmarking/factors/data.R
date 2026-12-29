# Real data with many factors or 0/1 columns, and more rows than those of ../data_sets.R. They are not in the repository: load_data(name, folder) downloads a file once, checks that it is the one that
# was used before, and returns X and y. The sources and terms are in README.md.
uci = function(number, name) paste0("https://archive.ics.uci.edu/static/public/", number, "/", name, ".zip")
openml = function(number, name) paste0("https://openml.org/data/v1/download/", number, "/", name, ".arff")

# a file of a zip archive, which may be in another one, in a new directory
unzipped = function(archive, ...){
	for (file in c(...)){
		directory = tempfile("unzipped")
		archive = utils::unzip(archive, files = file, exdir = directory)
		if (length(archive) != 1) stop("There is no file \"", file, "\" in the archive.")
	}
	archive
}
split_response = function(data, y, drop = NULL) list(X = data[setdiff(names(data), c(y, drop))], y = data[[y]])
as_factors = function(data, columns) {data[columns] = lapply(data[columns], factor); data}
# without a header; the response is the last column
table_of_text = function(file, ...){
	data = utils::read.csv(file, header = FALSE, stringsAsFactors = TRUE, strip.white = TRUE, ...)
	split_response(data, names(data)[ncol(data)])
}
# Only names, types and values of the simple files used here: @attribute 'name' type, then lines of a CSV
read_arff = function(file){
	lines = readLines(file, warn = FALSE)
	begin = grep("^@data", lines, ignore.case = TRUE)[1]
	head = grep("^@attribute", lines[seq_len(begin)], value = TRUE, ignore.case = TRUE)
	head = trimws(sub("^@attribute[[:space:]]+", "", head, ignore.case = TRUE))
	quoted = startsWith(head, "'")
	names = ifelse(quoted, sub("^'([^']*)'.*", "\\1", head), sub("[[:space:]].*", "", head))
	numeric = grepl("[[:space:]](numeric|real|integer)$", head, ignore.case = TRUE)
	data = utils::read.csv(text = lines[-seq_len(begin)], header = FALSE, quote = "'\"", na.strings = "?", strip.white = TRUE, colClasses = ifelse(numeric, "numeric", "character"), col.names = make.names(names, unique = TRUE))
	data[!numeric] = lapply(data[!numeric], factor)
	data
}

# url; md5: of the file; read(file): X and y. All categories are factors, also those that are numbers in the file.
factor_data = list(
	# --- regressions ---
	"bike sharing" = list(url = uci(275, "bike+sharing+dataset"), md5 = "2e92088f4617dfee0ec48a6452a6375a", read = function(file){
		data = utils::read.csv(unzipped(file, "hour.csv"))
		split_response(as_factors(data, c("season", "mnth", "hr", "weekday", "weathersit")), "cnt", c("instant", "dteday", "casual", "registered")) #the last two add up to the response
	}),
	"student performance" = list(url = uci(320, "student+performance"), md5 = "b908a41a11800e011195dac372258c54", read = function(file)
		split_response(utils::read.csv(unzipped(file, "student.zip", "student-por.csv"), sep = ";", stringsAsFactors = TRUE), "G3", c("G1", "G2"))), #the marks of the terms before
	"avocado prices" = list(url = openml(20649134, "avocado-sales"), md5 = "1e18b5d4f85b09f85fae42eefae61027", read = function(file){
		data = read_arff(file)
		data$month = factor(substr(as.character(data$Date), 6, 7))
		split_response(data, "AveragePrice", "Date")
	}),
	"black friday" = list(url = openml(21230845, "black_friday"), md5 = "afdd251ff1df9451fff90c127a193b64", read = function(file) split_response(read_arff(file), "Purchase")),
	# --- classifications ---
	"adult" = list(url = uci(2, "adult"), md5 = "1252efa3d4fd9b7a70b3460adb3deb28", read = function(file) {data = table_of_text(unzipped(file, "adult.data")); data$X$V3 = NULL; data}), #V3 is the weight of the census
	"bank marketing" = list(url = uci(222, "bank+marketing"), md5 = "3a3c6c4189975ea1f3040dbd60ad106c", read = function(file)
		split_response(utils::read.csv(unzipped(file, "bank.zip", "bank-full.csv"), sep = ";", stringsAsFactors = TRUE), "y")),
	"connect-4" = list(url = uci(26, "connect+4"), md5 = "e3f326b015f2c3b72c208990f77949a7", read = function(file) table_of_text(pipe(paste("gzip -dc", shQuote(unzipped(file, "connect-4.data.Z")))))),
	"nursery" = list(url = uci(76, "nursery"), md5 = "8c5036d7bc6b1e064e48d899f53f7c44", read = function(file){
		data = table_of_text(unzipped(file, "nursery.data"))
		keep = data$y != "recommend" #only 2 of 12,960 rows
		list(X = data$X[keep, ], y = droplevels(data$y[keep]))
	}),
	"phishing websites" = list(url = uci(327, "phishing+websites"), md5 = "ce69164070ba61c15f3a36e1ed9c9181", read = function(file){
		data = read_arff(unzipped(file, "Training Dataset.arff"))
		split_response(data, names(data)[ncol(data)])
	})
)

load_data = function(name, folder){
	of = factor_data[[name]]
	dir.create(folder, showWarnings = FALSE, recursive = TRUE)
	file = file.path(folder, basename(of$url))
	for (attempt in 1 : 4){
		if (file.exists(file) && identical(unname(tools::md5sum(file)), of$md5)) return(of$read(file))
		if (attempt == 4) stop("The data \"", name, "\" could not be downloaded from ", of$url, ", or are not those that were used before.")
		part = paste0(file, ".part")
		try(utils::download.file(of$url, part, mode = "wb", quiet = TRUE))
		if (file.exists(part)) file.rename(part, file)
	}
}
