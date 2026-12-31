# Data that are meant to break YARF. To be sourced, with `benchmarking` set to the folder above.
#   shapes_of_X     functions(n) that return a data frame
#   shapes_of_y     functions(n, signal) that return a response: numbers for a regression, a factor for a classification
#   real_data(name) real data sets: those of ../data_sets.R, and messy ones that come with R and its recommended packages
# All use R's random numbers, so a seed gives the same data.

plain_X = function(n) data.frame(a = rnorm(n), b = runif(n), c = sample(1 : 4, n, TRUE), f = factor(sample(c("u", "v", "w"), n, TRUE)))
with_missing = function(x, share) replace(x, runif(length(x)) < share, NA)
named = function(X, names) stats::setNames(X, names)

shapes_of_X = list(
	plain = plain_X,
	one_column = function(n) data.frame(a = rnorm(n)),
	constant_columns = function(n) data.frame(a = rnorm(n), k = 7, z = 0, g = factor(rep("only", n))),
	only_constant_columns = function(n) data.frame(k = rep(7, n), z = 0),
	all_missing_column = function(n) data.frame(a = rnorm(n), m = NA_real_, l = NA, f = factor(rep(NA, n), levels = c("u", "v"))),
	only_missing = function(n) data.frame(m = rep(NA_real_, n), k = NA_real_),
	mostly_missing = function(n) as.data.frame(lapply(plain_X(n), with_missing, share = 0.95)),
	missing_rows = function(n){
		X = plain_X(n)
		X[runif(n) < 0.3, ] = NA
		X
	},
	NaN_and_NA = function(n) data.frame(a = replace(rnorm(n), sample(n, n %/% 4), NaN), b = with_missing(rnorm(n), 0.25), c = with_missing(sample(5L, n, TRUE), 0.25)),
	infinite = function(n) data.frame(a = replace(replace(rnorm(n), sample(n, n %/% 5), Inf), sample(n, n %/% 5), -Inf), b = rnorm(n), c = sample(c(-Inf, Inf), n, TRUE)),
	infinite_and_missing = function(n) data.frame(a = sample(c(-Inf, Inf, NA, 0), n, TRUE), b = with_missing(rnorm(n), 0.3)),
	huge = function(n) data.frame(a = rnorm(n) * 1e300, b = sample(c(-1, 1), n, TRUE) * .Machine$double.xmax, c = runif(n) * 1e200),
	tiny = function(n) data.frame(a = rnorm(n) * 1e-300, b = sample(1 : 9, n, TRUE) * 4.940656e-324, c = runif(n) * 1e-200),
	neighbouring_numbers = function(n) data.frame(a = 1 + sample(0 : 5, n, TRUE) * .Machine$double.eps, b = 1e15 + sample(0 : 9, n, TRUE) / 8),
	signed_zeros = function(n) data.frame(a = sample(c(-0, 0, 1, -1), n, TRUE), b = sample(c(-0, 0), n, TRUE)),
	large_integers = function(n) data.frame(a = sample(.Machine$integer.max, n, TRUE), b = 2^53 + sample(10, n, TRUE) * 2, c = -sample(.Machine$integer.max, n, TRUE)),
	ties = function(n) data.frame(a = sample(0 : 1, n, TRUE), b = sample(0 : 1, n, TRUE), c = as.numeric(runif(n) < 0.02)),
	copies = function(n){
		a = rnorm(n)
		data.frame(a = a, b = a, c = -a, d = a * 2)
	},
	same_rows = function(n) plain_X(n)[rep(1 : max(1, n %/% 10), length.out = n), ],
	wide = function(n) as.data.frame(matrix(rnorm(n * 300), n)),
	wide_sparse = function(n) as.data.frame(matrix(rbinom(n * 200, 1, 0.02), n)),
	heavy_tails = function(n) data.frame(a = rcauchy(n), b = rcauchy(n)^3, c = exp(rnorm(n, sd = 50))),
	logicals = function(n) data.frame(a = runif(n) < 0.5, b = with_missing(runif(n) < 0.1, 0.2)),
	characters = function(n) data.frame(s = sample(c("x", "Y", "z z", ""), n, TRUE), t = with_missing(sample(letters, n, TRUE), 0.1), stringsAsFactors = FALSE),
	level_for_each_row = function(n) data.frame(id = factor(paste0("id", 1 : n)), a = rnorm(n)),
	many_levels = function(n) data.frame(f = factor(sample(paste0("L", 1 : 100), n, TRUE), levels = paste0("L", 1 : 100)), g = with_missing(factor(sample(LETTERS, n, TRUE)), 0.2)),
	unused_levels = function(n) data.frame(f = factor(sample(c("u", "v"), n, TRUE), levels = c("never", "u", "v", "nor this")), a = rnorm(n)),
	odd_levels = function(n) data.frame(f = factor(sample(c("", " ", "NA", "a_b", "\u00e9\u4e2d", "x\ny", "\"q\""), n, TRUE)), g = addNA(factor(sample(c("u", NA), n, TRUE)))),
	names_like_dummies = function(n) data.frame(f = factor(sample(c("a", "b"), n, TRUE)), f_a = rnorm(n), f_b = rnorm(n)),
	ordered_factors = function(n) data.frame(o = factor(sample(c("lo", "mid", "hi"), n, TRUE), levels = c("lo", "mid", "hi"), ordered = TRUE), p = with_missing(factor(sample(9, n, TRUE), ordered = TRUE), 0.2)),
	dates = function(n) data.frame(d = as.Date("2020-01-01") + sample(1000, n, TRUE), t = as.POSIXct("2020-01-01", tz = "UTC") + runif(n) * 1e7, u = as.difftime(runif(n), units = "hours")),
	odd_names = function(n) named(plain_X(n), c("(Intercept)", "a b", "if", "\u00e9\u4e2d")),
	names_of_the_package = function(n) named(plain_X(n), c("y", "X", "name", "n")),
	matrix_column = function(n){
		X = data.frame(a = rnorm(n))
		X$m = matrix(rnorm(2 * n), n)
		X
	},
	mixed_scales = function(n) data.frame(a = rnorm(n) * 1e-12, b = rnorm(n) * 1e12, c = rnorm(n, 1e9), f = factor(sample(20, n, TRUE)))
)

#a number for each row that depends on the features, whatever they are
signal_of = function(X){
	x = suppressWarnings(as.numeric(X[[1]]))
	x[!is.finite(x)] = 0
	r = rank(x)
	as.vector(2 * (r > length(r) / 2) + r / length(r))
}

shapes_of_y = list(
	numbers = function(n, signal) signal + rnorm(n, sd = 0.3),
	constant = function(n, signal) rep(3, n),
	zeros = function(n, signal) rep(0, n),
	two_values = function(n, signal) as.numeric(signal > 1.5),
	one_outlier = function(n, signal) replace(signal, sample.int(n, 1), 1e9),
	counts = function(n, signal) as.numeric(rpois(n, exp(signal / 2))),
	mostly_zero = function(n, signal) ifelse(runif(n) < 0.95, 0, rexp(n)),
	integers = function(n, signal) as.integer(round(10 * signal)),
	heavy_tails = function(n, signal) rcauchy(n) * 100,
	far_from_zero = function(n, signal) 1e12 + signal,
	small_numbers = function(n, signal) signal * 1e-12,
	tiny_numbers = function(n, signal) signal * 1e-200,
	large_numbers = function(n, signal) (signal - 1) * 1e100,
	huge_numbers = function(n, signal) (signal - 1) * 1e200,
	missing_numbers = function(n, signal) with_missing(signal, 0.3),
	infinite_numbers = function(n, signal) replace(signal, sample.int(n, 1), Inf),
	two_classes = function(n, signal) factor(ifelse(signal + rnorm(n, sd = 0.3) > 1.5, "yes", "no")),
	three_classes = function(n, signal) factor(c("low", "mid", "high")[1 + (signal > 1) + (signal > 2.2)], levels = c("low", "mid", "high")),
	many_classes = function(n, signal) factor(paste0("k", sample(30, n, TRUE))),
	class_for_each_row = function(n, signal) factor(paste0("k", 1 : n)),
	lone_class = function(n, signal) factor(replace(rep("many", n), sample.int(n, 1), "lone")),
	only_one_class = function(n, signal) factor(rep("only", n)),
	unused_classes = function(n, signal) factor(ifelse(signal > 1.5, "yes", "no"), levels = c("never", "yes", "no", "nor this")),
	odd_classes = function(n, signal) factor(c("", "NA", "a b", "1")[1 + round(signal) %% 4], levels = c("", "NA", "a b", "1")),
	missing_classes = function(n, signal) with_missing(factor(ifelse(signal > 1.5, "yes", "no")), 0.3)
)

# --- real data ---
from_R = function(package, name, response, drop = character(), class = FALSE) function(){
	env = new.env()
	utils::data(list = name, package = package, envir = env)
	data = as.data.frame(env[[name]])
	data = data[!is.na(data[[response]]), ]
	y = data[[response]]
	list(X = data[setdiff(names(data), c(response, drop))], y = if (class) factor(as.character(y)) else as.numeric(y))
}
real_from_R = list(
	airquality = from_R("datasets", "airquality", "Ozone"),
	esoph = from_R("datasets", "esoph", "ncases"),
	warpbreaks = from_R("datasets", "warpbreaks", "breaks"),
	infert = from_R("datasets", "infert", "case", class = TRUE),
	longley = from_R("datasets", "longley", "Employed"),
	attitude = from_R("datasets", "attitude", "rating"),
	mtcars_gear = from_R("datasets", "mtcars", "gear", class = TRUE),
	quakes = from_R("datasets", "quakes", "mag"),
	state = function() list(X = data.frame(datasets::state.x77, region = datasets::state.region, name = datasets::state.name, check.names = FALSE), y = datasets::state.area),
	car_test_frame = from_R("rpart", "car.test.frame", "Mileage"),
	cu_summary = from_R("rpart", "cu.summary", "Price"),
	cu_summary_reliability = from_R("rpart", "cu.summary", "Reliability", class = TRUE),
	stagec = from_R("rpart", "stagec", "pgstat", class = TRUE),
	solder = from_R("rpart", "solder.balance", "skips"),
	kyphosis = from_R("rpart", "kyphosis", "Kyphosis", class = TRUE),
	survey = from_R("MASS", "survey", "Pulse"),
	survey_smoke = from_R("MASS", "survey", "Smoke", class = TRUE),
	Cars93 = from_R("MASS", "Cars93", "Price"),
	Cars93_type = from_R("MASS", "Cars93", "Type", class = TRUE),
	Melanoma = from_R("MASS", "Melanoma", "status", class = TRUE),
	birthwt = from_R("MASS", "birthwt", "bwt"),
	quine = from_R("MASS", "quine", "Days"),
	Aids2 = from_R("MASS", "Aids2", "status", class = TRUE),
	fgl = from_R("MASS", "fgl", "type", class = TRUE),
	biopsy = from_R("MASS", "biopsy", "class", class = TRUE),
	GAGurine = from_R("MASS", "GAGurine", "GAG"),
	lung = from_R("survival", "lung", "time"),
	pbc = from_R("survival", "pbc", "bili"),
	pbc_stage = from_R("survival", "pbc", "stage", class = TRUE),
	colon = from_R("survival", "colon", "time"),
	mgus2 = from_R("survival", "mgus2", "mspike"),
	flchain = from_R("survival", "flchain", "creatinine")
)
source(file.path(benchmarking, "data_sets.R"), local = TRUE)
real_makers = c(lapply(real, function(data) function() data), real_from_R)
real_names = names(real_makers)
real_data = function(name) real_makers[[name]]()
