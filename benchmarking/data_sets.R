# The data sets of the benchmarks in convergence/ and tuning/: 6 simulated and 15 real ones. To be sourced, with `benchmarking` set to this folder.
#   draw(name)            training and test data: a list with X, y, X_test and y_test. It uses R's random numbers.
#   data_set_names        all of them; names(real) and names(simulated) are those of a kind
#   number_of_data(name)  a number for seeds
# The sources and terms of the real data are in Data/README.md and ?benchmark_datasets.

# --- simulated data: a function that draws n observations ---
friedman = function(n, noise, p = 10){
	X = as.data.frame(matrix(runif(n * p), n))
	list(X = X, y = 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5] + rnorm(n, sd = noise))
}
simulated = list(
	"Friedman" = function(n) friedman(n, 1),
	"Friedman, noisy" = function(n) friedman(n, 5),
	"Friedman, 20% missing" = function(n){
		data = friedman(n, 1)
		data$X[matrix(runif(n * 10) < 0.2, n)] = NA
		data
	},
	"linear, 50 features" = function(n){
		X = as.data.frame(matrix(rnorm(n * 50), n))
		list(X = X, y = as.vector(as.matrix(X[, 1 : 10]) %*% rep(1, 10)) + rnorm(n, sd = 2))
	},
	"Friedman, 2 classes" = function(n){
		data = friedman(n, 0)
		data$y = factor(ifelse(runif(n) < stats::plogis(data$y - 14.4), "yes", "no"), levels = c("no", "yes"))
		data
	},
	"Friedman, 4 classes" = function(n){
		data = friedman(n, 2)
		data$y = cut(data$y, c(-Inf, 11, 14.4, 18, Inf), labels = c("a", "b", "c", "d"))
		data
	}
)

# --- real data: all observations; a fifth of them, drawn anew each time, are for the test ---
read_data = function(...){
	env = new.env()
	load(file.path(benchmarking, ...), env)
	env
}
from_package = function(file, name){ #the response is the last column
	data = read_data("..", "R", "data", file)[[name]]
	list(X = data[, -ncol(data), drop = FALSE], y = as.numeric(data[[ncol(data)]]))
}
from_uci = function(name){
	env = read_data("Data", paste0(name, ".RData"))
	stopifnot(length(ls(env)) == 1)
	data = env[[ls(env)]]
	list(X = as.data.frame(data$X), y = factor(data$y))
}
real = list(
	"automobile" = from_package("automobile.RData", "automobile"),
	"triazine" = from_package("benchmark_datasets.RData", "triazine"),
	"red wine" = from_package("benchmark_datasets.RData", "wine.red")
)
for (name in c("australian_credit", "breast_cancer", "german_credit", "haberman", "ionosphere", "liver", "musk", "parkinsons", "sonar", "tic", "transfusion", "voting")){
	real[[gsub("_", " ", name)]] = from_uci(name)
}

draw = function(name){
	if (name %in% names(simulated)){
		train = simulated[[name]](500)
		test = simulated[[name]](5000)
		return(list(X = train$X, y = train$y, X_test = test$X, y_test = test$y))
	}
	data = real[[name]]
	test = sample(length(data$y), round(length(data$y) / 5))
	list(X = data$X[-test, , drop = FALSE], y = data$y[-test], X_test = data$X[test, , drop = FALSE], y_test = data$y[test])
}

data_set_names = c(names(simulated), names(real))
number_of_data = function(name) match(name, data_set_names)
