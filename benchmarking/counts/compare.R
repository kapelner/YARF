# Are two forests, YARF_counts(), better than one for counts with many zeros? The predicted means, the probability of zero and the whole distribution, on simulations with a known truth and on real data
#
#   Rscript compare.R --reps 20 --cores 2 --out fits.csv [--data "hurdle, steps;articles"] [--shard 1/4]
#
# Each repetition of a data set has one thread and a process of its own, --cores of them at the same time. Linux or macOS. It needs a C++ compiler, and the packages pscl (articles, and the hurdle regression) and
# AER (all other real data). summarize.R makes the report.
suppressPackageStartupMessages(library(YARF))
suppressPackageStartupMessages(library(pscl))

args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
reps = as.integer(arg("reps", 20))
cores = as.integer(arg("cores", 2))
out = arg("out", "fits.csv")

# All of this was fixed before any result was seen
TREES = 200 # in each of the two forests, and twice as many in a single one
N = 1000    # as in the paper
N_TEST = 2000
of_paper = list(nodesize = 30, min_leaf_size = 10, mtry = 3) # what the paper uses. The mtry is only for the simulations

# compiled custom functions, for all processes of this run
options(YARF.cache.dir = file.path(tempdir(), "functions"))

# --- simulations: 9 features, uniform on [0, 10], of which 5 matter. zero, lambda and the names A, B, C are those of the working paper (section 5.1) ---
zero_part = function(X, c) 1 - stats::plogis(c - 3 * log(X[, 1] + 0.5) + 0.2 * (10 * X[, 4] - X[, 4]^2) + 0.4 * X[, 5]) # probability of zero; c = 0.55: 35%, -1.1: 55%
lambdas = list(
	A = function(X) exp(-0.105 + 0.1 * X[, 1] - 0.1 * X[, 2] + 0.1 * X[, 3]),
	B = function(X) exp(-0.7 + 0.05 * X[, 1] + 2 * (X[, 2] > 5) + 0.05 * (10 * X[, 3] - X[, 3]^2) + 0.04 * (X[, 2] > 5) * (X[, 1] - 5)^2),
	C = function(X) ifelse(X[, 1] <= 5, ifelse(X[, 2] <= 5, 1.5, 3), ifelse(X[, 3] <= 5, 2.5, 2))
)
above_zero = function(rate) stats::qpois(stats::runif(length(rate), stats::dpois(0, rate), 1), rate) # a Poisson number that is not zero
mean_above = function(z) ifelse(z == 0, 1, z / -expm1(-z))
# its inverse, by Newton's method
rate_with_mean = function(mean){
	rate = as.vector(mean)
	for (step in 1 : 100) rate = ifelse(mean > 1, pmax(1e-12, rate - (mean_above(rate) - mean) * expm1(-rate)^2 / (-expm1(-rate) - rate * exp(-rate))), 0)
	stopifnot(max(abs(mean_above(rate) - pmax(mean, 1))) < 1e-8)
	rate
}
# kind: hurdle: zero with the probability theta, otherwise a number above zero. inflated: always zero with this probability, otherwise a Poisson number. poisson: no more zeros than that. overdispersed: a negative binomial number
simulation = function(kind, rate, c = NULL, exposed = FALSE) list(kind = kind, rate = rate, c = c, exposed = exposed)
simulated = list(
	"hurdle, main effects" = simulation("hurdle", lambdas$A, 0.55),
	"hurdle, curves" = simulation("hurdle", lambdas$B, -1.1),
	"hurdle, steps" = simulation("hurdle", lambdas$C, 0.55),
	"inflated, curves" = simulation("inflated", lambdas$B, 0.55),
	"inflated, exposures" = simulation("inflated", lambdas$A, 0.55, TRUE),
	# here two forests should not help
	"Poisson" = simulation("poisson", lambdas$A),
	"Poisson, exposures" = simulation("poisson", lambdas$A, exposed = TRUE),
	"overdispersed" = simulation("overdispersed", lambdas$A),
	"no signal" = simulation("hurdle", function(X) rep(2, nrow(X)), "none")
)
simulate = function(s, n){
	X = as.data.frame(matrix(stats::runif(9 * n, 0, 10), n))
	exposure = if (s$exposed) stats::runif(n, 0.2, 3)
	rate = s$rate(X)
	z = rate * if (s$exposed) exposure else 1
	theta = if (is.null(s$c)) rep(0, n) else if (s$c == "none") rep(0.4, n) else zero_part(X, s$c)
	is_zero = stats::runif(n) < theta
	y = switch(s$kind, hurdle = ifelse(is_zero, 0, above_zero(z)), inflated = ifelse(is_zero, 0, stats::rpois(n, z)), poisson = stats::rpois(n, z), overdispersed = stats::rnbinom(n, size = 1, mu = z))
	list(X = X, y = y, exposure = exposure,
		mean = switch(s$kind, hurdle = (1 - theta) * mean_above(z), inflated = (1 - theta) * z, z),
		zero = switch(s$kind, hurdle = theta, inflated = theta + (1 - theta) * exp(-z), poisson = exp(-z), overdispersed = stats::dnbinom(0, size = 1, mu = z)),
		rate = if (s$kind != "overdispersed") rate)
}

# --- real data: a fifth, drawn anew each time, is for the test ---
from = function(package, name) {env = new.env(); utils::data(list = name, package = package, envir = env); env[[name]]}
elderly = function(response) {d = from("AER", "NMES1988"); list(X = d[c("health", "chronic", "adl", "region", "age", "afam", "gender", "married", "school", "income", "employed", "insurance", "medicaid")], y = d[[response]])}
real = list(
	"articles" = function() {d = from("pscl", "bioChemists"); list(X = d[-1], y = d$art)},
	"boat trips" = function() {d = from("AER", "RecreationDemand"); list(X = d[-1], y = d$trips)},
	"hospital stays" = function() elderly("hospital"),
	"doctor visits" = function() elderly("visits"),
	"Medicaid visits, exposures" = function() {d = from("AER", "Medicaid1986"); list(X = d[setdiff(names(d), c("visits", "exposure"))], y = d$visits, exposure = d$exposure / 100)}
)
names_of_data = c(names(simulated), names(real))
data_of = function(name, rep){
	set.seed(1e6 + 1000 * rep + match(name, names_of_data))
	if (name %in% names(simulated)){
		return(list(train = simulate(simulated[[name]], N), test = simulate(simulated[[name]], N_TEST)))
	}
	d = real[[name]]()
	d$y = as.numeric(d$y)
	test = sample(length(d$y), round(length(d$y) / 5))
	part = function(rows) list(X = d$X[rows, , drop = FALSE], y = d$y[rows], exposure = d$exposure[rows])
	list(train = part(-test), test = part(test))
}

# The splits of the paper: the logarithm of the likelihood of a Poisson distribution without zeros (equations 5, 11 and 12), without what is the same for all splits. For counts without exposures and weights
paper_cost = "double nodeCost(Node& node) {
	const VectorXd y = node.node_ys();
	double sum = 0;
	const double n = static_cast<double>(y.size());
	for (int i = 0; i < y.size(); i++) sum += y[i];
	const double mean = sum / n;
	if (mean <= 1) return 0;
	double rate = mean;
	for (int step = 0; step < 50; step++) {
		const double e = std::exp(-rate), next = rate - (rate / (1 - e) - mean) * (1 - e) * (1 - e) / (1 - e - rate * e);
		if (!(rate - next > 1e-12 * rate)) break;
		rate = next;
	}
	return n * (std::log(-std::expm1(-rate)) - mean * std::log(rate) + rate);
}"

# the deviance and the log score as YARF_counts() reports them (see its help), but for new data. A count that cannot be has the probability 2^-52
errors_of = function(y, time, found, truncated){
	stopifnot(!anyNA(found$means))
	lowest = log(.Machine$double.eps)
	unit_deviance = function(mean) 2 * (ifelse(y > 0, y * log(y / mean), 0) - (y - mean))
	of_mean = stats::dpois(y, found$means, log = TRUE)
	z = time * found$rates
	of_all = if (truncated) suppressWarnings(ifelse(y == 0, log(found$zero), log1p(-found$zero) + ifelse(z == 0, ifelse(y == 1, 0, -Inf), stats::dpois(y, z, log = TRUE) - log(-expm1(-z))))) else of_mean
	list(deviance = mean(ifelse(is.infinite(of_mean), 2 * (stats::dpois(y, y, log = TRUE) - lowest), unit_deviance(found$means))), null_deviance = mean(unit_deviance(time * sum(y) / sum(rep_len(time, length(y))))),
		log_score = -mean(ifelse(is.infinite(of_all), lowest, of_all)), num_impossible = sum(is.infinite(of_mean) | is.infinite(of_all)))
}

seconds_of = function(f){
	gc()
	seconds = system.time(result <- f())[["elapsed"]]
	list(result = result, seconds = seconds)
}
fit_once = function(name, rep){
	data = data_of(name, rep)
	train = data$train
	test = data$test
	is_simulated = name %in% names(simulated)
	paper = if (is_simulated) of_paper else of_paper[c("nodesize", "min_leaf_size")]
	exposure = test$exposure
	time = if (is.null(exposure)) 1 else exposure
	mean_error = function(estimate, truth) if (is.null(truth) || is.null(estimate)) NA else mean(abs(estimate - truth))
	# found: list(means, zero, rates). Without a probability of zero of its own, a model is taken for a Poisson distribution
	row = function(method, found, truncated, seconds, reported = NULL){
		errors = errors_of(test$y, time, found, truncated)
		data.frame(data = name, repetition = rep, method = method, deviance = errors$deviance, null_deviance = errors$null_deviance, log_score = errors$log_score, impossible = errors$num_impossible,
			rmse = sqrt(mean((test$y - found$means)^2)), error_of_mean = mean_error(found$means, test$mean), error_of_zero = mean_error(found$zero, test$zero), error_of_rate = mean_error(found$rates, test$rate), seconds = seconds,
			reported_deviance = if (is.null(reported)) NA else reported$deviance_oob, reported_log_score = if (is.null(reported)) NA else reported$log_score_oob, zeros = mean(train$y == 0), n = length(train$y),
			version = as.character(utils::packageVersion("YARF")))
	}
	predictions = function(mod) list(means = predict(mod, test$X, exposure = exposure), zero = predict(mod, test$X, "zero", exposure = exposure), rates = predict(mod, test$X, "rate"))
	counts = function(method, zero_forest, settings = list(), ...){
		fitted = seconds_of(function() do.call(YARF_counts, c(list(train$X, train$y, exposure = train$exposure, zero_forest = zero_forest, num_trees = if (zero_forest) TREES else 2 * TREES, seed = rep, verbose = FALSE), settings, list(...))))
		list(mod = fitted$result, seconds = fitted$seconds, found = predictions(fitted$result), row = row(method, predictions(fitted$result), zero_forest, fitted$seconds, fitted$result))
	}
	two = counts("two forests", TRUE)
	two_paper = counts("two forests, larger leaves", TRUE, paper)
	rows = list(two$row, counts("Poisson forest", FALSE)$row, two_paper$row, counts("Poisson forest, larger leaves", FALSE, paper)$row)
	# an ordinary forest, which knows the exposure as a feature
	with_exposure = function(part) if (is.null(part$exposure)) part$X else cbind(part$X, exposure = part$exposure)
	ordinary = seconds_of(function() YARF(with_exposure(train), as.numeric(train$y), num_trees = 2 * TREES, seed = rep, verbose = FALSE))
	y_hat = predict(ordinary$result, with_exposure(test))
	rows = c(rows, list(row("ordinary forest", list(means = y_hat, zero = exp(-y_hat), rates = y_hat / time), FALSE, ordinary$seconds)))
	if (is.null(exposure)){
		if (is_simulated){ # the cost takes time that grows with the square of the number of counts above zero
			fitted = seconds_of(function() counts("splits of the paper", TRUE, paper, counts = list(cost_single_node_calc_script = paper_cost)))
			rows = c(rows, list(fitted$result$row))
			# and its mean of the rates of the trees
			alone = YARF_predict_all_trees(fitted$result$mod$forests$counts, test$X)
			rates = rowMeans(matrix(rate_with_mean(alone), nrow(alone)))
			zero = fitted$result$found$zero
			rows = c(rows, list(row("as in the paper", list(means = (1 - zero) * mean_above(rates), zero = zero, rates = rates), TRUE, fitted$result$seconds)))
		}
	} else {
		# without a thought of the zeros that are missing: the rates of the second forest as they are
		rates = predict(two$mod$forests$counts, test$X)
		zero = two$found$zero
		rows = c(rows, list(row("rates of the forest", list(means = (1 - zero) * rates * time, zero = zero, rates = rates), TRUE, two$seconds)))
	}
	# a regression with the same distribution. It can fail to converge
	frame = function(part) data.frame(part$X, log_time = if (is.null(part$exposure)) 0 else log(part$exposure))
	features = paste(names(train$X), collapse = " + ")
	formula = stats::as.formula(paste("y ~", features, if (!is.null(exposure)) "+ offset(log_time)", "|", features, if (!is.null(exposure)) "+ log_time"))
	regression = seconds_of(function() try(suppressWarnings(hurdle(formula, data = data.frame(frame(train), y = train$y))), silent = TRUE))
	if (!inherits(regression$result, "try-error")){
		mod = regression$result
		zero = 1 - stats::plogis(as.vector(stats::model.matrix(stats::delete.response(mod$terms$zero), frame(test), xlev = mod$levels) %*% stats::coef(mod, "zero")))
		z = stats::predict(mod, frame(test), type = "count")
		if (!anyNA(c(zero, z))) rows = c(rows, list(row("hurdle regression", list(means = (1 - zero) * mean_above(z), zero = zero, rates = z / time), TRUE, regression$seconds)))
	}
	do.call(rbind, rows)
}

chosen = arg("data", NA)
chosen = if (is.na(chosen)) names_of_data else strsplit(chosen, ";", fixed = TRUE)[[1]]
stopifnot(chosen %in% names_of_data)
invisible(utils::capture.output(set_YARF_num_cores(1)))
shard = as.integer(strsplit(arg("shard", "1/1"), "/", fixed = TRUE)[[1]]) #of the repetitions
jobs = expand.grid(name = chosen, rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), stringsAsFactors = FALSE)
# f(i) for each i, each in a new process. mclapply() makes none for one core. This process must never do any matrix algebra: some libraries for it start threads, and in a copy of a process that has them they hang
apart = function(is, f, cores){
	if (cores > 1) parallel::mclapply(is, f, mc.cores = cores, mc.preschedule = FALSE) else lapply(is, function(i) parallel::mccollect(parallel::mcparallel(f(i)))[[1]])
}
if (any(chosen %in% names(simulated))) invisible(apart(1, function(i) {YARF(data.frame(x = 1 : 20), rep(c(1, 2), 10), num_trees = 1, cost_single_node_calc_script = paper_cost, verbose = FALSE); TRUE}, 1))
results = apart(seq_len(nrow(jobs)), function(i) fit_once(jobs$name[i], jobs$rep[i]), cores)
failed = !vapply(results, is.data.frame, logical(1))
if (any(failed)){
	first = which(failed)[1]
	stop(sum(failed), " of ", length(failed), " jobs failed, first ", jobs$name[first], ": ", results[[first]])
}
utils::write.csv(do.call(rbind, results), out, row.names = FALSE)
