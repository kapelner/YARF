# YARF_select() against Boruta: are the useful features found, and is noise left out? 20 features and 500 observations, with known truth.
#   useful: features that the response depends on. copies: noisy copies of useful ones, without an effect of their own; both methods promise to find all features that tell something about the response, so also these. The rest is noise.
selection_data = function(make, useful, copies = integer()) function(){
	data = make(500)
	c(data, list(useful = useful, copies = copies, noise = setdiff(seq_len(ncol(data$X)), c(useful, copies))))
}
judge_selection = function(d, confirmed, tentative){ # by the numbers of the columns
	share = function(of, chosen) if (length(of) == 0) NA else mean(of %in% chosen)
	c(useful = share(d$useful, confirmed), copies = share(d$copies, confirmed), noise = share(d$noise, confirmed), tentative = length(tentative) / ncol(d$X))
}
of_yarf = function(d, rep, ...){
	# the forest that gives the settings is a part of the work
	time = timed(YARF_select(YARF(d$X, d$y, seed = rep, verbose = FALSE, ...)))
	decision = time$result$table
	fitted_by(time, judge_selection(d, match(time$result$selected, names(d$X)), match(time$result$tentative, names(d$X))))
}
of_boruta = function(d, ...){
	time = timed(Boruta(d$X, d$y, ...))
	decision = time$result$finalDecision[names(d$X)]
	stopifnot(!anyNA(decision))
	fitted_by(time, judge_selection(d, which(decision == "Confirmed"), which(decision == "Tentative")))
}
regressions = c("correlated copies", "weak effects", "Friedman, noisy", "only an interaction", "no signal")
comparison = list(
	title = "`YARF_select()` and Boruta", reps = 30, limit = 1200,
	data = list(
		# three useful features, and a copy of each with a correlation of 0.9
		"correlated copies" = selection_data(function(n){
			X = normal_features(n, 20)
			X[, 4 : 6] = 0.9 * X[, 1 : 3] + sqrt(1 - 0.9^2) * X[, 4 : 6]
			list(X = X, y = 1.5 * X[, 1] + X[, 2] + 0.5 * X[, 3] + rnorm(n, sd = 2))
		}, 1 : 3, 4 : 6),
		"weak effects" = selection_data(function(n){X = normal_features(n, 20); list(X = X, y = as.vector(as.matrix(X[, 1 : 5]) %*% c(0.5, 0.4, 0.3, 0.2, 0.1)) + rnorm(n))}, 1 : 5),
		"Friedman, noisy" = selection_data(function(n) friedman(n, 5, 20), 1 : 5),
		# the first two features matter only together: neither tells anything by itself. The third has an effect of its own
		"only an interaction" = selection_data(function(n){X = normal_features(n, 20); list(X = X, y = 2 * sign(X[, 1] * X[, 2]) + X[, 3] + rnorm(n))}, 1 : 3),
		"no signal" = selection_data(function(n) list(X = normal_features(n, 20), y = rnorm(n)), integer()),
		"two classes" = selection_data(function(n){
			data = friedman(n, 0, 20)
			list(X = data$X, y = factor(ifelse(runif(n) < stats::plogis(data$y - 14.4), "yes", "no"), levels = c("no", "yes")))
		}, 1 : 5)
	),
	methods = list(
		"YARF" = list(package = "YARF", fit = function(d, rep) of_yarf(d, rep)),
		"Boruta" = list(package = "Boruta", fit = function(d, rep) of_boruta(d, threads = 1)),
		# its forests try the square root of the number of features in each split, those of YARF a third for a regression. For classes both take the root
		"Boruta, mtry of YARF" = list(package = "Boruta", only = regressions, fit = function(d, rep) of_boruta(d, getImp = function(x, y, ...) getImpFruZ(x, y, tries = usual_mtry(x, y), threads = 1)))
	),
	pairs = list(c("YARF", "Boruta"), c("YARF", "Boruta, mtry of YARF")),
	measures = list(
		useful = list(label = "useful features found, %", better = "higher", scale = "points"),
		copies = list(label = "copies of useful features found, %", better = "higher", scale = "points"),
		noise = list(label = "noise kept, %", better = "lower", scale = "points"),
		tentative = list(label = "not decided, %", better = "neither", scale = "points")
	)
)
