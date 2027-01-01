# YARF_interactions() against iRF: are the sets of features that act together found, and how many others? 20 features and 500 observations, with known truth.
# A set is found if its stability is at least 0.5, as in the paper. A set is false if it is no part of a true one. In "only main effects" all sets are false.
interaction_data = function(make, true) function() c(make(500), list(true = true))
above = function(X, at) rowSums(X[, at, drop = FALSE] > 0.4) == length(at)
classes_of = function(p) factor(as.integer(runif(length(p)) < p), levels = 0 : 1)
# sets: a list of the numbers of the features, with their stability
judge_sets = function(d, sets, stability, passes = NULL){
	size = lengths(sets)
	sets = sets[size > 1]
	stability = stability[size > 1]
	is_part = vapply(sets, function(set) any(vapply(d$true, function(true) all(set %in% true), NA)), NA)
	is_true = vapply(sets, function(set) any(vapply(d$true, setequal, NA, set)), NA)
	highest = function(which) if (any(which)) max(stability[which]) else 0
	some = length(d$true) > 0
	count = function(found) c(if (some) length(unique(lapply(sets[found & is_true], sort))) / length(d$true) else NA, sum(found & !is_part))
	found = stability >= 0.5
	filtered = if (is.null(passes)) c(NA, NA) else count(found & passes[size > 1])
	best_true = if (some) highest(is_true) else NA
	c(true_found = count(found)[1], false_sets = count(found)[2], stability_true = best_true, stability_false = highest(!is_part), true_first = if (some) as.numeric(best_true > highest(!is_part)) + 0.5 * (best_true == highest(!is_part)) else NA,
		true_found_filtered = filtered[1], false_sets_filtered = filtered[2])
}
of_yarf = function(d, rep, arguments = list(), ...){
	time = timed(do.call(YARF_interactions, c(list(YARF(d$X, d$y, seed = rep, verbose = FALSE, ...)), arguments)))
	table = time$result$table
	fitted_by(time, judge_sets(d, lapply(table$features, match, names(d$X)), table$stability))
}
of_irf = function(d, ...){
	time = timed(iRF(x = as.matrix(d$X), y = d$y, n.bootstrap = 20, n.core = 1, verbose = FALSE, ...))
	table = as.data.frame(time$result$interaction)
	stopifnot("iRF gave no table of interactions" = all(c("int", "stability") %in% names(table)))
	# the names have signs for high and low values. A set has the highest stability of all its signs
	sets = lapply(strsplit(gsub("[+-]", "", table$int), "_", fixed = TRUE), match, names(d$X))
	stopifnot(!anyNA(unlist(sets)))
	passes = table$sta.cpe >= 0.5 & table$sta.fsd >= 0.5 & table$sta.mip >= 0.5
	passes[is.na(passes)] = FALSE
	key = vapply(sets, function(set) paste(sort(unique(set)), collapse = " "), "")
	first = !duplicated(key)
	best = tapply(table$stability, key, max)
	fitted_by(time, judge_sets(d, lapply(sets[first], unique), as.vector(best[key[first]]), as.vector(tapply(table$stability >= 0.5 & passes, key, any)[key[first]])))
}
with_classes = c("three together, classes", "two pairs, classes", "three together, correlated")
comparison = list(
	title = "`YARF_interactions()` and iRF", reps = 30, limit = 1800,
	data = list(
		"three together, classes" = interaction_data(function(n){X = uniform_features(n, 20); list(X = X, y = classes_of(ifelse(above(X, 1 : 3), 0.9, 0.1)))}, list(1 : 3)),
		"two pairs, classes" = interaction_data(function(n){X = uniform_features(n, 20); list(X = X, y = classes_of(ifelse(above(X, 1 : 2) | above(X, 3 : 4), 0.9, 0.1)))}, list(1 : 2, 3 : 4)),
		# all features have correlations of 0.5
		"three together, correlated" = interaction_data(function(n){
			X = as.data.frame(stats::pnorm(as.matrix(normal_features(n, 20)) * sqrt(0.5) + rnorm(n) * sqrt(0.5)))
			list(X = X, y = classes_of(ifelse(above(X, 1 : 3), 0.9, 0.1)))
		}, list(1 : 3)),
		"two pairs, regression" = interaction_data(function(n){X = uniform_features(n, 20); list(X = X, y = 3 * above(X, 1 : 2) + 3 * above(X, 3 : 4) + rnorm(n))}, list(1 : 2, 3 : 4)),
		# neither feature tells anything by itself
		"pair without main effects" = interaction_data(function(n){X = uniform_features(n, 20); list(X = X, y = 2 * sign((X[, 1] - 0.5) * (X[, 2] - 0.5)) + rnorm(n))}, list(1 : 2)),
		"only main effects" = interaction_data(function(n){X = uniform_features(n, 20); list(X = X, y = 5 * X[, 1] + 5 * X[, 2] + 5 * X[, 3] + rnorm(n))}, list())
	),
	methods = list(
		"YARF" = list(package = "YARF", fit = function(d, rep) of_yarf(d, rep)),
		# its default is one bootstrap sample, which says nothing about stability, and interactions of no iteration. So 20, as in YARF, and those of the last one, as in its vignette
		"iRF" = list(package = "iRF", fit = function(d, rep) of_irf(d, int.return = 5)),
		# 5 forests, the same mtry, and for classes only the paths to class 1
		"YARF, settings of iRF" = list(package = "YARF", fit = function(d, rep) of_yarf(d, rep, c(list(num_iterations = 5), if (is.factor(d$y)) list(class = "1")), mtry = floor(sqrt(ncol(d$X))))),
		# as YARF, it then does not tell high from low values
		"iRF, without signs" = list(package = "iRF", fit = function(d, rep) of_irf(d, int.return = 5, signed = FALSE))
	),
	pairs = list(c("YARF", "iRF"), c("YARF, settings of iRF", "iRF, without signs")),
	measures = list(
		true_found = list(label = "true sets found, %", better = "higher", scale = "points"),
		false_sets = list(label = "false sets", better = "lower", scale = "plain"),
		true_first = list(label = "a true set is the most stable, %", better = "higher", scale = "points"),
		stability_true = list(label = "stability of the best true set", better = "neither", scale = "plain"),
		stability_false = list(label = "stability of the best false set", better = "neither", scale = "plain"),
		true_found_filtered = list(label = "true sets found, with the filters of iRF, %", better = "neither", scale = "points"),
		false_sets_filtered = list(label = "false sets, with the filters of iRF", better = "neither", scale = "plain")
	)
)
