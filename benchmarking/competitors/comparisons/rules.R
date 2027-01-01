# YARF_rules() against sirus: the error for new data, the number of rules, and the stability, which is how many rules two lists from different samples share. Regressions and two classes.
# Both have rules with at most 2 conditions by default. In sirus this is max.depth = 2, as its root has depth 0; in YARF_rules() it is depth = 2, which builds trees with max_depth = 3, as the root counts there.

# A rule in words that are the same for both packages: the features, the sides, and at which tenth of all data the splits are, as two samples have slightly different quantiles.
# feature: the numbers of the columns; below: does the rule hold below the split?; value: the split. A single condition and its opposite are the same rule, as the rule also predicts for those where it does not hold
in_words = function(d, feature, below, value){
	tenth = mapply(function(j, v) round(10 * mean(d$reference[[j]] < v)), feature, value)
	side = if (length(feature) == 1) "|" else ifelse(below, "<", ">=")
	paste(sort(paste(feature, side, tenth)), collapse = " & ")
}
# two samples: for a simulation independent ones, for real data they have three quarters of their observations in common. The first one predicts the test data, which neither has seen
two_samples = function(name) function(){
	if (name %in% names(simulated)){
		a = draw(name)
		b = draw(name)
		return(list(a = list(X = a$X, y = a$y), b = list(X = b$X, y = b$y), X_test = a$X_test, y_test = a$y_test, reference = a$X_test))
	}
	if (name == "true rules"){
		X = uniform_features(6000, 10)
		y = 3 * (X[, 1] < 0.3) + 2 * (X[, 2] >= 0.6 & X[, 3] < 0.5) + rnorm(6000)
		part = function(rows) list(X = X[rows, ], y = y[rows])
		return(list(a = part(1 : 500), b = part(501 : 1000), X_test = X[-(1 : 1000), ], y_test = y[-(1 : 1000)], reference = X[-(1 : 1000), ]))
	}
	data = real[[name]]
	fifth = sample(rep_len(1 : 6, length(data$y))) # 1: the test data. Of the other five parts, each sample is without one
	part = function(without) list(X = data$X[!(fifth %in% c(1, without)), ], y = data$y[!(fifth %in% c(1, without))])
	list(a = part(2), b = part(3), X_test = data$X[fifth == 1, ], y_test = data$y[fifth == 1], reference = data$X)
}
# one(data): a list with predict(X), for classes the probabilities of the second one, and words, those of the rules
judge = function(d, one){
	time = timed(list(a = one(d$a), b = one(d$b)))
	a = time$result$a
	b = time$result$b
	y_hat = a$predict(d$X_test)
	classes = is.factor(d$y_test)
	y = if (classes) as.integer(d$y_test) - 1 else d$y_test
	time$seconds = time$seconds / 2
	time$elapsed = time$elapsed / 2
	rank = rank(y_hat)
	n1 = sum(y)
	auc = if (classes) (sum(rank[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * (length(y) - n1)) else NA
	fitted_by(time, c(rmse = if (classes) NA else rmse(y, y_hat), auc_loss = 1 - auc, brier = if (classes) mean((y - y_hat)^2) else NA, stability = 2 * length(intersect(a$words, b$words)) / max(1, length(a$words) + length(b$words)),
		num_rules = (length(a$words) + length(b$words)) / 2))
}
of_yarf = function(d, rep) judge(d, function(data){
	rules = YARF_rules(YARF(data$X, data$y, seed = rep, verbose = FALSE))
	conditions = rules$conditions
	words = vapply(split(conditions, conditions$rule), function(rule) in_words(d, rule$feature, rule$below, rule$value), "")
	stopifnot(length(words) == nrow(rules$rules))
	words = words[rules$rules$weight > 0]
	list(predict = function(X) predict(rules, X, type = if (is.factor(data$y)) "prob" else "response"), words = unname(words))
})
# One cross-validation in both variants, as in YARF. Its default of 10 is ten times as slow, and would take more than 10 minutes for one list.
# The number of rules is chosen as its help recommends, the error alone for classes, and the error with the stability for regressions. Or that of YARF, the second one for both
of_sirus = function(d, rep, like_yarf = FALSE) judge(d, function(data){
	classes = is.factor(data$y)
	y = if (classes) as.integer(data$y) - 1 else data$y
	more = if (like_yarf) list(num.trees = 1000, mtry = usual_mtry(data$X, data$y)) else list()
	same = c(list(data = data$X, y = y, type = if (classes) "classif" else "reg", num.threads = 1, verbose = FALSE, seed = rep), more)
	tried = do.call(sirus.cv, c(same, list(ncv = 1)))
	mod = do.call(sirus.fit, c(same, list(p0 = if (classes && !like_yarf) tried$p0.pred else tried$p0.stab)))
	# a rule is a list of conditions: the feature, the side ("<" or ">=", as there are no factors here) and the split
	stopifnot(vapply(unlist(mod$rules, recursive = FALSE), `[[`, "", 2) %in% c("<", ">="))
	words = vapply(mod$rules, function(rule) in_words(d, match(vapply(rule, `[[`, "", 1), names(data$X)), vapply(rule, `[[`, "", 2) == "<", as.numeric(vapply(rule, `[[`, "", 3))), "")
	if (!is.null(mod$rule.weights) && !classes) words = words[mod$rule.weights > 0] # rules with a weight of 0 are not used, and do not count, as for YARF
	list(predict = function(X) sirus.predict(mod, X), words = unique(words))
})
comparison = list(
	title = "`YARF_rules()` and sirus", reps = 20, limit = 1800,
	data = lapply(stats::setNames(nm = c("true rules", "Friedman", "red wine", "triazine", "Friedman, 2 classes", "haberman", "ionosphere", "breast cancer")), two_samples),
	methods = list(
		"YARF" = list(package = "YARF", fit = of_yarf),
		"sirus" = list(package = "sirus", fit = function(d, rep) of_sirus(d, rep)),
		"sirus, settings of YARF" = list(package = "sirus", fit = function(d, rep) of_sirus(d, rep, TRUE))
	),
	pairs = list(c("YARF", "sirus"), c("YARF", "sirus, settings of YARF")),
	measures = list(
		rmse = list(label = "RMSE of regressions", better = "lower", scale = "percent"),
		auc_loss = list(label = "1 - AUC of classes, x 100", better = "lower", scale = "points"),
		brier = list(label = "Brier score of classes, x 100", better = "lower", scale = "points"),
		stability = list(label = "stability, % of the rules that two samples share", better = "higher", scale = "points"),
		num_rules = list(label = "number of rules", better = "neither", scale = "plain")
	)
)
