# feature_penalty against RRF and the regularization.factor of ranger: the error for new data against the number of features that the forest uses, over the penalty.
# The same number does not mean the same in these packages, so the curves are compared: at the same number of features, over all numbers that all methods reach.
PENALTIES = c(0, 0.1, 0.2, 0.4, 0.6, 0.8, 0.9, 0.95, 0.99) # of YARF; the coefReg of RRF and the regularization.factor of ranger are 1 minus this
along_penalties = function(d, one){ # one(penalty): a list with the numbers used (how many features) and y_hat
	points = list()
	time = timed(for (penalty in PENALTIES) points[[length(points) + 1]] = one(penalty))
	points = do.call(rbind, lapply(seq_along(points), function(i){
		y_hat = points[[i]]$y_hat
		data.frame(item = PENALTIES[i], features = points[[i]]$used, error = if (is.factor(d$y)) 100 * mean(as.character(y_hat) != as.character(d$y_test)) else rmse(d$y_test, y_hat))
	}))
	# the details are long: a row for each number
	details = data.frame(item = rep(points$item, 2), key = rep(c("features", "error"), each = nrow(points)), value = c(points$features, points$error))
	fitted_by(time, c(error_without = points$error[1], features_most_penalty = points$features[nrow(points)]), details)
}
of_yarf = function(d, rep) along_penalties(d, function(penalty){
	mod = YARF(d$X, d$y, feature_penalty = penalty, seed = rep, verbose = FALSE)
	list(used = sum(query_variable_counts(mod) > 0), y_hat = predict(mod, d$X_test))
})
of_rrf = function(d, rep) along_penalties(d, function(penalty){
	set.seed(rep)
	# flagReg = 0 is the forest without regularization. coefReg = 1 is not quite the same for classes, and was worse
	mod = if (penalty == 0) RRF(d$X, d$y, flagReg = 0) else RRF(d$X, d$y, coefReg = 1 - penalty)
	list(used = sum(varUsed(mod) > 0), y_hat = predict(mod, d$X_test))
})
of_ranger = function(d, rep, ...) along_penalties(d, function(penalty){
	mod = ranger(x = d$X, y = d$y, regularization.factor = 1 - penalty, importance = "impurity", num.threads = 1, seed = rep, ...)
	list(used = sum(mod$variable.importance > 0), y_hat = predict(mod, d$X_test, num.threads = 1)$predictions)
})
comparison = list(
	title = "`feature_penalty`, RRF and ranger", reps = 20, limit = 1800,
	data = list(
		"linear, 50 features" = from_data_sets("linear, 50 features"),
		"Friedman, 50 features" = function(){
			data = friedman(5500, 1, 50)
			list(X = data$X[1 : 500, ], y = data$y[1 : 500], X_test = data$X[-(1 : 500), ], y_test = data$y[-(1 : 500)])
		},
		"triazine" = from_data_sets("triazine"),
		"sonar" = from_data_sets("sonar"),
		"ionosphere" = from_data_sets("ionosphere"),
		"musk" = from_data_sets("musk")
	),
	methods = list(
		"YARF" = list(package = "YARF", fit = of_yarf),
		"RRF" = list(package = "RRF", fit = of_rrf),
		"ranger" = list(package = "ranger", fit = function(d, rep) of_ranger(d, rep)),
		# ranger tries the square root of the number of features for regressions too
		"ranger, mtry of YARF" = list(package = "ranger", only = c("linear, 50 features", "Friedman, 50 features", "triazine"), fit = function(d, rep) of_ranger(d, rep, mtry = usual_mtry(d$X, d$y)))
	),
	pairs = list(c("YARF", "RRF"), c("YARF", "ranger"), c("YARF", "ranger, mtry of YARF")),
	measures = list(
		error_same_features = list(label = "error at the same number of features", better = "lower", scale = "percent"), # computed from all methods of a data set and repetition, in summarize.R
		error_without = list(label = "error without a penalty", better = "lower", scale = "percent"),
		features_most_penalty = list(label = "features used with the largest penalty, 0.99", better = "lower", scale = "plain")
	),
	# The mean error over the numbers of features that all methods reach for a data set and repetition, each number on a logarithmic scale: 5 to 10 features count as much as 10 to 20.
	extra = function(details){
		of = split(details, paste(details$data, details$repetition, sep = "\r"))
		do.call(rbind, lapply(of, function(all){
			curves = lapply(split(all, all$method), function(one){
				x = one$value[one$key == "features"]
				y = one$value[one$key == "error"][match(one$item[one$key == "features"], one$item[one$key == "error"])]
				keep = x > 0
				# one error for each number of features: the mean over the penalties that gave it
				list(x = log(sort(unique(x[keep]))), y = as.vector(tapply(y[keep], x[keep], mean)))
			})
			low = max(vapply(curves, function(curve) min(curve$x), 0))
			high = min(vapply(curves, function(curve) max(curve$x), 0))
			if (!(high > low)) return(NULL)
			at = seq(low, high, length.out = 101)
			data.frame(all[1, c("comparison", "data", "repetition")], method = names(curves), measure = "error_same_features", value = vapply(curves, function(curve) mean(stats::approx(curve$x, curve$y, at)$y), 0), row.names = NULL)
		}))
	},
	sections = function(details){
		mean_of = function(key){
			rows = details[details$key == key, ]
			stats::aggregate(rows$value, rows[c("data", "method", "item")], mean)
		}
		features = mean_of("features")
		error = mean_of("error")
		rows = unique(features[order(match(features$data, names(comparison$data)), match(features$method, names(comparison$methods))), c("data", "method")])
		cells = vapply(PENALTIES, function(penalty){
			key = paste(rows$data, rows$method, penalty)
			sprintf("%.1f: %.3g", features$x[match(key, paste(features$data, features$method, features$item))], error$x[match(key, paste(error$data, error$method, error$item))])
		}, character(nrow(rows)))
		c("The curves: the mean number of features used and the mean error for each penalty (1 minus it is the setting for RRF and ranger), RMSE or misclassification rate in %. The same column does not mean the same strength in different packages.", "",
			table_of(c("data", "method", paste("penalty", PENALTIES)), cbind(rows$data, rows$method, matrix(cells, ncol = length(PENALTIES)))))
	},
	plot = function(details){
		wide = merge(stats::setNames(details[details$key == "features", c("data", "repetition", "method", "item", "value")], c("data", "repetition", "method", "item", "features")),
			stats::setNames(details[details$key == "error", c("data", "repetition", "method", "item", "value")], c("data", "repetition", "method", "item", "error")))
		d = stats::aggregate(wide[c("features", "error")], wide[c("data", "method", "item")], mean)
		d = d[order(d$item), ]
		ggplot(d, aes(x = .data$features, y = .data$error, color = .data$method, shape = .data$method)) + geom_path() + geom_point() + scale_x_log10() + facet_wrap(~data, scales = "free") + theme_minimal() + theme(legend.position = "bottom") +
			labs(x = "features used (logarithmic scale)", y = "error for new data: RMSE, or misclassification rate in %", color = NULL, shape = NULL)
	}
)
