# Compares what YARF has in common with ranger and randomForest: statistically, as the random numbers differ. Prints tables, and stops if a difference is larger than
# chance and the choices described in the help explain.
#
# Usage: Rscript benchmarking/reference_packages.R [probabilities ...] [--reps 20]
# Needs the packages YARF, ranger and randomForest. A part is run if it is named, or if none is.
args = commandArgs(trailingOnly = TRUE)
at = match("--reps", args)
reps = if (is.na(at)) 20 else as.integer(args[at + 1])
parts = if (is.na(at)) args else args[-c(at, at + 1)]
suppressPackageStartupMessages(library(YARF))
invisible(capture.output(set_YARF_num_cores(4)))
#compiles standard_errors_of_predictions(), which calls the engine of the installed package
compile_standard_errors = function(){
	here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
	engine = file.path(here, "..", "bindings", "engine")
	library_of_YARF = system.file("libs", paste0("YARF", .Platform$dynlib.ext), package = "YARF")
	old = Sys.getenv(c("PKG_CPPFLAGS", "PKG_LIBS"), names = TRUE)
	on.exit(do.call(Sys.setenv, as.list(old)))
	Sys.setenv(PKG_CPPFLAGS = paste0("-I", shQuote(file.path(engine, "src")), " -I", shQuote(file.path(engine, "include"))), PKG_LIBS = shQuote(library_of_YARF))
	Rcpp::sourceCpp(file.path(here, "standard_errors_of_predictions.cpp"), env = globalenv())
}
wanted = function(part) length(parts) == 0 || part %in% parts
yarf = function(...) YARF(..., verbose = FALSE)
#mean and standard error of the columns of a matrix with a row for each repetition
table_of = function(results){
	print(round(rbind(mean = colMeans(results), "standard error" = apply(results, 2, sd) / sqrt(nrow(results))), 4))
	invisible(colMeans(results))
}
#do two paired columns differ by more than this share of the first?
about_equal = function(results, a, b, share){
	difference = mean(results[, b] - results[, a])
	stopifnot(abs(difference) <= share * abs(mean(results[, a])))
}

#the data and the importance for two of the parts
friedman = function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
simulate = function(n, classification){
	X = as.data.frame(matrix(runif(n * 8), n))
	y = if (classification) factor(ifelse(runif(n) < plogis((friedman(X) - 14) / 1.5), "a", "b")) else friedman(X) + rnorm(n)
	list(X = X, y = y)
}
importance_of = function(data, r, ...){
	table = YARF_importance(yarf(data$X, data$y, num_trees = 300, mtry = 3, seed = r, calculate_oob_error = FALSE), ...)$table
	table[match(names(data$X), table$name), ]
}

if (wanted("probabilities")){
	cat("Class probabilities: distance from the true ones, Brier and log score for new data\n")
	for (nodesize in c(1, 10, 30)){
		results = t(sapply(1 : reps, function(r){
			set.seed(r)
			n = 2000
			X = as.data.frame(matrix(runif(n * 8), n))
			truth = plogis(5 * X$V1 - 3 * X$V2 + 2 * X$V3 * X$V4 - 1)
			y = factor(ifelse(runif(n) < truth, "yes", "no"))
			train = 1 : 1000
			p = list(
				YARF = predict(yarf(X[train, ], y[train], num_trees = 500, nodesize = nodesize, seed = r), X[-train, ], type = "prob")[, "yes"],
				ranger = predict(ranger::ranger(y = y[train], x = X[train, ], probability = TRUE, num.trees = 500, min.node.size = nodesize, seed = r, num.threads = 4), X[-train, ])$predictions[, "yes"]
			)
			hit = y[-train] == "yes"
			unlist(lapply(p, function(p) c(rmse = sqrt(mean((p - truth[-train])^2)), brier = 2 * mean((p - hit)^2), log = -mean(log(pmax(ifelse(hit, p, 1 - p), 2^-52))))))
		}))
		cat("\nnodesize", nodesize, "\n")
		table_of(results)
		about_equal(results, "ranger.rmse", "YARF.rmse", 0.03)
		about_equal(results, "ranger.brier", "YARF.brier", 0.01)
	}
}

if (wanted("importance")){
	cat("\nPermutation importance: 10 sin(pi x1 x2) + 20 (x3 - 0.5)^2 + 10 x4 + 5 x5, and three features of noise\n")
	for (classification in c(FALSE, TRUE)){
		nodesize = if (classification) 1 else 5
		of_packages = lapply(1 : reps, function(r){
			set.seed(r)
			data = simulate(1000, classification)
			rf = randomForest::randomForest(data$X, data$y, ntree = 300, mtry = 3, nodesize = nodesize, importance = TRUE)
			rbind(YARF = importance_of(data, r)$importance,
				ranger = ranger::ranger(y = data$y, x = data$X, num.trees = 300, mtry = 3, min.node.size = nodesize, importance = "permutation", seed = r, num.threads = 4)$variable.importance,
				randomForest = randomForest::importance(rf, type = 1, scale = FALSE)[, 1])
		})
		means = Reduce(`+`, of_packages) / reps
		cat("\n", if (classification) "classification: rise of the misclassification rate\n" else "regression: rise of the mean squared error\n", sep = "")
		print(round(means, 3))
		cat("rank correlation with ranger, over the five features that matter:", round(mean(sapply(of_packages, function(m) cor(m["YARF", 1 : 5], m["ranger", 1 : 5], method = "spearman"))), 3), "\n")
		#the votes of a forest are right more often than its trees, so permuting costs more than it costs single trees, which the other packages average
		ratio = means["YARF", 1 : 5] / means["ranger", 1 : 5]
		stopifnot(identical(order(-means["YARF", 3 : 5]), order(-means["ranger", 3 : 5])), if (classification) all(ratio > 1 & ratio < 2) else all(abs(ratio - 1) < 0.1))
	}
}

if (wanted("standard_errors")){
	cat("\nStandard errors of the importance: the spread over new data sets, and what subsamples of one data set say\n")
	for (classification in c(FALSE, TRUE)){
		for (n in c(400, 1500)){
			over_data = t(sapply(1 : (3 * reps), function(r){
				set.seed(1000 + r)
				importance_of(simulate(n, classification), r)$importance
			}))
			from_subsamples = sapply(round(c("sqrt(n)" = sqrt(n), "n / 5" = n / 5, "n / 2" = n / 2)), function(size) sqrt(rowMeans(sapply(1 : max(5, reps / 3), function(r){
				set.seed(1000 + r)
				importance_of(simulate(n, classification), r, num_subsamples = 50, subsample_size = size)$standard_error^2
			}))))
			cat("\n", if (classification) "classification" else "regression", ", n = ", n, "\n", sep = "")
			print(signif(rbind("spread over data" = apply(over_data, 2, sd), t(from_subsamples)), 2))
		}
	}
}

if (wanted("settings")){
	cat("\nLimits and weights: errors for new data, of YARF without and with a setting, and of ranger with the same one\n")
	compare = function(title, data, arguments, of_ranger, error, nodesize, share = 0.03){
		results = t(sapply(1 : reps, function(r){
			set.seed(r)
			d = data(3000)
			train = 1 : 1000
			mine = function(...) predict(yarf(d$X[train, ], d$y[train], num_trees = 300, mtry = 3, nodesize = nodesize, seed = r, calculate_oob_error = FALSE, ...), d$X[-train, ])
			theirs = predict(do.call(ranger::ranger, c(list(y = d$y[train], x = d$X[train, ], num.trees = 300, mtry = 3, min.node.size = nodesize, seed = r, num.threads = 4), of_ranger)), d$X[-train, ])$predictions
			c(without = error(d$y[-train], mine()), YARF = error(d$y[-train], do.call(mine, arguments)), ranger = error(d$y[-train], theirs))
		}))
		cat("\n", title, "\n", sep = "")
		table_of(results)
		about_equal(results, "ranger", "YARF", share)
	}
	regression = function(n){
		X = as.data.frame(matrix(runif(n * 8), n))
		list(X = X, y = 10 * sin(pi * X$V1 * X$V2) + 20 * (X$V3 - 0.5)^2 + 10 * X$V4 + 5 * X$V5 + rnorm(n))
	}
	rare = function(n){
		X = as.data.frame(matrix(runif(n * 8), n))
		list(X = X, y = factor(ifelse(runif(n) < plogis(8 * X$V1 + 6 * X$V2 - 10), "rare", "usual")))
	}
	rmse = function(y, y_hat) sqrt(mean((y - y_hat)^2))
	missed = function(y, y_hat) mean(y_hat[y == "rare"] != "rare")
	compare("RMSE with at most 3 splits on a way: max_depth = 4, max.depth = 3", regression, list(max_depth = 4), list(max.depth = 3), rmse, 5)
	compare("RMSE with at least 20 observations in a leaf: min_leaf_size, min.bucket", regression, list(min_leaf_size = 20), list(min.bucket = 20), rmse, 5)
	compare("RMSE when the features that matter are drawn 5 times as often: feature_weights, split.select.weights", regression, list(feature_weights = rep(c(5, 1), c(5, 3))),
		list(split.select.weights = rep(c(1, 0.2), c(5, 3))), rmse, 5)
	compare("RMSE when two features are always tried: always_try, always.split.variables", regression, list(always_try = c("V4", "V1")), list(always.split.variables = c("V4", "V1")), rmse, 5)
	#ranger has the weights in the sums of the squared class counts but not in the sizes of the daughters, so its splits differ. YARF weighs both, as CART and scikit-learn do
	compare("Share of the rare class that is missed, when it weighs 10 times as much and leaves are not small: class_weights, class.weights", rare,
		list(class_weights = c(rare = 10), min_leaf_size = 10), list(class.weights = c(10, 1), min.bucket = 10), missed, 1, share = 0.25)
}

if (wanted("prediction_errors")){
	compile_standard_errors()
	cat("\nStandard errors of predictions, compared with ranger for the same samples and the same trees\n")
	#ranger never calibrates 20 rows or fewer, and tells so in a warning
	se_of_ranger = function(rf, X, method, calibrate){
		parts = split(seq_len(nrow(X)), if (calibrate) rep(1, nrow(X)) else (seq_len(nrow(X)) - 1) %/% 20)
		do.call(rbind, suppressWarnings(lapply(parts, function(rows) as.matrix(predict(rf, X[rows, , drop = FALSE], type = "se", se.method = method, num.threads = 4)$se))))
	}
	difference = function(a, b) if (all(is.na(a) & is.na(b))) 0 else max(abs(a^2 - b^2), na.rm = TRUE) #of the variances, as the root makes large ones of the rounding errors near 0
	compare_errors = function(r, n, num_trees, classification = FALSE, ...){
		result = list()
		for (num_features in c(1, 8)){
			set.seed(r)
			X = as.data.frame(matrix(runif((n + 200) * num_features), n + 200))
			mean_of = if (num_features == 1) function(X) 14 + 8 * sin(6 * X[, 1]) else friedman
			y = if (classification) factor(ifelse(runif(n + 200) < plogis((mean_of(X) - 14) / 1.5), "a", "b")) else mean_of(X) + rnorm(n + 200)
			train = seq_len(n)
			new = X[-train, , drop = FALSE]
			rf = ranger::ranger(y = y[train], x = X[train, , drop = FALSE], num.trees = num_trees, mtry = num_features, min.node.size = 20, probability = classification, keep.inbag = TRUE, seed = r, num.threads = 4, ...)
			N = do.call(cbind, rf$inbag.counts)
			samples = lapply(rf$inbag.counts, function(times) rep(train, times))
			trees = predict(rf, new, predict.all = TRUE)$predictions
			if (classification) trees = trees[, match("a", colnames(predict(rf, new)$predictions)), ]
			theirs = function(method, calibrate){
				se = se_of_ranger(rf, new, method, calibrate)
				if (classification) se[, "a"] else se[, 1]
			}
			if (num_features == 1){
				#The trees of YARF, which are the same: nothing is random in them, and with one feature no two splits are equally good, but for a few of a classification. A node of ranger is split if it has more than
				#min.node.size observations, and one of YARF if it has at least nodesize.
				mod = yarf(X[train, , drop = FALSE], y[train], num_trees = num_trees, mtry = "all", nodesize = 21, bootstrap_indices = samples, seed = r, calculate_oob_error = FALSE)
				mine = function(...){
					se = suppressWarnings(predict(mod, new, type = if (classification) "prob" else "response", se = TRUE, ...))$se.fit
					if (classification) se[, "a"] else se
				}
				result$trees = if (classification) max(abs(predict(mod, new, type = "prob")[, "a"] - rowMeans(trees))) else max(abs(YARF_predict_all_trees(mod, new) - trees))
				name = "predict"
			} else {
				#any trees: the engine gets the predictions and samples of ranger
				mine = function(se_method = "infjack", se_calibrate = FALSE){
					se = as.vector(standard_errors_of_predictions(trees, samples, n, any(N > 1), se_method == "jack", se_calibrate, r, 4L))
					replace(se, is.nan(se), NA)
				}
				name = "engine"
			}
			plain = list(mine = mine(), theirs = theirs("infjack", FALSE))
			result[[paste0(name, ".infjack")]] = difference(plain$mine, plain$theirs)
			result[[paste0(name, ".NA")]] = mean(is.na(plain$mine))
			result[[paste0(name, ".NA_differ")]] = sum(is.na(plain$mine) != is.na(plain$theirs))
			if (!classification){
				jack = list(mine = mine(se_method = "jack"), theirs = theirs("jack", FALSE))
				#ranger always takes the constant e - 1, which is that of samples of n observations with replacement. YARF has one for each size
				size = colSums(N)[1] / n
				constant = if (any(N > 1)) exp(size) - 1 else size / (1 - size)
				with_e = pmax(0, jack$mine^2 + (constant - (exp(1) - 1)) * sum(rowSums(N == 0) > 0) * rowSums((trees - rowMeans(trees))^2) / num_trees^2)
				result[[paste0(name, ".jack")]] = difference(jack$mine, jack$theirs)
				result[[paste0(name, ".jack_with_e")]] = difference(sqrt(with_e)[jack$mine > 0], jack$theirs[jack$mine > 0])
			}
			#Not the same: each takes a random half of the trees, and YARF estimates their noise in another way. It also leaves out rows for which all trees agree, whose standard error is 0. ranger moves these up with the
			#others, which makes a large difference for the probabilities with one feature, where they are many.
			calibrated = list(mine = mine(se_calibrate = TRUE), theirs = theirs("infjack", TRUE))
			result[[paste0(name, ".ratio")]] = mean(calibrated$mine) / mean(calibrated$theirs)
			result[[paste0(name, ".correlation")]] = cor(calibrated$mine, calibrated$theirs)
			result[[paste0(name, ".rmsd")]] = sqrt(mean((calibrated$mine - calibrated$theirs)^2)) / mean(calibrated$theirs)
		}
		unlist(result)
	}
	for (classification in c(FALSE, TRUE)){
		of_settings = lapply(list(
			"bootstrap, 1000 trees" = list(num_trees = 1000), "bootstrap, 100 trees" = list(num_trees = 100),
			"half with replacement" = list(num_trees = 1000, sample.fraction = 0.5), "half without replacement" = list(num_trees = 1000, replace = FALSE, sample.fraction = 0.5)
		), function(setting) t(sapply(seq_len(reps), function(r) do.call(compare_errors, c(list(r = r, n = 200, classification = classification), setting)))))
		columns = colnames(of_settings[[1]])
		is_mean = grepl("ratio|correlation|rmsd|NA$", columns)
		cat("\n", if (classification) "probabilities" else "regression", ", not calibrated: the largest difference of the variances, over ", reps, " repetitions\n", sep = "")
		print(signif(t(sapply(of_settings, function(m) apply(m[, !is_mean, drop = FALSE], 2, max))), 2))
		cat("\nthe share of NA, and calibrated ones: ratio of the means, correlation, and root mean squared difference as a share of the mean\n")
		print(round(t(sapply(of_settings, function(m) colMeans(m[, is_mean, drop = FALSE]))), 3))
		for (m in of_settings){
			exact = grep(if (classification) "engine.infjack" else "trees|infjack|jack_with_e", columns, value = TRUE)
			stopifnot(m[, exact] < 1e-9, m[, "engine.NA_differ"] == 0)
		}
		if (!classification) stopifnot(of_settings[[1]][, c("predict.jack", "engine.jack")] < 1e-9)
	}
}
