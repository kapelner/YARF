# An out-of-bag prediction is a mean of about a third of the trees, so it has more noise than that of the whole forest, and noise makes a slope smaller. How much does this cost, for forests with few trees?
#
#   Rscript trees.R --reps 20 --cores 2 --out trees.csv
#
# `line` is that of YARF_calibrate(). `without the noise` takes the variance that the missing trees add from that of the out-of-bag predictions. `best` is the line that is fitted to the true means of new data.
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
source(file.path(here, "common.R"))

NUM_TREES = c(20, 50, 100, 200, 500, 2000)
some = c("Friedman, 100 rows", "Friedman, 200 rows", "waves", "steps", "much noise", "heavy tails")
fit_once = function(name, rep, num_trees){
	data = data_of(name, rep)
	fit = YARF(data$X, data$y, num_trees = num_trees, seed = rep, verbose = FALSE)
	y_hat = predict(fit, data$X_test)
	line = lines_of(data$y, fit$y_oob)
	oob = YARF_all_oob_results_matrix(fit)
	num_oob = rowSums(!is.na(oob))
	ok = num_oob > 1
	noise = mean(apply(oob[ok, ], 1, var, na.rm = TRUE) * (1 / num_oob[ok] - 1 / num_trees))
	spread = var(fit$y_oob, na.rm = TRUE)
	slope = line$slope * spread / max(spread - noise, spread / 10)
	center = mean(fit$y_oob, na.rm = TRUE)
	without = list(slope = slope, intercept = line$intercept + (line$slope - slope) * center)
	best = lines_of(data$y_test, y_hat)
	do.call(rbind, Map(function(method, line) data.frame(data = name, repetition = rep, num_trees = num_trees, method = method, slope = line$slope, rmse = rmse(data, on_lines(line, y_hat))),
		c("forest", "line", "without the noise", "best"), list(list(slope = 1, intercept = 0), line, without, best)))
}
jobs = expand.grid(name = some, num_trees = NUM_TREES, rep = repetitions, stringsAsFactors = FALSE)
utils::write.csv(apart(seq_len(nrow(jobs)), function(i) fit_once(jobs$name[i], jobs$rep[i], jobs$num_trees[i]), cores), arg("out", "trees.csv"), row.names = FALSE)
