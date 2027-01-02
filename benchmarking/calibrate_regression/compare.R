# Is a regression forest better after YARF_calibrate(), which puts its predictions on a line? Errors on new data, against the forest, other ways to choose the line, YARF_boost_once() and YARF_offset().
#
#   Rscript compare.R --reps 20 --cores 2 --out compare.csv [--data "Friedman;steps"] [--shard 1/4]
#
# Each repetition of a data set has one thread and a process of its own, --cores of them at the same time. Linux or macOS. summarize.R makes the report.
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
source(file.path(here, "common.R"))

TREES = 500
fit_once = function(name, rep){
	data = data_of(name, rep)
	y = data$y
	seconds = function(f) {gc(); at = system.time(result <- f())[["elapsed"]]; list(result = result, seconds = at)}
	forest = seconds(function() YARF(data$X, y, num_trees = TREES, seed = rep, verbose = FALSE))
	fit = forest$result
	y_hat = predict(fit, data$X_test)
	row = function(method, predicted, y_oob = NULL, slope = NA, seconds = NA, reported = if (is.null(y_oob)) NA else sqrt(mean((y - y_oob)^2, na.rm = TRUE)))
		data.frame(data = name, repetition = rep, method = method, n = length(y), rmse = rmse(data, predicted), reported = reported, slope = slope, seconds = seconds,
			outside = mean(predicted < min(y) | predicted > max(y)), negative = if (min(y) >= 0) mean(predicted < 0) else NA)
	of_line = function(method, lowest){
		line = lines_of(y, fit$y_oob, lowest)
		row(method, on_lines(line, y_hat), on_lines(lines_of(y, fit$y_oob, lowest, without = TRUE), fit$y_oob), line$slope)
	}
	usual = row("forest", y_hat, fit$y_oob, seconds = forest$seconds)
	free = of_line("any slope", -Inf) # as lm(y ~ y_oob)
	at_least_1 = of_line("slope of at least 1", 1)
	# the forest stays unless the mean squared error of the line, with each observation left out of its own line, is lower by more than a standard error of the difference
	line = lines_of(y, fit$y_oob)
	left_out = on_lines(lines_of(y, fit$y_oob, without = TRUE), fit$y_oob)
	gain = (y - fit$y_oob)^2 - (y - left_out)^2
	sure = mean(gain, na.rm = TRUE) > sd(gain, na.rm = TRUE) / sqrt(sum(!is.na(gain)))
	careful = if (sure) row("only if clearly better", on_lines(line, y_hat), left_out, line$slope) else row("only if clearly better", y_hat, fit$y_oob, 1)
	# the feature, which must be the line that is calculated here
	corrected = suppressWarnings(seconds(function() YARF_calibrate(fit)))
	mod = corrected$result
	feature = row("line", predict(mod, data$X_test), mod$y_oob, mod$calibration$line[["slope"]], corrected$seconds)
	stopifnot(all.equal(unname(mod$calibration$line), c(line$intercept, line$slope)), all.equal(mod$y_oob, left_out))
	boosted = seconds(function() YARF_boost_once(data$X, y, num_trees = TREES, seed = rep, verbose = FALSE, calculate_oob_error = FALSE))
	offset = seconds(function() YARF_offset(data$X, y, num_trees = TREES, seed = rep, verbose = FALSE))
	rbind(usual, feature, free, at_least_1, careful, row("YARF_boost_once()", predict(boosted$result, data$X_test), seconds = boosted$seconds),
		row("YARF_offset()", predict(offset$result, data$X_test), seconds = offset$seconds, reported = if (is.null(offset$result$rmse_oob_corrected)) offset$result$rmse_oob else offset$result$rmse_oob_corrected))
}

chosen = arg("data", NA)
chosen = if (is.na(chosen)) all_data else strsplit(chosen, ";", fixed = TRUE)[[1]]
stopifnot(chosen %in% all_data)
jobs = expand.grid(name = chosen, rep = repetitions, stringsAsFactors = FALSE)
utils::write.csv(apart(seq_len(nrow(jobs)), function(i) fit_once(jobs$name[i], jobs$rep[i]), cores), arg("out", "compare.csv"), row.names = FALSE)
