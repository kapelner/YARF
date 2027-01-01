# The report of compare.R, with the pass mark that was fixed before any result: see docs/superpowers/specs/2027-01-01-causal-forests-design.md.
#   Rscript summarize.R --out report effects.csv averages.csv ...
args = commandArgs(trailingOnly = TRUE)
at = match("--out", args)
out = if (is.na(at)) "report" else args[at + 1]
files = if (is.na(at)) args else args[-c(at, at + 1)]
dir.create(out, showWarnings = FALSE)
all = lapply(files, utils::read.csv)
of_kind = function(column) unique(do.call(rbind, Filter(function(x) column %in% names(x), all)))
effects = of_kind("rmse")
averages = of_kind("target")
lines = character(0)
say = function(...) lines <<- c(lines, paste0(...))
table = function(x) {
	say("| ", paste(names(x), collapse = " | "), " |")
	say("|", strrep("---|", ncol(x)))
	for (i in seq_len(nrow(x))) say("| ", paste(unlist(lapply(x[i, ], as.character)), collapse = " | "), " |")
	say("")
}
mean_se = function(x, digits = 1, by = 1) sprintf("%.*f (%.*f)", digits, by * mean(x), digits, by * sd(x) / sqrt(length(x)))
passed = function(yes) if (yes) "**passed**" else "**failed**"
WITHOUT_OVERLAP = "rare"
say("# Causal forests\n")

if (!is.null(effects)){
	key = function(x) paste(x$data, x$n, x$repetition)
	cells = unique(effects[c("data", "n")])
	ours = effects[effects$method == "YARF_causal", ]
	against = lapply(setdiff(unique(effects$method), "YARF_causal"), function(method){
		other = effects[effects$method == method, ]
		both = ours[key(ours) %in% key(other), ]
		both$percent = 100 * log(both$rmse / other$rmse[match(key(both), key(other))])
		do.call(rbind, lapply(split(both, paste(both$data, both$n), drop = TRUE), function(x) data.frame(method = method, data = x$data[1], n = x$n[1], reps = nrow(x), mean = mean(x$percent), se = sd(x$percent) / sqrt(nrow(x)), p = if (nrow(x) > 1 && sd(x$percent) > 0) t.test(x$percent)$p.value else 1)))
	})
	against = do.call(rbind, against)
	against$clear = ave(against$p, against$method, FUN = function(p) p.adjust(p, "holm")) < 0.05
	grf = against[against$method == "grf", ]
	if (nrow(grf) > 0){
		say("## The pass mark: errors of the effects against grf\n")
		average = mean(grf$mean)
		se = sqrt(sum(grf$se^2)) / nrow(grf)
		worst = grf[which.max(grf$mean), ]
		say("- Not more than 3% above grf on average over the simulations: ", sprintf("%+.1f%% (%.1f)", 100 * (exp(average / 100) - 1), se), ", ", passed(100 * (exp(average / 100) - 1) <= 3))
		say("- Nowhere clearly worse by more than 10%: the worst is ", worst$data, " with n = ", worst$n, ", ", sprintf("%+.1f%% (%.1f)", 100 * (exp(worst$mean / 100) - 1), worst$se), ", ", passed(100 * (exp(worst$mean / 100) - 1) <= 10))
		say("")
	}
	say("## Errors of the effects\n")
	say("The root mean squared error of YARF_causal(), and 100 times the logarithm of its ratio to that of each other method, about the difference in %: below 0, YARF_causal() is better. In brackets: standard errors. *: clear after Holm's correction for all simulations.\n")
	shown = do.call(rbind, lapply(seq_len(nrow(cells)), function(i){
		cell = cells[i, ]
		mine = ours[ours$data == cell$data & ours$n == cell$n, ]
		row = data.frame(data = cell$data, n = cell$n, reps = nrow(mine), rmse = sprintf("%.3f", mean(mine$rmse)))
		for (method in unique(against$method)){
			x = against[against$method == method & against$data == cell$data & against$n == cell$n, ]
			row[[paste("against", method)]] = if (nrow(x) == 0) "" else sprintf("%+.1f (%.1f)%s", x$mean, x$se, if (x$clear) "*" else "")
		}
		row
	}))
	table(shown)
	say("## Single effects: how often is the truth within 1.96 standard errors, in %\n")
	of = effects[!is.na(effects$covered), ]
	table(do.call(rbind, lapply(seq_len(nrow(cells)), function(i){
		cell = cells[i, ]
		row = data.frame(data = cell$data, n = cell$n)
		for (method in unique(of$method)){
			x = of[of$data == cell$data & of$n == cell$n & of$method == method, ]
			row[[method]] = mean_se(x$covered, 0, 100)
			row[[paste("no se,", method)]] = sprintf("%.1f", 100 * mean(x$without_se))
		}
		row
	})))
	say("## Seconds\n")
	seconds = round(tapply(effects$seconds, list(effects$method, effects$n), mean), 1)
	table(data.frame(method = rownames(seconds), seconds, check.names = FALSE))
}

if (!is.null(averages)){
	known = averages[averages$target != "test", ]
	known$covered = abs(known$estimate - known$truth) <= stats::qnorm(0.975) * known$se
	tests = averages[averages$target == "test", ]
	share = function(x) sprintf("%.1f (%.1f)", 100 * mean(x), 100 * sqrt(mean(x) * (1 - mean(x)) / length(x)))
	say("## The pass mark: intervals for the average effect, and the test\n")
	main = known[known$method == "YARF_causal" & known$target == "all" & !(known$data %in% WITHOUT_OVERLAP), ]
	for (i in which(!duplicated(main[c("data", "n")]))){
		x = main[main$data == main$data[i] & main$n == main$n[i], ]
		say("- 95% intervals for the average effect, ", x$data[1], ", n = ", x$n[1], ": ", share(x$covered), "% hold it, ", passed(mean(x$covered) >= 0.92 && mean(x$covered) <= 0.97))
	}
	say("- all of these together: ", share(main$covered), "%, ", passed(mean(main$covered) >= 0.92 && mean(main$covered) <= 0.97))
	null = tests[tests$method == "YARF_causal" & tests$data %in% c("none", "constant"), ]
	for (i in which(!duplicated(null[c("data", "n")]))){
		x = null[null$data == null$data[i] & null$n == null$n[i], ]
		say("- the test without any differences, ", x$data[1], ", n = ", x$n[1], ": rejects in ", share(x$p < 0.05), "% of ", nrow(x), ", ", passed(mean(x$p < 0.05) >= 0.03 && mean(x$p < 0.05) <= 0.07))
	}
	if (nrow(null) > 0) say("- both together: ", share(null$p < 0.05), "%, ", passed(mean(null$p < 0.05) >= 0.03 && mean(null$p < 0.05) <= 0.07))
	say("\n## Average effects\n")
	say("bias and sd: of the estimates. se: the mean of the standard errors, which should be the sd.\n")
	groups = split(known, interaction(known$method, known$target, known$n, factor(known$data, unique(known$data)), drop = TRUE, lex.order = FALSE))
	table(do.call(rbind, lapply(groups, function(x) data.frame(data = x$data[1], n = x$n[1], target = x$target[1], method = x$method[1], reps = nrow(x), truth = sprintf("%.3f", x$truth[1]), bias = sprintf("%+.3f (%.3f)", mean(x$estimate - x$truth), sd(x$estimate) / sqrt(nrow(x))),
		sd = sprintf("%.3f", sd(x$estimate)), se = sprintf("%.3f", mean(x$se)), "covered, %" = share(x$covered), check.names = FALSE))))
	say("## The test for differences: how often p < 0.05, in %\n")
	groups = split(tests, interaction(tests$method, tests$n, factor(tests$data, unique(tests$data)), drop = TRUE))
	table(do.call(rbind, lapply(groups, function(x) data.frame(data = x$data[1], n = x$n[1], differences = if (x$data[1] %in% c("none", "constant")) "no" else "yes", method = x$method[1], reps = nrow(x), rejected = share(x$p < 0.05)))))
}
writeLines(lines, file.path(out, "summary.md"))
cat(lines, sep = "\n")
